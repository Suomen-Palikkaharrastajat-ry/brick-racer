module Racer.Debris exposing
    ( BurstParams
    , ClusterRef
    , DebrisLook(..)
    , DebrisPiece
    , PartSpec
    , PlacedPart
    , evenSample
    , landingRadiusM
    , linearPart
    , pieceWorldMatrix
    , propPivotAndRadius
    , spawnConfetti
    , spawnFromClusters
    , spawnFromParts
    , spawnFromPlacedParts
    , spawnGenericBurst
    , spawnRandomPlacedParts
    , spawnSampledPartBurst
    , step
    )

{-| Part-accurate ballistic debris particles for wrecked cars, detached car
parts, smashed scenery/buildings, and celebratory finish confetti.

Each `DebrisPiece` carries its exact world center (`position`), linear
orientation + scale (`orient`), local pivot in prop space (`pivot`), tumble
axis/angle/rate, and visual `DebrisLook`:

  - `Part { file, colorCode }` — a single catalog LDraw `.dat` part drawn with
    its exact LDraw colour tint (`Game.BrickLook.colour`).
  - `Cluster String` — a pre-partitioned multi-brick building sub-model cached
    lazily on smash, drawn with its baked brick colours (`noTint`).
  - `Generic` — celebratory finish confetti or fallback brick particles.

At `age = 0` (`spinAngle = 0`, `fade = 1`), `pieceWorldMatrix` reproduces the
exact parent placement transform (`W_part = W_parent * localToParent`) so parts
and building clusters begin at their exact assembled poses before flying apart.

-}

import Array
import Game.BrickLook as BrickLook
import Game.BrickProps exposing (PropModel)
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Racer.Track as Track
import Racer.Types exposing (GeneratedTrack, lduPerMeter, lduToMeters)
import Random


{-| Visual representation of a ballistic debris piece.
-}
type DebrisLook
    = Generic
    | Part { file : String, colorCode : Int }
    | Cluster String


{-| One constituent LDraw part placement in Y-up LDU parent space
(`localToParent = F * M * F`, where `F = diag(1, -1, -1)`).
-}
type alias PartSpec =
    { file : String
    , color : Int
    , localToParent : Mat4
    }


{-| A constituent part paired with its live parent world transform (in meters),
allowing articulated sub-assemblies (wheels, steering bogies, knuckles) to
carry their own live pose at wreck time.
-}
type alias PlacedPart =
    { part : PartSpec
    , parentWorld : Mat4
    }


{-| Minimal descriptor of a spatial building cluster for debris spawning.
-}
type alias ClusterRef =
    { key : String
    , boundsCenterLdu : Vec3
    , radiusLdu : Float
    }


{-| Ballistic debris particle knocked off a racer, ejected from a wreck,
shattered from roadside scenery, or showered as finish confetti.

`groundS` is the track arc length near which the piece lands on the terrain
(a negative value means it never lands and just falls).

-}
type alias DebrisPiece =
    { position : Vec3
    , velocity : Vec3
    , orient : Mat4
    , pivot : Vec3
    , spinAxis : Vec3
    , spinAngle : Float
    , spinRate : Float
    , radius : Float
    , look : DebrisLook
    , color : Vec3
    , age : Float
    , lifetime : Float
    , groundS : Float
    }


{-| Kinematic parameters for scattering a burst of parts or clusters.
-}
type alias BurstParams =
    { center : Vec3
    , baseVelocity : Vec3
    , outwardSpeed : Float
    , upwardSpeed : Float
    , spreadSpeed : Float
    , maxSpinRate : Float
    , lifetimeMin : Float
    , lifetimeMax : Float
    , groundS : Float
    , maxPieces : Int
    }


{-| Extract the upper-left 3×3 linear part of a 4×4 matrix (zeroing
translation while preserving rotation, scale, and reflections).
-}
linearPart : Mat4 -> Mat4
linearPart mat =
    let
        m =
            Mat4.toRecord mat
    in
    Mat4.fromRecord { m | m14 = 0, m24 = 0, m34 = 0 }


{-| Compute a comfortable resting half-height in meters from a prop's LDU
bounding box size, so flat plates do not hover and thick clusters do not sink.
-}
landingRadiusM : Vec3 -> Float
landingRadiusM propSizeLdu =
    let
        s =
            Vec3.toRecord propSizeLdu

        hx =
            abs s.x * 0.5

        hy =
            abs s.y * 0.5

        hz =
            abs s.z * 0.5

        minH =
            min hx (min hy hz)

        avgH =
            (hx + hy + hz) / 3.0
    in
    clamp 0.025 0.45 (lduToMeters (minH * 0.5 + avgH * 0.5))


{-| Geometric center (`pivot` in Y-up LDU prop space) and resting landing
radius (`radius` in meters) of a built `PropModel`.
-}
propPivotAndRadius : PropModel -> { pivot : Vec3, radius : Float }
propPivotAndRadius prop =
    { pivot = Vec3.scale 0.5 (Vec3.add prop.boundsMin prop.boundsMax)
    , radius = landingRadiusM prop.propSize
    }


{-| Compose the world model matrix for rendering a `Part` or `Cluster` piece at
its current `position`, `spinAngle`, `spinAxis`, `orient`, `pivot`, and fade
scale. At `spinAngle = 0` and `scaleFade = 1`, this reproduces the exact
assembled placement matrix `W_part`.
-}
pieceWorldMatrix : Float -> DebrisPiece -> Mat4
pieceWorldMatrix scaleFade piece =
    let
        rotMat =
            if abs piece.spinAngle < 1.0e-6 then
                Mat4.identity

            else
                Mat4.makeRotate piece.spinAngle piece.spinAxis

        scaleMat =
            if abs (scaleFade - 1.0) < 1.0e-6 then
                Mat4.identity

            else
                Mat4.makeScale3 scaleFade scaleFade scaleFade
    in
    Mat4.makeTranslate piece.position
        |> (\m -> Mat4.mul m rotMat)
        |> (\m -> Mat4.mul m scaleMat)
        |> (\m -> Mat4.mul m piece.orient)
        |> (\m -> Mat4.mul m (Mat4.makeTranslate (Vec3.negate piece.pivot)))


{-| Evenly subsample a list down to at most `cap` items while preserving order.
Returns the original list unchanged when `List.length items <= cap`.
-}
evenSample : Int -> List a -> List a
evenSample cap items =
    let
        n =
            List.length items
    in
    if cap <= 0 then
        []

    else if n <= cap then
        items

    else
        let
            arr =
                Array.fromList items
        in
        List.range 0 (cap - 1)
            |> List.filterMap (\i -> Array.get ((i * n) // cap) arr)


{-| Integrate tumbling debris particles: gravity, damped bounces on the
terrain, ground friction, spin damping, and expiry after their lifetime.
-}
step : Float -> GeneratedTrack -> List DebrisPiece -> List DebrisPiece
step dt track pieces =
    pieces
        |> List.filterMap
            (\p ->
                let
                    nextAge =
                        p.age + dt
                in
                if nextAge >= p.lifetime then
                    Nothing

                else
                    let
                        fallVel =
                            Vec3.add p.velocity (vec3 0 (-9.81 * dt) 0)

                        movedPos =
                            Vec3.add p.position (Vec3.scale dt fallVel)

                        halfHeight =
                            max 0.02 p.radius

                        groundY =
                            if p.groundS < 0.0 then
                                -1.0e9

                            else
                                Track.groundHeightAt track p.groundS (Vec3.getX movedPos) (Vec3.getZ movedPos) + halfHeight
                    in
                    if Vec3.getY movedPos <= groundY then
                        let
                            vy =
                                Vec3.getY fallVel

                            bounceVy =
                                if vy < -1.2 then
                                    -vy * 0.32

                                else
                                    0.0
                        in
                        Just
                            { p
                                | position = vec3 (Vec3.getX movedPos) groundY (Vec3.getZ movedPos)
                                , velocity = vec3 (Vec3.getX fallVel * 0.8) bounceVy (Vec3.getZ fallVel * 0.8)
                                , spinAngle = p.spinAngle + p.spinRate * dt
                                , spinRate = p.spinRate * 0.75
                                , age = nextAge
                            }

                    else
                        Just
                            { p
                                | position = movedPos
                                , velocity = fallVel
                                , spinAngle = p.spinAngle + p.spinRate * dt
                                , age = nextAge
                            }
            )


{-| Spawn exact constituent LDraw parts sharing a single parent world transform
(used for small/medium roadside scenery models).
-}
spawnFromParts :
    Int
    -> (String -> Maybe PropModel)
    -> Mat4
    -> BurstParams
    -> List PartSpec
    -> ( List DebrisPiece, Int )
spawnFromParts seed lookupProp parentWorld params parts =
    spawnFromPlacedParts seed
        lookupProp
        params
        (List.map (\p -> { part = p, parentWorld = parentWorld }) parts)


{-| Spawn exact constituent LDraw parts where each part carries its own live
parent world transform (used for cars with articulated steering and spinning
wheels).
-}
spawnFromPlacedParts :
    Int
    -> (String -> Maybe PropModel)
    -> BurstParams
    -> List PlacedPart
    -> ( List DebrisPiece, Int )
spawnFromPlacedParts seed lookupProp params placedParts =
    let
        chosen =
            evenSample params.maxPieces placedParts

        stepOne placed ( acc, s ) =
            let
                ( piece, nextS ) =
                    makePartPiece lookupProp params placed s
            in
            ( piece :: acc, nextS )

        ( revPieces, finalSeed ) =
            List.foldl stepOne ( [], Random.initialSeed seed ) chosen
    in
    ( List.reverse revPieces, nextIntSeed finalSeed )


makePartPiece :
    (String -> Maybe PropModel)
    -> BurstParams
    -> PlacedPart
    -> Random.Seed
    -> ( DebrisPiece, Random.Seed )
makePartPiece lookupProp params { part, parentWorld } seed =
    let
        partWorld =
            Mat4.mul parentWorld part.localToParent

        ( pivot, radius ) =
            case lookupProp part.file of
                Just prop ->
                    let
                        pr =
                            propPivotAndRadius prop
                    in
                    ( pr.pivot, pr.radius )

                Nothing ->
                    ( vec3 0 0 0, 0.06 )

        worldPos =
            Mat4.transform partWorld pivot

        resolvedColor =
            resolveColorCode part.color

        ( kin, nextSeed ) =
            Random.step (kinematicsGenerator params worldPos) seed
    in
    ( { position = worldPos
      , velocity = kin.velocity
      , orient = linearPart partWorld
      , pivot = pivot
      , spinAxis = kin.spinAxis
      , spinAngle = 0.0
      , spinRate = kin.spinRate
      , radius = radius
      , look = Part { file = part.file, colorCode = resolvedColor }
      , color = BrickLook.colour resolvedColor
      , age = 0.0
      , lifetime = kin.lifetime
      , groundS = params.groundS
      }
    , nextSeed
    )


{-| Spawn pre-partitioned spatial building clusters at their exact parent
building world pose (`t = 0`).
-}
spawnFromClusters :
    Int
    -> (String -> Maybe PropModel)
    -> Mat4
    -> BurstParams
    -> List { a | key : String, boundsCenterLdu : Vec3, radiusLdu : Float }
    -> ( List DebrisPiece, Int )
spawnFromClusters seed lookupCluster parentWorld params clusters =
    let
        chosen =
            evenSample params.maxPieces clusters

        orient =
            linearPart parentWorld

        stepOne cluster ( acc, s ) =
            let
                ( pivot, radius ) =
                    case lookupCluster cluster.key of
                        Just prop ->
                            if prop.triangleCount > 0 then
                                let
                                    pr =
                                        propPivotAndRadius prop
                                in
                                ( pr.pivot, pr.radius )

                            else
                                ( cluster.boundsCenterLdu, clamp 0.05 0.45 (lduToMeters (cluster.radiusLdu * 0.5)) )

                        Nothing ->
                            ( cluster.boundsCenterLdu, clamp 0.05 0.45 (lduToMeters (cluster.radiusLdu * 0.5)) )

                worldPos =
                    Mat4.transform parentWorld pivot

                ( kin, nextS ) =
                    Random.step (kinematicsGenerator params worldPos) s

                piece =
                    { position = worldPos
                    , velocity = kin.velocity
                    , orient = orient
                    , pivot = pivot
                    , spinAxis = kin.spinAxis
                    , spinAngle = 0.0
                    , spinRate = kin.spinRate
                    , radius = radius
                    , look = Cluster cluster.key
                    , color = vec3 1 1 1
                    , age = 0.0
                    , lifetime = kin.lifetime
                    , groundS = params.groundS
                    }
            in
            ( piece :: acc, nextS )

        ( revPieces, finalSeed ) =
            List.foldl stepOne ( [], Random.initialSeed seed ) chosen
    in
    ( List.reverse revPieces, nextIntSeed finalSeed )


{-| Randomly pick up to `count` distinct placed parts and launch them from
their live world poses (used for `BrickDetached` pop-offs).
-}
spawnRandomPlacedParts :
    Int
    -> (String -> Maybe PropModel)
    -> Int
    -> BurstParams
    -> List PlacedPart
    -> ( List DebrisPiece, Int )
spawnRandomPlacedParts seed lookupProp count params placedParts =
    let
        n =
            List.length placedParts
    in
    if n == 0 || count <= 0 then
        ( [], seed )

    else
        let
            takeN =
                min count n

            pickLoop rem avail s acc =
                if rem <= 0 then
                    ( acc, s )

                else
                    let
                        len =
                            List.length avail

                        ( idx, nextS ) =
                            Random.step (Random.int 0 (max 0 (len - 1))) s

                        chosen =
                            avail |> List.drop idx |> List.head

                        rest =
                            List.take idx avail ++ List.drop (idx + 1) avail
                    in
                    case chosen of
                        Just item ->
                            pickLoop (rem - 1) rest nextS (item :: acc)

                        Nothing ->
                            ( acc, nextS )

            ( sampled, seedAfterPick ) =
                pickLoop takeN placedParts (Random.initialSeed seed) []
        in
        spawnFromPlacedParts (nextIntSeed seedAfterPick) lookupProp params sampled


{-| Sample `count` real parts from a car's part list and burst them from
`origin` (used for car-car bumps and multiplayer bump events when full
per-sub-assembly transforms are not required). Falls back to
`spawnGenericBurst` when `parts` is empty.
-}
spawnSampledPartBurst :
    Int
    -> (String -> Maybe PropModel)
    -> Vec3
    -> Float
    -> Int
    -> List PartSpec
    -> List { r : Float, g : Float, b : Float }
    -> ( List DebrisPiece, Int )
spawnSampledPartBurst seed lookupProp origin groundS count parts fallbackPalette =
    let
        partArr =
            Array.fromList parts

        partCount =
            Array.length partArr
    in
    if partCount == 0 || count <= 0 then
        spawnGenericBurst seed origin groundS fallbackPalette

    else
        let
            s =
                1.0 / lduPerMeter

            scaleMat =
                Mat4.makeScale3 s s s

            genOne =
                Random.map5
                    (\idx ( vx, vy, vz ) axis spin life ->
                        let
                            part =
                                Array.get (modBy partCount idx) partArr
                                    |> Maybe.withDefault { file = "3004.dat", color = 4, localToParent = Mat4.identity }

                            resolvedColor =
                                resolveColorCode part.color

                            ( pivot, radius ) =
                                case lookupProp part.file of
                                    Just prop ->
                                        let
                                            pr =
                                                propPivotAndRadius prop
                                        in
                                        ( pr.pivot, pr.radius )

                                    Nothing ->
                                        ( vec3 0 0 0, 0.06 )
                        in
                        { position = Vec3.add origin (vec3 (vx * 0.04) 0.32 (vz * 0.04))
                        , velocity = vec3 vx vy vz
                        , orient = Mat4.mul scaleMat (linearPart part.localToParent)
                        , pivot = pivot
                        , spinAxis = axis
                        , spinAngle = 0.0
                        , spinRate = spin
                        , radius = radius
                        , look = Part { file = part.file, colorCode = resolvedColor }
                        , color = BrickLook.colour resolvedColor
                        , age = 0.0
                        , lifetime = life
                        , groundS = groundS
                        }
                    )
                    (Random.int 0 (max 0 (partCount - 1)))
                    (Random.map3 (\a b c -> ( a, b, c ))
                        (Random.float -4.8 4.8)
                        (Random.float 2.6 6.2)
                        (Random.float -4.8 4.8)
                    )
                    randomUnitAxis
                    (Random.float -11.0 11.0)
                    (Random.float 2.0 2.8)
        in
        Random.step (Random.list count genOne) (Random.initialSeed seed)
            |> Tuple.mapSecond nextIntSeed


{-| Spawn a small burst of generic brick particles (used only as a fallback
when no concrete part list is available).
-}
spawnGenericBurst : Int -> Vec3 -> Float -> List { r : Float, g : Float, b : Float } -> ( List DebrisPiece, Int )
spawnGenericBurst seed origin groundS palette =
    let
        palArray =
            if List.isEmpty palette then
                [ { r = 0.85, g = 0.16, b = 0.16 }
                , { r = 0.95, g = 0.78, b = 0.12 }
                , { r = 0.15, g = 0.42, b = 0.82 }
                ]

            else
                palette

        genPiece =
            Random.map5
                (\vx vz vy ( axis, spin ) colIdx ->
                    let
                        col =
                            palArray
                                |> List.drop (modBy (List.length palArray) colIdx)
                                |> List.head
                                |> Maybe.withDefault { r = 0.85, g = 0.16, b = 0.16 }
                    in
                    { position = Vec3.add origin (vec3 0 0.32 0)
                    , velocity = vec3 vx vy vz
                    , orient = Mat4.identity
                    , pivot = vec3 0 0 0
                    , spinAxis = axis
                    , spinAngle = vx * 0.4
                    , spinRate = spin
                    , radius = 0.04
                    , look = Generic
                    , color = vec3 col.r col.g col.b
                    , age = 0.0
                    , lifetime = 2.4
                    , groundS = groundS
                    }
                )
                (Random.float -4.8 4.8)
                (Random.float -4.8 4.8)
                (Random.float 2.6 6.2)
                (Random.map2 Tuple.pair randomUnitAxis (Random.float -11.0 11.0))
                (Random.int 0 99)
    in
    Random.step (Random.list 4 genPiece) (Random.initialSeed seed)
        |> Tuple.mapSecond nextIntSeed


{-| Spawn celebratory finish confetti as `Generic` colourful brick particles
flying up and showering down over the winner.
-}
spawnConfetti : Int -> Vec3 -> Float -> ( List DebrisPiece, Int )
spawnConfetti seed origin groundS =
    let
        pal =
            confettiPalette

        genPiece =
            Random.map5
                (\vx vz vy ( axis, spin ) colIdx ->
                    let
                        col =
                            pal
                                |> List.drop (modBy (List.length pal) colIdx)
                                |> List.head
                                |> Maybe.withDefault { r = 0.98, g = 0.78, b = 0.04 }
                    in
                    { position = Vec3.add origin (vec3 (vx * 0.3) 0.5 (vz * 0.3))
                    , velocity = vec3 vx vy vz
                    , orient = Mat4.identity
                    , pivot = vec3 0 0 0
                    , spinAxis = axis
                    , spinAngle = vx * 0.8
                    , spinRate = spin
                    , radius = 0.02
                    , look = Generic
                    , color = vec3 col.r col.g col.b
                    , age = 0.0
                    , lifetime = 4.5
                    , groundS = groundS
                    }
                )
                (Random.float -7.5 7.5)
                (Random.float -7.5 7.5)
                (Random.float 6.0 14.0)
                (Random.map2 Tuple.pair randomUnitAxis (Random.float -16.0 16.0))
                (Random.int 0 99)
    in
    Random.step (Random.list 28 genPiece) (Random.initialSeed seed)
        |> Tuple.mapSecond nextIntSeed



-- ── Internal Helpers ──────────────────────────────────────────────────────────


confettiPalette : List { r : Float, g : Float, b : Float }
confettiPalette =
    [ { r = 0.98, g = 0.78, b = 0.04 }
    , { r = 0.92, g = 0.23, b = 0.23 }
    , { r = 0.22, g = 0.74, b = 0.97 }
    , { r = 0.93, g = 0.28, b = 0.6 }
    , { r = 0.22, g = 0.78, b = 0.44 }
    , { r = 0.98, g = 0.55, b = 0.15 }
    , { r = 0.95, g = 0.95, b = 0.98 }
    ]


resolveColorCode : Int -> Int
resolveColorCode code =
    if code == 16 || code == -1 then
        15

    else
        code


type alias PieceKinematics =
    { velocity : Vec3
    , spinAxis : Vec3
    , spinRate : Float
    , lifetime : Float
    }


kinematicsGenerator : BurstParams -> Vec3 -> Random.Generator PieceKinematics
kinematicsGenerator params worldPos =
    let
        delta =
            Vec3.sub worldPos params.center

        horizDelta =
            vec3 (Vec3.getX delta) 0 (Vec3.getZ delta)

        horizLen =
            Vec3.length horizDelta
    in
    Random.map5
        (\( outMul, upMul, fallAngle ) ( sx, sz ) axis spin life ->
            let
                outDir =
                    if horizLen > 0.02 then
                        Vec3.scale (1.0 / horizLen) horizDelta

                    else
                        vec3 (cos fallAngle) 0 (sin fallAngle)

                vel =
                    params.baseVelocity
                        |> Vec3.add (Vec3.scale (params.outwardSpeed * outMul) outDir)
                        |> Vec3.add (vec3 (sx * params.spreadSpeed) (params.upwardSpeed * upMul) (sz * params.spreadSpeed))
            in
            { velocity = vel
            , spinAxis = axis
            , spinRate = spin
            , lifetime = life
            }
        )
        (Random.map3 (\a b c -> ( a, b, c ))
            (Random.float 0.55 1.35)
            (Random.float 0.55 1.35)
            (Random.float 0 (2.0 * pi))
        )
        (Random.map2 Tuple.pair (Random.float -1.0 1.0) (Random.float -1.0 1.0))
        randomUnitAxis
        (Random.float -params.maxSpinRate params.maxSpinRate)
        (Random.float params.lifetimeMin params.lifetimeMax)


randomUnitAxis : Random.Generator Vec3
randomUnitAxis =
    Random.map2
        (\theta z ->
            let
                r =
                    sqrt (max 0.0 (1.0 - z * z))
            in
            vec3 (r * cos theta) z (r * sin theta)
        )
        (Random.float 0 (2.0 * pi))
        (Random.float -1.0 1.0)


nextIntSeed : Random.Seed -> Int
nextIntSeed seed =
    Tuple.first (Random.step (Random.int 1 999999) seed)
