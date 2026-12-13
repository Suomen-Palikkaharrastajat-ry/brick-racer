module DebrisTest exposing (suite)

{-| Unit tests for part-accurate car and scenery destruction (`Racer.Debris`,
`Racer.Analyze`, `Racer.Render`, `Racer.Scenery`, and `Racer.SceneryParts`
integration).

Verifies:

  - Every preset starter car breaks into its exact constituent LDraw part files
    and resolved LDraw colour codes with zero `Generic` pieces.
  - `t = 0` world pose accuracy (`< 1e-3 m`) for chassis parts, steered
    turntable bogie parts, and steered/spun wheels against `Render.renderVehicle`.
  - Detached brick bursts and car-to-car bump bursts emit real car parts (`0`
    `Generic`), while finish confetti remains `Generic`.
  - Large custom cars respect the per-wreck cap via `evenSample`.
  - Lazy `Scenery.ensurePartModels` and `Scenery.ensureClusterModels` caching
    and exact `t = 0` building cluster world pose accuracy.
  - Ballistic `Debris.step` gravity, terrain bounce, spin, and lifetime expiry.

-}

import Dict exposing (Dict)
import Expect exposing (FloatingPointTolerance(..))
import Game.MapParams as Map
import LDraw.Catalog as Catalog
import LDraw.Document as Document
import LDraw.Geometry as Geometry
import LDraw.Resolve exposing (PartCache, PartStatus(..))
import LDraw.Types exposing (LDrawLine(..))
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Racer.Analyze as Analyze exposing (AnalyzedVehicle, CarSubAssembly(..))
import Racer.Debris as Debris exposing (BurstParams, DebrisLook(..), DebrisPiece)
import Racer.Ingest as Ingest
import Racer.Physics as Physics
import Racer.Render as Render
import Racer.Scenery as Scenery
import Racer.SceneryParts as SceneryParts exposing (ShatterPlan(..))
import Racer.Track as Track
import Racer.Types exposing (ObstacleKind(..), PhysicsState, TrackObstacle, lduPerMeter)
import Test exposing (Test, describe, test)


{-| Full debris test suite.
-}
suite : Test
suite =
    describe "Part-accurate car & scenery debris"
        [ carPartIdentitySuite
        , worldPoseAccuracySuite
        , burstAndConfettiSuite
        , sceneryClusterIntegrationSuite
        , physicsStepSuite
        ]



-- ── Helpers ───────────────────────────────────────────────────────────────────


unitBoxLines : List LDrawLine
unitBoxLines =
    let
        q a b c d =
            Quad { color = 16, p1 = a, p2 = b, p3 = c, p4 = d }

        p000 =
            vec3 -10 -12 -10

        p100 =
            vec3 10 -12 -10

        p010 =
            vec3 -10 12 -10

        p110 =
            vec3 10 12 -10

        p001 =
            vec3 -10 -12 10

        p101 =
            vec3 10 -12 10

        p011 =
            vec3 -10 12 10

        p111 =
            vec3 10 12 10
    in
    [ Comment "0 BFC CERTIFY CCW"
    , q p001 p101 p111 p011
    , q p100 p000 p010 p110
    , q p000 p100 p101 p001
    , q p110 p010 p011 p111
    , q p100 p110 p111 p101
    , q p010 p000 p001 p011
    ]


cacheForFiles : List String -> PartCache
cacheForFiles files =
    List.foldl (\f acc -> Dict.insert f (Loaded unitBoxLines) acc) Dict.empty files


resolveColor : Int -> Int
resolveColor c =
    if c == 16 || c == -1 then
        15

    else
        c


defaultBurst : Float -> BurstParams
defaultBurst groundS =
    { center = vec3 0 0.25 0
    , baseVelocity = vec3 0 0 0
    , outwardSpeed = 3.2
    , upwardSpeed = 3.8
    , spreadSpeed = 1.6
    , maxSpinRate = 9.0
    , lifetimeMin = 3.6
    , lifetimeMax = 4.6
    , groundS = groundS
    , maxPieces = 96
    }


samplePhysics : AnalyzedVehicle -> PhysicsState
samplePhysics analyzed =
    let
        track =
            Track.generate (Track.trackConfigFor { biome = Map.Farmland, season = Map.Summer, weather = Map.Clear, seed = 42 })

        base =
            Physics.initPhysics track analyzed.spec

        wheelCount =
            List.length analyzed.meshes.wheelMeshes
    in
    { base
        | position = vec3 12.5 3.4 -18.2
        , yaw = 0.62
        , pitch = -0.14
        , roll = 0.09
        , steerAngle = 0.31
        , wheelSpinAngles = List.indexedMap (\i _ -> 0.45 + toFloat i * 0.7) (List.repeat wheelCount 0)
    }


sortedMultiset : List comparable -> List comparable
sortedMultiset =
    List.sort


lduToMetersMat : Mat4
lduToMetersMat =
    let
        s =
            1.0 / lduPerMeter
    in
    Mat4.makeScale3 s s s


vecDistance : Vec3 -> Vec3 -> Float
vecDistance a b =
    Vec3.distance a b


expectCloseVec3 : Float -> Vec3 -> Vec3 -> Expect.Expectation
expectCloseVec3 tol expected actual =
    Expect.atMost tol (vecDistance expected actual)


isGenericLook : DebrisPiece -> Bool
isGenericLook piece =
    case piece.look of
        Generic ->
            True

        _ ->
            False


partTuple : DebrisPiece -> Maybe ( String, Int )
partTuple piece =
    case piece.look of
        Part { file, colorCode } ->
            Just ( file, colorCode )

        _ ->
            Nothing



-- ── 1. Exact Car Part Identity & Colors ───────────────────────────────────────


carPartIdentitySuite : Test
carPartIdentitySuite =
    describe "car wreck exact constituent parts and colors"
        (List.map testPresetCarWreck Ingest.presets
            ++ [ test "offline car populates fallbackPartModels and still emits 0 Generic pieces" <|
                    \_ ->
                        case List.head Ingest.presets of
                            Nothing ->
                                Expect.fail "No presets defined"

                            Just preset ->
                                let
                                    doc =
                                        Document.parse preset.ldrText

                                    analyzed =
                                        Analyze.analyzeDocument preset.nameEn doc Dict.empty Catalog.emptyPartIndex

                                    props =
                                        Scenery.ensurePartModels Dict.empty
                                            analyzed.meshes.fallbackPartModels
                                            (List.map .file analyzed.meshes.debrisParts)
                                            Scenery.empty

                                    phys =
                                        samplePhysics analyzed

                                    ( pieces, _ ) =
                                        Debris.spawnFromPlacedParts 42
                                            (Scenery.lookupPartModel props)
                                            (defaultBurst phys.progressS)
                                            (Render.carPlacedParts phys analyzed.spec analyzed.meshes)
                                in
                                Expect.all
                                    [ \_ -> Expect.greaterThan 0 (Dict.size analyzed.meshes.fallbackPartModels)
                                    , \_ -> Expect.equal (List.length analyzed.meshes.debrisParts) (List.length pieces)
                                    , \_ -> Expect.equal 0 (List.length (List.filter isGenericLook pieces))
                                    ]
                                    ()
               , test "huge custom car over cap uses evenSample and preserves 0 Generic pieces" <|
                    \_ ->
                        let
                            manyParts =
                                List.range 0 199
                                    |> List.map
                                        (\i ->
                                            { part =
                                                { file = "3001.dat"
                                                , color = modBy 15 i + 1
                                                , localToParent = Mat4.makeTranslate3 (toFloat i * 20) 0 0
                                                }
                                            , parentWorld = lduToMetersMat
                                            }
                                        )

                            cache =
                                cacheForFiles [ "3001.dat" ]

                            props =
                                Scenery.ensurePartModels cache Dict.empty [ "3001.dat" ] Scenery.empty

                            ( pieces, _ ) =
                                Debris.spawnFromPlacedParts 99
                                    (Scenery.lookupPartModel props)
                                    (defaultBurst 0)
                                    manyParts
                        in
                        Expect.all
                            [ \_ -> Expect.equal 96 (List.length pieces)
                            , \_ -> Expect.equal 0 (List.length (List.filter isGenericLook pieces))
                            ]
                            ()
               ]
        )


testPresetCarWreck : { a | nameEn : String, ldrText : String } -> Test
testPresetCarWreck preset =
    test ("preset '" ++ preset.nameEn ++ "' wrecks into exact files and LDraw colors with 0 Generic pieces") <|
        \_ ->
            let
                doc =
                    Document.parse preset.ldrText

                placements =
                    Document.flattenedPlacements doc

                partFiles =
                    List.map .part placements

                cache =
                    cacheForFiles partFiles

                analyzed =
                    Analyze.analyzeDocument preset.nameEn doc cache Catalog.emptyPartIndex

                props =
                    Scenery.ensurePartModels cache analyzed.meshes.fallbackPartModels partFiles Scenery.empty

                phys =
                    samplePhysics analyzed

                ( pieces, _ ) =
                    Debris.spawnFromPlacedParts 7
                        (Scenery.lookupPartModel props)
                        (defaultBurst phys.progressS)
                        (Render.carPlacedParts phys analyzed.spec analyzed.meshes)

                expectedPairs =
                    placements
                        |> List.map (\p -> ( p.part, resolveColor p.color ))
                        |> sortedMultiset

                actualPairs =
                    pieces
                        |> List.filterMap partTuple
                        |> sortedMultiset
            in
            Expect.all
                [ \_ -> Expect.equal (List.length placements) (List.length analyzed.meshes.debrisParts)
                , \_ -> Expect.equal 0 (List.length (List.filter isGenericLook pieces))
                , \_ -> Expect.equal expectedPairs actualPairs
                , \_ ->
                    -- Every constituent part must resolve in Scenery.lookupPartModel
                    Expect.equal True
                        (List.all (\f -> Scenery.lookupPartModel props f /= Nothing) partFiles)
                ]
                ()



-- ── 2. t = 0 World Pose Accuracy (< 1e-3 m) ───────────────────────────────────


worldPoseAccuracySuite : Test
worldPoseAccuracySuite =
    describe "t = 0 world pose accuracy (< 1e-3 m)"
        [ test "chassis, steered turntable bogie, and steered/spun wheels match live Render pose" <|
            \_ ->
                case Ingest.findPresetById "turntable-kart" of
                    Nothing ->
                        Expect.fail "Missing turntable-kart preset"

                    Just preset ->
                        let
                            doc =
                                Document.parse preset.ldrText

                            placements =
                                Document.flattenedPlacements doc

                            cache =
                                cacheForFiles (List.map .part placements)

                            analyzed =
                                Analyze.analyzeDocument preset.nameEn doc cache Catalog.emptyPartIndex

                            props =
                                Scenery.ensurePartModels cache analyzed.meshes.fallbackPartModels (List.map .part placements) Scenery.empty

                            phys =
                                samplePhysics analyzed

                            placedParts =
                                Render.carPlacedParts phys analyzed.spec analyzed.meshes

                            ( pieces, _ ) =
                                Debris.spawnFromPlacedParts 123
                                    (Scenery.lookupPartModel props)
                                    (defaultBurst phys.progressS)
                                    placedParts

                            -- Check an off-center vertex in prop-local LDU space so rotation + translation are BOTH tested
                            sampleVertex =
                                vec3 7.0 -5.0 9.0

                            maxErr =
                                List.map2
                                    (\placed piece ->
                                        let
                                            expectedWorldMat =
                                                Mat4.mul placed.parentWorld placed.part.localToParent

                                            actualWorldMat =
                                                Debris.pieceWorldMatrix 1.0 piece

                                            expectedPt =
                                                Mat4.transform expectedWorldMat sampleVertex

                                            actualPt =
                                                Mat4.transform actualWorldMat sampleVertex

                                            expectedCenter =
                                                Mat4.transform expectedWorldMat piece.pivot
                                        in
                                        max (vecDistance expectedPt actualPt) (vecDistance expectedCenter piece.position)
                                    )
                                    placedParts
                                    pieces
                                    |> List.maximum
                                    |> Maybe.withDefault 999.0

                            hasWheelParts =
                                List.any
                                    (\p ->
                                        case p.subAssembly of
                                            Wheel _ ->
                                                True

                                            _ ->
                                                False
                                    )
                                    analyzed.meshes.debrisParts

                            hasBogieParts =
                                List.any (\p -> p.subAssembly == Bogie) analyzed.meshes.debrisParts
                        in
                        Expect.all
                            [ \_ -> Expect.equal True hasWheelParts
                            , \_ -> Expect.equal True hasBogieParts
                            , \_ -> Expect.atMost 1.0e-3 maxErr
                            ]
                            ()
        , test "steered and spun wheels move away from their zero-steer/zero-spin pose" <|
            \_ ->
                case Ingest.findPresetById "turntable-kart" of
                    Nothing ->
                        Expect.fail "Missing turntable-kart preset"

                    Just preset ->
                        let
                            doc =
                                Document.parse preset.ldrText

                            placements =
                                Document.flattenedPlacements doc

                            cache =
                                cacheForFiles (List.map .part placements)

                            analyzed =
                                Analyze.analyzeDocument preset.nameEn doc cache Catalog.emptyPartIndex

                            physSteered =
                                samplePhysics analyzed

                            physZero =
                                { physSteered
                                    | steerAngle = 0.0
                                    , wheelSpinAngles = List.repeat (List.length analyzed.meshes.wheelMeshes) 0.0
                                }

                            sampleVertex =
                                vec3 8.0 10.0 0.0

                            wheelParts =
                                List.filter
                                    (\p ->
                                        case p.subAssembly of
                                            Wheel _ ->
                                                True

                                            _ ->
                                                False
                                    )
                                    analyzed.meshes.debrisParts

                            maxWheelShift =
                                wheelParts
                                    |> List.map
                                        (\part ->
                                            let
                                                mSteered =
                                                    Mat4.mul (Render.subAssemblyParentMatrix physSteered analyzed.spec analyzed.meshes part.subAssembly) part.localToParent

                                                mZero =
                                                    Mat4.mul (Render.subAssemblyParentMatrix physZero analyzed.spec analyzed.meshes part.subAssembly) part.localToParent
                                            in
                                            vecDistance (Mat4.transform mSteered sampleVertex) (Mat4.transform mZero sampleVertex)
                                        )
                                    |> List.maximum
                                    |> Maybe.withDefault 0.0
                        in
                        Expect.greaterThan 0.01 maxWheelShift
        , test "steered front wheel matches explicit Render.renderVehicle wheelWorld formula" <|
            \_ ->
                case Ingest.findPresetById "turntable-kart" of
                    Nothing ->
                        Expect.fail "Missing turntable-kart preset"

                    Just preset ->
                        let
                            doc =
                                Document.parse preset.ldrText

                            placements =
                                Document.flattenedPlacements doc

                            cache =
                                cacheForFiles (List.map .part placements)

                            analyzed =
                                Analyze.analyzeDocument preset.nameEn doc cache Catalog.emptyPartIndex

                            phys =
                                samplePhysics analyzed

                            carInMeters =
                                Mat4.mul (Render.buildCarWorldMatrix phys) lduToMetersMat

                            visualYaw =
                                -phys.steerAngle

                            firstSteerable =
                                analyzed.meshes.wheelMeshes
                                    |> List.indexedMap Tuple.pair
                                    |> List.filter (\( _, wm ) -> wm.wheel.isSteerable)
                                    |> List.head
                        in
                        case firstSteerable of
                            Nothing ->
                                Expect.fail "Expected steerable front wheel on turntable-kart"

                            Just ( idx, { wheel } ) ->
                                let
                                    spin =
                                        phys.wheelSpinAngles
                                            |> List.drop idx
                                            |> List.head
                                            |> Maybe.withDefault 0.0

                                    explicitWheelWorld =
                                        case analyzed.meshes.steeringBogie of
                                            Just bogie ->
                                                carInMeters
                                                    |> (\m -> Mat4.mul m (Mat4.makeTranslate bogie.pivotLdu))
                                                    |> (\m -> Mat4.mul m (Mat4.makeRotate visualYaw (vec3 0 1 0)))
                                                    |> (\m -> Mat4.mul m (Mat4.makeTranslate (Vec3.sub wheel.localHubPosLdu bogie.pivotLdu)))
                                                    |> (\m -> Mat4.mul m (Mat4.makeRotate spin wheel.spinAxis))

                                            Nothing ->
                                                carInMeters
                                                    |> (\m -> Mat4.mul m (Mat4.makeTranslate wheel.localHubPosLdu))
                                                    |> (\m -> Mat4.mul m (Mat4.makeRotate visualYaw (vec3 0 1 0)))
                                                    |> (\m -> Mat4.mul m (Mat4.makeRotate spin wheel.spinAxis))

                                    explicitFull =
                                        explicitWheelWorld
                                            |> (\m -> Mat4.mul m (Mat4.makeTranslate (Vec3.negate wheel.localHubPosLdu)))
                                            |> (\m -> Mat4.mul m analyzed.spec.modelToCarMatrix)

                                    actualFull =
                                        Render.subAssemblyParentMatrix phys analyzed.spec analyzed.meshes (Wheel idx)

                                    probe =
                                        vec3 14.0 6.0 -9.0
                                in
                                expectCloseVec3 1.0e-5
                                    (Mat4.transform explicitFull probe)
                                    (Mat4.transform actualFull probe)
        ]



-- ── 3. Detached Bricks, Bump Bursts & Finish Confetti ─────────────────────────


burstAndConfettiSuite : Test
burstAndConfettiSuite =
    describe "detached bricks, bump bursts, and finish confetti"
        [ test "BrickDetached (spawnRandomPlacedParts) emits 3 real car parts with 0 Generic" <|
            \_ ->
                case Ingest.findPresetById "pinewood-classic" of
                    Nothing ->
                        Expect.fail "Missing pinewood-classic preset"

                    Just preset ->
                        let
                            doc =
                                Document.parse preset.ldrText

                            placements =
                                Document.flattenedPlacements doc

                            cache =
                                cacheForFiles (List.map .part placements)

                            analyzed =
                                Analyze.analyzeDocument preset.nameEn doc cache Catalog.emptyPartIndex

                            props =
                                Scenery.ensurePartModels cache analyzed.meshes.fallbackPartModels (List.map .part placements) Scenery.empty

                            phys =
                                samplePhysics analyzed

                            ( pieces, _ ) =
                                Debris.spawnRandomPlacedParts 55
                                    (Scenery.lookupPartModel props)
                                    3
                                    (defaultBurst phys.progressS)
                                    (Render.carPlacedParts phys analyzed.spec analyzed.meshes)

                            validPairs =
                                List.map (\p -> ( p.part, resolveColor p.color )) placements
                        in
                        Expect.all
                            [ \_ -> Expect.equal 3 (List.length pieces)
                            , \_ -> Expect.equal 0 (List.length (List.filter isGenericLook pieces))
                            , \_ ->
                                Expect.equal True
                                    (List.all
                                        (\pc ->
                                            case partTuple pc of
                                                Just pair ->
                                                    List.member pair validPairs

                                                Nothing ->
                                                    False
                                        )
                                        pieces
                                    )
                            ]
                            ()
        , test "car-car bump (spawnSampledPartBurst) emits 4 real car parts with 0 Generic" <|
            \_ ->
                case Ingest.findPresetById "pinewood-classic" of
                    Nothing ->
                        Expect.fail "Missing pinewood-classic preset"

                    Just preset ->
                        let
                            doc =
                                Document.parse preset.ldrText

                            placements =
                                Document.flattenedPlacements doc

                            cache =
                                cacheForFiles (List.map .part placements)

                            analyzed =
                                Analyze.analyzeDocument preset.nameEn doc cache Catalog.emptyPartIndex

                            props =
                                Scenery.ensurePartModels cache analyzed.meshes.fallbackPartModels (List.map .part placements) Scenery.empty

                            partSpecs =
                                List.map (\p -> { file = p.file, color = p.color, localToParent = p.localToParent }) analyzed.meshes.debrisParts

                            ( pieces, _ ) =
                                Debris.spawnSampledPartBurst 88
                                    (Scenery.lookupPartModel props)
                                    (vec3 2 1 3)
                                    10.0
                                    4
                                    partSpecs
                                    analyzed.meshes.debrisColors
                        in
                        Expect.all
                            [ \_ -> Expect.equal 4 (List.length pieces)
                            , \_ -> Expect.equal 0 (List.length (List.filter isGenericLook pieces))
                            ]
                            ()
        , test "finish confetti (spawnConfetti) stays Generic" <|
            \_ ->
                let
                    ( pieces, _ ) =
                        Debris.spawnConfetti 42 (vec3 0 1 100) 100.0
                in
                Expect.all
                    [ \_ -> Expect.equal 28 (List.length pieces)
                    , \_ -> Expect.equal True (List.all isGenericLook pieces)
                    ]
                    ()
        ]



-- ── 4. Scenery & Building Cluster Integration ─────────────────────────────────


sceneryClusterIntegrationSuite : Test
sceneryClusterIntegrationSuite =
    describe "Scenery Props lazy caching & cluster pose integration"
        [ test "clusterDetailOptions uses BoxStuds without hollows or lines" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal Geometry.BoxStuds Scenery.clusterDetailOptions.studs
                    , \_ -> Expect.equal False Scenery.clusterDetailOptions.includeHollows
                    , \_ -> Expect.equal False Scenery.clusterDetailOptions.includeLines
                    ]
                    ()
        , test "building clusters cache lazily in Props and match parent world pose at t = 0" <|
            \_ ->
                let
                    cottageObs : TrackObstacle
                    cottageObs =
                        { id = 7
                        , s = 50.0
                        , position = vec3 8.0 2.0 50.0
                        , yaw = 0.75
                        , radiusM = 1.6
                        , heightM = 2.0
                        , kind = Cottage
                        }
                in
                case SceneryParts.shatterSpec Map.Summer cottageObs of
                    IndividualParts _ ->
                        Expect.fail "Expected Cottage to shatter into BuildingClusters"

                    BuildingClusters { clusters } ->
                        let
                            cottageParts =
                                SceneryParts.partsForModel "cottage"

                            cache =
                                cacheForFiles (List.map .file cottageParts)

                            refreshed =
                                Scenery.refresh cache Scenery.empty

                            propsBeforeSmash =
                                refreshed.props

                            propsAfterSmash =
                                Scenery.ensureClusterModels cache clusters propsBeforeSmash

                            parentWorld =
                                Scenery.obstacleWorldMatrix Map.Summer propsAfterSmash cottageObs

                            ( pieces, _ ) =
                                Debris.spawnFromClusters 11
                                    (Scenery.lookupClusterModel propsAfterSmash)
                                    parentWorld
                                    (defaultBurst cottageObs.s)
                                    clusters

                            probe =
                                vec3 12.0 24.0 -8.0

                            maxPoseErr =
                                List.map
                                    (\piece ->
                                        let
                                            actualMat =
                                                Debris.pieceWorldMatrix 1.0 piece
                                        in
                                        vecDistance (Mat4.transform parentWorld probe) (Mat4.transform actualMat probe)
                                    )
                                    pieces
                                    |> List.maximum
                                    |> Maybe.withDefault 999.0

                            allClusters =
                                List.all
                                    (\piece ->
                                        case piece.look of
                                            Cluster key ->
                                                Scenery.lookupClusterModel propsAfterSmash key /= Nothing

                                            _ ->
                                                False
                                    )
                                    pieces
                        in
                        Expect.all
                            [ \_ -> Expect.equal 0 (Dict.size propsBeforeSmash.clusterModels)
                            , \_ -> Expect.equal (List.length clusters) (Dict.size propsAfterSmash.clusterModels)
                            , \_ -> Expect.equal (List.length clusters) (List.length pieces)
                            , \_ -> Expect.equal True allClusters
                            , \_ -> Expect.atMost 1.0e-3 maxPoseErr
                            ]
                            ()
        ]



-- ── 5. Ballistic Step Physics ─────────────────────────────────────────────────


physicsStepSuite : Test
physicsStepSuite =
    describe "Debris.step physics"
        [ test "integrates gravity, advances spinAngle, and expires finished pieces" <|
            \_ ->
                let
                    track =
                        Track.generate (Track.trackConfigFor { biome = Map.Farmland, season = Map.Summer, weather = Map.Clear, seed = 42 })

                    fallingPiece : DebrisPiece
                    fallingPiece =
                        { position = vec3 0 50 10
                        , velocity = vec3 2 0 0
                        , orient = Mat4.identity
                        , pivot = vec3 0 0 0
                        , spinAxis = vec3 0 1 0
                        , spinAngle = 0.0
                        , spinRate = 4.0
                        , radius = 0.06
                        , look = Part { file = "3001.dat", colorCode = 4 }
                        , color = vec3 0.8 0.1 0.1
                        , age = 0.0
                        , lifetime = 2.0
                        , groundS = -1.0
                        }

                    expiringPiece : DebrisPiece
                    expiringPiece =
                        { fallingPiece | age = 1.95 }

                    after =
                        Debris.step 0.1 track [ fallingPiece, expiringPiece ]
                in
                case after of
                    [ single ] ->
                        Expect.all
                            [ \_ -> Expect.within (Absolute 1.0e-4) -0.981 (Vec3.getY single.velocity)
                            , \_ -> Expect.within (Absolute 1.0e-4) 0.4 single.spinAngle
                            , \_ -> Expect.within (Absolute 1.0e-4) 0.1 single.age
                            ]
                            ()

                    _ ->
                        Expect.fail ("Expected exactly 1 surviving piece, got " ++ String.fromInt (List.length after))
        ]
