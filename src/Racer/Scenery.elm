module Racer.Scenery exposing
    ( ArchKind(..)
    , ArchSpot
    , Props
    , archEntities
    , debrisEntities
    , empty
    , obstacleEntities
    , propDetailOptions
    , refresh
    )

{-| The brick-built things along a track: roadside scenery, the start,
checkpoint and finish arches and the loose bricks of a crash.

Every one is a model from `Game.BrickModels` (or, for the crates, barrels,
garden gnomes, brick walls, brick pallets, tile stacks, brick gates and slope
blocks, `Racer.SceneryModels`), made of catalog parts and
loaded like the car (`Game.BrickProps`). Each model is built once into
`Props` and drawn once per piece of scenery with its own model matrix, so a
course with hundreds of trees keeps one copy of the tree's geometry.

Only the looks live here. Where a piece stands and how big its collision
cylinder is stays in `Racer.Track` and `Racer.Physics`; the models are
scaled to the same sizes the old blocky scenery had.

-}

import Dict exposing (Dict)
import Game.BrickLook as BrickLook
import Game.BrickModels as BrickModels
import Game.BrickProps as BrickProps exposing (PropModel)
import Game.MapParams exposing (Season(..))
import LDraw.Geometry as Geometry
import LDraw.Resolve exposing (PartCache)
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Math.Vector4 exposing (Vec4, vec4)
import Racer.SceneryModels as SceneryModels
import Racer.TerrainShader exposing (DebrisPiece)
import Racer.Types exposing (ObstacleKind(..), TrackObstacle, lduPerMeter, lduToMeters)
import WebGL


{-| The prop models built so far, by name, along with their precomputed 1:1
base-to-origin model matrices. A model appears once all its parts are in the
cache; until then the pieces that use it are not drawn.
-}
type alias Props =
    { models : Dict String PropModel
    , fitted : Dict String Mat4
    }


{-| No models yet.
-}
empty : Props
empty =
    { models = Dict.empty
    , fitted = Dict.empty
    }


{-| Every model the racer draws: the scenery and the single bricks of the
arches and the debris.
-}
sources : List ( String, String )
sources =
    [ ( "leafyTree", BrickModels.leafyTree )
    , ( "autumnLeafyTree", BrickModels.leafyTreeIn { leaves = 484 } )
    , ( "pineTree", BrickModels.pineTree )
    , ( "snowyPineTree", BrickModels.pineTreeIn { needles = 288, cap = Just 15 } )
    , ( "palmTree", BrickModels.palmTree )
    , ( "bush", BrickModels.bush )
    , ( "rock", BrickModels.rock )
    , ( "signpost", BrickModels.signpost )
    , ( "hayBale", BrickModels.hayBale )
    , ( "hayStack", BrickModels.hayStack )
    ]
        ++ SceneryModels.all
        ++ [ ( "3001.dat", BrickModels.singlePart "3001.dat" )
           , ( "3003.dat", BrickModels.singlePart "3003.dat" )
           , ( debrisPart, BrickModels.singlePart debrisPart )
           , ( "54200.dat", BrickModels.singlePart "54200.dat" )
           , ( "6141.dat", BrickModels.singlePart "6141.dat" )
           ]


debrisPart : String
debrisPart =
    "3004.dat"


{-| Geometry detail options per scenery prop name: standalone arch and crash
debris single bricks keep full studs and undersides because they tumble or form
overhangs in isolation, while assembled roadside props and 1:1 buildings use
lightweight `BoxStuds` and omit hidden `stud3*`/`stud4*` underside hollows while
retaining seam edge lines for close-up passes.
-}
propDetailOptions : String -> Geometry.DetailOptions
propDetailOptions name =
    if String.endsWith ".dat" name then
        BrickProps.defaultDetailOptions

    else
        { flipYZ = True
        , trackInherit = True
        , studs = Geometry.BoxStuds
        , includeHollows = False
        , includeLines = True
        , includeConditionals = False
        }


{-| Build every model whose parts have all arrived, and list the part files
still to fetch (marked as loading in the returned cache).
-}
refresh : PartCache -> Props -> { props : Props, cache : PartCache, fetch : List String }
refresh cache props =
    let
        result =
            BrickProps.refreshWith propDetailOptions sources cache props.models

        fitted =
            if Dict.size result.props == Dict.size props.models then
                props.fitted

            else
                Dict.foldl
                    (\name prop acc ->
                        if Dict.member name acc then
                            acc

                        else
                            Dict.insert name (fit1to1 prop) acc
                    )
                    props.fitted
                    result.props
    in
    { props = { models = result.props, fitted = fitted }
    , cache = result.cache
    , fetch = result.fetch
    }



-- SCENERY


{-| Render a prop model at genuine 1:1 vehicle scale (160 LDU = 1.0 m,
so 1 LDU = 0.00625 m) without non-uniform or Duplo stretching.
-}
fit1to1 : PropModel -> Mat4
fit1to1 prop =
    let
        s =
            1.0 / lduPerMeter

        h =
            max 0.001 (Vec3.getY (BrickProps.size prop))
    in
    BrickProps.fitHeight (s * h) prop


{-| Which model a scenery piece is drawn with (at 1:1 vehicle scale, base on the
ground). Leafy trees turn dark orange in autumn and pines wear snow caps in
winter.
-}
modelNameFor : Season -> TrackObstacle -> String
modelNameFor season obs =
    case obs.kind of
        LeafyTree ->
            if season == Autumn then
                "autumnLeafyTree"

            else
                "leafyTree"

        PineTree ->
            if season == Winter then
                "snowyPineTree"

            else
                "pineTree"

        PalmTree ->
            "palmTree"

        Bush ->
            "bush"

        FenceSection ->
            "fence"

        Rock ->
            "rock"

        Signpost ->
            "signpost"

        HayBale ->
            if obs.heightM > 1.2 then
                "hayStack"

            else
                "hayBale"

        Cottage ->
            "cottage"

        Barn ->
            "barn"

        Crate ->
            if obs.heightM > 1.2 then
                "crateStack"

            else
                "crate"

        Barrel ->
            "barrels"

        GardenGnome ->
            "gnome"

        BrickWall ->
            "brickWall"

        BrickPallet ->
            "brickPallet"

        TileStack ->
            "tileStack"

        BrickGate ->
            "brickGate"

        SlopeBlock ->
            "slopeBlock"

        CountdownBoard ->
            "countdownBoard"

        Chalet ->
            "chalet"

        PitGarage ->
            "pitGarage"


noTint : Vec4
noTint =
    vec4 1 1 1 1


{-| Edge lines only on props close enough for them to read as edges.
-}
edgeWidthAt : Float -> Float
edgeWidthAt dist =
    clamp 0 1.2 (1.2 * (32 - dist) / 12)


{-| Draw the scenery pieces that are on screen and near enough to matter:
small pieces drop out sooner than trees and buildings, well inside the fog.
The map's season picks the tree variants (see `modelFor`).
-}
obstacleEntities : Season -> BrickProps.View -> (Vec3 -> Float -> Bool) -> Props -> List TrackObstacle -> List WebGL.Entity
obstacleEntities season v inView props obstacles =
    List.concatMap
        (\obs ->
            let
                dist =
                    Vec3.distance v.eye obs.position

                reach =
                    110 + 70 * max 1 obs.heightM

                boundR =
                    max obs.radiusM (obs.heightM * 0.7) + 1.5
            in
            if dist > reach || not (inView (Vec3.add obs.position (vec3 0 (obs.heightM * 0.5) 0)) boundR) then
                []

            else
                let
                    name =
                        modelNameFor season obs
                in
                case ( Dict.get name props.models, Dict.get name props.fitted ) of
                    ( Just prop, Just fitMat ) ->
                        let
                            world =
                                Mat4.makeTranslate obs.position
                                    |> (\m -> Mat4.mul m (Mat4.makeRotate obs.yaw (vec3 0 1 0)))
                                    |> (\m -> Mat4.mul m fitMat)
                        in
                        BrickProps.draw v world noTint (edgeWidthAt dist) prop

                    _ ->
                        []
        )
        obstacles



-- ARCHES


{-| Start, checkpoint or finish.
-}
type ArchKind
    = StartArch
    | CheckpointArch
    | FinishArch
    | SponsorGantry


{-| Where an arch stands: the road centre, the road's right and forward
directions (level), and the half width between the posts.
-}
type alias ArchSpot =
    { center : Vec3
    , right : Vec3
    , forward : Vec3
    , halfWidth : Float
    , kind : ArchKind
    }


{-| Draw arches of 2 x 2 brick posts and a 2 x 4 brick beam
(`Game.BrickModels.archBricks`), the size of the old arches.
-}
archEntities : BrickProps.View -> (Vec3 -> Float -> Bool) -> Props -> List ArchSpot -> List WebGL.Entity
archEntities v inView props spots =
    List.concatMap
        (\spot ->
            let
                ( postColor, banner ) =
                    case spot.kind of
                        StartArch ->
                            ( 2, [ 14 ] )

                        CheckpointArch ->
                            ( 1, [ 191, 14 ] )

                        FinishArch ->
                            ( 0, [ 15, 0 ] )

                        SponsorGantry ->
                            ( 71, [ 4, 15, 2 ] )

                frame =
                    Mat4.mul (Mat4.makeTranslate spot.center) (Mat4.makeBasis spot.right (vec3 0 1 0) spot.forward)

                dist =
                    Vec3.distance v.eye spot.center

                edges =
                    edgeWidthAt dist
            in
            if dist > 520 || not (inView (Vec3.add spot.center (vec3 0 2.5 0)) (spot.halfWidth + 3)) then
                []

            else
                BrickModels.archBricks
                    { halfWidth = spot.halfWidth
                    , postHeight = 4.8
                    , unit = lduToMeters 1.0
                    , postColor = postColor
                    , bannerColors = banner
                    }
                    |> List.concatMap
                        (\b ->
                            case Dict.get b.part props.models of
                                Just prop ->
                                    BrickProps.draw v (Mat4.mul frame b.transform) (tintOf b.color) edges prop

                                Nothing ->
                                    []
                        )
        )
        spots


tintOf : Int -> Vec4
tintOf code =
    let
        c =
            Vec3.toRecord (BrickLook.colour code)
    in
    vec4 c.x c.y c.z 1



-- DEBRIS


{-| Draw the loose bricks of a crash: catalog 1 x 2 bricks, 1 x 1 cheese slopes
and 1 x 1 round studs in each piece's colour, shrinking away over their last
half second.
-}
debrisEntities : BrickProps.View -> Props -> List DebrisPiece -> List WebGL.Entity
debrisEntities v props pieces =
    List.indexedMap Tuple.pair pieces
        |> List.concatMap
            (\( idx, piece ) ->
                let
                    partFile =
                        case modBy 3 idx of
                            0 ->
                                debrisPart

                            1 ->
                                "54200.dat"

                            _ ->
                                "6141.dat"
                in
                case Dict.get partFile props.models of
                    Just prop ->
                        let
                            fade =
                                clamp 0.0 1.0 ((piece.lifetime - piece.age) / 0.5)

                            u =
                                lduToMeters 1.0 * max 0.05 fade

                            h =
                                max 0.001 (Vec3.getY (BrickProps.size prop))

                            c =
                                Vec3.toRecord piece.color

                            world =
                                Mat4.makeTranslate piece.position
                                    |> (\m -> Mat4.mul m (Mat4.makeRotate piece.rotation (vec3 1 0.7 0.4)))
                                    |> (\m -> Mat4.mul m (BrickProps.fitHeight (u * h) prop))
                        in
                        BrickProps.draw v world (vec4 c.x c.y c.z 1) 0 prop

                    Nothing ->
                        []
            )
