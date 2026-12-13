module Racer.SceneryParts exposing
    ( ClusterSpec
    , PartPlacement
    , ShatterPlan(..)
    , clustersForModel
    , modelNameFor
    , partsForModel
    , shatterSpec
    )

{-| Part-accurate shatter decomposition for every crashable roadside obstacle,
prop, and full-scale building in Brick Racer.

Each of the 21 `Racer.Types.ObstacleKind` variants (plus seasonal `Autumn`
leafy tree, `Winter` snowy pine, and height-dependent `hayStack`/`crateStack`
variants) is parsed on demand via `LDraw.Parser.parseFile` from the exact same
LDraw model sources rendered by `Racer.Scenery`:

  - **Small & medium models (`<= 64` parts — 17 obstacle kinds):**
    `shatterSpec` returns `IndividualParts`, yielding 100% of the model's exact
    LDraw placements with their full 3×3 orientation/reflection matrices
    conjugated into Y-up LDU space (`localToParent = F * M * F`, where
    `F = diag(1, -1, -1)`).
  - **Large 1:1 buildings (`pitGarage`, `cottage`, `chalet`, `barn`):**
    `shatterSpec` returns `BuildingClusters`, deterministically partitioning
    100% of the building's type-1 LDraw lines across a spatial grid into
    24–48 cohesive wall, roof, gable, and detail sub-models. Every cluster keeps
    its lines in the parent building's exact LDraw coordinates (and preserves
    `0 BFC CERTIFY CCW`), so transforming each cluster by the parent building's
    world matrix places it at its exact built pose at `t = 0`.

-}

import Dict exposing (Dict)
import Game.BrickModels as BrickModels
import Game.MapParams exposing (Season(..))
import LDraw.Parser as Parser
import LDraw.Types exposing (LDrawLine(..), SubFileData)
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Racer.SceneryModels as SceneryModels
import Racer.Types exposing (ObstacleKind(..), TrackObstacle)


{-| One exact LDraw part placement inside a scenery model, expressed in Y-up
LDU coordinates (`localToParent = F * M * F` where `F = diag(1, -1, -1)`).

Transforming a `singlePart` prop mesh (built with `flipYZ = True`) by
`W_parent * localToParent` reproduces the part's exact built pose at `t = 0`,
including arbitrary 3×3 rotations and reflections.

-}
type alias PartPlacement =
    { file : String
    , color : Int
    , localToParent : Mat4
    }


{-| One cohesive spatial chunk of a large building, partitioning a disjoint
subset of the parent building's type-1 LDraw lines.

  - `key` — unique deterministic cache key (e.g. `"cottage#c0"`).
  - `ldraw` — self-contained LDraw sub-model text (`0 BFC CERTIFY CCW` + exact
    type-1 lines in the parent building's LDraw coordinates).
  - `boundsCenterLdu` — centroid of the cluster's part origins in Y-up LDU
    coordinates (matching `PropModel.boundsMin`/`boundsMax` and
    `parentProp.baseMatrix`).
  - `radiusLdu` — conservative bounding radius around `boundsCenterLdu` in LDU.

-}
type alias ClusterSpec =
    { key : String
    , ldraw : String
    , boundsCenterLdu : Vec3
    , radiusLdu : Float
    }


{-| How a smashed obstacle breaks apart:

  - `IndividualParts` — every single LDraw brick/part flies off individually.
  - `BuildingClusters` — a large building breaks into cohesive multi-brick
    spatial clusters whose union is 100% of the building's parts.

-}
type ShatterPlan
    = IndividualParts { modelName : String, parts : List PartPlacement }
    | BuildingClusters { modelName : String, clusters : List ClusterSpec }


{-| Maximum part count for individual-part shattering; models strictly larger
than this are partitioned into `BuildingClusters`.
-}
maxIndividualParts : Int
maxIndividualParts =
    64


{-| Spatial grid resolution `(nx, ny, nz)` used to partition large buildings
into cohesive wall, floor, roof, and gable clusters (at most `4 * 3 * 4 = 48`
non-empty clusters).
-}
clusterGrid : ( Int, Int, Int )
clusterGrid =
    ( 4, 3, 4 )


{-| Minimum radius padding (in LDU) added to a cluster's farthest part origin
to account for brick dimensions around each part's origin.
-}
partHalfExtentPaddingLdu : Float
partHalfExtentPaddingLdu =
    20.0


{-| Map of all 25 crashable scenery model names to their raw LDraw sources,
matching `Racer.Scenery.sources` without parsing any model eagerly at boot.
-}
scenerySources : Dict String String
scenerySources =
    Dict.fromList
        ([ ( "leafyTree", BrickModels.leafyTree )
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
        )


{-| The exact scenery model name drawn for an obstacle in a given season,
matching `Racer.Scenery.modelNameFor`.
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


{-| Produce the exact shatter plan for a smashed track obstacle in the current
season. Models with `<= 64` parts shatter into all of their individual parts;
larger buildings (`pitGarage`, `cottage`, `chalet`, `barn`) shatter into
exact-partition spatial clusters.
-}
shatterSpec : Season -> TrackObstacle -> ShatterPlan
shatterSpec season obs =
    let
        name =
            modelNameFor season obs
    in
    case Dict.get name scenerySources of
        Nothing ->
            IndividualParts { modelName = name, parts = [] }

        Just ldrawText ->
            let
                parsed =
                    Parser.parseFile ldrawText

                refs =
                    extractSubFileRefs parsed
            in
            if List.length refs <= maxIndividualParts then
                IndividualParts
                    { modelName = name
                    , parts = List.map toPartPlacement refs
                    }

            else
                BuildingClusters
                    { modelName = name
                    , clusters = buildClusters name (hasBfcCcw parsed) refs
                    }


{-| Parse a scenery model by name and return every exact `PartPlacement`
(with `localToParent = F * M * F` in Y-up LDU). Returns `[]` for unknown names.
-}
partsForModel : String -> List PartPlacement
partsForModel modelName =
    case Dict.get modelName scenerySources of
        Nothing ->
            []

        Just ldrawText ->
            Parser.parseFile ldrawText
                |> extractSubFileRefs
                |> List.map toPartPlacement


{-| Parse a scenery model by name and deterministically partition 100% of its
type-1 LDraw placements into spatial `ClusterSpec` chunks. Returns `[]` for
unknown names.
-}
clustersForModel : String -> List ClusterSpec
clustersForModel modelName =
    case Dict.get modelName scenerySources of
        Nothing ->
            []

        Just ldrawText ->
            let
                parsed =
                    Parser.parseFile ldrawText

                refs =
                    extractSubFileRefs parsed
            in
            buildClusters modelName (hasBfcCcw parsed) refs



-- INTERNAL HELPERS


extractSubFileRefs : List LDrawLine -> List SubFileData
extractSubFileRefs lines =
    List.filterMap
        (\line ->
            case line of
                SubFileRef ref ->
                    Just ref

                _ ->
                    Nothing
        )
        lines


hasBfcCcw : List LDrawLine -> Bool
hasBfcCcw lines =
    List.any
        (\line ->
            case line of
                Comment text ->
                    String.contains "BFC CERTIFY CCW" text

                _ ->
                    False
        )
        lines


toPartPlacement : SubFileData -> PartPlacement
toPartPlacement ref =
    { file = ref.file
    , color = ref.color
    , localToParent = conjugateFlipYZ ref.transform
    }


{-| Conjugate an LDraw 4×4 matrix `M` by `F = diag(1, -1, -1, 1)` to produce
`F * M * F` in Y-up LDU coordinates, preserving arbitrary 3×3 rotations,
scales, and reflections.
-}
conjugateFlipYZ : Mat4 -> Mat4
conjugateFlipYZ m =
    let
        r =
            Mat4.toRecord m
    in
    Mat4.fromRecord
        { m11 = r.m11
        , m12 = negateClean r.m12
        , m13 = negateClean r.m13
        , m14 = r.m14
        , m21 = negateClean r.m21
        , m22 = r.m22
        , m23 = r.m23
        , m24 = negateClean r.m24
        , m31 = negateClean r.m31
        , m32 = r.m32
        , m33 = r.m33
        , m34 = negateClean r.m34
        , m41 = r.m41
        , m42 = negateClean r.m42
        , m43 = negateClean r.m43
        , m44 = r.m44
        }


negateClean : Float -> Float
negateClean v =
    if v == 0 then
        0

    else
        -v


type alias Bounds3 =
    { minX : Float
    , maxX : Float
    , minY : Float
    , maxY : Float
    , minZ : Float
    , maxZ : Float
    }


ldrawOrigin : SubFileData -> ( Float, Float, Float )
ldrawOrigin ref =
    let
        r =
            Mat4.toRecord ref.transform
    in
    ( r.m14, r.m24, r.m34 )


yUpOrigin : SubFileData -> Vec3
yUpOrigin ref =
    let
        ( x, y, z ) =
            ldrawOrigin ref
    in
    vec3 x (negateClean y) (negateClean z)


computeBounds : List SubFileData -> Maybe Bounds3
computeBounds refs =
    case refs of
        [] ->
            Nothing

        first :: rest ->
            let
                ( fx, fy, fz ) =
                    ldrawOrigin first

                init =
                    { minX = fx
                    , maxX = fx
                    , minY = fy
                    , maxY = fy
                    , minZ = fz
                    , maxZ = fz
                    }

                grow ref b =
                    let
                        ( x, y, z ) =
                            ldrawOrigin ref
                    in
                    { minX = min b.minX x
                    , maxX = max b.maxX x
                    , minY = min b.minY y
                    , maxY = max b.maxY y
                    , minZ = min b.minZ z
                    , maxZ = max b.maxZ z
                    }
            in
            Just (List.foldl grow init rest)


cellIndex : Int -> Float -> Float -> Float -> Int
cellIndex bins lo hi v =
    let
        span =
            hi - lo
    in
    if span <= 1.0e-6 then
        0

    else
        clamp 0 (bins - 1) (floor (((v - lo) / span) * toFloat bins))


buildClusters : String -> Bool -> List SubFileData -> List ClusterSpec
buildClusters modelName bfcCertified refs =
    case computeBounds refs of
        Nothing ->
            []

        Just bounds ->
            let
                ( nx, ny, nz ) =
                    clusterGrid

                binOf ref =
                    let
                        ( x, y, z ) =
                            ldrawOrigin ref
                    in
                    ( cellIndex nx bounds.minX bounds.maxX x
                    , cellIndex ny bounds.minY bounds.maxY y
                    , cellIndex nz bounds.minZ bounds.maxZ z
                    )

                buckets : Dict ( Int, Int, Int ) (List SubFileData)
                buckets =
                    List.foldl
                        (\ref acc ->
                            let
                                cellKey =
                                    binOf ref
                            in
                            Dict.update cellKey
                                (\existing ->
                                    case existing of
                                        Nothing ->
                                            Just [ ref ]

                                        Just list ->
                                            Just (ref :: list)
                                )
                                acc
                        )
                        Dict.empty
                        refs
            in
            buckets
                |> Dict.toList
                |> List.indexedMap
                    (\idx ( _, revRefs ) ->
                        makeClusterSpec modelName bfcCertified idx (List.reverse revRefs)
                    )


makeClusterSpec : String -> Bool -> Int -> List SubFileData -> ClusterSpec
makeClusterSpec modelName bfcCertified idx cellRefs =
    let
        yUpPoints =
            List.map yUpOrigin cellRefs

        count =
            toFloat (max 1 (List.length yUpPoints))

        sumVec =
            List.foldl Vec3.add (vec3 0 0 0) yUpPoints

        centroid =
            Vec3.scale (1.0 / count) sumVec

        maxDist =
            List.foldl (\p acc -> max acc (Vec3.distance centroid p)) 0.0 yUpPoints

        headerLines =
            if bfcCertified then
                [ "0 " ++ modelName ++ " cluster " ++ String.fromInt idx
                , "0 BFC CERTIFY CCW"
                ]

            else
                [ "0 " ++ modelName ++ " cluster " ++ String.fromInt idx ]

        bodyLines =
            List.map formatSubFileRef cellRefs
    in
    { key = modelName ++ "#c" ++ String.fromInt idx
    , ldraw = String.join "\n" (headerLines ++ bodyLines)
    , boundsCenterLdu = centroid
    , radiusLdu = maxDist + partHalfExtentPaddingLdu
    }


formatSubFileRef : SubFileData -> String
formatSubFileRef ref =
    let
        m =
            Mat4.toRecord ref.transform
    in
    String.join " "
        [ "1"
        , String.fromInt ref.color
        , String.fromFloat m.m14
        , String.fromFloat m.m24
        , String.fromFloat m.m34
        , String.fromFloat m.m11
        , String.fromFloat m.m12
        , String.fromFloat m.m13
        , String.fromFloat m.m21
        , String.fromFloat m.m22
        , String.fromFloat m.m23
        , String.fromFloat m.m31
        , String.fromFloat m.m32
        , String.fromFloat m.m33
        , ref.file
        ]
