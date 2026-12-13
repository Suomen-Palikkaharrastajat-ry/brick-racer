module SceneryPartsTest exposing (suite)

{-| Unit tests for `Racer.SceneryParts`: exact LDraw part extraction across all
21 `ObstacleKind`s (including seasonal and height variants), arbitrary 3×3
matrix conjugation (`F * M * F`), and exact-partition spatial grid clustering
for the four full-scale buildings (`pitGarage`, `cottage`, `chalet`, `barn`).
-}

import Dict exposing (Dict)
import Expect exposing (Expectation, FloatingPointTolerance(..))
import Game.BrickModels as BrickModels
import Game.BrickProps as BrickProps
import Game.MapParams exposing (Season(..))
import LDraw.Geometry as Geometry
import LDraw.Parser as Parser
import LDraw.Resolve exposing (PartCache, PartStatus(..))
import LDraw.Types exposing (LDrawLine(..), SubFileData)
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Racer.Editor as Editor
import Racer.SceneryModels as SceneryModels
import Racer.SceneryParts as SceneryParts exposing (ClusterSpec, PartPlacement, ShatterPlan(..))
import Racer.Types exposing (ObstacleKind(..), TrackObstacle)
import Set
import Test exposing (Test, describe, test)


{-| Test suite for part-accurate scenery and building destruction.
-}
suite : Test
suite =
    describe "Racer.SceneryParts"
        [ describe "All 21 ObstacleKinds and variants match Scenery model selection"
            (List.map verifyObstacleVariant allObstacleVariants)
        , describe "Small and medium models emit 100% exact individual parts"
            (List.map verifySmallModel smallModelExpectations)
        , describe "Arbitrary 3x3 rotations and LieFlat orientations are preserved"
            [ verifyConjugationAllModels
            , verifyPalmTreeFronds
            , verifyPitGarageLieFlatTyres
            ]
        , describe "Seasonal and height variants pick distinct exact part sets"
            [ verifyAutumnLeafyTree
            , verifyWinterPineTree
            , verifyHeightVariants
            ]
        , describe "Large buildings partition 100% of type-1 lines into 24..48 cohesive clusters"
            (List.map verifyLargeBuilding largeBuildingExpectations)
        , describe "Building clusters match parent geometry and world pose at t = 0"
            (List.map verifyBuildingGeometryAtT0 largeBuildingExpectations)
        , test "unknown model names return empty lists" <|
            \_ ->
                Expect.all
                    [ \_ -> Expect.equal [] (SceneryParts.partsForModel "doesNotExist")
                    , \_ -> Expect.equal [] (SceneryParts.clustersForModel "doesNotExist")
                    ]
                    ()
        ]


type alias ObstacleVariantCase =
    { label : String
    , season : Season
    , kind : ObstacleKind
    , heightM : Float
    , expectedModel : String
    , expectClusters : Bool
    }


makeObstacle : ObstacleKind -> Float -> TrackObstacle
makeObstacle kind heightM =
    { id = 1
    , kind = kind
    , s = 50.0
    , position = vec3 10.0 2.0 30.0
    , radiusM = 1.0
    , heightM = heightM
    , yaw = 0.4
    }


allObstacleVariants : List ObstacleVariantCase
allObstacleVariants =
    [ { label = "LeafyTree (Summer)", season = Summer, kind = LeafyTree, heightM = 2.0, expectedModel = "leafyTree", expectClusters = False }
    , { label = "LeafyTree (Autumn)", season = Autumn, kind = LeafyTree, heightM = 2.0, expectedModel = "autumnLeafyTree", expectClusters = False }
    , { label = "PineTree (Summer)", season = Summer, kind = PineTree, heightM = 2.5, expectedModel = "pineTree", expectClusters = False }
    , { label = "PineTree (Winter)", season = Winter, kind = PineTree, heightM = 2.5, expectedModel = "snowyPineTree", expectClusters = False }
    , { label = "PalmTree", season = Summer, kind = PalmTree, heightM = 2.4, expectedModel = "palmTree", expectClusters = False }
    , { label = "Bush", season = Spring, kind = Bush, heightM = 0.6, expectedModel = "bush", expectClusters = False }
    , { label = "FenceSection", season = Summer, kind = FenceSection, heightM = 1.0, expectedModel = "fence", expectClusters = False }
    , { label = "Rock", season = Summer, kind = Rock, heightM = 0.7, expectedModel = "rock", expectClusters = False }
    , { label = "Signpost", season = Summer, kind = Signpost, heightM = 1.4, expectedModel = "signpost", expectClusters = False }
    , { label = "HayBale (single)", season = Summer, kind = HayBale, heightM = 0.8, expectedModel = "hayBale", expectClusters = False }
    , { label = "HayBale (stack, h > 1.2)", season = Summer, kind = HayBale, heightM = 1.5, expectedModel = "hayStack", expectClusters = False }
    , { label = "Crate (single)", season = Summer, kind = Crate, heightM = 0.7, expectedModel = "crate", expectClusters = False }
    , { label = "Crate (stack, h > 1.2)", season = Summer, kind = Crate, heightM = 1.4, expectedModel = "crateStack", expectClusters = False }
    , { label = "Barrel", season = Summer, kind = Barrel, heightM = 0.9, expectedModel = "barrels", expectClusters = False }
    , { label = "GardenGnome", season = Summer, kind = GardenGnome, heightM = 0.7, expectedModel = "gnome", expectClusters = False }
    , { label = "BrickWall", season = Summer, kind = BrickWall, heightM = 1.1, expectedModel = "brickWall", expectClusters = False }
    , { label = "BrickPallet", season = Summer, kind = BrickPallet, heightM = 0.9, expectedModel = "brickPallet", expectClusters = False }
    , { label = "TileStack", season = Summer, kind = TileStack, heightM = 0.6, expectedModel = "tileStack", expectClusters = False }
    , { label = "BrickGate", season = Summer, kind = BrickGate, heightM = 1.7, expectedModel = "brickGate", expectClusters = False }
    , { label = "SlopeBlock", season = Summer, kind = SlopeBlock, heightM = 0.6, expectedModel = "slopeBlock", expectClusters = False }
    , { label = "CountdownBoard", season = Summer, kind = CountdownBoard, heightM = 1.2, expectedModel = "countdownBoard", expectClusters = False }
    , { label = "PitGarage", season = Summer, kind = PitGarage, heightM = 2.5, expectedModel = "pitGarage", expectClusters = True }
    , { label = "Cottage", season = Summer, kind = Cottage, heightM = 3.6, expectedModel = "cottage", expectClusters = True }
    , { label = "Chalet", season = Winter, kind = Chalet, heightM = 3.8, expectedModel = "chalet", expectClusters = True }
    , { label = "Barn", season = Autumn, kind = Barn, heightM = 3.6, expectedModel = "barn", expectClusters = True }
    ]


rawSources : Dict String String
rawSources =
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


smallModelExpectations : List ( String, Int )
smallModelExpectations =
    [ ( "leafyTree", 13 )
    , ( "autumnLeafyTree", 13 )
    , ( "pineTree", 1 )
    , ( "snowyPineTree", 2 )
    , ( "palmTree", 19 )
    , ( "bush", 3 )
    , ( "rock", 3 )
    , ( "signpost", 6 )
    , ( "hayBale", 3 )
    , ( "hayStack", 7 )
    , ( "crate", 3 )
    , ( "crateStack", 9 )
    , ( "barrels", 6 )
    , ( "gnome", 6 )
    , ( "countdownBoard", 20 )
    , ( "brickPallet", 24 )
    , ( "tileStack", 28 )
    , ( "slopeBlock", 28 )
    , ( "fence", 32 )
    , ( "brickGate", 34 )
    , ( "brickWall", 48 )
    ]


largeBuildingExpectations : List ( String, ObstacleKind )
largeBuildingExpectations =
    [ ( "pitGarage", PitGarage )
    , ( "cottage", Cottage )
    , ( "chalet", Chalet )
    , ( "barn", Barn )
    ]


parseType1Refs : String -> List SubFileData
parseType1Refs ldr =
    Parser.parseFile ldr
        |> List.filterMap
            (\line ->
                case line of
                    SubFileRef ref ->
                        Just ref

                    _ ->
                        Nothing
            )


{-| Canonical sortable signature of a type-1 placement `(file, color, 12 floats)`
rounded to 1e-4 so multiset equality catches any dropped, duplicated, recolored,
or mis-transformed part.
-}
refSignature : SubFileData -> ( String, Int, List Int )
refSignature ref =
    let
        r =
            Mat4.toRecord ref.transform

        q v =
            round (v * 10000.0)
    in
    ( ref.file
    , ref.color
    , List.map q [ r.m14, r.m24, r.m34, r.m11, r.m12, r.m13, r.m21, r.m22, r.m23, r.m31, r.m32, r.m33 ]
    )


placementSignature : PartPlacement -> ( String, Int, List Int )
placementSignature p =
    let
        r =
            Mat4.toRecord p.localToParent

        q v =
            round (v * 10000.0)
    in
    ( p.file
    , p.color
    , List.map q [ r.m14, r.m24, r.m34, r.m11, r.m12, r.m13, r.m21, r.m22, r.m23, r.m31, r.m32, r.m33 ]
    )


flipYZMat : Mat4
flipYZMat =
    Mat4.makeScale3 1 -1 -1


expectedPlacementFromRef : SubFileData -> PartPlacement
expectedPlacementFromRef ref =
    { file = ref.file
    , color = ref.color
    , localToParent = Mat4.mul flipYZMat (Mat4.mul ref.transform flipYZMat)
    }


verifyObstacleVariant : ObstacleVariantCase -> Test
verifyObstacleVariant c =
    test c.label <|
        \_ ->
            let
                obs =
                    makeObstacle c.kind c.heightM

                plan =
                    SceneryParts.shatterSpec c.season obs
            in
            case ( c.expectClusters, plan ) of
                ( False, IndividualParts data ) ->
                    let
                        rawRefs =
                            Dict.get c.expectedModel rawSources
                                |> Maybe.map parseType1Refs
                                |> Maybe.withDefault []
                    in
                    Expect.all
                        [ \_ -> Expect.equal c.expectedModel data.modelName
                        , \_ -> Expect.equal c.expectedModel (SceneryParts.modelNameFor c.season obs)
                        , \_ -> Expect.equal (List.length rawRefs) (List.length data.parts)
                        , \_ ->
                            Expect.equal
                                (rawRefs |> List.map (expectedPlacementFromRef >> placementSignature) |> List.sort)
                                (data.parts |> List.map placementSignature |> List.sort)
                        ]
                        ()

                ( True, BuildingClusters data ) ->
                    Expect.all
                        [ \_ -> Expect.equal c.expectedModel data.modelName
                        , \_ -> Expect.equal c.expectedModel (SceneryParts.modelNameFor c.season obs)
                        , \_ -> Expect.atLeast 24 (List.length data.clusters)
                        , \_ -> Expect.atMost 48 (List.length data.clusters)
                        ]
                        ()

                ( False, BuildingClusters data ) ->
                    Expect.fail ("Expected IndividualParts for " ++ c.expectedModel ++ " but got BuildingClusters (" ++ String.fromInt (List.length data.clusters) ++ ")")

                ( True, IndividualParts data ) ->
                    Expect.fail ("Expected BuildingClusters for " ++ c.expectedModel ++ " but got IndividualParts (" ++ String.fromInt (List.length data.parts) ++ ")")


verifySmallModel : ( String, Int ) -> Test
verifySmallModel ( name, expectedCount ) =
    test (name ++ " has exact " ++ String.fromInt expectedCount ++ " individual parts") <|
        \_ ->
            let
                parts =
                    SceneryParts.partsForModel name

                rawRefs =
                    Dict.get name rawSources
                        |> Maybe.map parseType1Refs
                        |> Maybe.withDefault []
            in
            Expect.all
                [ \_ -> Expect.equal expectedCount (List.length parts)
                , \_ -> Expect.equal (List.length rawRefs) (List.length parts)
                , \_ ->
                    Expect.equal
                        (rawRefs |> List.map (expectedPlacementFromRef >> placementSignature) |> List.sort)
                        (parts |> List.map placementSignature |> List.sort)
                ]
                ()


verifyConjugationAllModels : Test
verifyConjugationAllModels =
    test "F * M * F maps flipped local points identically to F * (M * v) across all 25 scenery models" <|
        \_ ->
            let
                sampleLocal =
                    vec3 7.0 -13.0 19.0

                sampleFlipped =
                    Mat4.transform flipYZMat sampleLocal

                maxErrForModel ( name, ldr ) =
                    let
                        rawRefs =
                            parseType1Refs ldr

                        parts =
                            SceneryParts.partsForModel name
                    in
                    List.map2
                        (\ref part ->
                            let
                                expected =
                                    Mat4.transform flipYZMat (Mat4.transform ref.transform sampleLocal)

                                actual =
                                    Mat4.transform part.localToParent sampleFlipped
                            in
                            Vec3.distance expected actual
                        )
                        rawRefs
                        parts
                        |> List.maximum
                        |> Maybe.withDefault 0.0

                worstError =
                    rawSources
                        |> Dict.toList
                        |> List.map maxErrForModel
                        |> List.maximum
                        |> Maybe.withDefault 0.0
            in
            Expect.within (Absolute 1.0e-4) 0.0 worstError


verifyPalmTreeFronds : Test
verifyPalmTreeFronds =
    test "palmTree preserves 45-degree diagonal frond rotation matrices" <|
        \_ ->
            let
                parts =
                    SceneryParts.partsForModel "palmTree"

                diagonalFronds =
                    List.filter
                        (\p ->
                            let
                                r =
                                    Mat4.toRecord p.localToParent
                            in
                            p.file == "3039.dat" && abs (abs r.m11 - 0.7071) < 0.001 && abs (abs r.m13 - 0.7071) < 0.001
                        )
                        parts
            in
            Expect.all
                [ \_ -> Expect.equal 19 (List.length parts)
                , \_ -> Expect.equal 4 (List.length diagonalFronds)
                ]
                ()


verifyPitGarageLieFlatTyres : Test
verifyPitGarageLieFlatTyres =
    test "pitGarage preserves LieFlat 3x3 orientation on tyre stack parts" <|
        \_ ->
            let
                parts =
                    SceneryParts.partsForModel "pitGarage"

                tyreFiles =
                    [ "56890.dat", "6014b.dat", "56891.dat", "3641.dat" ]

                tyres =
                    List.filter (\p -> List.member p.file tyreFiles) parts

                allLieFlat =
                    List.all
                        (\p ->
                            let
                                r =
                                    Mat4.toRecord p.localToParent
                            in
                            abs (r.m11 - 1.0)
                                < 1.0e-5
                                && abs (r.m22 - 0.0)
                                < 1.0e-5
                                && abs (r.m23 - -1.0)
                                < 1.0e-5
                                && abs (r.m32 - 1.0)
                                < 1.0e-5
                                && abs (r.m33 - 0.0)
                                < 1.0e-5
                        )
                        tyres
            in
            Expect.all
                [ \_ -> Expect.equal 7 (List.length tyres)
                , \_ -> Expect.equal True allLieFlat
                ]
                ()


verifyAutumnLeafyTree : Test
verifyAutumnLeafyTree =
    test "Autumn LeafyTree uses dark orange (484) crown bricks instead of summer green" <|
        \_ ->
            case
                ( SceneryParts.shatterSpec Summer (makeObstacle LeafyTree 2.0)
                , SceneryParts.shatterSpec Autumn (makeObstacle LeafyTree 2.0)
                )
            of
                ( IndividualParts summer, IndividualParts autumn ) ->
                    Expect.all
                        [ \_ -> Expect.equal "leafyTree" summer.modelName
                        , \_ -> Expect.equal "autumnLeafyTree" autumn.modelName
                        , \_ -> Expect.equal True (List.any (\p -> p.color == 2) summer.parts)
                        , \_ -> Expect.equal False (List.any (\p -> p.color == 484) summer.parts)
                        , \_ -> Expect.equal True (List.any (\p -> p.color == 484) autumn.parts)
                        , \_ -> Expect.equal False (List.any (\p -> p.color == 2) autumn.parts)
                        ]
                        ()

                _ ->
                    Expect.fail "Expected IndividualParts for leafy trees"


verifyWinterPineTree : Test
verifyWinterPineTree =
    test "Winter PineTree adds the white (15) 3942c.dat snow cap cone" <|
        \_ ->
            case
                ( SceneryParts.shatterSpec Summer (makeObstacle PineTree 2.5)
                , SceneryParts.shatterSpec Winter (makeObstacle PineTree 2.5)
                )
            of
                ( IndividualParts summer, IndividualParts winter ) ->
                    Expect.all
                        [ \_ -> Expect.equal [ ( "3471.dat", 288 ) ] (List.map (\p -> ( p.file, p.color )) summer.parts)
                        , \_ ->
                            Expect.equal
                                [ ( "3471.dat", 288 ), ( "3942c.dat", 15 ) ]
                                (List.map (\p -> ( p.file, p.color )) winter.parts)
                        ]
                        ()

                _ ->
                    Expect.fail "Expected IndividualParts for pine trees"


verifyHeightVariants : Test
verifyHeightVariants =
    test "HayBale and Crate switch to hayStack/crateStack when heightM > 1.2" <|
        \_ ->
            let
                planCount plan =
                    case plan of
                        IndividualParts d ->
                            ( d.modelName, List.length d.parts )

                        BuildingClusters d ->
                            ( d.modelName, List.length d.clusters )
            in
            Expect.all
                [ \_ -> Expect.equal ( "hayBale", 3 ) (planCount (SceneryParts.shatterSpec Summer (makeObstacle HayBale 1.2)))
                , \_ -> Expect.equal ( "hayStack", 7 ) (planCount (SceneryParts.shatterSpec Summer (makeObstacle HayBale 1.21)))
                , \_ -> Expect.equal ( "crate", 3 ) (planCount (SceneryParts.shatterSpec Summer (makeObstacle Crate 1.2)))
                , \_ -> Expect.equal ( "crateStack", 9 ) (planCount (SceneryParts.shatterSpec Summer (makeObstacle Crate 1.21)))
                ]
                ()


verifyLargeBuilding : ( String, ObstacleKind ) -> Test
verifyLargeBuilding ( name, kind ) =
    test (name ++ " partitions 100% of type-1 lines into 24..48 valid non-empty clusters") <|
        \_ ->
            let
                rawLdr =
                    Dict.get name rawSources |> Maybe.withDefault ""

                originalRefs =
                    parseType1Refs rawLdr

                clusters =
                    SceneryParts.clustersForModel name

                clusterRefs =
                    List.concatMap (.ldraw >> parseType1Refs) clusters

                uniqueKeys =
                    clusters
                        |> List.map .key
                        |> Set.fromList
                        |> Set.size

                allNonEmpty =
                    List.all (\c -> not (String.isEmpty c.ldraw) && not (List.isEmpty (parseType1Refs c.ldraw))) clusters

                allBfcCcw =
                    List.all (\c -> String.contains "0 BFC CERTIFY CCW" c.ldraw) clusters

                allValidBounds =
                    List.all (\c -> c.radiusLdu > 0 && Vec3.getY c.boundsCenterLdu > 0) clusters

                shatterMatches =
                    case SceneryParts.shatterSpec Summer (makeObstacle kind 3.5) of
                        BuildingClusters data ->
                            data.modelName == name && List.length data.clusters == List.length clusters

                        IndividualParts _ ->
                            False
            in
            Expect.all
                [ \_ -> Expect.equal True shatterMatches
                , \_ -> Expect.atLeast 24 (List.length clusters)
                , \_ -> Expect.atMost 48 (List.length clusters)
                , \_ -> Expect.equal (List.length clusters) uniqueKeys
                , \_ -> Expect.equal True allNonEmpty
                , \_ -> Expect.equal True allBfcCcw
                , \_ -> Expect.equal True allValidBounds
                , \_ -> Expect.equal (List.length originalRefs) (List.length clusterRefs)
                , \_ ->
                    Expect.equal
                        (originalRefs |> List.map refSignature |> List.sort)
                        (clusterRefs |> List.map refSignature |> List.sort)
                ]
                ()


mockPartCache : PartCache
mockPartCache =
    let
        unitBrick =
            Parser.parseFile
                (String.join "\n"
                    [ "0 BFC CERTIFY CCW"
                    , "4 16 -10 0 -10 10 0 -10 10 24 -10 -10 24 -10"
                    , "4 16 -10 0 10 10 0 10 10 24 10 -10 24 10"
                    ]
                )

        allPartNames =
            List.map .file Editor.parts
                ++ [ "2412b.dat", "2423.dat", "3002.dat", "3005.dat", "3010.dat", "3020.dat", "3021.dat", "3022.dat", "3023.dat", "3024.dat", "3039.dat", "3062b.dat", "3068b.dat", "3070b.dat", "3471.dat", "3623.dat", "3641.dat", "3660b.dat", "3795.dat", "3942c.dat", "3957a.dat", "54200.dat", "56890.dat", "56891.dat", "6014b.dat", "6141.dat", "87580.dat" ]
    in
    allPartNames
        |> List.map (\n -> ( n, Loaded unitBrick ))
        |> Dict.fromList


verifyBuildingGeometryAtT0 : ( String, ObstacleKind ) -> Test
verifyBuildingGeometryAtT0 ( name, _ ) =
    test (name ++ " clusters reproduce parent triangle count, BFC certification, and world bounds at t = 0") <|
        \_ ->
            let
                opts =
                    { flipYZ = True
                    , trackInherit = True
                    , studs = Geometry.BoxStuds
                    , includeHollows = False
                    , includeLines = False
                    , includeConditionals = False
                    }

                rawLdr =
                    Dict.get name rawSources |> Maybe.withDefault ""

                parentProp =
                    BrickProps.buildWith opts rawLdr mockPartCache

                clusterProps =
                    SceneryParts.clustersForModel name
                        |> List.map (\c -> BrickProps.buildWith opts c.ldraw mockPartCache)

                totalClusterTris =
                    List.sum (List.map .triangleCount clusterProps)

                allBfc =
                    List.all (\p -> p.scene.bfcCertified) clusterProps

                combinedMin =
                    List.foldl
                        (\p acc ->
                            vec3
                                (min (Vec3.getX acc) (Vec3.getX p.boundsMin))
                                (min (Vec3.getY acc) (Vec3.getY p.boundsMin))
                                (min (Vec3.getZ acc) (Vec3.getZ p.boundsMin))
                        )
                        (vec3 1.0e9 1.0e9 1.0e9)
                        clusterProps

                combinedMax =
                    List.foldl
                        (\p acc ->
                            vec3
                                (max (Vec3.getX acc) (Vec3.getX p.boundsMax))
                                (max (Vec3.getY acc) (Vec3.getY p.boundsMax))
                                (max (Vec3.getZ acc) (Vec3.getZ p.boundsMax))
                        )
                        (vec3 -1.0e9 -1.0e9 -1.0e9)
                        clusterProps
            in
            Expect.all
                [ \_ -> Expect.equal parentProp.triangleCount totalClusterTris
                , \_ -> Expect.equal True allBfc
                , \_ -> Expect.within (Absolute 1.0e-4) 0.0 (Vec3.distance parentProp.boundsMin combinedMin)
                , \_ -> Expect.within (Absolute 1.0e-4) 0.0 (Vec3.distance parentProp.boundsMax combinedMax)
                ]
                ()
