module GamepadControlTest exposing (suite)

{-| Unit tests for `Racer.GamepadControl`: Xbox gamepad steering, triggers,
buttons, precedence with keyboard and tilt, and discrete race actions.
-}

import DesignTokens.Colors as Brand
import Dict
import Expect
import Game.Gamepad as Gamepad
import Game.GraphicsLoss as GraphicsLoss
import Game.MapParams as Map
import Game.MoveMode exposing (StepSize(..))
import Html.Attributes as Attr
import I18n exposing (Language(..))
import LDraw.Catalog as Catalog
import LDraw.Document as Document
import Math.Vector3 as Vec3
import Pages.Build as Build
import Pages.Garage as Garage
import Pages.Race as Race
import Pages.Results as Results
import Racer.Analyze as Analyze
import Racer.Camera as RacerCamera
import Racer.GamepadControl as GamepadControl exposing (BaseInput, RaceAction(..))
import Racer.HUD as HUD
import Racer.Ingest as Ingest
import Racer.Leaderboard as Leaderboard
import Racer.Physics as Physics
import Racer.Scenery as Scenery
import Racer.TerrainMesh as TerrainMesh
import Racer.Track as Track
import Racer.Types exposing (RaceMode(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import WebGL


type TestMsg
    = NoOp
    | NoOpFloat Float
    | NoOpTwoFloat Float Float
    | NoOpString String
    | NoOpBiome (Map.Pick Map.Biome)
    | NoOpSeason (Map.Pick Map.Season)
    | NoOpWeather (Map.Pick Map.WeatherKind)
    | NoOpMenu Garage.MenuPanel
    | NoOpTab Garage.PlayerModeTab
    | NoOpMode RaceMode
    | NoOpSlot Garage.PlayerSlot


neutralBase : BaseInput
neutralBase =
    { keySteer = 0.0
    , tiltSteer = 0.0
    , brake = 0.0
    , aeroTuck = 0.0
    , handbrake = False
    }


connectedPad : Gamepad.State
connectedPad =
    let
        empty =
            Gamepad.empty
    in
    { empty | connected = True }


noEdges : Gamepad.Edges
noEdges =
    Gamepad.noEdges


suite : Test
suite =
    describe "Racer.GamepadControl"
        [ describe "steering precedence"
            [ test "analog left stick steers and sets leanX proportionally" <|
                \_ ->
                    let
                        res =
                            GamepadControl.combine { connectedPad | leftX = -0.6 } neutralBase
                    in
                    Expect.all
                        [ \r -> Expect.within (Expect.Absolute 1.0e-6) -0.6 r.steer
                        , \r -> Expect.within (Expect.Absolute 1.0e-6) (-0.6 * 0.85) r.leanX
                        ]
                        res
            , test "D-Pad left and right steer at full lock" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 1.0e-6) 1.0 (GamepadControl.combine { connectedPad | dpadRight = True } neutralBase).steer
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) -1.0 (GamepadControl.combine { connectedPad | dpadLeft = True } neutralBase).steer
                        ]
                        ()
            , test "keyboard steering overrides gamepad, and gamepad overrides tilt" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            GamepadControl.combine { connectedPad | leftX = 0.7 } { neutralBase | keySteer = -1.0, tiltSteer = 0.3 }
                                |> .steer
                                |> Expect.within (Expect.Absolute 1.0e-6) -1.0
                        , \_ ->
                            GamepadControl.combine { connectedPad | leftX = 0.7 } { neutralBase | tiltSteer = -0.4 }
                                |> .steer
                                |> Expect.within (Expect.Absolute 1.0e-6) 0.7
                        , \_ ->
                            GamepadControl.combine Gamepad.empty { neutralBase | tiltSteer = -0.4 }
                                |> .steer
                                |> Expect.within (Expect.Absolute 1.0e-6) -0.4
                        ]
                        ()
            ]
        , describe "triggers and face/shoulder buttons"
            [ test "RT, A and D-Pad Up activate aero tuck" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 1.0e-6) 0.65 (GamepadControl.combine { connectedPad | rt = 0.65 } neutralBase).aeroTuck
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) 1.0 (GamepadControl.combine { connectedPad | a = True } neutralBase).aeroTuck
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) 1.0 (GamepadControl.combine { connectedPad | dpadUp = True } neutralBase).aeroTuck
                        ]
                        ()
            , test "LT, X and D-Pad Down activate brakes" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.within (Expect.Absolute 1.0e-6) 0.5 (GamepadControl.combine { connectedPad | lt = 0.5 } neutralBase).brake
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) 1.0 (GamepadControl.combine { connectedPad | x = True } neutralBase).brake
                        , \_ -> Expect.within (Expect.Absolute 1.0e-6) 1.0 (GamepadControl.combine { connectedPad | dpadDown = True } neutralBase).brake
                        ]
                        ()
            , test "B, LB and RB activate handbrake" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal False (GamepadControl.combine connectedPad neutralBase).handbrake
                        , \_ -> Expect.equal True (GamepadControl.combine { connectedPad | b = True } neutralBase).handbrake
                        , \_ -> Expect.equal True (GamepadControl.combine { connectedPad | lb = True } neutralBase).handbrake
                        , \_ -> Expect.equal True (GamepadControl.combine { connectedPad | rb = True } neutralBase).handbrake
                        ]
                        ()
            ]
        , describe "raceAction"
            [ test "Y respawns, Start restarts, Back exits only when stopped" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal Respawn (GamepadControl.raceAction { lost = False, gaveUp = False, stopped = False } { noEdges | y = True })
                        , \_ -> Expect.equal Restart (GamepadControl.raceAction { lost = False, gaveUp = False, stopped = False } { noEdges | start = True })
                        , \_ -> Expect.equal NoRaceAction (GamepadControl.raceAction { lost = False, gaveUp = False, stopped = False } { noEdges | back = True })
                        , \_ -> Expect.equal ExitToGarage (GamepadControl.raceAction { lost = False, gaveUp = False, stopped = True } { noEdges | back = True })
                        ]
                        ()
            , test "while WebGL context is lost, only gaveUp + B/Back exits" <|
                \_ ->
                    Expect.all
                        [ \_ -> Expect.equal NoRaceAction (GamepadControl.raceAction { lost = True, gaveUp = False, stopped = True } { noEdges | y = True, start = True, b = True, back = True })
                        , \_ -> Expect.equal ExitToGarage (GamepadControl.raceAction { lost = True, gaveUp = True, stopped = False } { noEdges | b = True })
                        , \_ -> Expect.equal ExitToGarage (GamepadControl.raceAction { lost = True, gaveUp = True, stopped = False } { noEdges | back = True })
                        , \_ -> Expect.equal NoRaceAction (GamepadControl.raceAction { lost = True, gaveUp = True, stopped = False } { noEdges | y = True, start = True })
                        ]
                        ()
            ]
        , xboxUiAndMenuSuite
        ]


xboxUiAndMenuSuite : Test
xboxUiAndMenuSuite =
    let
        presetLdr =
            Ingest.findPresetById "turntable-kart"
                |> Maybe.map .ldrText
                |> Maybe.withDefault "1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat"

        analyzed =
            Analyze.analyzeDocument "Test Kart" (Document.parse presetLdr) Dict.empty Catalog.emptyPartIndex

        testMap =
            Map.resolve Map.anySelection

        testTrack =
            Track.generate (Track.trackConfigFor testMap)

        testPhysics =
            Physics.initPhysics testTrack analyzed.spec

        emptyMesh =
            WebGL.triangles []

        testGarageData xboxConn mode focusMaybe =
            { language = En
            , vehicle = analyzed.spec
            , meshes = analyzed.meshes
            , camera = RacerCamera.initGarageCamera 720 analyzed.spec
            , plinthMesh = emptyMesh
            , shadowMesh = emptyMesh
            , wheelPreviewSpin = 0.0
            , partsLoaded = 1
            , partsTotal = 1
            , selection = Map.anySelection
            , map = testMap
            , seedText = "1"
            , editingSeed = False
            , menuPanel = Garage.WorldPanel
            , hasPreviousMap = False
            , leaderboard = Leaderboard.empty
            , viewportWidth = 1280
            , viewportHeight = 720
            , raceMode = mode
            , audioMuted = False
            , roomCode = ""
            , playerModeTab = Garage.HotSeatTab
            , multiplayer = Nothing
            , shareCopiedNotice = False
            , baseUrl = "https://pienajot.palikkaharrastajat.fi"
            , activeSlot = Garage.SlotPlayer1
            , playerOneTitle = "Kart 1"
            , playerTwoTitle = "Kart 2"
            , isFullscreen = False
            , xboxConnected = xboxConn
            , xboxFocus = focusMaybe
            }

        garageActions =
            { onOpenBuilder = NoOp
            , onStartRace = NoOp
            , onPickBiome = NoOpBiome
            , onPickSeason = NoOpSeason
            , onPickWeather = NoOpWeather
            , onToggleSteepness = NoOp
            , onChangeSeed = NoOpString
            , onStartSeedEdit = NoOp
            , onCommitSeed = NoOp
            , onCancelSeedEdit = NoOp
            , onCopySeed = NoOp
            , onSetMenuPanel = NoOpMenu
            , onRandomSeed = NoOp
            , onUsePreviousMap = NoOp
            , onSetPlayerModeTab = NoOpTab
            , onSetRaceMode = NoOpMode
            , onSelectPlayerSlot = NoOpSlot
            , onToggleFullscreen = NoOp
            , onToggleAudio = NoOp
            , onStartHostMultiplayer = \_ -> NoOp
            , onJoinMultiplayer = NoOpString
            , onRoomCodeChanged = NoOpString
            , onOpenQrScanner = NoOp
            , onCopyMultiplayerLink = NoOp
            , onStartMultiplayerCountdown = NoOp
            , onLeaveMultiplayer = NoOp
            , onMouseDown = NoOpTwoFloat
            , onMouseMove = NoOpTwoFloat
            , onMouseUp = NoOp
            , onWheel = NoOpFloat
            }

        baseHudData xboxConn =
            { language = En
            , courseTitle = "Test"
            , map = testMap
            , vehicle = analyzed.spec
            , physics = testPhysics
            , nextCheckpointM = 100.0
            , elapsedTime = 0.0
            , countdown = Nothing
            , crashRecovery = Nothing
            , audioMuted = False
            , splitDelta = Nothing
            , splitFlash = Nothing
            , hudAlert = Nothing
            , showTouchControls = False
            , tiltEnabled = False
            , tiltAvailable = False
            , touchLeftHeld = False
            , touchRightHeld = False
            , touchBrakeHeld = False
            , touchTuckHeld = False
            , touchDriftHeld = False
            , steerBrakeActive = False
            , xboxConnected = xboxConn
            }

        hudActions =
            { onGoMenu = NoOp
            , onRespawnCheckpoint = NoOp
            , onToggleAudio = NoOp
            , onTouchSteerLeft = \_ -> NoOp
            , onTouchSteerRight = \_ -> NoOp
            , onTouchBrake = \_ -> NoOp
            , onTouchTuck = \_ -> NoOp
            , onTouchDrift = \_ -> NoOp
            }

        initBuild =
            Build.init
                { ldrawBase = ""
                , ldrawFallbackBase = ""
                , supportsPointerEvents = True
                , language = En
                , width = 1280
                , height = 720
                }
                Nothing
                (Document.parse "0 Name: Test\n1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat\n")
                |> Tuple.first

        expectHint code html =
            Query.fromHtml html
                |> Query.has [ Selector.attribute (Attr.attribute "data-xbox-hint" code) ]
    in
    describe "Xbox UI hints & full-game controls"
        [ test "Garage replaces icons with Xbox hints and focuses target when connected" <|
            \_ ->
                let
                    connectedHtml =
                        Garage.view (testGarageData True SplitScreenTwoPlayer (Just Garage.FocusBuild)) garageActions

                    disconnectedHtml =
                        Garage.view (testGarageData False SinglePlayer Nothing) garageActions
                in
                Expect.all
                    [ \_ -> expectHint "A" connectedHtml
                    , \_ -> expectHint "X" connectedHtml
                    , \_ -> expectHint "Y" connectedHtml
                    , \_ -> expectHint "View" connectedHtml
                    , \_ -> expectHint "LB" connectedHtml
                    , \_ -> expectHint "RB" connectedHtml
                    , \_ ->
                        Query.fromHtml connectedHtml
                            |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "build-action-button") ]
                            |> Query.has [ Selector.style "outline" ("3px solid " ++ Brand.legoYellow) ]
                    , \_ ->
                        Query.fromHtml connectedHtml
                            |> Query.has [ Selector.attribute (Attr.attribute "data-testid" "menu-fullscreen-toggle") ]
                    , \_ ->
                        Query.fromHtml disconnectedHtml
                            |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "menu-fullscreen-toggle") ]
                            |> Query.count (Expect.equal 0)
                    , \_ ->
                        Query.fromHtml disconnectedHtml
                            |> Query.findAll [ Selector.attribute (Attr.attribute "data-xbox-hint" "A") ]
                            |> Query.count (Expect.equal 0)
                    ]
                    ()
        , test "Builder displays Xbox toolbar hints when connected and supports gamepad editing & Right Stick orbit" <|
            \_ ->
                let
                    xboxBuild =
                        Build.setXboxConnected True initBuild

                    ( addedBuild, _, _ ) =
                        Build.handleGamepad connectedPad { noEdges | a = True } xboxBuild

                    ( deletedBuild, _, _ ) =
                        Build.handleGamepad connectedPad { noEdges | x = True } addedBuild

                    ( tabbedBuild, _, _ ) =
                        Build.handleGamepad connectedPad { noEdges | rb = True } xboxBuild

                    ( stepBuild, _, _ ) =
                        Build.handleGamepad connectedPad { noEdges | l3 = True } xboxBuild

                    orbitedBuild =
                        Build.tickGamepad 0.5 { connectedPad | rightX = 1.0 } xboxBuild

                    html =
                        Build.view xboxBuild
                in
                Expect.all
                    [ \_ ->
                        Expect.equal 2 (List.length (Document.flattenedPlacements (Build.document addedBuild)))
                    , \_ ->
                        Expect.equal 1 (List.length (Document.flattenedPlacements (Build.document deletedBuild)))
                    , \_ ->
                        Expect.equal Build.AllBricksTab tabbedBuild.activeTab
                    , \_ ->
                        Expect.equal HalfStud stepBuild.stepSize
                    , \_ ->
                        Expect.equal 1 (List.length (Document.flattenedPlacements (Build.document orbitedBuild)))
                    , \_ -> expectHint "Start" html
                    , \_ -> expectHint "R3" html
                    , \_ -> expectHint "LB" html
                    , \_ -> expectHint "RB" html
                    , \_ -> expectHint "View" html
                    , \_ -> expectHint "Y" html
                    , \_ -> expectHint "RT" html
                    , \_ -> expectHint "LT" html
                    , \_ -> expectHint "X" html
                    ]
                    ()
        , test "Race HUD and 2P split-screen show Xbox badges when connected" <|
            \_ ->
                let
                    hudXbox =
                        HUD.viewHudOverlay (baseHudData True) hudActions

                    hudDesktop =
                        HUD.viewHudOverlay (baseHudData False) hudActions

                    bundle =
                        TerrainMesh.buildTrackRenderBundle testTrack

                    splitView =
                        Race.view
                            bundle
                            testTrack
                            analyzed.spec
                            analyzed.meshes
                            Scenery.empty
                            emptyMesh
                            testPhysics
                            []
                            (RacerCamera.initRaceCamera 720 testPhysics analyzed.spec)
                            1280
                            720
                            (baseHudData True)
                            hudActions
                            (Just
                                { p2Spec = analyzed.spec
                                , p2Meshes = analyzed.meshes
                                , p2Physics = testPhysics
                                , p2Camera = RacerCamera.initRaceCamera 720 testPhysics analyzed.spec
                                , p2HudData = baseHudData True
                                }
                            )
                            Nothing
                            { onStartCountdown = NoOp
                            , onCopyShareLink = NoOp
                            , remoteCar = \_ -> Nothing
                            }
                            { key = "race-canvas"
                            , canvasAttrs = []
                            }
                in
                Expect.all
                    [ \_ -> expectHint "View" hudXbox
                    , \_ -> expectHint "L3" hudXbox
                    , \_ ->
                        Query.fromHtml hudDesktop
                            |> Query.findAll [ Selector.attribute (Attr.attribute "data-xbox-hint" "View") ]
                            |> Query.count (Expect.equal 0)
                    , \_ ->
                        Query.fromHtml splitView
                            |> Query.findAll [ Selector.attribute (Attr.attribute "data-xbox-hint" "LS") ]
                            |> Query.count (Expect.equal 2)
                    ]
                    ()
        , test "Results screen renders Xbox action badges when connected" <|
            \_ ->
                let
                    resultsHtml =
                        Results.view
                            { language = En
                            , map = testMap
                            , vehicle = analyzed.spec
                            , finishTimeS = 42.5
                            , topSpeedKmh = 95.0
                            , finalIntegrityPct = 100
                            , splitTimes = [ 20.0 ]
                            , isNewBest = True
                            , leaderboard = Leaderboard.empty
                            , shareCopiedNotice = False
                            , xboxConnected = True
                            }
                            { onRaceAgain = NoOp
                            , onNewMap = NoOp
                            , onCopyShareLink = NoOp
                            , onInspectGarage = NoOp
                            , onBackToMenu = NoOp
                            }
                in
                Expect.all
                    [ \_ -> expectHint "A" resultsHtml
                    , \_ -> expectHint "Y" resultsHtml
                    , \_ -> expectHint "X" resultsHtml
                    , \_ -> expectHint "B" resultsHtml
                    ]
                    ()
        ]
