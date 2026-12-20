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
import Game.Multiplayer as Multiplayer
import Game.Quality exposing (QualityMode(..), QualityTier(..))
import Html
import Html.Attributes as Attr
import I18n exposing (Language(..))
import LDraw.Catalog as Catalog
import LDraw.Document as Document
import Main
import Math.Vector3 as Vec3
import Pages.Build as Build
import Pages.Garage as Garage
import Pages.Race as Race
import Pages.Results as Results
import Racer.Analyze as Analyze
import Racer.Camera as RacerCamera
import Racer.CoursePreview as CoursePreview
import Racer.Editor as Editor
import Racer.GamepadControl as GamepadControl exposing (BaseInput, RaceAction(..))
import Racer.HUD as HUD
import Racer.Ingest as Ingest
import Racer.Leaderboard as Leaderboard
import Racer.Physics as Physics
import Racer.Scenery as Scenery
import Racer.TerrainMesh as TerrainMesh
import Racer.Track as Track
import Racer.Types exposing (CameraMode(..), RaceMode(..))
import Studio.Core as Core
import Studio.Step exposing (StepSize(..))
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
    | NoOpPlayMode Garage.PlayMode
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

        testGarageData xboxConn playMode focusMaybe =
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
            , coursePreview = CoursePreview.fromTrack testTrack
            , seedText = "1"
            , editingSeed = False
            , menuPanel = Garage.WorldPanel
            , hasPreviousMap = False
            , leaderboard = Leaderboard.empty
            , viewportWidth = 1280
            , viewportHeight = 720
            , playMode = playMode
            , noDamage = False
            , showGhost = True
            , qualityMode = Auto
            , effectiveQuality = Balanced
            , audioMuted = False
            , roomCode = ""
            , multiplayer = Nothing
            , connection = Multiplayer.emptyConnection
            , shareCopiedNotice = False
            , baseUrl = "https://pienajot.palikkaharrastajat.fi"
            , activeSlot = Garage.SlotPlayer1
            , playerOneTitle = "Kart 1"
            , playerTwoTitle = "Kart 2"
            , isFullscreen = False
            , helpOpen = False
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
            , onSetPlayMode = NoOpPlayMode
            , onSelectPlayerSlot = NoOpSlot
            , onToggleNoDamage = NoOp
            , onToggleShowGhost = NoOp
            , onCycleQualityMode = NoOp
            , onToggleFullscreen = NoOp
            , onToggleAudio = NoOp
            , onToggleLanguage = NoOp
            , onToggleHelp = NoOp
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
            , braking = False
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
        [ test "Garage renders 3-card Track/Racers/Settings layout, always-visible fullscreen, help modal, and Xbox hints" <|
            \_ ->
                let
                    connectedHtml =
                        Garage.view (testGarageData True Garage.HotSeatTwoPlayer (Just Garage.FocusBuild)) garageActions

                    disconnectedHtml =
                        Garage.view (testGarageData False Garage.SoloPlay Nothing) garageActions

                    helpData =
                        let
                            base =
                                testGarageData True Garage.OnlineTwoPlayer (Just Garage.FocusModeOnline2P)
                        in
                        { base | helpOpen = True, noDamage = True, isFullscreen = True }

                    helpHtml =
                        Garage.view helpData garageActions
                in
                Expect.all
                    [ \_ -> expectHint "A" connectedHtml
                    , \_ -> expectHint "X" connectedHtml
                    , \_ -> expectHint "Y" connectedHtml
                    , \_ -> expectHint "View" connectedHtml
                    , \_ -> expectHint "Start" connectedHtml
                    , \_ -> expectHint "LB" connectedHtml
                    , \_ -> expectHint "RB" connectedHtml
                    , \_ ->
                        Query.fromHtml connectedHtml
                            |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "build-action-button") ]
                            |> Query.has [ Selector.style "outline" ("3px solid " ++ Brand.legoYellow) ]
                    , \_ ->
                        Query.fromHtml connectedHtml
                            |> Query.has
                                [ Selector.attribute (Attr.attribute "data-testid" "track-steepness-toggle")
                                , Selector.attribute (Attr.attribute "data-testid" "track-course-preview")
                                , Selector.attribute (Attr.attribute "data-testid" "mode-solo")
                                , Selector.attribute (Attr.attribute "data-testid" "mode-hotseat")
                                , Selector.attribute (Attr.attribute "data-testid" "mode-online-2p")
                                , Selector.attribute (Attr.attribute "data-testid" "mode-online-8p")
                                , Selector.attribute (Attr.attribute "data-testid" "crew-mode-visual")
                                , Selector.attribute (Attr.attribute "data-testid" "crew-join-row")
                                , Selector.attribute (Attr.attribute "data-testid" "config-section")
                                , Selector.attribute (Attr.attribute "data-testid" "no-damage-toggle")
                                , Selector.attribute (Attr.attribute "data-testid" "ghost-toggle")
                                , Selector.attribute (Attr.attribute "data-testid" "audio-toggle")
                                , Selector.attribute (Attr.attribute "data-testid" "fullscreen-toggle")
                                , Selector.attribute (Attr.attribute "data-testid" "header-language-toggle")
                                , Selector.attribute (Attr.attribute "data-testid" "header-help-button")
                                ]
                    , \_ ->
                        Query.fromHtml disconnectedHtml
                            |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "config-controls-row") ]
                            |> Query.has [ Selector.attribute (Attr.attribute "data-testid" "fullscreen-toggle") ]
                    , \_ ->
                        Query.fromHtml disconnectedHtml
                            |> Query.findAll [ Selector.attribute (Attr.attribute "data-xbox-hint" "A") ]
                            |> Query.count (Expect.equal 0)
                    , \_ ->
                        Query.fromHtml helpHtml
                            |> Query.has
                                [ Selector.attribute (Attr.attribute "data-testid" "garage-help-panel")
                                , Selector.attribute (Attr.attribute "data-testid" "garage-help-controls")
                                , Selector.attribute (Attr.attribute "data-mode" "online-2p")
                                ]
                    , \_ ->
                        Query.fromHtml helpHtml
                            |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "config-status-row") ]
                            |> Query.has [ Selector.text "Fullscreen" ]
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

                    ( orbitedBuild, _ ) =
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
        , test "Builder extra controls: unselected LS selection/category cycle, Y reselect, LT/RT zoom, Y chord 4-way turn, View duplicate, X redo, repeat, drawer jump/close, R3 group lock, and Start help modal" <|
            \_ ->
                case Editor.bases of
                    base :: _ ->
                        let
                            cfg =
                                { ldrawBase = ""
                                , ldrawFallbackBase = ""
                                , supportsPointerEvents = True
                                , language = En
                                , width = 1024
                                , height = 768
                                }

                            initial =
                                Build.init cfg (Just base) base.document
                                    |> Tuple.first
                                    |> Build.setXboxConnected True

                            countOf b =
                                List.length (Document.flattenedPlacements (Build.document b))

                            mainMatrices b =
                                Document.mainPlacements (Build.document b)
                                    |> List.map .matrix

                            -- 1. Add brick, duplicate with View, deselect with B, cycle selection with LS Left, reselect with Y
                            ( added, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | a = True } initial

                            ( duplicated, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | back = True } added

                            ( deselected, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | b = True } duplicated

                            ( cycledBack, _, _ ) =
                                Build.handleGamepad { connectedPad | leftX = -0.8 } { noEdges | stickLeft = True } deselected

                            ( reselected, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | y = True } deselected

                            -- 2. Category jump on unselected LS Down
                            ( catJumped, _, _ ) =
                                Build.handleGamepad { connectedPad | leftY = 0.8 } { noEdges | stickDown = True } deselected

                            -- 3. Analog LT / RT zoom when unselected, ignored when selected
                            ( zoomedIn, _ ) =
                                Build.tickGamepad 0.25 { connectedPad | rt = 0.9 } deselected

                            ( zoomedOut, _ ) =
                                Build.tickGamepad 0.25 { connectedPad | lt = 0.9 } deselected

                            ( selectedNoZoom, _ ) =
                                Build.tickGamepad 0.25 { connectedPad | rt = 0.9 } added

                            -- 4. Y tap rotates right on release; Y chord + DPad Left rotates left without extra TurnRight on release; Y chord + DPad Up tips forward
                            ( yPressed, _, _ ) =
                                Build.handleGamepad { connectedPad | y = True } { noEdges | y = True } added

                            ( yReleasedTap, _, _ ) =
                                Build.handleGamepad connectedPad noEdges yPressed

                            ( yHeldForChord, _, _ ) =
                                Build.handleGamepad { connectedPad | y = True } { noEdges | y = True } added

                            ( chordLeft, _, _ ) =
                                Build.handleGamepad { connectedPad | y = True, dpadLeft = True } { noEdges | dpadLeft = True } yHeldForChord

                            ( chordLeftReleased, _, _ ) =
                                Build.handleGamepad connectedPad noEdges chordLeft

                            ( yHeldForTip, _, _ ) =
                                Build.handleGamepad { connectedPad | y = True } { noEdges | y = True } added

                            ( chordTip, _, _ ) =
                                Build.handleGamepad { connectedPad | y = True, dpadUp = True } { noEdges | dpadUp = True } yHeldForTip

                            -- 5. X deletes, B with nothing selected does nothing, View undoes when
                            -- unselected, X redoes when unselected
                            ( deletedBrick, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | x = True } added

                            ( bOnNothing, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | b = True } deletedBrick

                            ( undoneDelete, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | back = True } deletedBrick

                            ( redoneDelete, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | x = True } undoneDelete

                            -- 6. Held LS auto-repeat moves selected brick further than one step
                            ( firstNudge, _, _ ) =
                                Build.handleGamepad { connectedPad | leftX = 0.9 } { noEdges | stickRight = True } added

                            ( repeatWait, _ ) =
                                Build.tickGamepad 0.35 { connectedPad | leftX = 0.9 } firstNudge

                            ( repeatSecond, _ ) =
                                Build.tickGamepad 0.15 { connectedPad | leftX = 0.9 } repeatWait

                            -- 7. AllBricksTab: RT category jump, DPad Down row jump, B closes AllBricksTab / BasesTab / ImportBuildTab / ReviewTab
                            ( catalogOpened, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | rb = True } initial

                            ( jumpedCategory, _, _ ) =
                                Build.handleGamepad { connectedPad | rt = 0.9 } { noEdges | rt = True } catalogOpened

                            ( rowDown, _, _ ) =
                                Build.handleGamepad { connectedPad | dpadDown = True } { noEdges | dpadDown = True } catalogOpened

                            ( closedCatalog, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | b = True } catalogOpened

                            ( importOpened, _, _ ) =
                                Build.update (Build.SelectTab Build.ImportBuildTab) initial

                            ( closedImport, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | b = True } importOpened

                            ( reviewOpened, _, _ ) =
                                Build.update (Build.SelectTab Build.ReviewTab) initial

                            ( closedReview, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | b = True } reviewOpened

                            -- 8. R3 unlocks starter base when base is selected (showing R3 on base-lock), and toggles group lock on user bricks (showing R3 on group-lock)
                            ( baseSelectedBuild, _, _ ) =
                                Build.handleGamepad { connectedPad | leftX = -0.8 } { noEdges | stickLeft = True } initial

                            baseSelectedHtml =
                                Build.view baseSelectedBuild

                            ( baseDuplicateBlocked, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | back = True } baseSelectedBuild

                            ( baseUnlocked, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | r3 = True } baseSelectedBuild

                            nonBaseIds =
                                Document.mainPlacements (Build.document duplicated)
                                    |> List.filter (not << Editor.isBasePlacement base)
                                    |> List.map .id

                            ( twoBricksSelected, _, _ ) =
                                Build.update (Build.SelectPlacements nonBaseIds) duplicated

                            twoBricksHtml =
                                Build.view twoBricksSelected

                            ( userGroupLocked, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | r3 = True } twoBricksSelected

                            -- 9. Start opens Help modal (not Finish); B closes, X leaves, A finishes
                            ( helpOpened, _, helpOpenOutcome ) =
                                Build.handleGamepad connectedPad { noEdges | start = True } added

                            helpHtml =
                                Build.view helpOpened

                            ( helpClosed, _, _ ) =
                                Build.handleGamepad connectedPad { noEdges | b = True } helpOpened

                            ( _, _, leaveOutcome ) =
                                Build.handleGamepad connectedPad { noEdges | x = True } helpOpened

                            ( _, _, finishOutcome ) =
                                Build.handleGamepad connectedPad { noEdges | a = True } helpOpened

                            isFinished outcome =
                                case outcome of
                                    Build.Finished _ ->
                                        True

                                    _ ->
                                        False
                        in
                        Expect.all
                            [ \_ -> Expect.equal (countOf added + 1) (countOf duplicated)
                            , \_ -> Expect.equal False (Core.hasSelection deselected.studio)
                            , \_ -> Expect.equal True (Core.hasSelection cycledBack.studio)
                            , \_ -> Expect.equal duplicated.studio.selection reselected.studio.selection
                            , \_ -> Expect.notEqual deselected.activePart catJumped.activePart
                            , \_ -> Expect.lessThan deselected.studio.viewport.camera.distance zoomedIn.studio.viewport.camera.distance
                            , \_ -> Expect.greaterThan deselected.studio.viewport.camera.distance zoomedOut.studio.viewport.camera.distance
                            , \_ -> Expect.within (Expect.Absolute 0.0001) added.studio.viewport.camera.distance selectedNoZoom.studio.viewport.camera.distance
                            , \_ -> Expect.notEqual (mainMatrices added) (mainMatrices yReleasedTap)
                            , \_ -> Expect.notEqual (mainMatrices added) (mainMatrices chordLeft)
                            , \_ -> Expect.equal (mainMatrices chordLeft) (mainMatrices chordLeftReleased)
                            , \_ -> Expect.notEqual (mainMatrices added) (mainMatrices chordTip)
                            , \_ -> Expect.equal (Build.document deletedBrick) (Build.document bOnNothing)
                            , \_ -> Expect.equal (countOf added) (countOf undoneDelete)
                            , \_ -> Expect.equal (countOf deletedBrick) (countOf redoneDelete)
                            , \_ -> Expect.notEqual (mainMatrices firstNudge) (mainMatrices repeatSecond)
                            , \_ -> Expect.greaterThan 1 jumpedCategory.drawerCursor
                            , \_ -> Expect.greaterThan 1 rowDown.drawerCursor
                            , \_ -> Expect.equal Build.BuildBricksTab closedCatalog.activeTab
                            , \_ -> Expect.equal Build.BuildBricksTab closedImport.activeTab
                            , \_ -> Expect.equal Build.BuildBricksTab closedReview.activeTab
                            , \_ -> Expect.equal True (Core.hasSelection baseSelectedBuild.studio)
                            , \_ -> Expect.equal (countOf baseSelectedBuild) (countOf baseDuplicateBlocked)
                            , \_ ->
                                Query.fromHtml baseSelectedHtml
                                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "base-lock") ]
                                    |> Query.has [ Selector.attribute (Attr.attribute "data-xbox-hint" "R3") ]
                            , \_ -> Expect.equal False baseUnlocked.baseLocked
                            , \_ ->
                                Query.fromHtml twoBricksHtml
                                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "group-lock") ]
                                    |> Query.has [ Selector.attribute (Attr.attribute "data-xbox-hint" "R3") ]
                            , \_ -> Expect.equal Core.GroupLockLocked (Core.groupLock userGroupLocked.studio)
                            , \_ -> Expect.equal Build.Stay helpOpenOutcome
                            , \_ -> Expect.equal True helpOpened.helpOpen
                            , \_ ->
                                Query.fromHtml helpHtml
                                    |> Query.has
                                        [ Selector.attribute (Attr.attribute "data-testid" "build-help-panel")
                                        , Selector.attribute (Attr.attribute "data-testid" "build-help-gamepad")
                                        , Selector.attribute (Attr.attribute "data-testid" "build-help-actions")
                                        ]
                            , \_ -> Expect.equal False helpClosed.helpOpen
                            , \_ -> Expect.equal Build.Quit leaveOutcome
                            , \_ -> Expect.equal True (isFinished finishOutcome)
                            ]
                            ()

                    [] ->
                        Expect.fail "expected at least one starter base"
        , test "Main menu settings, auto-2P on 2nd gamepad connect, P2 car mirroring & builder, Help modal, and P2 slot-1 race respawn" <|
            \_ ->
                let
                    initFlags : Main.Flags
                    initFlags =
                        { ldrawBase = ""
                        , ldrawFallbackBase = ""
                        , indicesBase = ""
                        , initialHash = ""
                        , initialBytes = Nothing
                        , predecodedInitialBytes = Nothing
                        , coarsePointer = False
                        , language = "en"
                        , savedAudioMuted = False
                        , savedLeaderboardJson = ""
                        , baseUrl = "https://pienajot.palikkaharrastajat.fi/"
                        , supportsPointerEvents = True
                        }

                    ( m0, _ ) =
                        Main.init initFlags

                    pressPad pad model =
                        Main.update (Main.GamepadUpdated pad) model
                            |> Tuple.first

                    stepRight m =
                        m
                            |> pressPad { connectedPad | dpadRight = True }
                            |> pressPad connectedPad

                    -- 1. Start opens Garage Help modal, B closes it
                    mHelpOpened =
                        m0
                            |> pressPad connectedPad
                            |> pressPad { connectedPad | start = True }
                            |> pressPad connectedPad

                    mHelpClosed =
                        mHelpOpened
                            |> pressPad { connectedPad | b = True }
                            |> pressPad connectedPad

                    -- 2. Navigate focus from FocusRace(1) to FocusModeOnline2P(9) & FocusNoDamage(11)
                    -- Focus order in Solo: 0:Build, 1:Race, 2:Seed, 3:Biome, 4:Season, 5:Weather, 6:Steepness,
                    -- 7:Mode1P, 8:Mode2P, 9:ModeOnline2P, 10:ModeOnline8P, 11:NoDamage, 12:ShowGhost, ...
                    mAtOnline2P =
                        mHelpClosed
                            |> stepRight
                            |> stepRight
                            |> stepRight
                            |> stepRight
                            |> stepRight
                            |> stepRight
                            |> stepRight
                            |> stepRight
                            |> pressPad { connectedPad | a = True }
                            |> pressPad connectedPad

                    mNoDamageToggled =
                        mAtOnline2P
                            |> stepRight
                            |> stepRight
                            |> pressPad { connectedPad | a = True }
                            |> pressPad connectedPad

                    -- 3. Connecting 2nd gamepad (slot 1) on SetupPage in SoloPlay auto-enables HotSeatTwoPlayer
                    p2Neutral =
                        { connectedPad | slot = 1 }

                    mAuto2P =
                        pressPad p2Neutral m0

                    -- 4. P2 presses X on SetupPage -> selects SlotPlayer2 and opens BuildPage; P2 A adds a brick
                    mP2InBuilder =
                        mAuto2P
                            |> pressPad { p2Neutral | x = True }
                            |> pressPad p2Neutral

                    p2BuildPartsBefore =
                        case mP2InBuilder.page of
                            Main.BuildPage b ->
                                List.length (Document.flattenedPlacements (Build.document b))

                            _ ->
                                0

                    mP2AddedBrick =
                        mP2InBuilder
                            |> pressPad { p2Neutral | a = True }
                            |> pressPad p2Neutral

                    p2BuildPartsAfter =
                        case mP2AddedBrick.page of
                            Main.BuildPage b ->
                                List.length (Document.flattenedPlacements (Build.document b))

                            _ ->
                                0

                    -- 5. P2 defaults to mirroring P1 when playerTwoCar == Nothing; P2 slot-1 Y respawns P2 in 2P race
                    ( mRace, _ ) =
                        Main.update Main.GarageToRace mAuto2P

                    mMovedP2 =
                        case mRace.page of
                            Main.RacePage race ->
                                case race.player2 of
                                    Just p2 ->
                                        let
                                            phys =
                                                p2.physics

                                            movedPhys =
                                                { phys | position = Vec3.vec3 99.0 99.0 99.0 }
                                        in
                                        { mRace | page = Main.RacePage { race | player2 = Just { p2 | physics = movedPhys } } }

                                    Nothing ->
                                        mRace

                            _ ->
                                mRace

                    mRespawnedP2 =
                        mMovedP2
                            |> pressPad p2Neutral
                            |> pressPad { p2Neutral | y = True }

                    p2PosAfter =
                        case mRespawnedP2.page of
                            Main.RacePage race ->
                                race.player2 |> Maybe.map (.physics >> .position >> Vec3.getX)

                            _ ->
                                Nothing
                in
                Expect.all
                    [ \_ -> Expect.equal True mHelpOpened.garageHelpOpen
                    , \_ -> Expect.equal False mHelpClosed.garageHelpOpen
                    , \_ -> Expect.equal Garage.OnlineTwoPlayer mAtOnline2P.playMode
                    , \_ -> Expect.equal True mNoDamageToggled.noDamage
                    , \_ -> Expect.equal Garage.HotSeatTwoPlayer mAuto2P.playMode
                    , \_ -> Expect.equal SplitScreenTwoPlayer mAuto2P.raceMode
                    , \_ -> Expect.equal Nothing mAuto2P.playerTwoCar
                    , \_ -> Expect.equal Garage.SlotPlayer2 mP2InBuilder.activeSlot
                    , \_ -> Expect.greaterThan p2BuildPartsBefore p2BuildPartsAfter
                    , \_ ->
                        case p2PosAfter of
                            Just x ->
                                Expect.notWithin (Expect.Absolute 1.0) 99.0 x

                            Nothing ->
                                Expect.fail "expected Player 2 to be present in 2P race"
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
                            , connection = Multiplayer.emptyConnection
                            , reconnectingLabel = ""
                            , connectionBanner = Html.text ""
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
        , test "Race HUD notices scale with each race view (Game.HudScale)" <|
            \_ ->
                let
                    base =
                        baseHudData False

                    alerting =
                        HUD.viewHudOverlay
                            { base | hudAlert = Just { title = "Checkpoint!", subtitle = Just "+1.2 s", positive = True, timer = 1 } }
                            hudActions
                            |> Query.fromHtml

                    braking =
                        HUD.viewHudOverlay { base | showTouchControls = True, steerBrakeActive = True } hudActions
                            |> Query.fromHtml
                            |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "hud-steer-brake") ]

                    splitView =
                        Race.view
                            (TerrainMesh.buildTrackRenderBundle testTrack)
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
                            base
                            hudActions
                            (Just
                                { p2Spec = analyzed.spec
                                , p2Meshes = analyzed.meshes
                                , p2Physics = testPhysics
                                , p2Camera = RacerCamera.initRaceCamera 720 testPhysics analyzed.spec
                                , p2HudData = base
                                }
                            )
                            Nothing
                            { onStartCountdown = NoOp
                            , onCopyShareLink = NoOp
                            , remoteCar = \_ -> Nothing
                            , connection = Multiplayer.emptyConnection
                            , reconnectingLabel = ""
                            , connectionBanner = Html.text ""
                            }
                            { key = "race-canvas"
                            , canvasAttrs = []
                            }
                in
                Expect.all
                    [ \_ -> Query.has [ Selector.attribute (Attr.attribute "data-testid" "hud-overlay"), Selector.class "hud-scope" ] alerting
                    , \_ ->
                        alerting
                            |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "hud-alert") ]
                            |> Query.has [ Selector.class "hud-toast-text" ]
                    , \_ ->
                        alerting
                            |> Query.findAll [ Selector.class "hud-notice-text", Selector.text "+1.2 s" ]
                            |> Query.count (Expect.equal 1)
                    , \_ -> Query.has [ Selector.class "hud-notice-text" ] braking
                    , -- `HudScale.icon` (class hud-icon, which elm-test's class
                      -- selectors cannot see on an SVG) hides it from screen readers.
                      \_ ->
                        braking
                            |> Query.findAll [ Selector.tag "svg", Selector.attribute (Attr.attribute "aria-hidden" "true") ]
                            |> Query.count (Expect.equal 1)
                    , \_ ->
                        Query.fromHtml splitView
                            |> Query.findAll [ Selector.class "hud-scope" ]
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
        , test "Results screen renders all 4 action buttons even without a gamepad" <|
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
                            , isNewBest = False
                            , leaderboard = Leaderboard.empty
                            , shareCopiedNotice = False
                            , xboxConnected = False
                            }
                            { onRaceAgain = NoOp
                            , onNewMap = NoOp
                            , onCopyShareLink = NoOp
                            , onInspectGarage = NoOp
                            , onBackToMenu = NoOp
                            }
                in
                Expect.all
                    [ \_ ->
                        Query.fromHtml resultsHtml
                            |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "results-actions") ]
                            |> Query.findAll [ Selector.tag "button" ]
                            |> Query.count (Expect.equal 4)
                    , \_ ->
                        Query.fromHtml resultsHtml
                            |> Query.findAll [ Selector.attribute (Attr.attribute "data-xbox-hint" "A") ]
                            |> Query.count (Expect.equal 0)
                    ]
                    ()
        , test "celebrationAction supports focus navigation, 0.4s grace delay, and direct shortcuts" <|
            \_ ->
                let
                    focusRight =
                        GamepadControl.celebrationAction 0.1 GamepadControl.FocusCelebRaceAgain { noEdges | dpadRight = True }

                    focusWrapLeft =
                        GamepadControl.celebrationAction 0.1 GamepadControl.FocusCelebRaceAgain { noEdges | lb = True }

                    earlyA =
                        GamepadControl.celebrationAction 0.2 GamepadControl.FocusCelebRaceAgain { noEdges | a = True }

                    readyAOnMenu =
                        GamepadControl.celebrationAction 0.5 GamepadControl.FocusCelebBackToMenu { noEdges | a = True }

                    readyY =
                        GamepadControl.celebrationAction 0.5 GamepadControl.FocusCelebRaceAgain { noEdges | y = True }

                    readyX =
                        GamepadControl.celebrationAction 0.5 GamepadControl.FocusCelebRaceAgain { noEdges | x = True }

                    readyB =
                        GamepadControl.celebrationAction 0.5 GamepadControl.FocusCelebRaceAgain { noEdges | b = True }
                in
                Expect.all
                    [ \_ -> Expect.equal (GamepadControl.CelebMoveFocus GamepadControl.FocusCelebNewMap) focusRight
                    , \_ -> Expect.equal (GamepadControl.CelebMoveFocus GamepadControl.FocusCelebBackToMenu) focusWrapLeft
                    , \_ -> Expect.equal GamepadControl.CelebNoAction earlyA
                    , \_ -> Expect.equal GamepadControl.CelebBackToMenu readyAOnMenu
                    , \_ -> Expect.equal GamepadControl.CelebNewMap readyY
                    , \_ -> Expect.equal GamepadControl.CelebOpenBuilder readyX
                    , \_ -> Expect.equal GamepadControl.CelebBackToMenu readyB
                    ]
                    ()
        , test "right stick orbits race camera in ChaseCam and OrbitCam, and ChaseCam recenters on release" <|
            \_ ->
                let
                    cam0 =
                        RacerCamera.initRaceCamera 720 testPhysics analyzed.spec

                    pannedChase =
                        RacerCamera.updateRaceCameraWithStick 0.1 ChaseCam { rightX = 1.0, rightY = 0.0 } testPhysics analyzed.spec cam0

                    releasedChase =
                        RacerCamera.updateRaceCameraWithStick 0.1 ChaseCam { rightX = 0.0, rightY = 0.0 } testPhysics analyzed.spec pannedChase

                    pannedOrbit =
                        RacerCamera.updateRaceCameraWithStick 0.1 OrbitCam { rightX = 1.0, rightY = 0.5 } testPhysics analyzed.spec cam0
                in
                Expect.all
                    [ \_ -> Expect.notWithin (Expect.Absolute 0.01) cam0.azimuth pannedChase.azimuth
                    , \_ -> Expect.lessThan (abs (pannedChase.azimuth - cam0.azimuth)) (abs (releasedChase.azimuth - cam0.azimuth))
                    , \_ -> Expect.notWithin (Expect.Absolute 0.01) cam0.azimuth pannedOrbit.azimuth
                    , \_ -> Expect.notWithin (Expect.Absolute 0.01) cam0.elevation pannedOrbit.elevation
                    ]
                    ()
        ]
