module MobileBrakeAndCameraTest exposing (suite)

{-| Tests for Step E2 mobile braking and chase camera framing:

  - The bottom-left damage panel acts as a hold-to-brake pedal with accessible
    labels and pressed-state feedback.
  - Backward phone tilt (`TiltPitch.Backward`) activates braking in
    `Main.sampleP1Input` alongside touch braking.
  - `Racer.Camera.updateRaceCameraForViewport` adapts chase elevation and
    distance to car height, portrait/mobile viewport aspect, and downhill slope.

-}

import Dict
import Expect
import Game.MapParams as Map
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Json.Encode as Encode
import LDraw.Catalog as Catalog
import LDraw.Document as Document
import Main
import Math.Vector3 as Vec3 exposing (vec3)
import Racer.Analyze as Analyze
import Racer.Camera as RacerCamera
import Racer.HUD as HUD exposing (HudActions, HudViewData)
import Racer.Ingest as Ingest
import Racer.Physics as Physics
import Racer.TiltPitch as TiltPitch
import Racer.Track as Track
import Racer.Types exposing (CameraMode(..), GeneratedTrack, PhysicsState, VehicleSpec)
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


type TestMsg
    = NoOp
    | BrakeSet Bool


initFlags : Main.Flags
initFlags =
    { ldrawBase = ""
    , ldrawFallbackBase = ""
    , indicesBase = ""
    , initialHash = ""
    , initialBytes = Nothing
    , predecodedInitialBytes = Nothing
    , coarsePointer = True
    , language = "en"
    , savedAudioMuted = False
    , savedLeaderboardJson = ""
    , baseUrl = "https://pienajot.palikkaharrastajat.fi/"
    , supportsPointerEvents = True
    }


testMap : Map.MapParams
testMap =
    { biome = Map.Farmland
    , season = Map.Summer
    , weather = Map.Clear
    , seed = 1
    }


testTrack : GeneratedTrack
testTrack =
    Track.generate (Track.trackConfigFor testMap)


baseSpec : VehicleSpec
baseSpec =
    let
        ldr =
            Ingest.findPresetById "turntable-kart"
                |> Maybe.map .ldrText
                |> Maybe.withDefault "1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat"
    in
    Analyze.analyzeDocument "turntable-kart" (Document.parse ldr) Dict.empty Catalog.emptyPartIndex
        |> .spec


basePhysics : PhysicsState
basePhysics =
    Physics.initPhysics testTrack baseSpec


hudDataWith : Language -> Bool -> HudViewData
hudDataWith lang isBraking =
    { language = lang
    , courseTitle = "Test"
    , map = testMap
    , vehicle = baseSpec
    , physics = basePhysics
    , nextCheckpointM = 100.0
    , elapsedTime = 0.0
    , countdown = Nothing
    , crashRecovery = Nothing
    , audioMuted = False
    , musicMuted = True
    , splitDelta = Nothing
    , splitFlash = Nothing
    , hudAlert = Nothing
    , showTouchControls = False
    , tiltEnabled = True
    , tiltAvailable = True
    , touchLeftHeld = False
    , touchRightHeld = False
    , touchBrakeHeld = False
    , touchTuckHeld = False
    , touchDriftHeld = False
    , braking = isBraking
    , xboxConnected = False
    }


hudActions : HudActions TestMsg
hudActions =
    { onGoMenu = NoOp
    , onRespawnCheckpoint = NoOp
    , onToggleAudio = NoOp
    , onToggleMusic = NoOp
    , onTouchSteerLeft = \_ -> NoOp
    , onTouchSteerRight = \_ -> NoOp
    , onTouchBrake = BrakeSet
    , onTouchTuck = \_ -> NoOp
    , onTouchDrift = \_ -> NoOp
    }


settleCamera : Int -> Int -> PhysicsState -> VehicleSpec -> ( Float, Float, Vec3.Vec3 )
settleCamera width height physics spec =
    let
        step n cam =
            if n <= 0 then
                cam

            else
                step (n - 1) (RacerCamera.updateRaceCameraForViewport (1 / 60) width height ChaseCam { rightX = 0, rightY = 0 } physics spec cam)

        settled =
            step 300 (RacerCamera.initRaceCamera height physics spec)
    in
    ( settled.elevation, settled.distance, settled.target )


suite : Test
suite =
    describe "Mobile brake pedal, tilt braking, and smart chase camera"
        [ describe "hud-damage-panel hold-to-brake pedal"
            [ test "pointerdown presses brake and pointerup/cancel/leave release it" <|
                \_ ->
                    let
                        panel =
                            HUD.viewHudOverlay (hudDataWith En False) hudActions
                                |> Query.fromHtml
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "hud-damage-panel") ]
                    in
                    Expect.all
                        [ \_ ->
                            panel
                                |> Event.simulate (Event.custom "pointerdown" (Encode.object []))
                                |> Event.expect (BrakeSet True)
                        , \_ ->
                            panel
                                |> Event.simulate (Event.custom "pointerup" (Encode.object []))
                                |> Event.expect (BrakeSet False)
                        , \_ ->
                            panel
                                |> Event.simulate (Event.custom "pointercancel" (Encode.object []))
                                |> Event.expect (BrakeSet False)
                        , \_ ->
                            panel
                                |> Event.simulate (Event.custom "pointerleave" (Encode.object []))
                                |> Event.expect (BrakeSet False)
                        ]
                        ()
            , test "exposes role button, localized aria-label, caption, and aria-pressed feedback" <|
                \_ ->
                    Expect.all
                        [ \_ ->
                            HUD.viewHudOverlay (hudDataWith En False) hudActions
                                |> Query.fromHtml
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "hud-damage-panel") ]
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "role" "button")
                                    , Selector.attribute (Attr.attribute "aria-label" "Brake — tap and hold")
                                    , Selector.attribute (Attr.attribute "aria-pressed" "false")
                                    , Selector.text "BRAKE"
                                    ]
                        , \_ ->
                            HUD.viewHudOverlay (hudDataWith Fi True) hudActions
                                |> Query.fromHtml
                                |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "hud-damage-panel") ]
                                |> Query.has
                                    [ Selector.attribute (Attr.attribute "role" "button")
                                    , Selector.attribute (Attr.attribute "aria-label" "Jarru — pidä painettuna")
                                    , Selector.attribute (Attr.attribute "aria-pressed" "true")
                                    , Selector.text "JARRU"
                                    ]
                        ]
                        ()
            ]
        , describe "Backward tilt braking in race input"
            [ test "TiltPitch.receive stays Level at 17°, moves to Backward past 22°, and returns to Level inside 12°" <|
                \_ ->
                    let
                        neutral =
                            TiltPitch.init |> TiltPitch.receive 45.0

                        mildBack =
                            neutral |> TiltPitch.receive 62.0

                        tiltedBack =
                            mildBack |> TiltPitch.receive 69.0

                        returnedLevel =
                            tiltedBack |> TiltPitch.receive 55.0
                    in
                    Expect.equal [ TiltPitch.Level, TiltPitch.Level, TiltPitch.Backward, TiltPitch.Level ]
                        [ neutral.zone, mildBack.zone, tiltedBack.zone, returnedLevel.zone ]
            , test "TiltOrientation backward pitch activates brake in Main.sampleP1Input past 22°" <|
                \_ ->
                    let
                        m0 =
                            Main.init initFlags |> Tuple.first

                        mNeutral =
                            Main.update (Main.TiltOrientation { available = True, gamma = 0.0, beta = 45.0 }) m0 |> Tuple.first

                        mMildBack =
                            Main.update (Main.TiltOrientation { available = True, gamma = 0.0, beta = 63.0 }) mNeutral |> Tuple.first

                        mBack =
                            Main.update (Main.TiltOrientation { available = True, gamma = 0.0, beta = 70.0 }) mMildBack |> Tuple.first

                        mLevel =
                            Main.update (Main.TiltOrientation { available = True, gamma = 0.0, beta = 50.0 }) mBack |> Tuple.first

                        mTouch =
                            Main.update (Main.TouchBrake True) mLevel |> Tuple.first
                    in
                    Expect.all
                        [ \_ -> (Main.sampleP1Input mNeutral).brake |> Expect.within (Expect.Absolute 1.0e-6) 0.0
                        , \_ -> (Main.sampleP1Input mMildBack).brake |> Expect.within (Expect.Absolute 1.0e-6) 0.0
                        , \_ -> (Main.sampleP1Input mBack).brake |> Expect.within (Expect.Absolute 1.0e-6) 1.0
                        , \_ -> (Main.sampleP1Input mLevel).brake |> Expect.within (Expect.Absolute 1.0e-6) 0.0
                        , \_ -> (Main.sampleP1Input mTouch).brake |> Expect.within (Expect.Absolute 1.0e-6) 1.0
                        ]
                        ()
            , test "TouchSteerLeft and TouchSteerRight steer without pressing brake on mobile" <|
                \_ ->
                    let
                        m0 =
                            Main.init initFlags |> Tuple.first

                        mLeft =
                            Main.update (Main.TouchSteerLeft True) m0 |> Tuple.first

                        mRight =
                            Main.update (Main.TouchSteerRight True) m0 |> Tuple.first

                        mBrake =
                            Main.update (Main.TouchBrake True) mLeft |> Tuple.first
                    in
                    Expect.all
                        [ \_ -> (Main.sampleP1Input mLeft).steer |> Expect.lessThan 0.0
                        , \_ -> (Main.sampleP1Input mLeft).brake |> Expect.within (Expect.Absolute 1.0e-6) 0.0
                        , \_ -> (Main.sampleP1Input mRight).steer |> Expect.greaterThan 0.0
                        , \_ -> (Main.sampleP1Input mRight).brake |> Expect.within (Expect.Absolute 1.0e-6) 0.0
                        , \_ -> (Main.sampleP1Input mBrake).brake |> Expect.within (Expect.Absolute 1.0e-6) 1.0
                        ]
                        ()
            ]
        , describe "Racer.Camera.updateRaceCameraForViewport"
            [ test "tall car yields higher chase elevation than low car" <|
                \_ ->
                    let
                        lowSpec =
                            { baseSpec
                                | boundsMinLdu = vec3 -40 0 -60
                                , boundsMaxLdu = vec3 40 60 60
                            }

                        tallSpec =
                            { baseSpec
                                | boundsMinLdu = vec3 -40 0 -60
                                , boundsMaxLdu = vec3 40 220 60
                            }

                        ( lowEl, _, _ ) =
                            settleCamera 1280 720 basePhysics lowSpec

                        ( tallEl, _, _ ) =
                            settleCamera 1280 720 basePhysics tallSpec
                    in
                    tallEl |> Expect.greaterThan lowEl
            , test "portrait viewport lifts camera well above 0.35 rad and pulls back further than desktop" <|
                \_ ->
                    let
                        ( deskEl, deskDist, _ ) =
                            settleCamera 1280 720 basePhysics baseSpec

                        ( portEl, portDist, _ ) =
                            settleCamera 390 844 basePhysics baseSpec
                    in
                    Expect.all
                        [ \_ -> portEl |> Expect.greaterThan 0.35
                        , \_ -> portEl |> Expect.greaterThan deskEl
                        , \_ -> portDist |> Expect.greaterThan deskDist
                        ]
                        ()
            , test "downhill slope lifts elevation and aims further ahead along the track" <|
                \_ ->
                    let
                        fwd =
                            Physics.forwardVector basePhysics.yaw

                        flatPhysics =
                            { basePhysics
                                | velocity = Vec3.scale 18.0 fwd
                                , gradeRatio = 0.0
                                , pitch = 0.0
                            }

                        downhillPhysics =
                            { basePhysics
                                | velocity = Vec3.scale 18.0 fwd
                                , gradeRatio = 0.3
                                , pitch = -(atan 0.3)
                            }

                        ( flatEl, _, flatTarget ) =
                            settleCamera 1280 720 flatPhysics baseSpec

                        ( downEl, _, downTarget ) =
                            settleCamera 1280 720 downhillPhysics baseSpec

                        horizAhead t =
                            Vec3.dot (Vec3.sub t basePhysics.position) fwd
                    in
                    Expect.all
                        [ \_ -> downEl |> Expect.greaterThan flatEl
                        , \_ -> horizAhead downTarget |> Expect.greaterThan (horizAhead flatTarget)
                        ]
                        ()
            ]
        ]
