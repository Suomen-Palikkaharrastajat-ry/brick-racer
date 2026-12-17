module Pages.Race exposing (SplitScreenData, RaceGraphics, view, viewWithQuality, graphicsEvents, viewGraphicsNotice)

{-| Live downhill 3D racing viewport composition (`RacePage`).
Supports single-player full-bleed racing, dual-player local split-screen driving
(two players sharing one device), and online rooms. In an online room every
player races on their own device, so their own chase view fills the whole
screen and the other racers are cars in that view.

The race view restores its own lost WebGL context (`Racer.GraphicsLoss`):
its canvases carry `graphicsEvents` and are keyed by the canvas generation,
and `viewGraphicsNotice` says the graphics are being restored, or offers the
way back once they cannot be.

@docs SplitScreenData, RaceGraphics, view, viewWithQuality, graphicsEvents, viewGraphicsNotice

-}

import DesignTokens.Colors as Brand
import FeatherIcons
import Game.GraphicsLoss as GraphicsLoss exposing (Graphics)
import Game.Grid as Grid
import Game.Multiplayer as Multiplayer exposing (Connection, RemotePlayer, Role(..), RoomState, RoomStatus(..))
import Game.MultiplayerUI as MultiplayerUI
import Game.Quality exposing (QualityTier(..))
import Game.XboxHints as XboxHints exposing (Button(..))
import Html exposing (Html, button, div, span, text)
import Html.Attributes as Attr
import Html.Events exposing (onClick)
import Html.Keyed as Keyed
import I18n exposing (Language)
import Math.Vector3 as Vec3 exposing (vec3)
import Racer.Analyze exposing (CarMeshBundle)
import Racer.Debris exposing (DebrisPiece)
import Racer.HUD as HUD exposing (HudActions, HudViewData)
import Racer.I18n as RI18n
import Racer.Render as Render exposing (RenderCarSlot)
import Racer.Scenery exposing (Props)
import Racer.TerrainMesh exposing (TrackRenderBundle)
import Racer.TerrainShader exposing (TerrainVertex)
import Racer.Track as Track
import Racer.Types exposing (CameraMode(..), GeneratedTrack, PhysicsState, SurfaceType(..), VehicleSpec)
import Render.Camera as Camera exposing (Camera)
import Tailwind as Tw
import Tailwind.Theme as Th
import WebGL


{-| Telemetry and render bundle for Player 2 during local two-player split-screen races.
-}
type alias SplitScreenData =
    { p2Spec : VehicleSpec
    , p2Meshes : CarMeshBundle
    , p2Physics : PhysicsState
    , p2Camera : Camera
    , p2HudData : HudViewData
    }


{-| The race view's canvases: their `Html.Keyed` key (a new one makes Elm
draw on a fresh canvas, `GraphicsLoss.canvasKey`) and their attributes
(`graphicsEvents`).
-}
type alias RaceGraphics msg =
    { key : String
    , canvasAttrs : List (Html.Attribute msg)
    }


{-| Listeners on a race canvas for its WebGL context. A lost context is
`preventDefault`ed so the browser may restore it (mobile browsers drop the
context under memory pressure or when the tab is backgrounded). The canvas is
marked as restoring itself, so `webgl-recovery.js` (which reloads the page
for the other canvases) leaves it alone.
-}
graphicsEvents : { onLost : msg, onRestored : msg } -> List (Html.Attribute msg)
graphicsEvents msgs =
    GraphicsLoss.canvasEvents msgs


{-| Over the race view while its WebGL context is lost: a notice that the
graphics are being restored, or, once they cannot be (`GraphicsLoss.gaveUp`),
that they could not, with a button back to the garage (`onExit`). Nothing
while the graphics are fine.
-}
viewGraphicsNotice : Language -> Graphics -> msg -> Html msg
viewGraphicsNotice lang graphics onExit =
    if GraphicsLoss.gaveUp graphics then
        noticeBox
            [ span [] [ text (RI18n.graphicsFailed lang) ]
            , button
                [ Attr.type_ "button"
                , onClick onExit
                , Attr.attribute "data-testid" "graphics-exit"
                , Tw.classes [ Tw.px Th.s4, Tw.py Th.s2, Tw.rounded_xl, Tw.border, Tw.font_bold, Tw.text_simple Th.white, Tw.pointer_events_auto ]
                , Attr.style "background" "rgba(30, 41, 59, 0.95)"
                , Attr.style "border-color" "rgba(148, 163, 184, 0.3)"
                , Attr.style "cursor" "pointer"
                ]
                [ text (RI18n.graphicsBackToGarage lang) ]
            ]

    else if graphics.lost then
        noticeBox [ span [] [ text (RI18n.graphicsRestoring lang) ] ]

    else
        text ""


noticeBox : List (Html msg) -> Html msg
noticeBox children =
    div
        [ Tw.classes [ Tw.absolute, Tw.z_40, Tw.flex, Tw.justify_center, Tw.pointer_events_none ]
        , Attr.style "left" "0"
        , Attr.style "right" "0"
        , Attr.style "top" "40%"
        , Attr.attribute "data-testid" "graphics-notice"
        ]
        [ div
            [ Tw.classes [ Tw.flex, Tw.flex_col, Tw.items_center, Tw.rounded_xl, Tw.hud_notice_text, Tw.font_bold, Tw.text_simple Th.white ]

            -- Sized with the screen (`Game.HudScale`), the rest with its text.
            , Attr.style "gap" "0.75em"
            , Attr.style "padding" "0.75em 1em"
            , Attr.style "background" "rgba(15, 23, 42, 0.88)"
            ]
            children
        ]


{-| Render the full-viewport WebGL racing scene and overlaid HUD, with optional
Player 2 split-screen dual viewports, or an online room's cars and room bar.
-}
view :
    TrackRenderBundle
    -> GeneratedTrack
    -> VehicleSpec
    -> CarMeshBundle
    -> Props
    -> WebGL.Mesh TerrainVertex
    -> PhysicsState
    -> List DebrisPiece
    -> Camera
    -> Int
    -> Int
    -> HudViewData
    -> HudActions msg
    -> Maybe SplitScreenData
    -> Maybe RoomState
    -> MultiplayerActions msg
    -> RaceGraphics msg
    -> Html msg
view bundle track spec meshes props shadowMesh physics debris camera width height hudData hudActions maybeSplit maybeMulti multiActions graphics =
    viewWithQuality { quality = High, renderScale = 1.0 } bundle track spec meshes props shadowMesh physics debris camera width height hudData hudActions maybeSplit maybeMulti multiActions graphics


{-| Render the active race page with adaptive `Render.QualityOptions`.
-}
viewWithQuality :
    Render.QualityOptions
    -> TrackRenderBundle
    -> GeneratedTrack
    -> VehicleSpec
    -> CarMeshBundle
    -> Props
    -> WebGL.Mesh TerrainVertex
    -> PhysicsState
    -> List DebrisPiece
    -> Camera
    -> Int
    -> Int
    -> HudViewData
    -> HudActions msg
    -> Maybe SplitScreenData
    -> Maybe RoomState
    -> MultiplayerActions msg
    -> RaceGraphics msg
    -> Html msg
viewWithQuality qualityOpts bundle track spec meshes props shadowMesh physics debris camera width height hudData hudActions maybeSplit maybeMulti multiActions graphics =
    div [ Attr.class "is-racing relative w-full h-full overflow-hidden" ]
        [ case maybeMulti of
            Just room ->
                viewRoomRace qualityOpts bundle track spec meshes props shadowMesh physics debris camera width height hudData hudActions room multiActions graphics

            Nothing ->
                case maybeSplit of
                    Nothing ->
                        viewSinglePlayer qualityOpts bundle track spec meshes props shadowMesh physics debris camera width height hudData hudActions graphics

                    Just p2 ->
                        viewTwoPlayerSplitScreen qualityOpts bundle track spec meshes props shadowMesh physics debris camera width height hudData hudActions p2 graphics
        , multiActions.connectionBanner
        ]


{-| Room callbacks, plus the look of another player's car by vehicle id once
their model has arrived (`Nothing` until then: the car shows with the local
car's look), the room's `connection` (dropped players' seats show greyed with
`reconnectingLabel`) and the connection banner to lay over the race
(`Game.MultiplayerUI.viewConnectionBanner`).
-}
type alias MultiplayerActions msg =
    { onStartCountdown : msg
    , onCopyShareLink : msg
    , remoteCar : String -> Maybe { spec : VehicleSpec, meshes : CarMeshBundle }
    , connection : Connection
    , reconnectingLabel : String
    , connectionBanner : Html msg
    }


{-| Spec and meshes to draw a room player's car with.
-}
lookFor : MultiplayerActions msg -> VehicleSpec -> CarMeshBundle -> RemotePlayer -> ( VehicleSpec, CarMeshBundle )
lookFor actions spec meshes p =
    case actions.remoteCar p.vehicleId of
        Just look ->
            ( look.spec, look.meshes )

        Nothing ->
            ( spec, meshes )


{-| An online room's race on this device: the local player's chase view fills
the screen, with the same camera, size and aspect as a single-player race, and
every other racer is a car in it.
-}
viewRoomRace :
    Render.QualityOptions
    -> TrackRenderBundle
    -> GeneratedTrack
    -> VehicleSpec
    -> CarMeshBundle
    -> Props
    -> WebGL.Mesh TerrainVertex
    -> PhysicsState
    -> List DebrisPiece
    -> Camera
    -> Int
    -> Int
    -> HudViewData
    -> HudActions msg
    -> RoomState
    -> MultiplayerActions msg
    -> RaceGraphics msg
    -> Html msg
viewRoomRace qualityOpts bundle track spec meshes props shadowMesh physics debris camera width height hudData hudActions room multiActions graphics =
    let
        localCar =
            { spec = spec
            , meshes = meshes
            , physics = physics
            }

        remoteCars =
            List.filter (\p -> p.slot /= room.mySlot) room.players
                |> List.map
                    (\p ->
                        let
                            remY =
                                (Vec3.toRecord p.rotation).y

                            remP =
                                (Vec3.toRecord p.rotation).x

                            remR =
                                (Vec3.toRecord p.rotation).z

                            remPhysics =
                                { position = p.position
                                , velocity = vec3 0 0 p.speed
                                , yaw = remY
                                , yawRate = 0.0
                                , pitch = remP
                                , pitchRate = 0.0
                                , roll = remR
                                , rollRate = 0.0
                                , steerAngle = 0.0
                                , leanInput = { x = 0, y = 0 }
                                , wheelSpinAngles = [ 0, 0, 0, 0 ]
                                , suspensionCompressions = [ 0, 0, 0, 0 ]
                                , groundedWheels = 4
                                , airborneTime = 0.0
                                , surfaceUnderCar = DirtRoad
                                , integrity = 1.0
                                , chassisScraping = False
                                , offTrack = False
                                , highSpeedBonus = False
                                , rolloverTimer = 0.0
                                , progressS = p.progress * track.totalLengthM
                                , checkpointIndex = 0
                                , checkpointAnchor = { s = 0, position = p.position, yaw = remY }
                                , lastImpactCooldown = 0.0
                                , nextPopThreshold = 1.0
                                , gradeRatio = 0.0
                                , loopRide = Nothing
                                }

                            ( remSpec, remMeshes ) =
                                lookFor multiActions spec meshes p
                        in
                        { spec = remSpec
                        , meshes = remMeshes
                        , physics = remPhysics
                        }
                    )

        allCars =
            localCar :: remoteCars

        portrait =
            width < height

        -- Name, colour and speed of every racer, the local player's first.
        racerBadges =
            Grid.selfFirst .slot room.mySlot room.players
                |> List.map (racerBadge room multiActions.connection)
    in
    Keyed.node "div"
        [ Tw.classes [ Tw.relative, Tw.w_screen, Tw.h_screen, Tw.overflow_hidden ]
        , Attr.style "background" Brand.legoBlack
        ]
        [ ( graphics.key, Render.renderRaceViewportMultiWithQuality qualityOpts bundle track allCars props shadowMesh debris hudData.elapsedTime camera width height graphics.canvasAttrs )
        , ( "hud"
          , if portrait then
                -- Portrait is too narrow for floating badges beside the timer and
                -- the health bar: stack them into the HUD column instead.
                HUD.viewHudOverlayWith
                    { belowTopBar =
                        [ roomBar room multiActions
                        , div [ Tw.classes [ Tw.flex, Tw.flex_wrap, Tw.gap Th.s2, Tw.w_full ] ] racerBadges
                        ]
                    , aboveFooter = rosterSlot room multiActions
                    }
                    hudData
                    hudActions

            else
                div []
                    [ roomHeader room multiActions
                    , HUD.viewHudOverlay hudData hudActions
                    , div
                        [ Tw.classes [ Tw.absolute, Tw.z_20, Tw.flex, Tw.flex_col, Tw.gap Th.s1_dot_5, Tw.pointer_events_none ]
                        , Attr.style "top" "4.5rem"
                        , Attr.style "left" "1rem"
                        ]
                        racerBadges
                    , rosterStrip room multiActions
                    ]
          )
        , ( "countdown"
          , case room.status of
                Countdown n ->
                    MultiplayerUI.viewCountdownOverlay { secondsRemaining = n }

                _ ->
                    text ""
          )
        ]


{-| Top bar of an online room: the commentator controls (count, copy link,
start) for the host, a room badge for everyone else.
-}
roomHeader : RoomState -> MultiplayerActions msg -> Html msg
roomHeader room multiActions =
    case room.role of
        HostCommentator ->
            MultiplayerUI.viewCommentatorHeader
                { room = room
                , startLabel = "START RACE"
                , onCopyShareLink = multiActions.onCopyShareLink
                , onStartCountdown = multiActions.onStartCountdown
                }

        JoinedPlayer ->
            joinerPill
                [ Tw.classes [ Tw.absolute, Tw.z_30 ]
                , Attr.style "top" "1rem"
                , Attr.style "left" "1rem"
                ]
                room
                multiActions


{-| `roomHeader` laid out in the HUD column (portrait): the joiner's pill in
flow under the timer, and the host's commentator bar, whose shared markup
floats it, pinned back into flow by `.racer-room-bar` (main.css).
-}
roomBar : RoomState -> MultiplayerActions msg -> Html msg
roomBar room multiActions =
    case room.role of
        HostCommentator ->
            div [ Attr.class "racer-room-bar", Tw.classes [ Tw.w_full ] ]
                [ roomHeader room multiActions ]

        JoinedPlayer ->
            joinerPill [ Tw.classes [ Tw.self_start, Tw.pointer_events_auto ] ] room multiActions


{-| Room badge of a joined player: their colour, slot, the room code and a
copy-link button. `placement` positions it.
-}
joinerPill : List (Html.Attribute msg) -> RoomState -> MultiplayerActions msg -> Html msg
joinerPill placement room multiActions =
    div
        (placement
            ++ [ Tw.classes [ Tw.flex, Tw.items_center, Tw.gap Th.s2, Tw.px Th.s3, Tw.py Th.s1_dot_5, Tw.rounded_xl, Tw.border ]
               , Attr.style "background" "rgba(15, 23, 42, 0.88)"
               , Attr.style "border-color" (Multiplayer.slotColor room.mySlot)
               ]
        )
        [ span
            [ Tw.classes [ Tw.rounded_full ]
            , Attr.style "width" "10px"
            , Attr.style "height" "10px"
            , Attr.style "background" (Multiplayer.slotColor room.mySlot)
            ]
            []
        , span [ Tw.classes [ Tw.text_xs, Tw.font_extrabold, Tw.text_simple Th.white ] ]
            [ text ("P" ++ String.fromInt room.mySlot ++ " • ROOM: " ++ room.roomId) ]
        , button
            [ Attr.type_ "button"
            , onClick multiActions.onCopyShareLink
            , Tw.classes [ Tw.text_xs, Tw.font_bold, Tw.px Th.s2, Tw.py Th.s0_dot_5, Tw.rounded_lg, Tw.border ]
            , Attr.style "background" "rgba(30, 41, 59, 0.8)"
            , Attr.style "border-color" "rgba(148, 163, 184, 0.3)"
            , Attr.style "color" "#94a3b8"
            , Attr.style "cursor" "pointer"
            ]
            [ text "Copy" ]
        ]


{-| Who is in the room, shown while the room waits in its lobby.
-}
rosterStrip : RoomState -> MultiplayerActions msg -> Html msg
rosterStrip room multiActions =
    case room.status of
        Lobby ->
            div
                [ Tw.classes [ Tw.absolute, Tw.z_30, Tw.px Th.s3, Tw.py Th.s1_dot_5 ]
                , Attr.style "left" "0"
                , Attr.style "right" "0"
                , Attr.style "bottom" "1rem"
                ]
                [ viewRoomRoster room multiActions ]

        _ ->
            text ""


{-| The lobby roster in the HUD column (portrait), above the health bar.
-}
rosterSlot : RoomState -> MultiplayerActions msg -> List (Html msg)
rosterSlot room multiActions =
    case room.status of
        Lobby ->
            [ viewRoomRoster room multiActions ]

        _ ->
            []


{-| The lobby roster, the seats of players who dropped out greyed.
-}
viewRoomRoster : RoomState -> MultiplayerActions msg -> Html msg
viewRoomRoster room multiActions =
    MultiplayerUI.viewRosterWithConnection
        { connection = multiActions.connection
        , reconnectingLabel = multiActions.reconnectingLabel
        }
        room


{-| Name, colour and speed of a racer in the room, the name cut short rather
than running into the next badge; faded while the racer is dropped out.
-}
racerBadge : RoomState -> Connection -> RemotePlayer -> Html msg
racerBadge room connection p =
    let
        isMe =
            p.slot == room.mySlot

        -- A racer who dropped out (the room keeps the seat for a minute)
        -- shows faded until it is back.
        opacity =
            if Multiplayer.seatConnected connection p.slot then
                "1"

            else
                "0.45"
    in
    div
        [ Tw.classes [ Tw.flex, Tw.items_center, Tw.gap Th.s2, Tw.px Th.s2_dot_5, Tw.py Th.s1, Tw.rounded_lg, Tw.border, Tw.w_fit, Tw.max_w_full, Tw.overflow_hidden, Tw.whitespace_nowrap ]
        , Attr.style "background" "rgba(15, 23, 42, 0.85)"
        , Attr.style "border-color" (Multiplayer.slotColor p.slot)
        , Attr.style "opacity" opacity
        ]
        [ span
            [ Tw.classes [ Tw.rounded_full, Tw.shrink_0 ]
            , Attr.style "width" "8px"
            , Attr.style "height" "8px"
            , Attr.style "background" (Multiplayer.slotColor p.slot)
            ]
            []
        , span [ Tw.classes [ Tw.text_xs, Tw.font_black, Tw.text_simple Th.white, Tw.min_w Th.s0, Tw.truncate ] ]
            [ text
                ("P"
                    ++ String.fromInt p.slot
                    ++ ": "
                    ++ p.name
                    ++ (if isMe then
                            " (you)"

                        else
                            ""
                       )
                )
            ]
        , span [ Tw.classes [ Tw.text_xs, Tw.font_mono, Tw.font_bold, Tw.shrink_0 ], Attr.style "color" "#38bdf8" ]
            [ text (String.fromInt (round (p.speed * 3.6)) ++ " km/h") ]
        , if p.finished then
            span [ Tw.classes [ Tw.text_xs, Tw.font_black ], Attr.style "color" "#4ade80" ]
                [ text "FINISH" ]

          else
            text ""
        ]


viewSinglePlayer :
    Render.QualityOptions
    -> TrackRenderBundle
    -> GeneratedTrack
    -> VehicleSpec
    -> CarMeshBundle
    -> Props
    -> WebGL.Mesh TerrainVertex
    -> PhysicsState
    -> List DebrisPiece
    -> Camera
    -> Int
    -> Int
    -> HudViewData
    -> HudActions msg
    -> RaceGraphics msg
    -> Html msg
viewSinglePlayer qualityOpts bundle track spec meshes props shadowMesh physics debris camera width height hudData hudActions graphics =
    Keyed.node "div"
        [ Tw.classes [ Tw.relative, Tw.w_screen, Tw.h_screen, Tw.overflow_hidden ]
        , Attr.style "background" Brand.legoBlack
        ]
        [ ( graphics.key, Render.renderRaceViewportMultiWithQuality qualityOpts bundle track [ { spec = spec, meshes = meshes, physics = physics } ] props shadowMesh debris hudData.elapsedTime camera width height graphics.canvasAttrs )
        , ( "hud", HUD.viewHudOverlay hudData hudActions )
        ]


viewTwoPlayerSplitScreen :
    Render.QualityOptions
    -> TrackRenderBundle
    -> GeneratedTrack
    -> VehicleSpec
    -> CarMeshBundle
    -> Props
    -> WebGL.Mesh TerrainVertex
    -> PhysicsState
    -> List DebrisPiece
    -> Camera
    -> Int
    -> Int
    -> HudViewData
    -> HudActions msg
    -> SplitScreenData
    -> RaceGraphics msg
    -> Html msg
viewTwoPlayerSplitScreen qualityOpts bundle track p1Spec p1Meshes props shadowMesh p1Physics debris p1Camera width height p1HudData hudActions p2 graphics =
    let
        isWide =
            width >= height

        ( ( p1W, p1H ), ( p2W, p2H ) ) =
            if isWide then
                let
                    halfW =
                        width // 2
                in
                ( ( halfW, height ), ( width - halfW, height ) )

            else
                let
                    halfH =
                        height // 2
                in
                ( ( width, halfH ), ( width, height - halfH ) )

        bothCars =
            [ { spec = p1Spec, meshes = p1Meshes, physics = p1Physics }
            , { spec = p2.p2Spec, meshes = p2.p2Meshes, physics = p2.p2Physics }
            ]

        p2FirstCars =
            [ { spec = p2.p2Spec, meshes = p2.p2Meshes, physics = p2.p2Physics }
            , { spec = p1Spec, meshes = p1Meshes, physics = p1Physics }
            ]

        playerBadge xboxConnected placement label colorStr keyStr =
            div
                (placement
                    ++ [ Tw.classes [ Tw.flex, Tw.items_center, Tw.gap Th.s1_dot_5, Tw.px Th.s2_dot_5, Tw.py Th.s1, Tw.rounded_lg, Tw.border, Tw.shadow_lg ]
                       , Attr.style "background" "rgba(15, 23, 42, 0.82)"
                       , Attr.style "border-color" colorStr
                       ]
                )
                [ span
                    [ Tw.classes [ Tw.rounded_full ]
                    , Attr.style "width" "10px"
                    , Attr.style "height" "10px"
                    , Attr.style "background" colorStr
                    ]
                    []
                , span [ Tw.classes [ Tw.text_xs, Tw.font_black, Tw.text_simple Th.white ] ] [ text label ]
                , XboxHints.smallHintOrIcon xboxConnected
                    BtnLS
                    (span [ Tw.classes [ Tw.text_xs, Tw.font_mono ], Attr.style "color" "#94a3b8" ] [ text ("[" ++ keyStr ++ "]") ])
                ]

        -- Side by side, each badge floats in its view's top-left corner. Stacked
        -- (portrait), the halves are too narrow for it beside the timer and
        -- toolbar, so it goes into the HUD column under them.
        viewHalf hudData label colorStr keyStr =
            List.indexedMap (\i child -> ( "hud-" ++ String.fromInt i, child )) <|
                viewHalfHud hudData label colorStr keyStr

        viewHalfHud hudData label colorStr keyStr =
            if isWide then
                [ playerBadge hudData.xboxConnected
                    [ Tw.classes [ Tw.absolute, Tw.z_20 ]
                    , Attr.style "top" "0.75rem"
                    , Attr.style "left" "0.75rem"
                    ]
                    label
                    colorStr
                    keyStr
                , HUD.viewHudOverlay hudData hudActions
                ]

            else
                [ HUD.viewHudOverlayWith
                    { belowTopBar = [ playerBadge hudData.xboxConnected [ Tw.classes [ Tw.self_start ] ] label colorStr keyStr ]
                    , aboveFooter = []
                    }
                    hudData
                    hudActions
                ]
    in
    div
        [ Tw.classes
            ([ Tw.relative, Tw.w_screen, Tw.h_screen, Tw.overflow_hidden, Tw.flex ]
                ++ (if isWide then
                        [ Tw.flex_row ]

                    else
                        [ Tw.flex_col ]
                   )
            )
        , Attr.style "background" Brand.legoBlack
        ]
        [ -- Player 1 Viewport + HUD
          Keyed.node "div"
            [ Tw.classes
                ([ Tw.relative, Tw.overflow_hidden ]
                    ++ (if isWide then
                            [ Tw.w_1over2, Tw.h_full, Tw.border_r_2 ]

                        else
                            [ Tw.w_full, Tw.h_1over2, Tw.border_b_2 ]
                       )
                )
            , Attr.style "border-color" Brand.legoYellow
            ]
            (( graphics.key, Render.renderRaceViewportMultiWithQuality qualityOpts bundle track bothCars props shadowMesh debris p1HudData.elapsedTime p1Camera p1W p1H graphics.canvasAttrs )
                :: viewHalf p1HudData "PLAYER 1" "#38bdf8" "WASD"
            )

        -- Player 2 Viewport + HUD
        , Keyed.node "div"
            [ Tw.classes
                ([ Tw.relative, Tw.overflow_hidden ]
                    ++ (if isWide then
                            [ Tw.w_1over2, Tw.h_full ]

                        else
                            [ Tw.w_full, Tw.h_1over2 ]
                       )
                )
            ]
            (( graphics.key, Render.renderRaceViewportMultiWithQuality qualityOpts bundle track p2FirstCars props shadowMesh debris p1HudData.elapsedTime p2.p2Camera p2W p2H graphics.canvasAttrs )
                :: viewHalf p2.p2HudData "PLAYER 2" "#f43f5e" "ARROWS"
            )
        ]
