module Racer.HUD exposing
    ( HudActions
    , HudAlert
    , HudSlots
    , HudViewData
    , noSlots
    , touchPadsVisible
    , viewHudOverlay
    , viewHudOverlayWith
    )

{-| Gameplay HUD overlay: a toolbar with the course title and a badge naming
the map's biome, season and weather, and audio, an analog speed dial
with the race counter and metrics under it, the damage skeleton, and the
countdown, crash, exit and fallback touch prompts.
-}

import Char
import DesignTokens.Colors as Brand
import FeatherIcons
import Game.HudScale as HudScale
import Game.MapParams as Map exposing (MapParams)
import Game.XboxHints as XboxHints exposing (Button(..))
import Html exposing (Html, button, div, span, text)
import Html.Attributes as Attr
import Html.Events exposing (onClick)
import I18n exposing (Language)
import Json.Decode as Decode
import Math.Vector3 as Vec3
import Racer.I18n as RI18n
import Racer.TouchBrake as TouchBrake
import Racer.Types exposing (CrashReason(..), PhysicsState, SteeringMechanism(..), VehicleSpec, WheelSpec)
import Svg exposing (Svg)
import Svg.Attributes as SvgA
import Tailwind as Tw
import Tailwind.Theme as Th
import UI.Button as Button


{-| Transient celebratory or split banner centered near upper HUD.
-}
type alias HudAlert =
    { title : String
    , subtitle : Maybe String
    , positive : Bool
    , timer : Float
    }


{-| Read-only HUD telemetry snapshot rendered over the 3D race canvas.
-}
type alias HudViewData =
    { language : Language
    , courseTitle : String
    , map : MapParams
    , vehicle : VehicleSpec
    , physics : PhysicsState
    , nextCheckpointM : Float
    , elapsedTime : Float
    , countdown : Maybe Float
    , crashRecovery : Maybe { timer : Float, reason : CrashReason }
    , audioMuted : Bool
    , splitDelta : Maybe Float
    , splitFlash : Maybe Float
    , hudAlert : Maybe HudAlert
    , showTouchControls : Bool
    , tiltEnabled : Bool
    , tiltAvailable : Bool
    , touchLeftHeld : Bool
    , touchRightHeld : Bool
    , touchBrakeHeld : Bool
    , touchTuckHeld : Bool
    , touchDriftHeld : Bool
    , steerBrakeActive : Bool
    , braking : Bool
    , xboxConnected : Bool
    }


{-| Interactive callbacks triggered from HUD buttons and mobile touch controls.
-}
type alias HudActions msg =
    { onGoMenu : msg
    , onRespawnCheckpoint : msg
    , onToggleAudio : msg
    , onTouchSteerLeft : TouchBrake.PadPress -> msg
    , onTouchSteerRight : TouchBrake.PadPress -> msg
    , onTouchBrake : Bool -> msg
    , onTouchTuck : Bool -> msg
    , onTouchDrift : Bool -> msg
    }


{-| Extra controls laid out in the HUD's own column instead of floating over
it: `belowTopBar` sits under the toolbar, `aboveFooter` above the damage and
speed panels. Portrait screens use them for room and player badges, which
would otherwise land on top of the HUD.
-}
type alias HudSlots msg =
    { belowTopBar : List (Html msg)
    , aboveFooter : List (Html msg)
    }


{-| No extra controls.
-}
noSlots : HudSlots msg
noSlots =
    { belowTopBar = [], aboveFooter = [] }


{-| Render the full HUD, overlays, and responsive mobile controls above the race canvas.
-}
viewHudOverlay : HudViewData -> HudActions msg -> Html msg
viewHudOverlay =
    viewHudOverlayWith noSlots


{-| `viewHudOverlay` with extra controls stacked into the HUD (`HudSlots`).
-}
viewHudOverlayWith : HudSlots msg -> HudViewData -> HudActions msg -> Html msg
viewHudOverlayWith slots data actions =
    div
        [ Attr.attribute "data-testid" "hud-overlay"
        , Tw.classes
            [ Tw.absolute

            -- The size container its notices measure (`Game.HudScale`): each
            -- view of a split screen sizes its own.
            , Tw.hud_scope
            , Tw.pointer_events_none
            , Tw.flex
            , Tw.flex_col
            , Tw.justify_between
            , Tw.select_none
            ]
        , Attr.style "inset" "0"

        -- Keep the controls clear of the notch and home indicator (the page
        -- itself runs edge to edge with viewport-fit=cover).
        , Attr.style "padding" "max(12px, env(safe-area-inset-top)) max(12px, env(safe-area-inset-right)) max(12px, env(safe-area-inset-bottom)) max(12px, env(safe-area-inset-left))"
        ]
        [ viewTopArea slots.belowTopBar data actions
        , viewCenterOverlays data actions
        , viewBottomArea slots.aboveFooter data actions
        ]


viewTopArea : List (Html msg) -> HudViewData -> HudActions msg -> Html msg
viewTopArea belowTopBar data actions =
    div [ Attr.attribute "data-testid" "hud-top-area", Tw.classes [ Tw.flex, Tw.flex_col, Tw.gap Th.s2, Tw.w_full ] ]
        (viewTopBar data actions :: belowTopBar)


viewTopBar : HudViewData -> HudActions msg -> Html msg
viewTopBar data actions =
    div [ Attr.attribute "data-testid" "hud-top-bar", Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_between, Tw.w_full ] ]
        [ div [ Tw.classes [ Tw.flex, Tw.items_center ] ]
            [ if carStopped data then
                hudIconBtnWith actions.onGoMenu data.xboxConnected BtnView FeatherIcons.logOut (RI18n.exitRaceLabel data.language)

              else
                text ""
            ]
        , viewToolbar data actions
        ]


viewToolbar : HudViewData -> HudActions msg -> Html msg
viewToolbar data actions =
    let
        audioLabel =
            if data.audioMuted then
                RI18n.audioMutedLabel data.language

            else
                RI18n.audioUnmutedLabel data.language
    in
    div [ Attr.attribute "data-testid" "hud-toolbar", Tw.classes [ Tw.pointer_events_auto, Tw.flex, Tw.items_center, Tw.gap Th.s2 ] ]
        [ hudIconBtnWith actions.onToggleAudio
            data.xboxConnected
            BtnL3
            (if data.audioMuted then
                FeatherIcons.volumeX

             else
                FeatherIcons.volume2
            )
            audioLabel
        ]


{-| Whether the on-screen steering and brake pads are shown: only while the
player wants touch controls and is not steering by tilt, so tilt play keeps the
screen clear.
-}
touchPadsVisible : { a | showTouchControls : Bool, tiltEnabled : Bool, tiltAvailable : Bool } -> Bool
touchPadsVisible data =
    data.showTouchControls && not (data.tiltEnabled && data.tiltAvailable)


{-| Icon-only toolbar button; the label is kept for screen readers and tooltips.
-}
hudIconBtnWith : msg -> Bool -> Button -> FeatherIcons.Icon -> String -> Html msg
hudIconBtnWith clickMsg xboxConnected btn ic labelText =
    button
        [ Attr.type_ "button"
        , onClick clickMsg
        , Attr.title labelText
        , Attr.attribute "aria-label" labelText
        , Attr.style "cursor" "pointer"
        , Attr.style "display" "flex"
        , Attr.style "align-items" "center"
        , Attr.style "justify-content" "center"
        , Attr.style "width" "2.5rem"
        , Attr.style "height" "2.5rem"
        , Attr.style "border-radius" "0.75rem"
        , Attr.style "border" "1px solid rgba(148, 163, 184, 0.28)"
        , Attr.style "background" "rgba(15, 23, 42, 0.78)"
        , Attr.style "color" "#ffffff"
        , Attr.style "pointer-events" "auto"
        ]
        [ XboxHints.hintOrIcon xboxConnected btn (ic |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml []) ]


speedKmh : PhysicsState -> Float
speedKmh physics =
    Vec3.length physics.velocity * 3.6


{-| Whether the car has stopped, which is when the player may leave the race.
-}
carStopped : HudViewData -> Bool
carStopped data =
    speedKmh data.physics < 1.0


viewCenterOverlays : HudViewData -> HudActions msg -> Html msg
viewCenterOverlays data actions =
    case data.countdown of
        Just c ->
            let
                bannerText =
                    if c <= 0.15 then
                        RI18n.goBanner data.language

                    else
                        String.fromInt (max 1 (ceiling c))
            in
            div [ Tw.classes [ Tw.flex, Tw.flex_col, Tw.items_center, Tw.justify_center, Tw.my_auto ] ]
                [ div
                    [ Tw.classes [ Tw.text_n6xl, Tw.font_extrabold, Tw.px Th.s8, Tw.py Th.s4, Tw.rounded_n2xl, Tw.border ]
                    , Attr.style "background" "rgba(5, 19, 29, 0.88)"
                    , Attr.style "border-color" Brand.legoYellow
                    , Attr.style "color" Brand.legoYellow
                    ]
                    [ text bannerText ]
                ]

        Nothing ->
            div [ Tw.classes [ Tw.flex, Tw.flex_col, Tw.items_center, Tw.justify_center, Tw.my_auto, Tw.gap Th.s3 ] ]
                (viewCrashOrAlert data actions)


viewCrashOrAlert : HudViewData -> HudActions msg -> List (Html msg)
viewCrashOrAlert data actions =
    case data.crashRecovery of
        Just rec ->
            [ viewCrashOverlay data.language rec actions ]

        Nothing ->
            case data.hudAlert of
                Just alert ->
                    [ div [ Tw.classes [ Tw.flex, Tw.flex_col, Tw.items_center, Tw.mt Th.s2 ] ]
                        [ div
                            [ Attr.attribute "data-testid" "hud-alert"

                            -- Sized with the race view (`Game.HudScale`), the padding with its title.
                            , Tw.classes [ Tw.hud_toast_text, Tw.rounded_xl, Tw.border, Tw.text_center ]
                            , Attr.style "padding" "0.35em 1.1em"
                            , Attr.style "background" "rgba(15, 23, 42, 0.8)"
                            , Attr.style "border-color"
                                (if alert.positive then
                                    "#4ade80"

                                 else
                                    "#f59e0b"
                                )
                            ]
                            [ div [ Tw.classes [ Tw.font_bold, Tw.text_simple Th.white ] ] [ text alert.title ]
                            , case alert.subtitle of
                                Just s ->
                                    div [ Tw.classes [ Tw.hud_notice_text ], Attr.style "color" "#cbd5e1" ] [ text s ]

                                Nothing ->
                                    text ""
                            ]
                        ]
                    ]

                Nothing ->
                    []


viewCrashOverlay : Language -> { timer : Float, reason : CrashReason } -> HudActions msg -> Html msg
viewCrashOverlay lang { timer } _ =
    div
        [ Tw.classes [ Tw.pointer_events_auto, Tw.flex, Tw.items_center, Tw.justify_center ]
        ]
        [ div
            [ Tw.classes [ Tw.rounded_n2xl, Tw.p Th.s6, Tw.border, Tw.w_full, Tw.text_center, Tw.flex, Tw.flex_col, Tw.gap Th.s3 ]
            , Attr.style "max-width" "28rem"
            , Attr.style "background" "rgba(5, 19, 29, 0.92)"
            , Attr.style "border-color" Brand.red
            ]
            -- Relative to `hud-toast-text` (18 px on a phone): 1.33em keeps
            -- the former text-2xl (24 px) headline and 1.1em the former
            -- text-xl (20 px) timer on phones, still scaling up on desktop.
            [ div [ Tw.classes [ Tw.hud_toast_text, Tw.flex, Tw.flex_col, Tw.gap Th.s3 ] ]
                [ div [ Tw.classes [ Tw.font_extrabold ], Attr.style "font-size" "1.33em", Attr.style "color" "#f87171" ]
                    [ text (RI18n.crashHeadline lang) ]
                , div [ Tw.classes [ Tw.font_bold ], Attr.style "font-size" "1.1em", Attr.style "color" "#fef08a" ]
                    [ text (String.fromFloat (toFloat (round (max 0 timer * 10)) / 10.0) ++ " s") ]
                ]
            ]
        ]


viewBottomArea : List (Html msg) -> HudViewData -> HudActions msg -> Html msg
viewBottomArea aboveFooter data actions =
    div [ Attr.attribute "data-testid" "hud-bottom-area", Tw.classes [ Tw.flex, Tw.flex_col, Tw.gap Th.s2, Tw.w_full ] ]
        ((if touchPadsVisible data then
            viewTouchControls data actions

          else
            text ""
         )
            :: aboveFooter
            ++ [ viewFooter data actions ]
        )


{-| Bottom row: interactive damage skeleton / brake pedal on the left, speed dial and metrics on the right.
-}
viewFooter : HudViewData -> HudActions msg -> Html msg
viewFooter data actions =
    div [ Attr.attribute "data-testid" "hud-footer", Tw.classes [ Tw.flex, Tw.items_end, Tw.justify_between, Tw.gap Th.s3, Tw.w_full ] ]
        [ viewDamagePanel data actions
        , viewSpeedPanel data
        ]



-- DAMAGE


holdEvents : (Bool -> msg) -> List (Html.Attribute msg)
holdEvents setter =
    [ Html.Events.preventDefaultOn "pointerdown" (Decode.succeed ( setter True, True ))
    , Html.Events.on "pointerup" (Decode.succeed (setter False))
    , Html.Events.on "pointercancel" (Decode.succeed (setter False))
    , Html.Events.on "pointerleave" (Decode.succeed (setter False))
    ]


viewDamagePanel : HudViewData -> HudActions msg -> Html msg
viewDamagePanel data actions =
    let
        lang =
            data.language

        damage =
            100 - healthPercent data.physics.integrity

        damageRatio =
            toFloat damage / 100.0
    in
    div
        ([ Attr.attribute "data-testid" "hud-damage-panel"
         , Attr.attribute "role" "button"
         , Attr.attribute "aria-label" (RI18n.damageBrakeLabel lang)
         , Attr.attribute "aria-pressed"
            (if data.braking then
                "true"

             else
                "false"
            )
         , Tw.classes [ Tw.rounded_xl, Tw.px Th.s3, Tw.py Th.s2_dot_5, Tw.border, Tw.flex, Tw.flex_col, Tw.items_center ]
         , Attr.style "pointer-events" "auto"
         , Attr.style "touch-action" "none"
         , Attr.style "cursor" "pointer"
         , Attr.style "background"
            (if data.braking then
                "rgba(185, 28, 28, 0.72)"

             else
                "rgba(15, 23, 42, 0.78)"
            )
         , Attr.style "border-color"
            (if data.braking then
                "#f87171"

             else
                "rgba(148, 163, 184, 0.25)"
            )
         , Attr.style "box-shadow"
            (if data.braking then
                "0 0 12px rgba(239, 68, 68, 0.55)"

             else
                "none"
            )
         , Attr.style "width" "min(20vw, 6rem)"
         ]
            ++ holdEvents actions.onTouchBrake
        )
        [ div [ Tw.classes [ Tw.flex, Tw.justify_between, Tw.w_full, Tw.text_xs, Tw.font_semibold ], Attr.style "color" "#e2e8f0" ]
            [ span [] [ text (RI18n.damageLabel lang) ]
            , span [ Tw.classes [ Tw.tabular_nums, Tw.font_bold ], Attr.style "color" (skeletonColor damageRatio 0.0) ]
                [ text (String.fromInt damage ++ "%") ]
            ]
        , viewSkeleton data.vehicle damageRatio
        , div [ Tw.classes [ Tw.flex, Tw.gap Th.s1_dot_5, Tw.flex_wrap, Tw.justify_center ] ]
            [ if data.physics.chassisScraping then
                hazardChip "#f59e0b" (RI18n.warningScraping lang)

              else
                text ""
            , if abs data.physics.roll > 0.72 then
                hazardChip "#ef4444" (RI18n.warningTipping lang)

              else
                text ""
            , if data.physics.offTrack then
                hazardChip "#fb923c" (RI18n.warningOffTrack lang)

              else
                text ""
            ]
        , div
            [ Attr.attribute "data-testid" "hud-damage-brake-label"
            , Tw.classes [ Tw.mt Th.s1, Tw.px Th.s2, Tw.py Th.s0_dot_5, Tw.rounded_full, Tw.text_xs, Tw.font_bold ]
            , Attr.style "letter-spacing" "0.04em"
            , Attr.style "background"
                (if data.braking then
                    "rgba(239, 68, 68, 0.92)"

                 else
                    "rgba(148, 163, 184, 0.22)"
                )
            , Attr.style "color"
                (if data.braking then
                    "#ffffff"

                 else
                    "#cbd5e1"
                )
            ]
            [ text (RI18n.damageBrakeCaption lang) ]
        ]


{-| Vertical white skeleton of the car, top view with the nose at the top,
generated dynamically from the chosen vehicle's geometry and wheel layout.
Each part turns from white to red once the damage passes its threshold, so the
wheels show damage first and the steering last.
-}
viewSkeleton : VehicleSpec -> Float -> Html msg
viewSkeleton vehicle damage =
    let
        minX =
            Vec3.getX vehicle.boundsMinLdu

        maxX =
            Vec3.getX vehicle.boundsMaxLdu

        minZ =
            Vec3.getZ vehicle.boundsMinLdu

        maxZ =
            Vec3.getZ vehicle.boundsMaxLdu

        centerZ =
            (minZ + maxZ) * 0.5

        spanZ =
            max 60.0 (maxZ - minZ)

        spanX =
            max 30.0 (maxX - minX)

        scale =
            min (86.0 / spanZ) (44.0 / spanX)

        toSvgX lduX =
            30.0 + lduX * scale

        toSvgY lduZ =
            56.0 - (lduZ - centerZ) * scale

        -- Wheels (threshold 0.1)
        wheelElements =
            List.map
                (\w ->
                    let
                        cx =
                            toSvgX (Vec3.getX w.localHubPosLdu)

                        cy =
                            toSvgY (Vec3.getZ w.localHubPosLdu)

                        ww =
                            clamp 5.0 9.0 (w.widthLdu * scale)

                        wh =
                            clamp 10.0 20.0 (w.radiusLdu * 2.0 * scale)
                    in
                    Svg.rect
                        [ SvgA.x (String.fromFloat (cx - ww * 0.5))
                        , SvgA.y (String.fromFloat (cy - wh * 0.5))
                        , SvgA.width (String.fromFloat ww)
                        , SvgA.height (String.fromFloat wh)
                        , SvgA.rx "2"
                        ]
                        []
                )
                vehicle.wheels

        -- Axles connecting each wheel to the centerline (threshold 0.25)
        axleElements =
            List.map
                (\w ->
                    let
                        cx =
                            toSvgX (Vec3.getX w.localHubPosLdu)

                        cy =
                            toSvgY (Vec3.getZ w.localHubPosLdu)
                    in
                    Svg.line
                        [ SvgA.x1 (String.fromFloat cx)
                        , SvgA.y1 (String.fromFloat cy)
                        , SvgA.x2 "30"
                        , SvgA.y2 (String.fromFloat cy)
                        ]
                        []
                )
                vehicle.wheels

        -- Body outline (threshold 0.4)
        bx1 =
            clamp 10.0 23.0 (toSvgX (minX * 0.72))

        bx2 =
            clamp 37.0 50.0 (toSvgX (maxX * 0.72))

        byFront =
            clamp 8.0 22.0 (toSvgY maxZ)

        byRear =
            clamp 90.0 106.0 (toSvgY minZ)

        noseY =
            max 6.0 (byFront - 4.0)

        taperFrontY =
            min (byRear - 10.0) (byFront + 12.0)

        taperRearY =
            max (byFront + 10.0) (byRear - 12.0)

        bodyD =
            "M 30 "
                ++ String.fromFloat noseY
                ++ " L "
                ++ String.fromFloat bx2
                ++ " "
                ++ String.fromFloat taperFrontY
                ++ " L "
                ++ String.fromFloat bx2
                ++ " "
                ++ String.fromFloat taperRearY
                ++ " L "
                ++ String.fromFloat (bx2 - 3.0)
                ++ " "
                ++ String.fromFloat byRear
                ++ " L "
                ++ String.fromFloat (bx1 + 3.0)
                ++ " "
                ++ String.fromFloat byRear
                ++ " L "
                ++ String.fromFloat bx1
                ++ " "
                ++ String.fromFloat taperRearY
                ++ " L "
                ++ String.fromFloat bx1
                ++ " "
                ++ String.fromFloat taperFrontY
                ++ " Z"

        -- Cockpit / midsection (threshold 0.6)
        cockpitWidth =
            (bx2 - bx1) * 0.5

        cockpitElements =
            [ Svg.rect
                [ SvgA.x (String.fromFloat (30.0 - cockpitWidth * 0.5))
                , SvgA.y "44"
                , SvgA.width (String.fromFloat cockpitWidth)
                , SvgA.height "24"
                , SvgA.rx "2"
                ]
                []
            ]

        -- Steering element (threshold 0.7)
        steeringElements =
            case vehicle.steering of
                TurntableBogie bogie ->
                    [ Svg.circle
                        [ SvgA.cx (String.fromFloat (toSvgX (Vec3.getX bogie.pivotPosLdu)))
                        , SvgA.cy (String.fromFloat (toSvgY (Vec3.getZ bogie.pivotPosLdu)))
                        , SvgA.r "3.5"
                        ]
                        []
                    ]

                TwinKnuckle knuckle ->
                    [ Svg.circle
                        [ SvgA.cx (String.fromFloat (toSvgX (Vec3.getX knuckle.leftPivotLdu)))
                        , SvgA.cy (String.fromFloat (toSvgY (Vec3.getZ knuckle.leftPivotLdu)))
                        , SvgA.r "2.5"
                        ]
                        []
                    , Svg.circle
                        [ SvgA.cx (String.fromFloat (toSvgX (Vec3.getX knuckle.rightPivotLdu)))
                        , SvgA.cy (String.fromFloat (toSvgY (Vec3.getZ knuckle.rightPivotLdu)))
                        , SvgA.r "2.5"
                        ]
                        []
                    ]

                FixedAxleFallback ->
                    case vehicle.steeringWheelPivotLdu of
                        Just pivot ->
                            [ Svg.circle
                                [ SvgA.cx (String.fromFloat (toSvgX (Vec3.getX pivot)))
                                , SvgA.cy (String.fromFloat (toSvgY (Vec3.getZ pivot)))
                                , SvgA.r "3.0"
                                ]
                                []
                            ]

                        Nothing ->
                            [ Svg.circle [ SvgA.cx "30", SvgA.cy (String.fromFloat (byFront + 10.0)), SvgA.r "3.0" ] [] ]
    in
    Svg.svg
        [ SvgA.viewBox "0 0 60 112"
        , Attr.style "width" "4rem"
        , Attr.style "height" "auto"
        , Attr.style "display" "block"
        , Attr.style "margin" "0.25rem auto"
        ]
        [ skeletonPart damage 0.1 wheelElements
        , skeletonPart damage 0.25 axleElements
        , skeletonPart damage 0.4 [ Svg.path [ SvgA.d bodyD ] [] ]
        , skeletonPart damage 0.6 cockpitElements
        , skeletonPart damage 0.7 steeringElements
        ]


skeletonPart : Float -> Float -> List (Svg msg) -> Svg msg
skeletonPart damage threshold children =
    Svg.g
        [ SvgA.stroke (skeletonColor damage threshold)
        , SvgA.strokeWidth "2"
        , SvgA.strokeLinecap "round"
        , SvgA.strokeLinejoin "round"
        , SvgA.fill "none"
        , SvgA.style "transition: stroke 0.4s ease"
        ]
        children


{-| White at no damage, red (`#ef4444`) once the damage is 0.25 past the part's
threshold, with linear blending in between.
-}
skeletonColor : Float -> Float -> String
skeletonColor damage threshold =
    let
        t =
            clamp 0.0 1.0 ((damage - threshold) / 0.25)

        mix target =
            String.fromInt (round (255 + (target - 255) * t))
    in
    "rgb(" ++ mix 239 ++ "," ++ mix 68 ++ "," ++ mix 68 ++ ")"


{-| Car integrity as a whole percentage, 0 .. 100.
-}
healthPercent : Float -> Int
healthPercent integrity =
    clamp 0 100 (round integrity)


hazardChip : String -> String -> Html msg
hazardChip col labelStr =
    span
        [ Tw.classes [ Tw.text_xs, Tw.font_bold, Tw.px Th.s1_dot_5, Tw.py Th.s0_dot_5, Tw.rounded_sm ]
        , Attr.style "background" col
        , Attr.style "color" Brand.legoBlack
        ]
        [ text labelStr ]



-- SPEED


viewSpeedPanel : HudViewData -> Html msg
viewSpeedPanel data =
    div
        [ Attr.attribute "data-testid" "hud-speed-panel"
        , Tw.classes [ Tw.rounded_xl, Tw.px Th.s3, Tw.py Th.s2, Tw.border, Tw.flex, Tw.flex_col, Tw.items_center, Tw.gap Th.s1 ]
        , Attr.style "background" "rgba(15, 23, 42, 0.8)"
        , Attr.style "border-color" "rgba(148, 163, 184, 0.28)"
        , Attr.style "width" "min(40vw, 9.5rem)"
        ]
        [ viewSpeedDial (speedKmh data.physics)
        , viewCounter (formatTimer data.elapsedTime)
        , viewMetrics data
        ]


{-| Top speed of the dial in km/h; the needle sweeps 270 degrees up to it.
-}
dialMaxKmh : Float
dialMaxKmh =
    80.0


{-| Needle angle in degrees from 12 o'clock for a speed in km/h.
-}
dialAngle : Float -> Float
dialAngle kmh =
    -135.0 + 270.0 * clamp 0.0 1.0 (kmh / dialMaxKmh)


{-| Point on the dial at a radius and an angle from 12 o'clock.
-}
pointOn : Float -> Float -> ( Float, Float )
pointOn radius angleDeg =
    let
        a =
            degrees angleDeg
    in
    ( 100.0 + radius * sin a, 100.0 - radius * cos a )


viewSpeedDial : Float -> Html msg
viewSpeedDial kmh =
    Svg.svg
        [ SvgA.viewBox "0 0 200 200"
        , Attr.style "width" "100%"
        , Attr.style "height" "auto"
        , Attr.style "display" "block"
        ]
        (List.concat
            [ [ Svg.circle
                    [ SvgA.cx "100"
                    , SvgA.cy "100"
                    , SvgA.r "98"
                    , SvgA.fill "#0b1220"
                    , SvgA.stroke "rgba(148, 163, 184, 0.35)"
                    , SvgA.strokeWidth "2"
                    ]
                    []
              ]
            , List.map dialTick (List.range 0 16)
            , List.map dialLabel [ 0, 20, 40, 60, 80 ]
            , [ Svg.text_
                    [ SvgA.x "100"
                    , SvgA.y "136"
                    , SvgA.textAnchor "middle"
                    , SvgA.fontSize "26"
                    , SvgA.fontWeight "800"
                    , SvgA.fill "#ffffff"
                    ]
                    [ Svg.text (String.fromInt (round kmh)) ]
              , Svg.text_
                    [ SvgA.x "100"
                    , SvgA.y "156"
                    , SvgA.textAnchor "middle"
                    , SvgA.fontSize "12"
                    , SvgA.fill "#94a3b8"
                    ]
                    [ Svg.text "km/h" ]
              , Svg.g
                    -- No CSS transition: the needle is turned anew every frame,
                    -- and a transition would start another transform animation
                    -- on top of the running one each frame (they stack up in
                    -- iOS Safari).
                    [ SvgA.transform ("rotate(" ++ String.fromFloat (dialAngle kmh) ++ " 100 100)")
                    ]
                    [ Svg.line
                        [ SvgA.x1 "100"
                        , SvgA.y1 "114"
                        , SvgA.x2 "100"
                        , SvgA.y2 "28"
                        , SvgA.stroke "#f59e0b"
                        , SvgA.strokeWidth "3"
                        , SvgA.strokeLinecap "round"
                        ]
                        []
                    ]
              , Svg.circle [ SvgA.cx "100", SvgA.cy "100", SvgA.r "6", SvgA.fill "#f59e0b" ] []
              ]
            ]
        )


dialTick : Int -> Svg msg
dialTick i =
    let
        kmh =
            toFloat (i * 5)

        major =
            modBy 4 i == 0

        angle =
            dialAngle kmh

        ( x1, y1 ) =
            pointOn
                (if major then
                    78.0

                 else
                    86.0
                )
                angle

        ( x2, y2 ) =
            pointOn 92.0 angle
    in
    Svg.line
        [ SvgA.x1 (String.fromFloat x1)
        , SvgA.y1 (String.fromFloat y1)
        , SvgA.x2 (String.fromFloat x2)
        , SvgA.y2 (String.fromFloat y2)
        , SvgA.stroke
            (if major then
                "#e2e8f0"

             else
                "#64748b"
            )
        , SvgA.strokeWidth
            (if major then
                "3"

             else
                "1.5"
            )
        ]
        []


dialLabel : Float -> Svg msg
dialLabel kmh =
    let
        ( x, y ) =
            pointOn 62.0 (dialAngle kmh)
    in
    Svg.text_
        [ SvgA.x (String.fromFloat x)
        , SvgA.y (String.fromFloat y)
        , SvgA.textAnchor "middle"
        , SvgA.dominantBaseline "middle"
        , SvgA.fontSize "13"
        , SvgA.fontWeight "600"
        , SvgA.fill "#cbd5e1"
        ]
        [ Svg.text (String.fromInt (round kmh)) ]


{-| Race time as `mm:ss.d`: the seconds to one decimal.
-}
formatTimer : Float -> String
formatTimer seconds =
    let
        tenths =
            floor (max 0 seconds * 10)

        pad2 n =
            String.padLeft 2 '0' (String.fromInt n)
    in
    pad2 (tenths // 600) ++ ":" ++ pad2 (modBy 60 (tenths // 10)) ++ "." ++ String.fromInt (modBy 10 tenths)


{-| The race timer as a mechanical counter: one dark tile per digit.
-}
viewCounter : String -> Html msg
viewCounter timeText =
    div [ Tw.classes [ Tw.flex, Tw.items_center, Tw.gap Th.s0_dot_5 ] ]
        (List.map counterChar (String.toList timeText))


counterChar : Char -> Html msg
counterChar c =
    if Char.isDigit c then
        span
            [ Attr.style "display" "inline-block"
            , Attr.style "min-width" "1.1rem"
            , Attr.style "padding" "0.1rem 0.25rem"
            , Attr.style "text-align" "center"
            , Attr.style "border-radius" "0.3rem"
            , Attr.style "border" "1px solid rgba(148, 163, 184, 0.3)"
            , Attr.style "background" "#020617"
            , Attr.style "box-shadow" "inset 0 2px 4px rgba(0, 0, 0, 0.6)"
            , Attr.style "color" "#f8fafc"
            , Attr.style "font-family" "ui-monospace, SFMono-Regular, Menlo, monospace"
            , Attr.style "font-size" "1.1rem"
            , Attr.style "font-weight" "700"
            ]
            [ text (String.fromChar c) ]

    else
        span
            [ Attr.style "color" "#94a3b8"
            , Attr.style "font-size" "1.2rem"
            , Attr.style "font-weight" "700"
            ]
            [ text (String.fromChar c) ]


{-| Race metrics under the dial: checkpoints and split on the same line as the
metres to the next checkpoint, then the surface and the slope.
-}
viewMetrics : HudViewData -> Html msg
viewMetrics data =
    let
        cpTotal =
            4

        cpPassed =
            min cpTotal data.physics.checkpointIndex

        surfaceBadge =
            if data.physics.groundedWheels == 0 then
                "AIRBORNE!"

            else
                RI18n.surfaceName data.language data.physics.surfaceUnderCar

        splitView =
            case data.splitDelta of
                Nothing ->
                    text ""

                Just d ->
                    span
                        [ Tw.classes [ Tw.font_semibold, Tw.tabular_nums, Tw.whitespace_nowrap ]
                        , Attr.style "color"
                            (if d <= 0.0 then
                                "#4ade80"

                             else
                                "#fbbf24"
                            )
                        ]
                        [ text (formatDelta d) ]
    in
    div [ Tw.classes [ Tw.flex, Tw.flex_col, Tw.gap Th.s1, Tw.w_full, Tw.text_xs ], Attr.style "color" "#cbd5e1" ]
        [ metricRow
            (div [ Tw.classes [ Tw.flex, Tw.items_center, Tw.gap Th.s1 ] ]
                [ span [ Tw.classes [ Tw.tabular_nums, Tw.font_semibold ] ]
                    [ text (String.fromInt cpPassed ++ "/" ++ String.fromInt cpTotal) ]
                , splitView
                ]
            )
            (case data.splitFlash of
                Just t ->
                    span
                        [ Tw.classes [ Tw.tabular_nums, Tw.font_semibold, Tw.whitespace_nowrap ]
                        , Attr.style "color"
                            (if Maybe.withDefault 0 data.splitDelta <= 0 then
                                "#4ade80"

                             else
                                "#fbbf24"
                            )
                        ]
                        [ text (formatSeconds t) ]

                Nothing ->
                    span [ Tw.classes [ Tw.tabular_nums, Tw.whitespace_nowrap ] ]
                        [ text (RI18n.metersToNextCheckpointLabel data.language (round data.nextCheckpointM)) ]
            )
        , metricRow
            (span
                [ Tw.classes [ Tw.px Th.s1_dot_5, Tw.py Th.s0_dot_5, Tw.rounded_sm, Tw.font_semibold ]
                , Attr.style "background" "rgba(56, 189, 248, 0.2)"
                , Attr.style "color" "#7dd3fc"
                ]
                [ text surfaceBadge ]
            )
            (viewSlope data.physics.gradeRatio)
        ]


{-| Checkpoint time in seconds with one decimal, e.g. `32.6 s`.
-}
formatSeconds : Float -> String
formatSeconds seconds =
    let
        tenths =
            floor (max 0 seconds * 10)
    in
    String.fromInt (tenths // 10) ++ "." ++ String.fromInt (modBy 10 tenths) ++ " s"


{-| Split delta with its sign and one decimal, e.g. `+23.0 s`.
-}
formatDelta : Float -> String
formatDelta delta =
    let
        tenths =
            floor (abs delta * 10)

        sign =
            if delta < 0 then
                "-"

            else
                "+"
    in
    sign ++ String.fromInt (tenths // 10) ++ "." ++ String.fromInt (modBy 10 tenths) ++ " s"


{-| Road slope as a line tilted by the grade with the car on it, the tilt capped
at 30 degrees. The grade is only ever downhill, so the line always tilts down to
the right.
-}
viewSlope : Float -> Html msg
viewSlope gradeRatio =
    let
        angle =
            clamp -30.0 30.0 (atan gradeRatio * 180.0 / pi)
    in
    Svg.svg
        [ SvgA.viewBox "0 0 48 24"
        , Attr.style "width" "2.75rem"
        , Attr.style "height" "auto"
        , Attr.style "display" "block"
        ]
        [ Svg.line
            [ SvgA.x1 "0"
            , SvgA.y1 "12"
            , SvgA.x2 "48"
            , SvgA.y2 "12"
            , SvgA.stroke "rgba(148, 163, 184, 0.45)"
            , SvgA.strokeWidth "1"
            , SvgA.strokeDasharray "2 2"
            ]
            []
        , Svg.g
            -- No CSS transition: the tilt is set anew every frame (see the
            -- speedometer needle in `viewSpeedDial`).
            [ SvgA.transform ("rotate(" ++ String.fromFloat angle ++ " 24 12)")
            ]
            [ Svg.line
                [ SvgA.x1 "2"
                , SvgA.y1 "12"
                , SvgA.x2 "46"
                , SvgA.y2 "12"
                , SvgA.stroke "#7dd3fc"
                , SvgA.strokeWidth "3"
                , SvgA.strokeLinecap "round"
                ]
                []
            , Svg.circle [ SvgA.cx "24", SvgA.cy "12", SvgA.r "3.5", SvgA.fill "#ffffff" ] []
            ]
        ]


metricRow : Html msg -> Html msg -> Html msg
metricRow left right =
    div [ Tw.classes [ Tw.flex, Tw.justify_between, Tw.items_center, Tw.w_full ] ]
        [ left, right ]



-- TOUCH FALLBACK


viewTouchControls : HudViewData -> HudActions msg -> Html msg
viewTouchControls data actions =
    let
        lang =
            data.language

        padStyle held =
            [ Tw.classes
                [ Tw.pointer_events_auto
                , Tw.px Th.s5
                , Tw.py Th.s4
                , Tw.rounded_n2xl
                , Tw.border
                , Tw.font_bold
                , Tw.text_base
                , Tw.text_simple Th.white
                ]
            , Attr.style "background"
                (if held then
                    "rgba(56, 189, 248, 0.72)"

                 else
                    "rgba(15, 23, 42, 0.74)"
                )
            , Attr.style "border-color" "rgba(148, 163, 184, 0.4)"
            , Attr.style "touch-action" "none"
            ]

        -- Steer pads also report the pointer type, so a finger brakes too.
        steerEvents setter =
            [ Html.Events.preventDefaultOn "pointerdown" (TouchBrake.padPressDecoder True |> Decode.map (\p -> ( setter p, True )))
            , Html.Events.on "pointerup" (TouchBrake.padPressDecoder False |> Decode.map setter)
            , Html.Events.on "pointercancel" (TouchBrake.padPressDecoder False |> Decode.map setter)
            , Html.Events.on "pointerleave" (TouchBrake.padPressDecoder False |> Decode.map setter)
            ]
    in
    div [ Attr.attribute "data-testid" "hud-touch-controls", Tw.classes [ Tw.flex, Tw.items_end, Tw.justify_between, Tw.w_full, Tw.mb Th.s1 ] ]
        [ div [ Tw.classes [ Tw.flex, Tw.flex_col, Tw.items_start, Tw.gap Th.s2 ] ]
            [ viewSteerBrakeIndicator lang data.steerBrakeActive
            , div [ Tw.classes [ Tw.flex, Tw.gap Th.s2 ] ]
                [ button (Attr.type_ "button" :: steerEvents actions.onTouchSteerLeft ++ padStyle data.touchLeftHeld) [ text "◀" ]
                , button (Attr.type_ "button" :: steerEvents actions.onTouchSteerRight ++ padStyle data.touchRightHeld) [ text "▶" ]
                ]
            ]
        , div [ Tw.classes [ Tw.flex, Tw.gap Th.s2, Tw.items_center ] ]
            [ button (Attr.type_ "button" :: holdEvents actions.onTouchDrift ++ padStyle data.touchDriftHeld) [ text (RI18n.handbrakeHint lang) ]
            , button (Attr.type_ "button" :: holdEvents actions.onTouchTuck ++ padStyle data.touchTuckHeld) [ text "▲" ]
            , button (Attr.type_ "button" :: holdEvents actions.onTouchBrake ++ padStyle data.touchBrakeHeld) [ text "■" ]
            ]
        ]


{-| Red "braking" pill with a stop-sign icon, shown above the steer pads while
a finger holds one of them. It keeps its space when hidden, so the pads do not
jump when braking starts.
-}
viewSteerBrakeIndicator : Language -> Bool -> Html msg
viewSteerBrakeIndicator lang active =
    div
        [ Attr.attribute "data-testid" "hud-steer-brake"
        , Attr.attribute "role" "status"
        , Attr.attribute "aria-hidden"
            (if active then
                "false"

             else
                "true"
            )
        , Tw.classes
            [ Tw.flex
            , Tw.items_center
            , Tw.rounded_full
            , Tw.font_bold
            , Tw.hud_notice_text
            , Tw.text_simple Th.white
            , Tw.pointer_events_none
            ]

        -- Sized with the race view (`Game.HudScale`), the rest with its text.
        , Attr.style "gap" "0.3em"
        , Attr.style "padding" "0.3em 0.9em"
        , Attr.style "background" "rgba(220, 38, 38, 0.85)"
        , Attr.style "visibility"
            (if active then
                "visible"

             else
                "hidden"
            )
        ]
        [ HudScale.icon "" FeatherIcons.octagon
        , span [] [ text (RI18n.steerBrakeLabel lang) ]
        ]
