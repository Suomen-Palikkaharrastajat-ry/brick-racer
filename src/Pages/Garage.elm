module Pages.Garage exposing
    ( GarageActions
    , GarageFocus(..)
    , GarageViewData
    , MenuPanel(..)
    , PlayMode(..)
    , PlayerSlot(..)
    , seedInputId
    , view
    )

{-| Unified setup screen (main menu) for Brick Racer (`SetupPage`).

From top to bottom: the toolbar, the 3D turntable with the car, the two main
buttons (build a car, race), a "Course | World" switch, and the player mode
row. The world panel is a row of icon buttons: a die that rolls a new seed,
and the biome, season, weather and slope of the generated world, each of
which steps that property on. Under them sits the small seed, which opens an
editor when clicked, and a copy button. The course panel shows the plan of the
course. Player modes (1P / 2P, local / network, joining a room) are icon-only
buttons with labels for screen readers and tooltips. The host waiting room
replaces the player mode row while a room is open.

-}

import Component.Navbar as Navbar
import DesignTokens.Colors as Brand
import FeatherIcons exposing (Icon)
import Game.MapParams as Map exposing (Biome, MapParams, Pick(..), Season, Selection, WeatherKind)
import Game.Multiplayer as Multiplayer exposing (Connection, Role(..), RoomState)
import Game.Quality as Quality exposing (QualityMode(..), QualityTier(..))
import Game.XboxHints as XboxHints exposing (Button(..))
import Html exposing (Html, button, div, input, span, text)
import Html.Attributes as Attr
import Html.Events exposing (onBlur, onClick, onInput)
import I18n exposing (Language(..))
import Json.Decode as Decode
import QRCode
import Racer.Analyze exposing (CarMeshBundle)
import Racer.Course as Course
import Racer.CoursePreview as CoursePreview exposing (CoursePreview)
import Racer.I18n as RI18n
import Racer.Leaderboard exposing (Leaderboard)
import Racer.MenuIcons as MenuIcons
import Racer.Render as Render
import Racer.TerrainShader exposing (TerrainVertex)
import Racer.Types exposing (VehicleSpec)
import Render.Camera exposing (Camera)
import Svg
import Svg.Attributes as SvgAttr
import Tailwind as Tw
import Tailwind.Breakpoints as Bp
import Tailwind.Theme as Th
import WebGL


{-| Unified player / multiplayer mode on the setup screen (mirroring Brick
Sails' `PlayMode`).
-}
type PlayMode
    = SoloPlay
    | HotSeatTwoPlayer
    | OnlineTwoPlayer
    | OnlineGridSession


{-| Active car preview slot in two-player mode.
-}
type PlayerSlot
    = SlotPlayer1
    | SlotPlayer2


{-| The two panels under the main buttons: the course plan or the world
buttons.
-}
type MenuPanel
    = CoursePanel
    | WorldPanel


{-| Focusable menu target on the unified setup screen for Xbox controller navigation.
-}
type GarageFocus
    = FocusBuild
    | FocusRace
    | FocusRandomSeed
    | FocusBiome
    | FocusSeason
    | FocusWeather
    | FocusSteepness
    | FocusMode1P
    | FocusMode2P
    | FocusModeOnline2P
    | FocusModeOnline8P
    | FocusNoDamage
    | FocusShowGhost
    | FocusQualityMode
    | FocusAudio
    | FocusMusic
    | FocusFullscreen
    | FocusSlotP1
    | FocusSlotP2
    | FocusLanguage
    | FocusHelp


{-| View-model snapshot for rendering the unified setup screen.
-}
type alias GarageViewData =
    { language : Language
    , vehicle : VehicleSpec
    , meshes : CarMeshBundle
    , camera : Camera
    , plinthMesh : WebGL.Mesh TerrainVertex
    , shadowMesh : WebGL.Mesh TerrainVertex
    , wheelPreviewSpin : Float
    , partsLoaded : Int
    , partsTotal : Int
    , selection : Selection
    , map : MapParams
    , coursePreview : CoursePreview
    , seedText : String
    , editingSeed : Bool
    , menuPanel : MenuPanel
    , hasPreviousMap : Bool
    , leaderboard : Leaderboard
    , viewportWidth : Int
    , viewportHeight : Int
    , playMode : PlayMode
    , noDamage : Bool
    , showGhost : Bool
    , qualityMode : QualityMode
    , effectiveQuality : QualityTier
    , audioMuted : Bool
    , musicMuted : Bool
    , roomCode : String
    , multiplayer : Maybe RoomState
    , connection : Connection
    , shareCopiedNotice : Bool
    , baseUrl : String
    , activeSlot : PlayerSlot
    , playerOneTitle : String
    , playerTwoTitle : String
    , isFullscreen : Bool
    , helpOpen : Bool
    , xboxConnected : Bool
    , xboxFocus : Maybe GarageFocus
    }


{-| Actions dispatched by the unified setup screen controls.

`onChangeSeed` sends each keystroke of the seed editor; the seed is applied
with `onCommitSeed` (Enter or leaving the field) and dropped with
`onCancelSeedEdit` (Escape).

-}
type alias GarageActions msg =
    { onOpenBuilder : msg
    , onStartRace : msg
    , onPickBiome : Pick Biome -> msg
    , onPickSeason : Pick Season -> msg
    , onPickWeather : Pick WeatherKind -> msg
    , onToggleSteepness : msg
    , onChangeSeed : String -> msg
    , onStartSeedEdit : msg
    , onCommitSeed : msg
    , onCancelSeedEdit : msg
    , onCopySeed : msg
    , onRandomSeed : msg
    , onUsePreviousMap : msg
    , onSetMenuPanel : MenuPanel -> msg
    , onSetPlayMode : PlayMode -> msg
    , onSelectPlayerSlot : PlayerSlot -> msg
    , onToggleNoDamage : msg
    , onToggleShowGhost : msg
    , onCycleQualityMode : msg
    , onToggleFullscreen : msg
    , onToggleAudio : msg
    , onToggleMusic : msg
    , onToggleLanguage : msg
    , onToggleHelp : msg
    , onJoinMultiplayer : String -> msg
    , onRoomCodeChanged : String -> msg
    , onOpenQrScanner : msg
    , onCopyMultiplayerLink : msg
    , onStartMultiplayerCountdown : msg
    , onLeaveMultiplayer : msg
    , onMouseDown : Float -> Float -> msg
    , onMouseMove : Float -> Float -> msg
    , onMouseUp : msg
    , onWheel : Float -> msg
    }


{-| The DOM id of the seed editor, which `Main` focuses when it opens.
-}
seedInputId : String
seedInputId =
    "racer-seed-input"


{-| Render the unified Setup screen.
-}
view : GarageViewData -> GarageActions msg -> Html msg
view data actions =
    let
        canvasWidth =
            max 320 (data.viewportWidth - 32)

        canvasHeight =
            clamp 240 500 (round (toFloat data.viewportHeight * 0.46))

        mouseDecoder msgCtor =
            Decode.map2 msgCtor
                (Decode.field "clientX" Decode.float)
                (Decode.field "clientY" Decode.float)

        wheelDecoder =
            Decode.field "deltaY" Decode.float
                |> Decode.map (\dy -> ( actions.onWheel dy, True ))

        canvasEvents =
            [ Html.Events.on "mousedown" (mouseDecoder actions.onMouseDown)
            , Html.Events.on "mousemove" (mouseDecoder actions.onMouseMove)
            , Html.Events.on "mouseup" (Decode.succeed actions.onMouseUp)
            , Html.Events.on "mouseleave" (Decode.succeed actions.onMouseUp)
            , Html.Events.preventDefaultOn "wheel" wheelDecoder
            ]
    in
    div
        [ Attr.attribute "data-testid" "garage-page"
        , Tw.classes
            [ Tw.min_h_screen
            , Tw.w_full
            , Tw.flex
            , Tw.flex_col
            ]
        , Attr.style "background" ("linear-gradient(170deg, " ++ Brand.legoBlack ++ " 0%, #081b2a 50%, " ++ Brand.legoBlack ++ " 100%)")
        , Attr.style "color" Brand.legoWhite
        ]
        [ viewHeader data actions
        , div
            [ Tw.classes
                [ Tw.flex_1
                , Tw.flex
                , Tw.flex_col
                , Tw.items_center
                , Tw.w_full
                , Tw.px Th.s4
                , Tw.py Th.s4
                , Tw.gap Th.s5
                ]
            ]
            [ div
                [ Attr.attribute "data-testid" "main-content"
                , Tw.classes
                    [ Tw.w_full
                    , Tw.flex
                    , Tw.flex_col
                    , Tw.gap Th.s4
                    ]
                , Attr.style "max-width" "64rem"
                ]
                [ viewPlayerSlotSelector data actions
                , viewTurntableHero data canvasWidth canvasHeight canvasEvents
                , viewActionButtons data actions
                , div
                    [ Attr.attribute "data-testid" "options-row"
                    , Tw.classes
                        [ Tw.w_full
                        , Tw.grid
                        , Tw.grid_cols_1
                        , Bp.md [ Tw.grid_cols_2 ]
                        , Bp.lg [ Tw.grid_cols_3 ]
                        , Tw.gap Th.s4
                        , Tw.items_stretch
                        ]
                    ]
                    [ viewTrackSection data actions
                    , viewPlayerOptions data actions
                    , viewConfigSection data actions
                    ]
                ]
            ]
        , viewHelpModal data actions
        ]


{-| Header using master-builder Navbar with brand, language switch and help button.
-}
viewHeader : GarageViewData -> GarageActions msg -> Html msg
viewHeader data actions =
    let
        langCode =
            case data.language of
                Fi ->
                    "FI"

                En ->
                    "EN"
    in
    div [ Attr.attribute "data-testid" "header-navbar" ]
        [ Navbar.viewAppHeader
            { brand =
                Navbar.viewBrand
                    { href = "#"
                    , iconSrc = "/favicon.svg"
                    , title = RI18n.menuTitle data.language
                    , onClick = Nothing
                    }
            , navLabel = "Päävalikko"
            , links = []
            , trailing =
                [ button
                    ([ Attr.type_ "button"
                     , onClick actions.onToggleLanguage
                     , Attr.attribute "data-testid" "header-language-toggle"
                     , Attr.attribute "aria-label" (RI18n.languageSwitchLabel data.language)
                     , Attr.title (RI18n.languageSwitchLabel data.language)
                     , Tw.classes
                        [ Tw.px Th.s2_dot_5
                        , Tw.py Th.s1_dot_5
                        , Tw.rounded_lg
                        , Tw.text_xs
                        , Tw.font_black
                        , Tw.tracking_wider
                        , Tw.text_simple Th.white
                        , Tw.cursor_pointer
                        , Bp.hover [ Tw.bg_color (Th.yellow Th.s400), Tw.text_simple Th.black ]
                        ]
                     ]
                        ++ focusBorderStyle (isFocusedTarget data FocusLanguage)
                    )
                    [ text langCode ]
                , button
                    ([ Attr.type_ "button"
                     , onClick actions.onToggleHelp
                     , Attr.attribute "data-testid" "header-help-button"
                     , Attr.attribute "aria-label" (RI18n.helpLabel data.language)
                     , Attr.title (RI18n.helpLabel data.language)
                     , Tw.classes
                        [ Tw.p Th.s2
                        , Tw.rounded_lg
                        , Tw.text_simple Th.white
                        , Tw.cursor_pointer
                        , Bp.hover [ Tw.bg_color (Th.yellow Th.s400), Tw.text_simple Th.black ]
                        ]
                     ]
                        ++ focusBorderStyle (isFocusedTarget data FocusHelp)
                    )
                    [ XboxHints.hintOrIcon data.xboxConnected
                        BtnStart
                        (FeatherIcons.helpCircle |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ])
                    ]
                ]
            , menuToggle = Nothing
            , sticky = False
            }
        ]


{-| Dual Player Car Switcher (when in 2-Player mode).
-}
viewPlayerSlotSelector : GarageViewData -> GarageActions msg -> Html msg
viewPlayerSlotSelector data actions =
    let
        p1Active =
            data.activeSlot == SlotPlayer1

        p2Active =
            data.activeSlot == SlotPlayer2

        slotButton isSelected btn icon title slot target =
            button
                ([ Attr.type_ "button"
                 , onClick (actions.onSelectPlayerSlot slot)
                 , Tw.classes
                    [ Tw.flex_1
                    , Tw.flex
                    , Tw.items_center
                    , Tw.justify_center
                    , Tw.gap Th.s2
                    , Tw.py Th.s2_dot_5
                    , Tw.px Th.s4
                    , Tw.rounded_xl
                    , Tw.font_bold
                    , Tw.text_sm
                    , Tw.cursor_pointer
                    , Tw.transition_all
                    ]
                 , Attr.style "background"
                    (if isSelected then
                        Brand.legoYellow

                     else
                        "rgba(255, 255, 255, 0.08)"
                    )
                 , Attr.style "color"
                    (if isSelected then
                        Brand.legoBlack

                     else
                        Brand.legoWhite
                    )
                 , Attr.style "border"
                    (if isSelected then
                        "1px solid " ++ Brand.legoYellow

                     else
                        "1px solid rgba(255, 255, 255, 0.15)"
                    )
                 ]
                    ++ focusBorderStyle (isFocusedTarget data target)
                )
                [ XboxHints.smallHintOrIcon data.xboxConnected btn (span [] [ text icon ])
                , span [ Tw.classes [ Tw.truncate ] ] [ text title ]
                ]
    in
    if data.playMode == HotSeatTwoPlayer then
        div [ Attr.attribute "data-testid" "player-slot-selector", Tw.classes [ Tw.flex, Tw.gap Th.s3, Tw.w_full ] ]
            [ slotButton p1Active BtnLB "🏎️ P1:" data.playerOneTitle SlotPlayer1 FocusSlotP1
            , slotButton p2Active BtnRB "🚙 P2:" data.playerTwoTitle SlotPlayer2 FocusSlotP2
            ]

    else
        text ""


{-| 3D Turntable Hero container taking roughly half screen height.
-}
viewTurntableHero : GarageViewData -> Int -> Int -> List (Html.Attribute msg) -> Html msg
viewTurntableHero data canvasWidth canvasHeight canvasEvents =
    div
        [ Attr.attribute "data-testid" "hero-preview"
        , Tw.classes
            [ Tw.relative
            , Tw.w_full
            , Tw.rounded_2xl
            , Tw.overflow_hidden
            , Tw.border
            , Tw.shrink_0
            ]
        , Attr.style "height" "46vh"
        , Attr.style "min-height" "240px"
        , Attr.style "max-height" "50vh"
        , Attr.style "touch-action" "pan-y"
        , Attr.style "background" Brand.legoBlack
        , Attr.style "border-color" "rgba(255, 255, 255, 0.12)"
        ]
        [ Render.renderGarageViewport
            data.map
            data.plinthMesh
            data.shadowMesh
            data.wheelPreviewSpin
            data.vehicle
            data.meshes
            data.camera
            canvasWidth
            canvasHeight
            canvasEvents
        , div
            [ Tw.classes [ Tw.absolute, Tw.flex, Tw.items_center, Tw.gap Th.s2, Tw.pointer_events_none ]
            , Attr.style "top" "12px"
            , Attr.style "left" "12px"
            ]
            [ span
                [ Tw.classes [ Tw.px Th.s3, Tw.py Th.s1_dot_5, Tw.rounded_xl, Tw.text_xs, Tw.font_bold, Tw.border ]
                , Attr.style "background" "rgba(5, 19, 29, 0.88)"
                , Attr.style "border-color" "rgba(255, 255, 255, 0.2)"
                ]
                [ text data.vehicle.name ]
            , if data.partsTotal > 0 && data.partsLoaded < data.partsTotal then
                span
                    [ Tw.classes [ Tw.px Th.s3, Tw.py Th.s1_dot_5, Tw.rounded_xl, Tw.text_xs, Tw.font_semibold ]
                    , Attr.style "background" "rgba(2, 132, 199, 0.9)"
                    ]
                    [ text (RI18n.garageResolveProgress data.language data.partsLoaded data.partsTotal) ]

              else
                text ""
            ]
        ]


{-| The two main buttons under the turntable: build a car, and race.
-}
viewActionButtons : GarageViewData -> GarageActions msg -> Html msg
viewActionButtons data actions =
    let
        lang =
            data.language

        tooFewWheels =
            List.length data.vehicle.wheels < 3

        inMultiplayerLobby =
            data.multiplayer /= Nothing

        mainButtonClasses =
            [ Tw.flex_1
            , Tw.flex
            , Tw.items_center
            , Tw.justify_center
            , Tw.gap Th.s2_dot_5
            , Tw.py Th.s3_dot_5
            , Tw.px Th.s6
            , Tw.rounded_xl
            , Tw.font_extrabold
            , Tw.text_base
            , Tw.cursor_pointer
            , Tw.transition_all
            ]

        iconOf icon =
            icon |> FeatherIcons.withSize 22 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
    in
    div [ Attr.attribute "data-testid" "action-buttons", Tw.classes [ Tw.flex, Tw.flex_col, Bp.sm [ Tw.flex_row ], Tw.gap Th.s3, Tw.w_full ] ]
        [ button
            ([ Attr.type_ "button"
             , onClick actions.onOpenBuilder
             , Attr.title
                (if data.playMode == HotSeatTwoPlayer then
                    if data.activeSlot == SlotPlayer1 then
                        RI18n.openBuilderButton lang ++ " (P1)"

                    else
                        RI18n.openBuilderButton lang ++ " (P2)"

                 else
                    RI18n.openBuilderButton lang
                )
             , Attr.attribute "data-testid" "build-action-button"
             , Tw.classes mainButtonClasses
             , Attr.style "background" "rgba(255, 255, 255, 0.1)"
             , Attr.style "border" "1px solid rgba(255, 255, 255, 0.25)"
             , Attr.style "color" Brand.legoWhite
             ]
                ++ focusBorderStyle (isFocusedTarget data FocusBuild)
            )
            [ XboxHints.hintOrIcon data.xboxConnected BtnX (iconOf FeatherIcons.tool)
            , span []
                [ text
                    (if data.playMode == HotSeatTwoPlayer then
                        if data.activeSlot == SlotPlayer1 then
                            RI18n.openBuilderButton lang ++ " (P1)"

                        else
                            RI18n.openBuilderButton lang ++ " (P2)"

                     else
                        RI18n.openBuilderButton lang
                    )
                ]
            ]
        , if inMultiplayerLobby then
            button
                ([ Attr.type_ "button"
                 , onClick actions.onStartMultiplayerCountdown
                 , Attr.title (RI18n.startRaceButton lang)
                 , Attr.attribute "data-testid" "race-action-button"
                 , Tw.classes (Tw.shadow_lg :: mainButtonClasses)
                 , Attr.style "background" Brand.legoYellow
                 , Attr.style "color" Brand.legoBlack
                 ]
                    ++ focusBorderStyle (isFocusedTarget data FocusRace)
                )
                [ XboxHints.hintOrIcon data.xboxConnected BtnA (iconOf FeatherIcons.users)
                , span [] [ text (RI18n.startRaceButton lang) ]
                ]

          else
            button
                ([ Attr.type_ "button"
                 , onClick actions.onStartRace
                 , Attr.title
                    (if tooFewWheels then
                        RI18n.raceAnywayButton lang

                     else
                        RI18n.startRaceButton lang
                    )
                 , Attr.attribute "data-testid" "race-action-button"
                 , Tw.classes (Tw.shadow_lg :: mainButtonClasses)
                 , Attr.style "background"
                    (if tooFewWheels then
                        "#475569"

                     else
                        Brand.legoYellow
                    )
                 , Attr.style "color"
                    (if tooFewWheels then
                        "#94a3b8"

                     else
                        Brand.legoBlack
                    )
                 ]
                    ++ focusBorderStyle (isFocusedTarget data FocusRace)
                )
                [ XboxHints.hintOrIcon data.xboxConnected BtnA (iconOf FeatherIcons.play)
                , span []
                    [ text
                        (if tooFewWheels then
                            RI18n.raceAnywayButton lang

                         else
                            RI18n.startRaceButton lang
                        )
                    ]
                ]
        ]


{-| Track randomization: dice icon to randomize track, then three icons
visualizing the result (biome, season, weather) that cycle their feature axes on
click; below them, right-aligned map code + seed without explanation and small
copy icon button. Clicking the code + seed opens inline editing.
-}
viewTrackSection : GarageViewData -> GarageActions msg -> Html msg
viewTrackSection data actions =
    let
        lang =
            data.language

        labels =
            RI18n.mapPickerLabels lang

        map =
            data.map

        nextWeather =
            nextIn (Map.allowedWeathers map.biome map.season) map.weather

        labelText =
            case lang of
                Fi ->
                    "Rata"

                En ->
                    "Track"
    in
    div
        [ Attr.attribute "data-testid" "track-section"
        , Tw.classes
            [ Tw.flex
            , Tw.flex_row
            , Tw.items_stretch
            , Tw.gap Th.s3
            , Tw.p Th.s3
            , Tw.rounded_2xl
            , Tw.border
            , Tw.w_full
            , Tw.h_full
            ]
        , Attr.style "background" "rgba(13, 34, 53, 0.95)"
        , Attr.style "border-color" "rgba(255, 255, 255, 0.1)"
        ]
        [ div
            [ Tw.classes
                [ Tw.flex
                , Tw.items_center
                , Tw.justify_center
                , Tw.select_none
                , Tw.shrink_0
                , Tw.pr Th.s3
                , Tw.border_r
                ]
            , Attr.style "border-color" "rgba(255, 255, 255, 0.1)"
            , Attr.attribute "aria-hidden" "true"
            ]
            [ span
                [ Tw.classes
                    [ Tw.text_xs
                    , Tw.font_black
                    , Tw.uppercase
                    , Tw.tracking_widest
                    ]
                , Attr.style "color" Brand.legoYellow
                , Attr.style "writing-mode" "vertical-rl"
                , Attr.style "transform" "rotate(180deg)"
                ]
                [ text labelText ]
            ]
        , div
            [ Tw.classes
                [ Tw.flex_1
                , Tw.flex
                , Tw.flex_col
                , Tw.justify_between
                , Tw.gap Th.s2
                , Tw.min_w Th.s0
                ]
            ]
            [ -- Icon row: Dice to randomize, then Biome, Season, Weather
              div
                [ Attr.attribute "data-testid" "track-axes-row"
                , Tw.classes [ Tw.flex, Tw.flex_wrap, Tw.items_center, Tw.justify_center, Bp.sm [ Tw.justify_start ], Tw.gap Th.s3 ]
                ]
                [ iconButtonWith
                    { label = RI18n.randomWorldLabel lang
                    , pressed = Nothing
                    , onPress = actions.onRandomSeed
                    , icon = MenuIcons.dice
                    , accent = True
                    , xboxHint = Just BtnY
                    , xboxConnected = data.xboxConnected
                    , focused = isFocusedTarget data FocusRandomSeed
                    }
                , span [ Tw.classes [ Tw.w_px, Tw.h Th.s8, Tw.mx Th.s1 ], Attr.style "background" "rgba(255, 255, 255, 0.15)", Attr.attribute "aria-hidden" "true" ] []
                , iconButtonWith
                    { label = labels.biome ++ ": " ++ labels.biomeName map.biome
                    , pressed = Nothing
                    , onPress = actions.onPickBiome (Exactly (nextIn Map.allBiomes map.biome))
                    , icon = MenuIcons.biome map.biome
                    , accent = False
                    , xboxHint = Nothing
                    , xboxConnected = data.xboxConnected
                    , focused = isFocusedTarget data FocusBiome
                    }
                , iconButtonWith
                    { label = labels.season ++ ": " ++ labels.seasonName map.season
                    , pressed = Nothing
                    , onPress = actions.onPickSeason (Exactly (nextIn Map.allSeasons map.season))
                    , icon = MenuIcons.season map.season
                    , accent = False
                    , xboxHint = Nothing
                    , xboxConnected = data.xboxConnected
                    , focused = isFocusedTarget data FocusSeason
                    }
                , iconButtonWith
                    { label = labels.weather ++ ": " ++ labels.weatherName map.weather
                    , pressed = Nothing
                    , onPress = actions.onPickWeather (Exactly nextWeather)
                    , icon = MenuIcons.weather map.weather
                    , accent = False
                    , xboxHint = Nothing
                    , xboxConnected = data.xboxConnected
                    , focused = isFocusedTarget data FocusWeather
                    }
                , span [ Tw.classes [ Tw.w_px, Tw.h Th.s8, Tw.mx Th.s1 ], Attr.style "background" "rgba(255, 255, 255, 0.15)", Attr.attribute "aria-hidden" "true" ] []
                , let
                    slope =
                        Course.steepness map

                    slopeLabel =
                        RI18n.steepnessLabel lang slope (Course.gradientPercent map)
                  in
                  button
                    ([ Attr.type_ "button"
                     , onClick actions.onToggleSteepness
                     , Attr.attribute "data-testid" "track-steepness-toggle"
                     , Attr.attribute "aria-label" slopeLabel
                     , Attr.title slopeLabel
                     , Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_center, Tw.rounded_xl, Tw.cursor_pointer, Tw.transition_all, Tw.shrink_0 ]
                     , Attr.style "width" "44px"
                     , Attr.style "height" "44px"
                     , Attr.style "background" "rgba(15, 23, 42, 0.65)"
                     , Attr.style "color" Brand.legoWhite
                     , Attr.style "border" "1px solid rgba(255, 255, 255, 0.15)"
                     ]
                        ++ focusBorderStyle (isFocusedTarget data FocusSteepness)
                    )
                    [ MenuIcons.steepness slope |> FeatherIcons.withSize 22 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
                ]
            , div
                [ Attr.attribute "data-testid" "track-course-preview"
                , Tw.classes [ Tw.w_full, Tw.rounded_xl, Tw.p Th.s2 ]
                , Attr.style "background" "#07192c"
                , Attr.style "border" "1px solid rgba(255, 255, 255, 0.1)"
                ]
                [ CoursePreview.view (RI18n.mapTitle lang map) data.coursePreview ]
            , -- Right-aligned code + seed row without explanation
              viewSeedRow data actions
            ]
        ]


{-| The right-aligned map code + seed without explanation under the icon row.
Clicking the code + seed opens inline editing. Next to it is a small icon button
to copy the map code to clipboard.
-}
viewSeedRow : GarageViewData -> GarageActions msg -> Html msg
viewSeedRow data actions =
    let
        lang =
            data.language

        codeText =
            Map.toCode data.map

        keyDecoder =
            Decode.field "key" Decode.string
                |> Decode.andThen
                    (\key ->
                        case key of
                            "Enter" ->
                                Decode.succeed actions.onCommitSeed

                            "Escape" ->
                                Decode.succeed actions.onCancelSeedEdit

                            _ ->
                                Decode.fail "other key"
                    )

        seedView =
            if data.editingSeed then
                input
                    [ Attr.id seedInputId
                    , Attr.type_ "text"
                    , Attr.attribute "inputmode" "text"
                    , Attr.attribute "aria-label" (RI18n.mapPickerLabels lang).seed
                    , Attr.attribute "data-testid" "track-seed-input"
                    , Attr.value data.seedText
                    , onInput actions.onChangeSeed
                    , onBlur actions.onCommitSeed
                    , Html.Events.on "keydown" keyDecoder
                    , Tw.classes [ Tw.px Th.s2_dot_5, Tw.py Th.s1, Tw.rounded_md, Tw.text_xs, Tw.font_mono, Tw.text_right ]
                    , Attr.style "min-width" "14rem"
                    , Attr.style "max-width" "100%"
                    , Attr.style "background" "rgba(15, 23, 42, 0.8)"
                    , Attr.style "border" "1px solid rgba(148, 163, 184, 0.3)"
                    , Attr.style "color" Brand.legoWhite
                    ]
                    []

            else
                button
                    [ Attr.type_ "button"
                    , onClick actions.onStartSeedEdit
                    , Attr.attribute "aria-label" (RI18n.editSeedLabel lang data.map.seed)
                    , Attr.attribute "data-testid" "track-seed-display"
                    , Attr.title (RI18n.editSeedLabel lang data.map.seed)
                    , Tw.classes [ Tw.px Th.s2, Tw.py Th.s1, Tw.rounded_md, Tw.text_xs, Tw.font_mono, Tw.cursor_pointer, Tw.transition_colors ]
                    , Attr.style "background" "transparent"
                    , Attr.style "color" "#94a3b8"
                    ]
                    [ text codeText ]
    in
    div [ Attr.attribute "data-testid" "track-seed-row", Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_end, Tw.gap Th.s1_dot_5, Tw.w_full, Tw.pt Th.s1 ] ]
        [ seedView
        , button
            [ Attr.type_ "button"
            , onClick actions.onCopySeed
            , Attr.attribute "data-testid" "track-seed-copy"
            , Attr.attribute "aria-label" (RI18n.copySeedLabel lang)
            , Attr.title (RI18n.copySeedLabel lang)
            , Tw.classes [ Tw.p Th.s1, Tw.rounded, Tw.cursor_pointer, Tw.transition_colors ]
            , Attr.style "background" "transparent"
            , Attr.style "color"
                (if data.shareCopiedNotice then
                    Brand.legoYellow

                 else
                    "#94a3b8"
                )
            ]
            [ (if data.shareCopiedNotice then
                FeatherIcons.check

               else
                FeatherIcons.copy
              )
                |> FeatherIcons.withSize 14
                |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
            ]
        ]


focusBorderStyle : Bool -> List (Html.Attribute msg)
focusBorderStyle focused =
    if focused then
        [ Attr.style "outline" ("3px solid " ++ Brand.legoYellow)
        , Attr.style "outline-offset" "2px"
        , Attr.style "box-shadow" "0 0 14px rgba(250, 200, 10, 0.55)"
        ]

    else
        []


isFocusedTarget : GarageViewData -> GarageFocus -> Bool
isFocusedTarget data target =
    data.xboxConnected && data.xboxFocus == Just target


{-| A square icon-only button with its label as `aria-label` and tooltip.
`pressed` adds `aria-pressed` (and the selected look) to toggle buttons;
`accent` gives a yellow outline to the button that stands out in its row.
-}
iconButton :
    { label : String
    , pressed : Maybe Bool
    , onPress : msg
    , icon : Icon
    , accent : Bool
    }
    -> Html msg
iconButton cfg =
    iconButtonWith
        { label = cfg.label
        , pressed = cfg.pressed
        , onPress = cfg.onPress
        , icon = cfg.icon
        , accent = cfg.accent
        , xboxHint = Nothing
        , xboxConnected = False
        , focused = False
        }


iconButtonWith :
    { label : String
    , pressed : Maybe Bool
    , onPress : msg
    , icon : Icon
    , accent : Bool
    , xboxHint : Maybe Button
    , xboxConnected : Bool
    , focused : Bool
    }
    -> Html msg
iconButtonWith cfg =
    let
        isSelected =
            cfg.pressed == Just True

        baseIcon =
            cfg.icon |> FeatherIcons.withSize 22 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
    in
    button
        ([ Attr.type_ "button"
         , onClick cfg.onPress
         , Attr.attribute "aria-label" cfg.label
         , Attr.title cfg.label
         , Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_center, Tw.rounded_xl, Tw.cursor_pointer, Tw.transition_all, Tw.shrink_0 ]
         , Attr.style "width" "44px"
         , Attr.style "height" "44px"
         , Attr.style "background"
            (if isSelected then
                Brand.legoYellow

             else
                "rgba(15, 23, 42, 0.65)"
            )
         , Attr.style "color"
            (if isSelected then
                Brand.legoBlack

             else if cfg.accent then
                Brand.legoYellow

             else
                Brand.legoWhite
            )
         , Attr.style "border"
            (if isSelected || cfg.accent then
                "1px solid " ++ Brand.legoYellow

             else
                "1px solid rgba(255, 255, 255, 0.15)"
            )
         ]
            ++ focusBorderStyle cfg.focused
            ++ (case cfg.pressed of
                    Just on ->
                        [ Attr.attribute "aria-pressed" (boolText on) ]

                    Nothing ->
                        []
               )
        )
        [ case cfg.xboxHint of
            Just btn ->
                XboxHints.hintOrIcon cfg.xboxConnected btn baseIcon

            Nothing ->
                baseIcon
        ]


{-| The value after `current` in `options`, wrapping to the first; the first
when `current` is not among them.
-}
nextIn : List a -> a -> a
nextIn options current =
    case options of
        first :: _ ->
            nextAfter first current options

        [] ->
            current


{-| Walk `options` to the one after `current`; `first` when `current` is the
last one or missing.
-}
nextAfter : a -> a -> List a -> a
nextAfter first current options =
    case options of
        x :: rest ->
            if x == current then
                List.head rest |> Maybe.withDefault first

            else
                nextAfter first current rest

        [] ->
            first


{-| `"true"` or `"false"` for ARIA attributes.
-}
boolText : Bool -> String
boolText b =
    if b then
        "true"

    else
        "false"


{-| Unified player mode & multiplayer: hot seat vs network play, and host waiting room.
-}
viewPlayerOptions : GarageViewData -> GarageActions msg -> Html msg
viewPlayerOptions data actions =
    div [ Attr.attribute "data-testid" "player-options", Tw.classes [ Tw.w_full, Tw.h_full ] ]
        [ case data.multiplayer of
            Just room ->
                viewMultiplayerLobby data actions room

            Nothing ->
                viewNormalPlayerOptions data actions
        ]


{-| Host / client waiting room dialog showing QR code, room code, and joined player roster.
-}
viewMultiplayerLobby : GarageViewData -> GarageActions msg -> RoomState -> Html msg
viewMultiplayerLobby data actions room =
    let
        lang =
            data.language

        isHost =
            room.role == Multiplayer.HostCommentator

        isTwoPlayerHost =
            isHost && room.maxPlayers == 2

        playerCount =
            List.length room.players

        roomUrl =
            makeRoomUrl data.baseUrl room.roomId

        readyToStart =
            if isTwoPlayerHost then
                playerCount >= 2

            else
                playerCount >= 1
    in
    div
        [ Attr.attribute "data-testid" "multiplayer-lobby"
        , Tw.classes [ Tw.flex, Tw.flex_col, Tw.items_center, Tw.gap Th.s4, Tw.p Th.s5, Tw.rounded_2xl, Tw.border ]
        , Attr.style "background" "rgba(8, 27, 42, 0.95)"
        , Attr.style "border-color" Brand.legoYellow
        , Attr.style "box-shadow" "0 0 24px rgba(250, 200, 10, 0.15)"
        ]
        [ -- Room header: icon + room code + copy & leave/start icon buttons
          div [ Tw.classes [ Tw.flex, Tw.flex_wrap, Tw.items_center, Tw.justify_center, Tw.gap Th.s2, Tw.w_full ] ]
            ([ span
                [ Tw.classes [ Tw.text_lg, Tw.font_mono, Tw.font_black, Tw.tracking_widest, Tw.px Th.s3, Tw.py Th.s1, Tw.rounded_lg, Tw.border ]
                , Attr.style "color" Brand.legoYellow
                , Attr.style "background" "rgba(15, 23, 42, 0.8)"
                , Attr.style "border-color" "rgba(250, 200, 10, 0.3)"
                ]
                [ text room.roomId ]
             , iconButton
                { label = RI18n.copyRoomLinkButton lang
                , pressed = Just data.shareCopiedNotice
                , onPress = actions.onCopyMultiplayerLink
                , icon =
                    if data.shareCopiedNotice then
                        FeatherIcons.check

                    else
                        FeatherIcons.copy
                , accent = False
                }
             , iconButtonWith
                { label = RI18n.leaveRoomButton lang
                , pressed = Nothing
                , onPress = actions.onLeaveMultiplayer
                , icon = FeatherIcons.logOut
                , accent = False
                , xboxHint = Just BtnB
                , xboxConnected = data.xboxConnected
                , focused = False
                }
             ]
                ++ (if isHost && readyToStart then
                        [ iconButtonWith
                            { label = RI18n.startMultiplayerRaceButton lang
                            , pressed = Nothing
                            , onPress = actions.onStartMultiplayerCountdown
                            , icon = FeatherIcons.play
                            , accent = True
                            , xboxHint = Just BtnA
                            , xboxConnected = data.xboxConnected
                            , focused = False
                            }
                        ]

                    else
                        []
                   )
            )
        , if isHost then
            viewQrCode roomUrl

          else
            text ""
        , -- Player Roster
          div [ Tw.classes [ Tw.flex, Tw.flex_col, Tw.items_center, Tw.gap Th.s1_dot_5, Tw.w_full ], Attr.style "max-width" "24rem" ]
            (List.map
                (\p ->
                    let
                        -- A player who dropped out keeps its seat for a
                        -- minute: greyed, "reconnecting…", until it is back.
                        connected =
                            Multiplayer.seatConnected data.connection p.slot
                    in
                    div
                        [ Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_between, Tw.px Th.s3, Tw.py Th.s1_dot_5, Tw.rounded_lg, Tw.border, Tw.w_full ]
                        , Attr.style "background" "rgba(15, 23, 42, 0.7)"
                        , Attr.style "border-color" "rgba(255, 255, 255, 0.1)"
                        , Attr.style "opacity"
                            (if connected then
                                "1"

                             else
                                "0.5"
                            )
                        , Attr.attribute "data-connected"
                            (if connected then
                                "true"

                             else
                                "false"
                            )
                        ]
                        [ div [ Tw.classes [ Tw.flex, Tw.items_center, Tw.gap Th.s2 ] ]
                            [ span [ Tw.classes [ Tw.text_xs, Tw.font_mono, Tw.font_bold ], Attr.style "color" Brand.legoYellow ]
                                [ text ("#" ++ String.fromInt p.slot) ]
                            , span [ Tw.classes [ Tw.text_xs, Tw.font_semibold ] ] [ text p.name ]
                            , if connected then
                                text ""

                              else
                                span [ Tw.classes [ Tw.text_xs, Tw.italic ], Attr.style "color" "#94a3b8" ]
                                    [ text (RI18n.seatReconnectingLabel lang) ]
                            ]
                        , span
                            [ Tw.classes [ Tw.text_xs ]
                            , Attr.style "color"
                                (if p.vehicleReady then
                                    "#22c55e"

                                 else
                                    "#94a3b8"
                                )
                            ]
                            [ (if p.vehicleReady then
                                FeatherIcons.check

                               else
                                FeatherIcons.clock
                              )
                                |> FeatherIcons.withSize 14
                                |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                            ]
                        ]
                )
                room.players
            )
        ]


{-| Unified Racers card when no room is open: flat 4-button mode row (Solo,
2P Hot-Seat, 2P Online, 2–8P Online Grid), SVG visual mode preview, always-
visible room-code join row, and status summary (mirroring Brick Sails'
`Shipyard.viewCrew`).
-}
viewNormalPlayerOptions : GarageViewData -> GarageActions msg -> Html msg
viewNormalPlayerOptions data actions =
    let
        lang =
            data.language

        modeBtn testId mode icon label target =
            let
                isSelected =
                    data.playMode == mode
            in
            button
                ([ Attr.type_ "button"
                 , onClick (actions.onSetPlayMode mode)
                 , Attr.title label
                 , Attr.attribute "aria-label" label
                 , Attr.attribute "data-testid" testId
                 , Attr.attribute "aria-pressed" (boolText isSelected)
                 , Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_center, Tw.rounded_xl, Tw.cursor_pointer, Tw.transition_all, Tw.shrink_0 ]
                 , Attr.style "width" "44px"
                 , Attr.style "height" "44px"
                 , Attr.style "background"
                    (if isSelected then
                        Brand.legoYellow

                     else
                        "rgba(15, 23, 42, 0.65)"
                    )
                 , Attr.style "color"
                    (if isSelected then
                        Brand.legoBlack

                     else
                        Brand.legoWhite
                    )
                 , Attr.style "border"
                    (if isSelected then
                        "1px solid " ++ Brand.legoYellow

                     else
                        "1px solid rgba(255, 255, 255, 0.15)"
                    )
                 ]
                    ++ focusBorderStyle (isFocusedTarget data target)
                )
                [ icon |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
    in
    div
        [ Attr.attribute "data-testid" "normal-player-options"
        , Tw.classes
            [ Tw.flex
            , Tw.flex_row
            , Tw.items_stretch
            , Tw.gap Th.s3
            , Tw.p Th.s3
            , Tw.rounded_2xl
            , Tw.border
            , Tw.w_full
            , Tw.h_full
            ]
        , Attr.style "background" "rgba(13, 34, 53, 0.95)"
        , Attr.style "border-color" "rgba(255, 255, 255, 0.1)"
        ]
        [ div
            [ Tw.classes
                [ Tw.flex
                , Tw.items_center
                , Tw.justify_center
                , Tw.select_none
                , Tw.shrink_0
                , Tw.pr Th.s3
                , Tw.border_r
                ]
            , Attr.style "border-color" "rgba(255, 255, 255, 0.1)"
            , Attr.attribute "aria-hidden" "true"
            ]
            [ span
                [ Tw.classes
                    [ Tw.text_xs
                    , Tw.font_black
                    , Tw.uppercase
                    , Tw.tracking_widest
                    ]
                , Attr.style "color" Brand.legoYellow
                , Attr.style "writing-mode" "vertical-rl"
                , Attr.style "transform" "rotate(180deg)"
                ]
                [ text (RI18n.racersHeading lang) ]
            ]
        , div
            [ Tw.classes
                [ Tw.flex_1
                , Tw.flex
                , Tw.flex_col
                , Tw.justify_between
                , Tw.gap Th.s2
                , Tw.min_w Th.s0
                ]
            ]
            [ div
                [ Attr.attribute "data-testid" "crew-controls-row"
                , Tw.classes
                    [ Tw.flex
                    , Tw.flex_wrap
                    , Tw.items_center
                    , Tw.justify_center
                    , Bp.sm [ Tw.justify_start ]
                    , Tw.gap Th.s2
                    ]
                ]
                [ div
                    [ Attr.attribute "data-testid" "hotseat-options"
                    , Attr.attribute "role" "group"
                    , Tw.classes [ Tw.flex, Tw.flex_wrap, Tw.items_center, Tw.rounded_xl, Tw.p Th.s1, Tw.gap Th.s1 ]
                    , Attr.style "background" "rgba(15, 23, 42, 0.85)"
                    ]
                    [ modeBtn "mode-solo" SoloPlay FeatherIcons.user (RI18n.singlePlayerModeLabel lang) FocusMode1P
                    , modeBtn "mode-hotseat" HotSeatTwoPlayer FeatherIcons.users (RI18n.splitScreenModeLabel lang) FocusMode2P
                    , span [ Tw.classes [ Tw.w_px, Tw.h Th.s7, Tw.mx Th.s1, Tw.self_center ], Attr.style "background" "rgba(255, 255, 255, 0.15)", Attr.attribute "aria-hidden" "true" ] []
                    , modeBtn "mode-online-2p" OnlineTwoPlayer FeatherIcons.globe (RI18n.createTwoPlayerRoomButton lang) FocusModeOnline2P
                    , modeBtn "mode-online-8p" OnlineGridSession FeatherIcons.tv (RI18n.createGridRoomButton lang) FocusModeOnline8P
                    ]
                ]
            , viewCrewVisual lang data.playMode data.roomCode
            , div
                [ Attr.attribute "data-testid" "crew-join-row"
                , Tw.classes [ Tw.flex, Tw.items_center, Tw.gap Th.s2, Tw.w_full ]
                ]
                [ input
                    [ Attr.type_ "text"
                    , Attr.placeholder (RI18n.roomCodePlaceholder lang)
                    , Attr.attribute "aria-label" (RI18n.roomCodePlaceholder lang)
                    , Attr.attribute "autocomplete" "off"
                    , Attr.attribute "data-testid" "crew-room-input"
                    , Attr.value data.roomCode
                    , onInput actions.onRoomCodeChanged
                    , Tw.classes [ Tw.flex_1, Tw.min_w Th.s0, Tw.px Th.s3, Tw.rounded_lg, Tw.text_base, Bp.sm [ Tw.text_xs ], Tw.font_mono ]
                    , Attr.style "min-height" "44px"
                    , Attr.style "background" "rgba(15, 23, 42, 0.8)"
                    , Attr.style "border" "1px solid rgba(148, 163, 184, 0.3)"
                    , Attr.style "color" Brand.legoWhite
                    ]
                    []
                , button
                    [ Attr.type_ "button"
                    , onClick actions.onOpenQrScanner
                    , Attr.title (RI18n.scanQrLabel lang)
                    , Attr.attribute "aria-label" (RI18n.scanQrLabel lang)
                    , Attr.attribute "data-testid" "crew-scan-qr"
                    , Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_center, Tw.rounded_lg, Tw.cursor_pointer, Tw.shrink_0 ]
                    , Attr.style "width" "44px"
                    , Attr.style "height" "44px"
                    , Attr.style "background" "rgba(15, 23, 42, 0.8)"
                    , Attr.style "border" "1px solid rgba(148, 163, 184, 0.3)"
                    , Attr.style "color" Brand.legoWhite
                    ]
                    [ FeatherIcons.camera |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
                , button
                    [ Attr.type_ "button"
                    , onClick (actions.onJoinMultiplayer data.roomCode)
                    , Attr.title (RI18n.networkJoinTitle lang)
                    , Attr.attribute "aria-label" (RI18n.networkJoinTitle lang)
                    , Attr.attribute "data-testid" "crew-join-button"
                    , Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_center, Tw.rounded_lg, Tw.cursor_pointer, Tw.shrink_0 ]
                    , Attr.style "width" "44px"
                    , Attr.style "height" "44px"
                    , Attr.style "background" Brand.legoYellow
                    , Attr.style "color" Brand.legoBlack
                    , Attr.style "border" "none"
                    ]
                    [ FeatherIcons.logIn |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
                ]
            , viewPlayerStatusRow data
            ]
        ]


{-| Graphic visualization of the active Racers mode (1P solo, 2P hot-seat split
screen, 2P linked online race, or 2–8P online grid), mirroring Brick Sails'
`viewCrewVisual`.
-}
viewCrewVisual : Language -> PlayMode -> String -> Html msg
viewCrewVisual language playMode roomCode =
    let
        modeKey =
            case playMode of
                SoloPlay ->
                    "solo"

                HotSeatTwoPlayer ->
                    "hotseat"

                OnlineTwoPlayer ->
                    "online-2p"

                OnlineGridSession ->
                    "online-8p"

        graticule =
            [ 64, 128, 192, 256 ]
                |> List.map
                    (\gx ->
                        Svg.line
                            [ SvgAttr.x1 (String.fromInt gx)
                            , SvgAttr.y1 "6"
                            , SvgAttr.x2 (String.fromInt gx)
                            , SvgAttr.y2 "134"
                            , SvgAttr.stroke "rgba(255,255,255,0.05)"
                            , SvgAttr.strokeWidth "0.75"
                            ]
                            []
                    )
                |> (++)
                    ([ 35, 70, 105 ]
                        |> List.map
                            (\gy ->
                                Svg.line
                                    [ SvgAttr.x1 "6"
                                    , SvgAttr.y1 (String.fromInt gy)
                                    , SvgAttr.x2 "314"
                                    , SvgAttr.y2 (String.fromInt gy)
                                    , SvgAttr.stroke "rgba(255,255,255,0.05)"
                                    , SvgAttr.strokeWidth "0.75"
                                    ]
                                    []
                            )
                    )

        screenFrame x y w h accent =
            Svg.rect
                [ SvgAttr.x (String.fromFloat x)
                , SvgAttr.y (String.fromFloat y)
                , SvgAttr.width (String.fromFloat w)
                , SvgAttr.height (String.fromFloat h)
                , SvgAttr.rx "8"
                , SvgAttr.fill "#0b243b"
                , SvgAttr.stroke accent
                , SvgAttr.strokeWidth "1.5"
                ]
                []

        miniCar cx cy scale bodyColor =
            let
                s =
                    String.fromFloat
            in
            Svg.g [ SvgAttr.transform ("translate(" ++ s cx ++ "," ++ s cy ++ ") scale(" ++ s scale ++ ")") ]
                [ Svg.rect
                    [ SvgAttr.x "-18"
                    , SvgAttr.y "-4"
                    , SvgAttr.width "36"
                    , SvgAttr.height "11"
                    , SvgAttr.rx "4"
                    , SvgAttr.fill bodyColor
                    ]
                    []
                , Svg.path
                    [ SvgAttr.d "M -10 -4 L -5 -12 L 8 -12 L 13 -4 Z"
                    , SvgAttr.fill "#e2e8f0"
                    ]
                    []
                , Svg.circle [ SvgAttr.cx "-10", SvgAttr.cy "8", SvgAttr.r "4.5", SvgAttr.fill "#0f172a", SvgAttr.stroke "#cbd5e1", SvgAttr.strokeWidth "1.5" ] []
                , Svg.circle [ SvgAttr.cx "10", SvgAttr.cy "8", SvgAttr.r "4.5", SvgAttr.fill "#0f172a", SvgAttr.stroke "#cbd5e1", SvgAttr.strokeWidth "1.5" ] []
                ]

        badge cx cy label bgColor textColor =
            Svg.g []
                [ Svg.rect
                    [ SvgAttr.x (String.fromFloat (cx - 18))
                    , SvgAttr.y (String.fromFloat (cy - 9))
                    , SvgAttr.width "36"
                    , SvgAttr.height "18"
                    , SvgAttr.rx "9"
                    , SvgAttr.fill bgColor
                    ]
                    []
                , Svg.text_
                    [ SvgAttr.x (String.fromFloat cx)
                    , SvgAttr.y (String.fromFloat (cy + 3.5))
                    , SvgAttr.textAnchor "middle"
                    , SvgAttr.fill textColor
                    , SvgAttr.fontSize "10"
                    , SvgAttr.fontWeight "800"
                    ]
                    [ Svg.text label ]
                ]

        roadLine x1 y x2 =
            Svg.line
                [ SvgAttr.x1 (String.fromFloat x1)
                , SvgAttr.y1 (String.fromFloat y)
                , SvgAttr.x2 (String.fromFloat x2)
                , SvgAttr.y2 (String.fromFloat y)
                , SvgAttr.stroke "rgba(148, 163, 184, 0.35)"
                , SvgAttr.strokeWidth "2"
                , SvgAttr.strokeDasharray "8 6"
                ]
                []

        sceneNodes =
            case playMode of
                SoloPlay ->
                    [ screenFrame 54 16 212 108 "rgba(250, 200, 10, 0.7)"
                    , roadLine 74 92 246
                    , miniCar 160 72 1.25 Brand.legoYellow
                    , badge 244 32 "1P" Brand.legoYellow Brand.legoBlack
                    ]

                HotSeatTwoPlayer ->
                    [ screenFrame 24 16 272 108 "rgba(250, 200, 10, 0.7)"
                    , roadLine 36 92 148
                    , roadLine 172 92 284
                    , Svg.line
                        [ SvgAttr.x1 "160"
                        , SvgAttr.y1 "22"
                        , SvgAttr.x2 "160"
                        , SvgAttr.y2 "118"
                        , SvgAttr.stroke "rgba(255,255,255,0.45)"
                        , SvgAttr.strokeWidth "1.5"
                        , SvgAttr.strokeDasharray "4 4"
                        ]
                        []
                    , miniCar 92 74 1.05 Brand.legoYellow
                    , miniCar 228 74 1.05 "#38bdf8"
                    , badge 52 32 "P1" Brand.legoYellow Brand.legoBlack
                    , badge 268 32 "P2" "#38bdf8" Brand.legoBlack
                    ]

                OnlineTwoPlayer ->
                    [ Svg.path
                        [ SvgAttr.d "M 122 46 Q 160 12 198 46"
                        , SvgAttr.fill "none"
                        , SvgAttr.stroke Brand.legoYellow
                        , SvgAttr.strokeWidth "1.75"
                        , SvgAttr.strokeDasharray "4 3"
                        ]
                        []
                    , Svg.circle [ SvgAttr.cx "160", SvgAttr.cy "29", SvgAttr.r "4", SvgAttr.fill Brand.legoYellow ] []
                    , screenFrame 20 26 112 94 "rgba(250, 200, 10, 0.7)"
                    , screenFrame 188 26 112 94 "rgba(56, 189, 248, 0.65)"
                    , roadLine 32 94 120
                    , roadLine 200 94 288
                    , miniCar 76 76 0.95 Brand.legoYellow
                    , miniCar 244 76 0.95 "#38bdf8"
                    , badge 160 98 "2P" Brand.legoYellow Brand.legoBlack
                    ]

                OnlineGridSession ->
                    let
                        tileCoords =
                            [ ( 24, 18, Brand.legoYellow )
                            , ( 92, 18, "#38bdf8" )
                            , ( 168, 18, "#38bdf8" )
                            , ( 236, 18, "#38bdf8" )
                            , ( 24, 78, "#38bdf8" )
                            , ( 92, 78, "#38bdf8" )
                            , ( 168, 78, "#38bdf8" )
                            , ( 236, 78, Brand.legoYellow )
                            ]

                        tile ( tx, ty, col ) =
                            Svg.g []
                                [ screenFrame tx ty 60 44 "rgba(255,255,255,0.22)"
                                , miniCar (tx + 30) (ty + 24) 0.56 col
                                ]
                    in
                    [ Svg.line
                        [ SvgAttr.x1 "54"
                        , SvgAttr.y1 "40"
                        , SvgAttr.x2 "266"
                        , SvgAttr.y2 "100"
                        , SvgAttr.stroke "rgba(250, 200, 10, 0.35)"
                        , SvgAttr.strokeWidth "1.25"
                        , SvgAttr.strokeDasharray "4 3"
                        ]
                        []
                    , Svg.line
                        [ SvgAttr.x1 "266"
                        , SvgAttr.y1 "40"
                        , SvgAttr.x2 "54"
                        , SvgAttr.y2 "100"
                        , SvgAttr.stroke "rgba(56, 189, 248, 0.35)"
                        , SvgAttr.strokeWidth "1.25"
                        , SvgAttr.strokeDasharray "4 3"
                        ]
                        []
                    ]
                        ++ List.map tile tileCoords
                        ++ [ badge 160 70 "2–8P" Brand.legoYellow Brand.legoBlack ]

        trimmedCode =
            String.trim roomCode

        roomOverlay =
            if String.isEmpty trimmedCode then
                []

            else
                [ Svg.rect
                    [ SvgAttr.x "96"
                    , SvgAttr.y "114"
                    , SvgAttr.width "128"
                    , SvgAttr.height "20"
                    , SvgAttr.rx "10"
                    , SvgAttr.fill Brand.legoYellow
                    ]
                    []
                , Svg.text_
                    [ SvgAttr.x "160"
                    , SvgAttr.y "128"
                    , SvgAttr.textAnchor "middle"
                    , SvgAttr.fill Brand.legoBlack
                    , SvgAttr.fontSize "10"
                    , SvgAttr.fontWeight "800"
                    ]
                    [ Svg.text ("→ " ++ trimmedCode) ]
                ]
    in
    Svg.svg
        [ SvgAttr.viewBox "0 0 320 140"
        , SvgAttr.width "100%"
        , SvgAttr.preserveAspectRatio "xMidYMid meet"
        , Attr.style "border-radius" "12px"
        , Attr.attribute "role" "img"
        , Attr.attribute "aria-label" (RI18n.crewVisualLabel language)
        , Attr.attribute "data-testid" "crew-mode-visual"
        , Attr.attribute "data-mode" modeKey
        ]
        (Svg.title [] [ Svg.text (RI18n.crewVisualLabel language) ]
            :: Svg.rect
                [ SvgAttr.x "0"
                , SvgAttr.y "0"
                , SvgAttr.width "320"
                , SvgAttr.height "140"
                , SvgAttr.rx "8"
                , SvgAttr.fill "#07192c"
                , SvgAttr.stroke "rgba(255,255,255,0.10)"
                , SvgAttr.strokeWidth "1"
                ]
                []
            :: graticule
            ++ sceneNodes
            ++ roomOverlay
        )


{-| A written description of the chosen gameplay combination under the racer controls.
-}
viewPlayerStatusRow : GarageViewData -> Html msg
viewPlayerStatusRow data =
    let
        lang =
            data.language

        desc =
            if not (String.isEmpty (String.trim data.roomCode)) then
                case lang of
                    Fi ->
                        "Liittymässä huoneeseen: " ++ String.trim data.roomCode

                    En ->
                        "Joining room: " ++ String.trim data.roomCode

            else
                case data.playMode of
                    SoloPlay ->
                        case lang of
                            Fi ->
                                if data.showGhost then
                                    "Yksinpeli haamuvertailulla (1 pelaaja)"

                                else
                                    "Yksinpeli (1 pelaaja)"

                            En ->
                                if data.showGhost then
                                    "Solo race with pace ghost (1 player)"

                                else
                                    "Solo race (1 player)"

                    HotSeatTwoPlayer ->
                        case lang of
                            Fi ->
                                "Jaettu ruutu (2 pelaajaa tällä laitteella)"

                            En ->
                                "Split screen (2 players on this device)"

                    OnlineTwoPlayer ->
                        case lang of
                            Fi ->
                                "2 pelaajan verkkohuone • Paina Kisaan avataksesi"

                            En ->
                                "2-player online room • Press Race to host"

                    OnlineGridSession ->
                        case lang of
                            Fi ->
                                "2–8 pelaajan verkkohuone • Paina Kisaan avataksesi"

                            En ->
                                "2–8 player online room • Press Race to host"
    in
    div
        [ Attr.attribute "data-testid" "player-status-row"
        , Tw.classes
            [ Tw.flex
            , Tw.items_center
            , Tw.justify_end
            , Tw.gap Th.s1_dot_5
            , Tw.w_full
            , Tw.pt Th.s1
            ]
        ]
        [ span
            [ Tw.classes
                [ Tw.px Th.s2
                , Tw.py Th.s1
                , Tw.text_xs
                ]
            , Attr.style "color" "#94a3b8"
            ]
            [ text desc ]
        ]


{-| Game settings card next to Track and Racers: sturdy/no-damage car toggle,
PB pace ghost toggle, sound toggle, and always-visible fullscreen toggle
(mirroring Brick Sails' `Shipyard.viewConfigSection`).
-}
viewConfigSection : GarageViewData -> GarageActions msg -> Html msg
viewConfigSection data actions =
    let
        lang =
            data.language

        fsLabel =
            if data.isFullscreen then
                RI18n.exitFullscreenLabel lang

            else
                RI18n.fullscreenLabel lang

        fsIcon =
            if data.isFullscreen then
                FeatherIcons.minimize2

            else
                FeatherIcons.maximize2

        audioLabel =
            if data.audioMuted then
                RI18n.audioMutedLabel lang

            else
                RI18n.audioUnmutedLabel lang

        audioIcon =
            if data.audioMuted then
                FeatherIcons.volumeX

            else
                FeatherIcons.volume2

        musicLabel =
            RI18n.musicLabel lang data.musicMuted

        musicIcon =
            if data.musicMuted then
                MenuIcons.musicOff

            else
                FeatherIcons.music

        ghostLabel =
            if data.showGhost then
                RI18n.ghostCarOnLabel lang

            else
                RI18n.ghostCarOffLabel lang

        ghostIcon =
            if data.showGhost then
                FeatherIcons.eye

            else
                FeatherIcons.eyeOff

        damageLabel =
            if data.noDamage then
                RI18n.noDamageLabel lang

            else
                RI18n.damageOnLabel lang

        tierLabel tier =
            case tier of
                High ->
                    RI18n.qualityHighLabel lang

                Balanced ->
                    RI18n.qualityBalancedLabel lang

                Low ->
                    RI18n.qualityLowLabel lang

        qualityModeLabel =
            case data.qualityMode of
                Auto ->
                    RI18n.qualityAutoLabel lang

                Fixed tier ->
                    tierLabel tier

        qualityBadge =
            case data.qualityMode of
                Auto ->
                    "AUTO"

                Fixed High ->
                    "HI"

                Fixed Balanced ->
                    "MID"

                Fixed Low ->
                    "LOW"

        qualityStatus =
            RI18n.qualityStatusLabel lang qualityModeLabel (tierLabel data.effectiveQuality)

        qualityFixed =
            not (Quality.isAdaptive data.qualityMode)

        statusParts =
            [ if data.noDamage then
                RI18n.noDamageLabel lang

              else
                RI18n.damageOnLabel lang
            , ghostLabel
            , qualityStatus
            , if data.audioMuted then
                RI18n.audioOffLabel lang

              else
                RI18n.audioOnLabel lang
            , if data.musicMuted then
                RI18n.musicOffLabel lang

              else
                RI18n.musicOnLabel lang
            ]
                ++ (if data.isFullscreen then
                        [ RI18n.fullscreenLabel lang ]

                    else
                        []
                   )

        statusText =
            String.join " • " statusParts

        configToggle testId msg label active icon maybeBtn target =
            let
                baseIcon =
                    icon |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
            in
            button
                ([ Attr.type_ "button"
                 , onClick msg
                 , Attr.title label
                 , Attr.attribute "aria-label" label
                 , Attr.attribute "aria-pressed" (boolText active)
                 , Attr.attribute "data-testid" testId
                 , Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_center, Tw.rounded_xl, Tw.cursor_pointer, Tw.transition_all, Tw.shrink_0 ]
                 , Attr.style "width" "44px"
                 , Attr.style "height" "44px"
                 , Attr.style "background"
                    (if active then
                        Brand.legoYellow

                     else
                        "rgba(15, 23, 42, 0.8)"
                    )
                 , Attr.style "color"
                    (if active then
                        Brand.legoBlack

                     else
                        Brand.legoWhite
                    )
                 , Attr.style "border"
                    (if active then
                        "1px solid " ++ Brand.legoYellow

                     else
                        "1px solid rgba(148, 163, 184, 0.3)"
                    )
                 ]
                    ++ focusBorderStyle (isFocusedTarget data target)
                )
                [ case maybeBtn of
                    Just btn ->
                        XboxHints.hintOrIcon data.xboxConnected btn baseIcon

                    Nothing ->
                        baseIcon
                ]
    in
    div
        [ Attr.attribute "aria-label" (RI18n.configHeading lang)
        , Attr.attribute "data-testid" "config-section"
        , Tw.classes
            [ Tw.flex
            , Tw.flex_row
            , Tw.items_stretch
            , Tw.gap Th.s3
            , Tw.p Th.s3
            , Tw.rounded_2xl
            , Tw.border
            , Tw.w_full
            , Tw.h_full
            , Bp.md [ Tw.col_span_2 ]
            , Bp.lg [ Tw.col_span_1 ]
            ]
        , Attr.style "background" "rgba(13, 34, 53, 0.95)"
        , Attr.style "border-color" "rgba(255, 255, 255, 0.1)"
        ]
        [ div
            [ Tw.classes
                [ Tw.flex
                , Tw.items_center
                , Tw.justify_center
                , Tw.select_none
                , Tw.shrink_0
                , Tw.pr Th.s3
                , Tw.border_r
                ]
            , Attr.style "border-color" "rgba(255, 255, 255, 0.1)"
            , Attr.attribute "aria-hidden" "true"
            ]
            [ span
                [ Tw.classes
                    [ Tw.text_xs
                    , Tw.font_black
                    , Tw.uppercase
                    , Tw.tracking_widest
                    ]
                , Attr.style "color" Brand.legoYellow
                , Attr.style "writing-mode" "vertical-rl"
                , Attr.style "transform" "rotate(180deg)"
                ]
                [ text (RI18n.configHeading lang) ]
            ]
        , div
            [ Tw.classes
                [ Tw.flex_1
                , Tw.flex
                , Tw.flex_col
                , Tw.justify_between
                , Tw.gap Th.s2
                , Tw.min_w Th.s0
                ]
            ]
            [ div
                [ Attr.attribute "data-testid" "config-controls-row"
                , Tw.classes [ Tw.flex, Tw.flex_wrap, Tw.items_center, Tw.gap Th.s2 ]
                ]
                [ configToggle "no-damage-toggle" actions.onToggleNoDamage damageLabel data.noDamage FeatherIcons.shield Nothing FocusNoDamage
                , configToggle "ghost-toggle" actions.onToggleShowGhost ghostLabel data.showGhost ghostIcon Nothing FocusShowGhost
                , button
                    ([ Attr.type_ "button"
                     , onClick actions.onCycleQualityMode
                     , Attr.title qualityStatus
                     , Attr.attribute "aria-label" qualityStatus
                     , Attr.attribute "aria-pressed" (boolText qualityFixed)
                     , Attr.attribute "data-testid" "quality-mode-toggle"
                     , Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_center, Tw.gap Th.s1_dot_5, Tw.px Th.s3, Tw.rounded_xl, Tw.text_xs, Tw.font_black, Tw.tracking_wide, Tw.cursor_pointer, Tw.transition_all, Tw.shrink_0 ]
                     , Attr.style "height" "44px"
                     , Attr.style "background"
                        (if qualityFixed then
                            Brand.legoYellow

                         else
                            "rgba(15, 23, 42, 0.8)"
                        )
                     , Attr.style "color"
                        (if qualityFixed then
                            Brand.legoBlack

                         else
                            Brand.legoWhite
                        )
                     , Attr.style "border"
                        (if qualityFixed then
                            "1px solid " ++ Brand.legoYellow

                         else
                            "1px solid rgba(148, 163, 184, 0.3)"
                        )
                     ]
                        ++ focusBorderStyle (isFocusedTarget data FocusQualityMode)
                    )
                    [ FeatherIcons.sliders |> FeatherIcons.withSize 16 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                    , span [] [ text qualityBadge ]
                    ]
                , configToggle "audio-toggle" actions.onToggleAudio audioLabel (not data.audioMuted) audioIcon (Just BtnView) FocusAudio
                , configToggle "music-toggle" actions.onToggleMusic musicLabel (not data.musicMuted) musicIcon Nothing FocusMusic
                , configToggle "fullscreen-toggle" actions.onToggleFullscreen fsLabel data.isFullscreen fsIcon Nothing FocusFullscreen
                ]
            , div
                [ Attr.attribute "data-testid" "config-status-row"
                , Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_end, Tw.gap Th.s1_dot_5, Tw.pt Th.s1, Tw.w_full ]
                ]
                [ span
                    [ Tw.classes [ Tw.px Th.s2, Tw.py Th.s1, Tw.text_xs ]
                    , Attr.style "color" "#94a3b8"
                    ]
                    [ text statusText ]
                ]
            ]
        ]


{-| Main menu help modal explaining car building, track selection, 2-gamepad
split screen & multiplayer, and Xbox controller shortcuts.
-}
viewHelpModal : GarageViewData -> GarageActions msg -> Html msg
viewHelpModal data actions =
    if data.helpOpen then
        let
            lang =
                data.language

            helpRow icon iconColor testId copy =
                div
                    [ Attr.attribute "data-testid" testId
                    , Tw.classes [ Tw.flex, Tw.items_center, Tw.gap Th.s2_dot_5, Tw.text_xs, Tw.p Th.s3, Tw.rounded_xl, Tw.border ]
                    , Attr.style "color" "#cbd5e1"
                    , Attr.style "background" "rgba(255, 255, 255, 0.05)"
                    , Attr.style "border-color" "rgba(255, 255, 255, 0.1)"
                    ]
                    [ span [ Attr.style "color" iconColor, Attr.style "flex-shrink" "0", Attr.style "display" "inline-flex" ]
                        [ icon |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ] ]
                    , span [] [ text copy ]
                    ]
        in
        div
            [ Tw.classes [ Tw.fixed, Tw.z_50, Tw.flex, Tw.items_center, Tw.justify_center, Tw.p Th.s2 ]
            , Attr.style "inset" "0"
            ]
            [ div
                [ Attr.attribute "data-testid" "garage-help-backdrop"
                , Attr.attribute "aria-hidden" "true"
                , onClick actions.onToggleHelp
                , Tw.classes [ Tw.absolute ]
                , Attr.style "inset" "0"
                , Attr.style "background" "rgba(0, 0, 0, 0.75)"
                ]
                []
            , div
                [ Attr.attribute "data-testid" "garage-help-panel"
                , Attr.attribute "role" "dialog"
                , Attr.attribute "aria-modal" "true"
                , Attr.attribute "aria-labelledby" "garage-help-title"
                , Attr.tabindex -1
                , Tw.classes [ Tw.relative, Tw.w_full, Tw.max_h_full, Tw.overflow_y_auto, Tw.border, Tw.rounded_3xl, Tw.p Th.s4, Tw.flex, Tw.flex_col, Tw.gap Th.s3 ]
                , Attr.style "max-width" "min(36rem, 100%)"
                , Attr.style "background" "rgba(15, 23, 42, 0.96)"
                , Attr.style "border-color" "rgba(255, 255, 255, 0.15)"
                , Attr.style "color" Brand.legoWhite
                , Attr.style "box-shadow" "0 20px 50px rgba(0, 0, 0, 0.6)"
                ]
                [ div
                    [ Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_between, Tw.border_b, Tw.pb Th.s3 ]
                    , Attr.style "border-color" "rgba(255, 255, 255, 0.1)"
                    ]
                    [ span
                        [ Attr.id "garage-help-title"
                        , Tw.classes [ Tw.text_lg, Tw.font_black, Tw.tracking_wide, Tw.flex, Tw.items_center, Tw.gap Th.s2 ]
                        ]
                        [ FeatherIcons.helpCircle |> FeatherIcons.withSize 20 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]
                        , text (RI18n.garageHelpTitle lang)
                        ]
                    , button
                        [ Attr.type_ "button"
                        , Attr.attribute "data-testid" "garage-help-close"
                        , Attr.title (RI18n.closeDialog lang)
                        , Attr.attribute "aria-label" (RI18n.closeDialog lang)
                        , onClick actions.onToggleHelp
                        , Tw.classes [ Tw.flex, Tw.items_center, Tw.justify_center, Tw.rounded_full, Tw.cursor_pointer ]
                        , Attr.style "width" "44px"
                        , Attr.style "height" "44px"
                        , Attr.style "background" "rgba(255, 255, 255, 0.1)"
                        , Attr.style "border" "none"
                        , Attr.style "color" Brand.legoWhite
                        ]
                        [ XboxHints.smallHintOrIcon data.xboxConnected BtnB (FeatherIcons.x |> FeatherIcons.withSize 18 |> FeatherIcons.toHtml [ Attr.attribute "aria-hidden" "true" ]) ]
                    ]
                , helpRow FeatherIcons.truck "#38bdf8" "garage-help-cars" (RI18n.garageHelpCars lang)
                , helpRow FeatherIcons.map "#fbbf24" "garage-help-track" (RI18n.garageHelpTrack lang)
                , helpRow FeatherIcons.users "#34d399" "garage-help-multiplayer" (RI18n.garageHelpMultiplayer lang)
                , helpRow FeatherIcons.sliders "#a78bfa" "garage-help-controls" (RI18n.garageHelpControls lang)
                , helpRow FeatherIcons.shield "#60a5fa" "garage-help-privacy" (RI18n.garageHelpPrivacy lang)
                ]
            ]

    else
        text ""


{-| Render a scannable QR Code element.
-}
viewQrCode : String -> Html msg
viewQrCode url =
    case QRCode.fromString url of
        Ok qr ->
            div
                [ Attr.style "background" "#ffffff"
                , Attr.style "padding" "12px"
                , Attr.style "border-radius" "16px"
                , Attr.style "box-shadow" "0 4px 20px rgba(0, 0, 0, 0.4)"
                , Attr.style "display" "inline-block"
                ]
                [ QRCode.toSvg
                    [ SvgAttr.width "180px"
                    , SvgAttr.height "180px"
                    ]
                    qr
                ]

        Err _ ->
            text ""


{-| Construct full or fragment room URL for QR codes.
-}
makeRoomUrl : String -> String -> String
makeRoomUrl baseUrl roomId =
    let
        cleanBase =
            if String.endsWith "/" baseUrl then
                String.dropRight 1 baseUrl

            else
                baseUrl
    in
    if String.isEmpty cleanBase then
        "#room=" ++ roomId

    else
        cleanBase ++ "/#room=" ++ roomId
