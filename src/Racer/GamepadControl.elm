module Racer.GamepadControl exposing
    ( BaseInput
    , CelebrationFocus(..)
    , CelebrationOutcome(..)
    , RaceAction(..)
    , celebrationAction
    , combine
    , raceAction
    , stepCelebrationFocus
    )

{-| Combine keyboard, touch and tilt driving inputs with a connected gamepad
(`Game.Gamepad`), and map controller button edges to race actions.

Xbox Wireless Controller mapping (W3C standard):

  - Left Stick X / D-Pad Left & Right: steering
  - RT (analog) / A / D-Pad Up: aero tuck
  - LT (analog) / X / D-Pad Down: brakes
  - B / LB / RB: handbrake / drift
  - Y: respawn at last checkpoint
  - Start (Menu): restart race
  - Back (View): exit to garage when stopped (or after WebGL recovery gives up)

-}

import Game.Gamepad as Gamepad
import Racer.Types exposing (InputState)


{-| Combined keyboard, touch and tilt driving controls before gamepad input is
folded in.
-}
type alias BaseInput =
    { keySteer : Float
    , tiltSteer : Float
    , brake : Float
    , aeroTuck : Float
    , handbrake : Bool
    }


{-| Discrete race-level action triggered by a single-frame controller edge.
-}
type RaceAction
    = NoRaceAction
    | Respawn
    | Restart
    | ExitToGarage


{-| Merge `Gamepad.State` with keyboard, touch and tilt inputs into `InputState`.

Keyboard steering takes precedence over gamepad steering, which in turn takes
precedence over tilt steering. Brakes, aero tuck and handbrake combine cleanly
across input sources.

-}
combine : Gamepad.State -> BaseInput -> InputState
combine pad base =
    let
        padSteer =
            Gamepad.steer pad

        steer =
            if abs base.keySteer > 0.05 then
                base.keySteer

            else if abs padSteer > 0.01 then
                padSteer

            else
                base.tiltSteer

        padBrake =
            if pad.connected then
                max pad.lt
                    (if pad.x || pad.dpadDown then
                        1.0

                     else
                        0.0
                    )

            else
                0.0

        padTuck =
            if pad.connected then
                max pad.rt
                    (if pad.a || pad.dpadUp then
                        1.0

                     else
                        0.0
                    )

            else
                0.0

        brake =
            clamp 0.0 1.0 (max base.brake padBrake)

        aeroTuck =
            clamp 0.0 1.0 (max base.aeroTuck padTuck)

        handbrake =
            base.handbrake || (pad.connected && (pad.b || pad.lb || pad.rb))
    in
    { steer = clamp -1.0 1.0 steer
    , brake = brake
    , handbrake = handbrake
    , aeroTuck = aeroTuck
    , leanX = clamp -1.0 1.0 steer * 0.85
    }


{-| Map single-frame button edges during a race to a discrete `RaceAction`,
respecting WebGL context-loss pause and stopped-car exit gating.
-}
raceAction : { lost : Bool, gaveUp : Bool, stopped : Bool } -> Gamepad.Edges -> RaceAction
raceAction flags edges =
    if flags.lost then
        if flags.gaveUp && (edges.b || edges.back) then
            ExitToGarage

        else
            NoRaceAction

    else if edges.y then
        Respawn

    else if edges.start then
        Restart

    else if edges.back && flags.stopped then
        ExitToGarage

    else
        NoRaceAction


{-| Focusable action buttons on the post-race celebration overlay.
-}
type CelebrationFocus
    = FocusCelebRaceAgain
    | FocusCelebNewMap
    | FocusCelebBuilder
    | FocusCelebBackToMenu


{-| Discrete outcome of a gamepad input during `CelebrationPhase`.
-}
type CelebrationOutcome
    = CelebNoAction
    | CelebMoveFocus CelebrationFocus
    | CelebRaceAgain
    | CelebNewMap
    | CelebOpenBuilder
    | CelebBackToMenu


celebrationOrder : List CelebrationFocus
celebrationOrder =
    [ FocusCelebRaceAgain
    , FocusCelebNewMap
    , FocusCelebBuilder
    , FocusCelebBackToMenu
    ]


{-| Step focus horizontally across the celebration action bar, wrapping at ends.
-}
stepCelebrationFocus : Int -> CelebrationFocus -> CelebrationFocus
stepCelebrationFocus delta current =
    let
        total =
            List.length celebrationOrder

        idx =
            celebrationOrder
                |> List.indexedMap (\i item -> ( i, item ))
                |> List.filterMap
                    (\( i, item ) ->
                        if item == current then
                            Just i

                        else
                            Nothing
                    )
                |> List.head
                |> Maybe.withDefault 0

        nextIdx =
            modBy total (idx + delta)
    in
    celebrationOrder
        |> List.drop nextIdx
        |> List.head
        |> Maybe.withDefault FocusCelebRaceAgain


{-| Map gamepad button edges during the post-goal celebration overlay.

Applies a 0.4s grace period after crossing the finish line so players still
holding buttons from the race do not accidentally dismiss the end screen.

-}
celebrationAction : Float -> CelebrationFocus -> Gamepad.Edges -> CelebrationOutcome
celebrationAction timer focus edges =
    if Gamepad.navLeft edges || edges.lb then
        CelebMoveFocus (stepCelebrationFocus -1 focus)

    else if Gamepad.navRight edges || edges.rb then
        CelebMoveFocus (stepCelebrationFocus 1 focus)

    else if timer < 0.4 then
        CelebNoAction

    else if edges.a || edges.start then
        case focus of
            FocusCelebRaceAgain ->
                CelebRaceAgain

            FocusCelebNewMap ->
                CelebNewMap

            FocusCelebBuilder ->
                CelebOpenBuilder

            FocusCelebBackToMenu ->
                CelebBackToMenu

    else if edges.y then
        CelebNewMap

    else if edges.x then
        CelebOpenBuilder

    else if edges.b || edges.back then
        CelebBackToMenu

    else
        CelebNoAction
