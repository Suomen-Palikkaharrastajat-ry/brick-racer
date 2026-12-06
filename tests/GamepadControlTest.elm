module GamepadControlTest exposing (suite)

{-| Unit tests for `Racer.GamepadControl`: Xbox gamepad steering, triggers,
buttons, precedence with keyboard and tilt, and discrete race actions.
-}

import Expect
import Game.Gamepad as Gamepad
import Racer.GamepadControl as GamepadControl exposing (BaseInput, RaceAction(..))
import Test exposing (Test, describe, test)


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
        ]
