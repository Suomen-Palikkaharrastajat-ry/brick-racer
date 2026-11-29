module SafeModeTest exposing (suite)

{-| The safe mode after a crash (`Racer.SafeMode`): when `main.js` finds that
the previous page did not end normally (`crash-guard.js`) it sends
`Ports.safeModeChanged`, and the race view's canvas is drawn at
`SafeMode.canvasScale` per side. Without it the canvas is drawn at full size.
-}

import Expect
import Racer.SafeMode as SafeMode
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Racer.SafeMode"
        [ test "a normal start draws at full size" <|
            \_ ->
                SafeMode.canvasSide False 1000 |> Expect.equal 1000
        , test "after a crash the canvas is drawn smaller" <|
            \_ ->
                SafeMode.canvasSide True 1000 |> Expect.equal (round (1000 * SafeMode.canvasScale))
        , test "the smaller canvas keeps the screen's shape" <|
            \_ ->
                ( SafeMode.canvasSide True 1280, SafeMode.canvasSide True 720 )
                    |> (\( w, h ) -> toFloat w / toFloat h)
                    |> Expect.within (Expect.Absolute 0.01) (1280 / 720)
        , test "it frees about half the pixels" <|
            \_ ->
                (SafeMode.canvasScale * SafeMode.canvasScale)
                    |> Expect.all [ Expect.atLeast 0.4, Expect.atMost 0.6 ]
        , test "a canvas side is never below one pixel" <|
            \_ ->
                SafeMode.canvasSide True 1 |> Expect.equal 1
        ]
