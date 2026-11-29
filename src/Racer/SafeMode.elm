module Racer.SafeMode exposing (canvasScale, canvasSide)

{-| The safe mode after a crash: when `main.js` finds that the previous page
did not end normally (`crash-guard.js`: iOS killed it, most likely for memory,
and reloaded it), it sends `Ports.safeModeChanged`, and this load draws the
race view's 3D canvas at `canvasScale` per side. The canvas is still stretched
to the full screen in CSS, so only its resolution (and the GPU memory of its
colour and depth buffers) drops, to about half. One load only.

@docs canvasScale, canvasSide

-}


{-| The canvas scale (per side) in the safe mode: about half the pixels of
the full size.
-}
canvasScale : Float
canvasScale =
    0.7


{-| A canvas side (CSS pixels) to draw at: the side itself normally, scaled
by `canvasScale` in the safe mode, at least 1 pixel.
-}
canvasSide : Bool -> Int -> Int
canvasSide safeMode side =
    if safeMode then
        max 1 (round (toFloat side * canvasScale))

    else
        side
