module Racer.GraphicsLoss exposing
    ( Graphics
    , init, lost, restored, tick
    , gaveUp, canvasKey
    , retryMs, maxRetries
    )

{-| The race view's WebGL context, as the race view restores it itself
(the canvas is marked `data-webgl-recovery="self"`, so `webgl-recovery.js`
does not reload the page and restart the race from the garage).

While the context is `lost`, the race waits (`Main` skips its frames and the
player's driving inputs) and the HUD says the graphics are being restored.
On `restored`, or after `retryMs` of waiting (at most `maxRetries` times),
`generation` moves on: the canvases are keyed by it (`canvasKey`), so Elm
draws on a fresh canvas that uploads every mesh again. A dead fresh canvas
reports its context lost again. Once the retries are used up, `gaveUp`
offers the way back to the garage.

The same bookkeeping as Brick Sails' voyage (`Pages.Sail`).

@docs Graphics
@docs init, lost, restored, tick
@docs gaveUp, canvasKey
@docs retryMs, maxRetries

-}


{-| Whether the context is `lost`, the canvas `generation`, the time (ms)
it has been lost since the last fresh canvas (`lostMs`), and the fresh
canvases made for it (`retries`).
-}
type alias Graphics =
    { lost : Bool, generation : Int, lostMs : Float, retries : Int }


{-| A race's first canvas, its context fine.
-}
init : Graphics
init =
    { lost = False, generation = 0, lostMs = 0, retries = 0 }


{-| How long (ms) the context may stay lost before the canvas is recreated.
-}
retryMs : Float
retryMs =
    5000


{-| How many times the canvas is recreated before giving up.
-}
maxRetries : Int
maxRetries =
    3


{-| The context stayed lost through every retry.
-}
gaveUp : Graphics -> Bool
gaveUp g =
    g.lost && g.retries >= maxRetries && g.lostMs >= retryMs


{-| The canvas reported its context lost (`webglcontextlost`): the wait
starts again, keeping the retries made so far. Once given up, it stays so.
-}
lost : Graphics -> Graphics
lost g =
    if gaveUp g then
        g

    else
        { g | lost = True, lostMs = 0 }


{-| The browser restored the context (`webglcontextrestored`). The old
canvas's shaders and buffers died with its context: a new generation makes
Elm draw on a fresh canvas, and the retries start over.
-}
restored : Graphics -> Graphics
restored g =
    { lost = False, generation = g.generation + 1, lostMs = 0, retries = 0 }


{-| Lost-time bookkeeping for one animation frame (ms): nothing while the
graphics are fine; otherwise count up, and at the timeout recreate the
canvas (a new `generation`, no longer `lost`) unless the retries are used
up, when the count just stays at the timeout.
-}
tick : Float -> Graphics -> Graphics
tick dtMs g =
    if not g.lost || gaveUp g then
        g

    else if g.lostMs + dtMs < retryMs then
        { g | lostMs = g.lostMs + dtMs }

    else if g.retries < maxRetries then
        { g | generation = g.generation + 1, retries = g.retries + 1, lostMs = 0, lost = False }

    else
        { g | lostMs = retryMs }


{-| The `Html.Keyed` key of the race view's canvas: a new one for each
generation.
-}
canvasKey : Graphics -> String
canvasKey g =
    "race-canvas-" ++ String.fromInt g.generation
