module GraphicsLossTest exposing (suite)

{-| The race view restores its own lost WebGL context (`Racer.GraphicsLoss`)
instead of reloading the page and restarting the race from the garage. While
lost, the race waits; after `GraphicsLoss.retryMs` a fresh canvas is made, at
most `GraphicsLoss.maxRetries` times, and then the player is offered the way
back (`Pages.Race.viewGraphicsNotice`).
-}

import Expect
import Game.GraphicsLoss as GraphicsLoss exposing (Graphics)
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Pages.Race as Race
import Racer.I18n as RI18n
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


ticks : Int -> Float -> Graphics -> Graphics
ticks n ms g =
    List.foldl (\_ x -> GraphicsLoss.tick ms x) g (List.range 1 n)


{-| Every canvas, however often recreated, reports its context lost again.
-}
deadCanvas : Graphics
deadCanvas =
    List.foldl (\_ x -> ticks 5 1000 (GraphicsLoss.lost x)) GraphicsLoss.init (List.range 1 4)
        |> GraphicsLoss.lost
        |> ticks 5 1000


type Msg
    = Exit


notice : Graphics -> Query.Single Msg
notice g =
    Race.viewGraphicsNotice En g Exit |> Query.fromHtml


suite : Test
suite =
    describe "Racer.GraphicsLoss"
        [ test "no change while the graphics are fine" <|
            \_ ->
                ticks 600 16 GraphicsLoss.init |> Expect.equal GraphicsLoss.init
        , test "still lost before the timeout: no new canvas" <|
            \_ ->
                ticks 4 1000 (GraphicsLoss.lost GraphicsLoss.init)
                    |> (\g -> ( g.lost, g.generation, g.retries ))
                    |> Expect.equal ( True, 0, 0 )
        , test "after the timeout a new canvas is made and the pause ends" <|
            \_ ->
                ticks 5 1000 (GraphicsLoss.lost GraphicsLoss.init)
                    |> (\g -> ( g.lost, g.generation, g.retries ))
                    |> Expect.equal ( False, 1, 1 )
        , test "a new canvas has a new key" <|
            \_ ->
                GraphicsLoss.canvasKey "race-canvas" (ticks 5 1000 (GraphicsLoss.lost GraphicsLoss.init))
                    |> Expect.notEqual (GraphicsLoss.canvasKey "race-canvas" GraphicsLoss.init)
        , test "retries stop after the limit and the player may give up" <|
            \_ ->
                ( deadCanvas.generation, deadCanvas.retries, GraphicsLoss.gaveUp deadCanvas )
                    |> Expect.equal ( GraphicsLoss.maxRetries, GraphicsLoss.maxRetries, True )
        , test "a new canvas reporting lost again restarts the wait, keeping the retries" <|
            \_ ->
                GraphicsLoss.lost (ticks 3 1000 (ticks 5 1000 (GraphicsLoss.lost GraphicsLoss.init)))
                    |> (\g -> ( g.lostMs, g.retries, GraphicsLoss.gaveUp g ))
                    |> Expect.equal ( 0, 1, False )
        , test "after the last retry it gives up only once the final wait is over" <|
            \_ ->
                let
                    last =
                        List.foldl (\_ x -> ticks 5 1000 (GraphicsLoss.lost x)) GraphicsLoss.init (List.range 1 3)
                            |> GraphicsLoss.lost
                in
                ( GraphicsLoss.gaveUp (ticks 4 1000 last), GraphicsLoss.gaveUp (ticks 5 1000 last) )
                    |> Expect.equal ( False, True )
        , test "restore cancels the timer and makes a fresh canvas" <|
            \_ ->
                ticks 100 1000 (GraphicsLoss.restored (ticks 4 1000 (GraphicsLoss.lost GraphicsLoss.init)))
                    |> Expect.equal { lost = False, generation = 1, lostMs = 0, retries = 0 }
        , test "restore after a retry resets the retries" <|
            \_ ->
                GraphicsLoss.restored (ticks 5 1000 (GraphicsLoss.lost GraphicsLoss.init))
                    |> (\g -> ( g.lost, g.retries ))
                    |> Expect.equal ( False, 0 )
        , test "a repeated loss after giving up keeps the give-up state" <|
            \_ ->
                GraphicsLoss.lost deadCanvas |> Expect.equal deadCanvas
        , test "no notice while the graphics are fine" <|
            \_ ->
                notice GraphicsLoss.init
                    |> Query.hasNot [ Selector.attribute (Attr.attribute "data-testid" "graphics-notice") ]
        , test "while lost the notice says the graphics are being restored" <|
            \_ ->
                notice (GraphicsLoss.lost GraphicsLoss.init)
                    |> Expect.all
                        [ Query.has [ Selector.text (RI18n.graphicsRestoring En) ]
                        , Query.hasNot [ Selector.attribute (Attr.attribute "data-testid" "graphics-exit") ]
                        ]
        , test "once given up the notice says so and offers the way back" <|
            \_ ->
                notice deadCanvas
                    |> Expect.all
                        [ Query.has [ Selector.text (RI18n.graphicsFailed En) ]
                        , Query.find [ Selector.attribute (Attr.attribute "data-testid" "graphics-exit") ]
                            >> Query.has [ Selector.text (RI18n.graphicsBackToGarage En) ]
                        , Query.find [ Selector.attribute (Attr.attribute "data-testid" "graphics-exit") ]
                            >> Event.simulate Event.click
                            >> Event.expect Exit
                        ]
        ]
