module MoveModeTest exposing (suite)

{-| The car editor's movement mode: two quick taps on a selected brick
(`TapTimed`) open it, slow taps do not, the locked starter base never opens
it, `MoveSelected` moves the selected bricks one `StepSize` step as one undoable
edit, and `SetStepSize` picks the step.
-}

import Expect
import Html.Attributes as Attr
import I18n
import LDraw.Document as Document
import Math.Matrix4 as Mat4
import Pages.Build as Build exposing (Msg(..))
import Racer.Editor as Editor exposing (Base)
import Set
import Studio.Core as Core
import Studio.Shortcuts as StudioShortcuts
import Studio.Step exposing (StepSize(..))
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Time


suite : Test
suite =
    case Editor.bases of
        base :: _ ->
            tests base

        [] ->
            test "there is a starter base" <| \_ -> Expect.fail "no starter bases"


tests : Base -> Test
tests base =
    let
        opened =
            open base

        baseId =
            Document.mainPlacements base.document |> List.map .id |> List.head |> Maybe.withDefault -1

        added =
            opened |> step (AddPart "3001.dat") |> step (AddPart "3001.dat")

        brickIds =
            Document.mainPlacements (Build.document added)
                |> List.filter (\p -> p.part == "3001.dat")
                |> List.map .id

        oneBrick =
            step (StudioMsg (Core.Select (Set.fromList (List.take 1 (List.sort brickIds))))) added

        baseSelected =
            step (StudioMsg (Core.Select (Set.singleton baseId))) opened

        tapTwice first second model =
            model
                |> step (TapTimed (Time.millisToPosix first))
                |> step (TapTimed (Time.millisToPosix second))
    in
    describe "Car editor movement mode"
        [ test "two quick taps on a selected brick open the mode" <|
            \_ ->
                (tapTwice 1000 1300 oneBrick).moveMode
                    |> Expect.equal (Just oneBrick.studio.selection)
        , test "a double-tap on a different selection does not open the mode" <|
            \_ ->
                let
                    otherId =
                        brickIds
                            |> List.sort
                            |> List.filter (\id -> not (Set.member id (selectedIds oneBrick)))
                            |> List.head
                            |> Maybe.withDefault -1

                    switched =
                        oneBrick
                            |> step (TapTimed (Time.millisToPosix 1000))
                            |> step (StudioMsg (Core.Select (Set.singleton otherId)))
                            |> step (TapTimed (Time.millisToPosix 1200))
                in
                switched.moveMode
                    |> Expect.equal Nothing
        , test "two slow taps do not open the mode" <|
            \_ ->
                (tapTwice 1000 2000 oneBrick).moveMode
                    |> Expect.equal Nothing
        , test "a double-tap with nothing selected does not open the mode" <|
            \_ ->
                (tapTwice 1000 1200 (step (StudioMsg (Core.Select Set.empty)) added)).moveMode
                    |> Expect.equal Nothing
        , test "the locked starter base does not open the mode" <|
            \_ ->
                (tapTwice 1000 1200 baseSelected).moveMode
                    |> Expect.equal Nothing
        , test "MoveSelected Up changes the build and one Undo restores it" <|
            \_ ->
                let
                    moved =
                        oneBrick |> step OpenMoveMode |> step (MoveSelected StudioShortcuts.Up)
                in
                Expect.all
                    [ \m -> Expect.notEqual (Build.document oneBrick) (Build.document m)
                    , \m -> Expect.equal (Build.document oneBrick) (Build.document (step Undo m))
                    ]
                    moved
        , test "the locked starter base does not move in the mode" <|
            \_ ->
                let
                    moved =
                        baseSelected |> step OpenMoveMode |> step (MoveSelected StudioShortcuts.Left)
                in
                Expect.all
                    [ \m -> Expect.equal Nothing m.moveMode
                    , \m -> Expect.equal (Build.document baseSelected) (Build.document m)
                    ]
                    moved
        , test "closing the mode resets the step and leaves fine mode" <|
            \_ ->
                let
                    closed =
                        oneBrick |> step OpenMoveMode |> step (SetStepSize Bit) |> step CloseMoveMode
                in
                Expect.equal ( Stud, False ) ( closed.stepSize, Core.fineMove closed.studio )
        , test "the step size sets how far a move goes" <|
            \_ ->
                Expect.equal
                    [ 24, 8, 1 ]
                    [ moveUpBy Stud oneBrick, moveUpBy HalfStud oneBrick, moveUpBy Bit oneBrick ]
        , test "narrow phone renders 2-row movement toolbar with Undo, Redo, step sizes, and Done" <|
            \_ ->
                let
                    narrowMove =
                        oneBrick
                            |> Build.resize 360 800
                            |> Tuple.first
                            |> step OpenMoveMode

                    toolbar =
                        Build.view narrowMove
                            |> Query.fromHtml
                            |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "movement-toolbar") ]
                in
                Expect.all
                    [ \_ -> Query.has [ Selector.style "flex-direction" "column" ] toolbar
                    , \_ -> Query.has [ Selector.attribute (Attr.attribute "aria-label" "Undo") ] toolbar
                    , \_ -> Query.has [ Selector.attribute (Attr.attribute "aria-label" "Redo") ] toolbar
                    , \_ -> Query.has [ Selector.attribute (Attr.attribute "aria-label" "Done") ] toolbar
                    , \_ -> Query.has [ Selector.text "1", Selector.text "½", Selector.text "Bit" ] toolbar
                    ]
                    ()
        ]


{-| The height change of the selected brick after one move up in `size`, in
whole LDU.
-}
moveUpBy : StepSize -> Build.Model -> Int
moveUpBy size model =
    let
        before =
            heightOfSelected model

        after =
            model
                |> step OpenMoveMode
                |> step (SetStepSize size)
                |> step (MoveSelected StudioShortcuts.Up)
                |> heightOfSelected
    in
    round (before - after)


selectedIds : Build.Model -> Set.Set Int
selectedIds model =
    model.studio.selection


heightOfSelected : Build.Model -> Float
heightOfSelected model =
    Document.mainPlacements (Build.document model)
        |> List.filter (\p -> p.part == "3001.dat")
        |> List.sortBy .id
        |> List.head
        |> Maybe.map (\p -> (Mat4.toRecord p.matrix).m24)
        |> Maybe.withDefault 0


open : Base -> Build.Model
open base =
    Build.init
        { ldrawBase = ""
        , ldrawFallbackBase = ""
        , supportsPointerEvents = True
        , language = I18n.En
        , width = 390
        , height = 844
        }
        (Just base)
        base.document
        |> Tuple.first


step : Msg -> Build.Model -> Build.Model
step msg model =
    let
        ( next, _, _ ) =
            Build.update msg model
    in
    next
