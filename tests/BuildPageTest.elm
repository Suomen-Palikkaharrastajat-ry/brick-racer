module BuildPageTest exposing (suite)

{-| The car editor screen (`Pages.Build`) keeps the base in one piece: with
the base selected, the keys and buttons that would ungroup, delete, cut,
duplicate or regroup it leave the build as it was, while parts added from the
dock can still be turned and deleted.
-}

import Browser.Dom as Dom
import Expect
import Game.BuilderCamera as BuilderCamera
import Html.Attributes as Attr
import I18n exposing (Language(..))
import LDraw.Document as Document exposing (Document)
import Main
import Math.Matrix4 as Mat4
import Pages.Build as Build exposing (Msg(..))
import Racer.Editor as Editor exposing (Base)
import Studio.Core as Core
import Studio.Health as Health
import Studio.Shortcuts exposing (TurnDirection(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Viewport


suite : Test
suite =
    describe "Car editor screen"
        (List.map baseTest Editor.bases
            ++ [ test "custom document without starter base opens and can be edited" <|
                    \_ ->
                        let
                            doc =
                                Document.parse "0 Name: Custom\n1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat\n"

                            opened =
                                Build.init
                                    { ldrawBase = ""
                                    , ldrawFallbackBase = ""
                                    , supportsPointerEvents = True
                                    , language = En
                                    , width = 390
                                    , height = 844
                                    }
                                    Nothing
                                    doc
                                    |> Tuple.first

                            added =
                                step (AddPart "3001.dat") opened
                        in
                        Expect.equal (partCount doc + 1) (partCount (Build.document added))
               , test "TipForward button renders in toolbar and pitches the selected brick" <|
                    \_ ->
                        let
                            doc =
                                Document.parse "0 Name: Custom\n1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat\n"

                            opened =
                                Build.init
                                    { ldrawBase = ""
                                    , ldrawFallbackBase = ""
                                    , supportsPointerEvents = True
                                    , language = En
                                    , width = 360
                                    , height = 800
                                    }
                                    Nothing
                                    doc
                                    |> Tuple.first

                            added =
                                step (AddPart "3001.dat") opened

                            tipped =
                                step (Turn TipForward) added
                        in
                        Expect.all
                            [ \_ ->
                                Build.view added
                                    |> Query.fromHtml
                                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "tip-forward-button") ]
                                    |> Event.simulate Event.click
                                    |> Event.expect (Turn TipForward)
                            , \_ ->
                                Expect.notEqual
                                    (placementMatrices (Build.document added))
                                    (placementMatrices (Build.document tipped))
                            ]
                            ()
               , test "narrow portrait phone stacks colours above parts and keeps Duplicate/Paste reachable" <|
                    \_ ->
                        let
                            doc =
                                Document.parse "0 Name: Custom\n1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat\n"

                            portrait =
                                Build.init
                                    { ldrawBase = ""
                                    , ldrawFallbackBase = ""
                                    , supportsPointerEvents = True
                                    , language = En
                                    , width = 360
                                    , height = 800
                                    }
                                    Nothing
                                    doc
                                    |> Tuple.first

                            landscape =
                                Build.resize 800 400 portrait |> Tuple.first

                            portraitHtml =
                                Query.fromHtml (Build.view portrait)

                            landscapeHtml =
                                Query.fromHtml (Build.view landscape)
                        in
                        Expect.all
                            [ \_ ->
                                portraitHtml
                                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "palette-row") ]
                                    |> Query.has [ Selector.attribute (Attr.attribute "data-layout" "stacked") ]
                            , \_ ->
                                portraitHtml
                                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "modelling-toolbar") ]
                                    |> Query.has
                                        [ Selector.attribute (Attr.attribute "aria-label" "Duplicate")
                                        , Selector.attribute (Attr.attribute "aria-label" "Paste")
                                        , Selector.attribute (Attr.attribute "data-testid" "tidy-up-button")
                                        ]
                            , \_ ->
                                landscapeHtml
                                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "palette-row") ]
                                    |> Query.has [ Selector.attribute (Attr.attribute "data-layout" "inline") ]
                            ]
                            ()
               , test "Copy and Paste render on narrow mobile and CopySelected populates clipboard" <|
                    \_ ->
                        let
                            doc =
                                Document.parse "0 Name: Custom\n1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat\n"

                            opened =
                                Build.init
                                    { ldrawBase = ""
                                    , ldrawFallbackBase = ""
                                    , supportsPointerEvents = True
                                    , language = Fi
                                    , width = 360
                                    , height = 800
                                    }
                                    Nothing
                                    doc
                                    |> Tuple.first

                            added =
                                step (AddPart "3001.dat") opened

                            copied =
                                step CopySelected added

                            toolbar =
                                Build.view added
                                    |> Query.fromHtml
                                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "modelling-toolbar") ]
                        in
                        Expect.all
                            [ \_ ->
                                toolbar
                                    |> Query.find [ Selector.attribute (Attr.attribute "data-testid" "copy-part-button") ]
                                    |> Event.simulate Event.click
                                    |> Event.expect CopySelected
                            , \_ ->
                                toolbar
                                    |> Query.has
                                        [ Selector.attribute (Attr.attribute "data-testid" "copy-part-button")
                                        , Selector.attribute (Attr.attribute "aria-label" "Liitä")
                                        ]
                            , \_ -> Expect.equal False (Core.hasClipboard added.studio)
                            , \_ -> Expect.equal True (Core.hasClipboard copied.studio)
                            ]
                            ()
               , test "camera globe toggle opens and closes the floating overlay" <|
                    \_ ->
                        let
                            doc =
                                Document.parse "0 Name: Custom\n1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat\n"

                            closed =
                                Build.init
                                    { ldrawBase = ""
                                    , ldrawFallbackBase = ""
                                    , supportsPointerEvents = True
                                    , language = En
                                    , width = 390
                                    , height = 844
                                    }
                                    Nothing
                                    doc
                                    |> Tuple.first

                            opened =
                                step ToggleCameraGlobe closed

                            closedAgain =
                                step CloseCameraGlobe opened
                        in
                        Expect.all
                            [ \_ -> Expect.equal False (BuilderCamera.isOpen closed.cameraGlobe)
                            , \_ -> Expect.equal True (BuilderCamera.isOpen opened.cameraGlobe)
                            , \_ ->
                                Query.fromHtml (Build.view opened)
                                    |> Query.has
                                        [ Selector.attribute (Attr.attribute "data-testid" "camera-globe-toggle")
                                        , Selector.attribute (Attr.attribute "data-testid" "camera-globe-overlay")
                                        ]
                            , \_ -> Expect.equal False (BuilderCamera.isOpen closedAgain.cameraGlobe)
                            , \_ ->
                                Query.fromHtml (Build.view closedAgain)
                                    |> Query.findAll [ Selector.attribute (Attr.attribute "data-testid" "camera-globe-overlay") ]
                                    |> Query.count (Expect.equal 0)
                            ]
                            ()
               , test "GotDomViewport and ViewportResized resize BuildPage to match window viewport" <|
                    \_ ->
                        let
                            garageFlags : Main.Flags
                            garageFlags =
                                { ldrawBase = ""
                                , ldrawFallbackBase = ""
                                , indicesBase = ""
                                , initialHash = "#garage"
                                , initialBytes = Nothing
                                , predecodedInitialBytes = Nothing
                                , coarsePointer = True
                                , language = "en"
                                , savedAudioMuted = False
                                , savedLeaderboardJson = ""
                                , baseUrl = "https://pienajot.palikkaharrastajat.fi/"
                                , supportsPointerEvents = True
                                }

                            viewportOf : Float -> Float -> Dom.Viewport
                            viewportOf w h =
                                { scene = { width = w, height = h }
                                , viewport = { x = 0, y = 0, width = w, height = h }
                                }

                            opened =
                                Main.init garageFlags |> Tuple.first

                            afterDomViewport =
                                Main.update (Main.GotDomViewport (viewportOf 390 844)) opened |> Tuple.first

                            afterResize =
                                Main.update (Main.ViewportResized { width = 844, height = 390 }) afterDomViewport |> Tuple.first

                            pageSize : Main.Model -> Maybe ( Int, Int )
                            pageSize m =
                                case m.page of
                                    Main.BuildPage build ->
                                        Just ( build.width, build.height )

                                    _ ->
                                        Nothing
                        in
                        Expect.all
                            [ \_ -> Expect.equal ( 390, 844 ) ( afterDomViewport.viewportWidth, afterDomViewport.viewportHeight )
                            , \_ -> Expect.equal (Just ( 390, 844 )) (pageSize afterDomViewport)
                            , \_ -> Expect.equal ( 844, 390 ) ( afterResize.viewportWidth, afterResize.viewportHeight )
                            , \_ -> Expect.equal (Just ( 844, 390 )) (pageSize afterResize)
                            ]
                            ()
               , test "TidyUp preserves starter base integrity when a fix targets a locked base" <|
                    \_ ->
                        case Editor.bases of
                            base :: _ ->
                                let
                                    opened =
                                        Build.init
                                            { ldrawBase = ""
                                            , ldrawFallbackBase = ""
                                            , supportsPointerEvents = True
                                            , language = En
                                            , width = 390
                                            , height = 844
                                            }
                                            (Just base)
                                            base.document
                                            |> Tuple.first

                                    basePlacement =
                                        Document.mainPlacements base.document |> List.head

                                    withFakeBaseFix =
                                        case basePlacement of
                                            Just p ->
                                                { opened
                                                    | tidyFixes =
                                                        [ { placement = p.id
                                                          , from = p.matrix
                                                          , to = Mat4.makeTranslate3 20 0 0
                                                          , reason = Health.SnapToStud
                                                          }
                                                        ]
                                                }

                                            Nothing ->
                                                opened

                                    afterTidy =
                                        step TidyUp withFakeBaseFix

                                    cleanTidy =
                                        step TidyUp opened
                                in
                                Expect.all
                                    [ \_ -> Expect.equal True (Editor.baseIntact base (Build.document afterTidy))
                                    , \_ -> Expect.equal (placementMatrices base.document) (placementMatrices (Build.document afterTidy))
                                    , \_ -> Expect.notEqual Nothing cleanTidy.notice
                                    ]
                                    ()

                            [] ->
                                Expect.fail "expected at least one starter base"
               ]
        )


baseTest : Base -> Test
baseTest base =
    let
        opened =
            Build.init
                { ldrawBase = ""
                , ldrawFallbackBase = ""
                , supportsPointerEvents = True
                , language = En
                , width = 390
                , height = 844
                }
                (Just base)
                base.document
                |> Tuple.first

        baseId =
            Document.mainPlacements base.document |> List.map .id |> List.head |> Maybe.withDefault -1

        withBaseSelected =
            step (StudioMsg (Core.SelectOnly baseId)) opened

        attempts =
            [ ( "Ctrl+Shift+G ungroups", key "G" True True )
            , ( "Delete", key "Delete" False False )
            , ( "Backspace", key "Backspace" False False )
            , ( "Ctrl+X cuts", key "x" False True )
            , ( "Ctrl+D duplicates", key "d" False True )
            , ( "Ctrl+G regroups", key "g" False True )
            , ( "the delete button", DeleteSelected )
            ]
    in
    describe base.id
        (List.map
            (\( label, msg ) ->
                test (label ++ " leaves the base in one piece") <|
                    \_ ->
                        let
                            after =
                                Build.document (step msg withBaseSelected)
                        in
                        Expect.all
                            [ \d -> Expect.equal True (Editor.baseIntact base d)
                            , \d -> Expect.equal (partCount base.document) (partCount d)
                            ]
                            after
            )
            attempts
            ++ [ test "the studio alone would ungroup it (so the checks above mean something)" <|
                    \_ ->
                        case key "G" True True of
                            StudioMsg studioMsg ->
                                let
                                    ( studio, _, _ ) =
                                        Core.update studioMsg withBaseSelected.studio
                                in
                                Expect.equal False (Editor.baseIntact base (Core.getDocument studio))

                            _ ->
                                Expect.fail "not a studio message"
               , test "added parts can be turned and deleted" <|
                    \_ ->
                        let
                            added =
                                opened |> step (AddPart "3001.dat") |> step (AddPart "3039.dat")

                            turned =
                                step (Turn TurnLeft) added

                            deleted =
                                step DeleteSelected turned
                        in
                        Expect.all
                            [ \_ -> Expect.equal (partCount base.document + 2) (partCount (Build.document added))
                            , \_ -> Expect.notEqual (Build.document added |> placementMatrices) (Build.document turned |> placementMatrices)
                            , \_ -> Expect.equal (partCount base.document + 1) (partCount (Build.document deleted))
                            , \_ -> Expect.equal True (Editor.baseIntact base (Build.document deleted))
                            ]
                            ()
               , test "picking a colour recolours the selected part" <|
                    \_ ->
                        let
                            added =
                                opened |> step (AddPart "3001.dat") |> step (PickColour 14)

                            colours =
                                Document.mainPlacements (Build.document added) |> List.map .color
                        in
                        Expect.equal True (List.member 14 colours)
               , test "toggling base lock unlocks and explodes base grouping into individual placements" <|
                    \_ ->
                        let
                            unlocked =
                                step ToggleBaseLock opened

                            doc =
                                Build.document unlocked
                        in
                        Expect.all
                            [ \_ -> Expect.equal False unlocked.baseLocked
                            , \_ -> Expect.equal False (List.any (Editor.isBasePlacement base) (Document.mainPlacements doc))
                            , \_ -> Expect.equal base.partCount (List.length (Document.mainPlacements doc))
                            ]
                            ()
               ]
        )


step : Msg -> Build.Model -> Build.Model
step msg model =
    let
        ( next, _, _ ) =
            Build.update msg model
    in
    next


key : String -> Bool -> Bool -> Msg
key k shift ctrl =
    StudioMsg
        (Core.ViewportMsg
            (Viewport.KeyPressed
                { key = k
                , shift = shift
                , ctrl = ctrl
                , meta = False
                , alt = False
                , repeat = False
                , targetTag = "BODY"
                , targetEditable = False
                , targetRole = ""
                }
            )
        )


partCount : Document -> Int
partCount doc =
    List.length (Document.flattenedPlacements doc)


placementMatrices : Document -> List String
placementMatrices doc =
    Document.mainPlacements doc |> List.map (\p -> Debug.toString p.matrix)
