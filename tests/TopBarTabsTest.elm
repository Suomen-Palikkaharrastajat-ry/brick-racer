module TopBarTabsTest exposing (suite)

{-| The car editor's top-bar tab row scrolls sideways only. The shared theme
moves a pressed button down 1 px (`button:active` in `theme.css`), which would
make the 40 px row overflow vertically and show a vertical scrollbar while a
tab is held, unless the row clips its vertical overflow.
-}

import Html.Attributes
import I18n
import LDraw.Document as Document
import Pages.Build as Build
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    describe "Car editor top-bar tabs"
        [ test "the tab row scrolls sideways but never vertically" <|
            \_ ->
                Build.init
                    { ldrawBase = ""
                    , ldrawFallbackBase = ""
                    , supportsPointerEvents = True
                    , language = I18n.En
                    , width = 390
                    , height = 844
                    }
                    Nothing
                    (Document.parse "0 Name: Custom\n1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat\n")
                    |> Tuple.first
                    |> Build.view
                    |> Query.fromHtml
                    |> Query.find [ Selector.attribute (Html.Attributes.attribute "data-testid" "topbar-tabs") ]
                    |> Query.has
                        [ Selector.style "overflow-x" "auto"
                        , Selector.style "overflow-y" "hidden"
                        ]
        ]
