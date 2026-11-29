module LastBuildTest exposing (suite)

{-| The car a page drives when it is opened without a car in its link
(`Racer.LastBuild`): the last used (newest saved) build of the car editor's
history. A car or a car editor build in the link is kept, and a room link is
joined with its URL kept.
-}

import Expect
import Game.BuildHistory as BuildHistory exposing (History)
import Game.MapParams as Map exposing (MapParams)
import Racer.Editor as Editor
import Racer.Ingest as Ingest
import Racer.LastBuild as LastBuild
import Test exposing (Test, describe, test)


{-| The first and second starter bases with their build links.
-}
starters : ( ( Editor.Base, String ), ( Editor.Base, String ) )
starters =
    case Editor.bases of
        first :: second :: _ ->
            ( ( first, Ingest.encodeBuildLink first.document ), ( second, Ingest.encodeBuildLink second.document ) )

        _ ->
            Debug.todo "two starter bases"


{-| A history saved oldest first, so the last one given is the newest.
-}
historyWith : List ( Editor.Base, String ) -> History
historyWith builds =
    builds
        |> List.indexedMap Tuple.pair
        |> List.foldl
            (\( i, ( base, code ) ) history ->
                BuildHistory.record { code = code, base = base.id, parts = 1, savedAt = i, session = i } history
            )
            BuildHistory.empty


farmland : MapParams
farmland =
    { biome = Map.Farmland, season = Map.Summer, weather = Map.Clear, seed = 7 }


awaits : String -> Bool
awaits hash =
    LastBuild.awaits { hash = hash, hasBytes = False }


suite : Test
suite =
    describe "Racer.LastBuild"
        [ describe "awaits"
            [ test "a page opened without a hash waits for its last build" <|
                \_ -> awaits "" |> Expect.equal True
            , test "a link with only a map waits for its last build" <|
                \_ -> awaits ("#map=" ++ Map.toCode farmland) |> Expect.equal True
            , test "a car in the link is kept" <|
                \_ ->
                    let
                        ( ( first, _ ), _ ) =
                            starters
                    in
                    awaits (Ingest.encodeRaceHash farmland first.document) |> Expect.equal False
            , test "a car editor build in the link is kept" <|
                \_ ->
                    let
                        ( ( first, _ ), _ ) =
                            starters
                    in
                    awaits (Ingest.encodeGarageHash farmland first.document) |> Expect.equal False
            , test "a room link is joined, its URL not replaced by the last build" <|
                \_ -> awaits "#room=ABCD" |> Expect.equal False
            , test "a car decoded by the page script is kept" <|
                \_ -> LastBuild.awaits { hash = "", hasBytes = True } |> Expect.equal False
            ]
        , describe "pick"
            [ test "the newest saved build is driven" <|
                \_ ->
                    let
                        ( ( first, firstCode ), ( second, secondCode ) ) =
                            starters
                    in
                    LastBuild.pick (historyWith [ ( first, firstCode ), ( second, secondCode ) ])
                        |> Maybe.map (\b -> ( Ingest.encodeBuildLink b.document, Maybe.map .id b.base ))
                        |> Expect.equal (Just ( secondCode, Just second.id ))
            , test "without a saved build the garage car stays" <|
                \_ -> LastBuild.pick BuildHistory.empty |> Expect.equal Nothing
            , test "an unreadable saved build is not driven" <|
                \_ ->
                    let
                        ( ( first, _ ), _ ) =
                            starters
                    in
                    LastBuild.pick (historyWith [ ( first, "#b/not-a-build" ) ])
                        |> Expect.equal Nothing
            ]
        ]
