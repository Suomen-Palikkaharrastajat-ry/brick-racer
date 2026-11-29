module Racer.LastBuild exposing (LastBuild, awaits, pick)

{-| The car a page drives when it is opened without a car in its link: the
last used (newest saved) build of the car editor's history
(`Game.BuildHistory`), once the history arrives at start-up
(`Main.BuildHistoryLoaded`). A car in the link is never replaced, and a room
link is joined with its URL kept.
-}

import Game.BuildHistory as BuildHistory exposing (History)
import LDraw.Document exposing (Document)
import Racer.Editor as Editor
import Racer.Ingest as Ingest


{-| A saved build to drive: its document and the starter base it stands on.
-}
type alias LastBuild =
    { document : Document
    , base : Maybe Editor.Base
    }


{-| Whether a page opened with this URL hash (and, when `hasBytes`, a build
decoded by the page script) waits for its last used build: only when the link
holds no car, no car editor build and no room.
-}
awaits : { hash : String, hasBytes : Bool } -> Bool
awaits { hash, hasBytes } =
    let
        trimmed =
            String.trim hash

        parsed =
            Ingest.parseHash trimmed

        hasCar =
            not (String.isEmpty (String.replace "#" "" trimmed))
                && (parsed.base64Payload /= Nothing || parsed.hasModelParam)
    in
    not hasBytes
        && not (String.contains "room=" (String.toLower trimmed))
        && not parsed.isGarage
        && not hasCar


{-| The newest saved build, when there is one and it can be read.
-}
pick : History -> Maybe LastBuild
pick history =
    BuildHistory.latest history
        |> Maybe.andThen
            (\entry ->
                Ingest.decodeRaceInput Nothing entry.code
                    |> Result.toMaybe
                    |> Maybe.map
                        (\decoded ->
                            { document = decoded.document
                            , base =
                                case List.filter (\b -> b.id == entry.base) Editor.bases of
                                    base :: _ ->
                                        Just base

                                    [] ->
                                        Editor.baseOf decoded.document
                            }
                        )
            )
