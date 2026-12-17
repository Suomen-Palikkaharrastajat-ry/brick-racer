module Racer.Connection exposing (fromPort, needsClock)

{-| The connection of a resilient multiplayer room (`Game.Multiplayer.Connection`,
from the `multiplayerConnectionChanged` port) as Brick Racer keeps it: the
banner over the race and the garage reads it, and a clock ticks while it
counts down to a deadline.
-}

import Game.Multiplayer as Multiplayer exposing (Connection)
import Json.Decode as Decode


{-| The connection a `multiplayerConnectionChanged` payload tells of (missing
fields take their defaults); a payload that cannot be read keeps `current`.
-}
fromPort : Decode.Value -> Connection -> Connection
fromPort raw current =
    case Decode.decodeValue Multiplayer.decodeConnection raw of
        Ok connection ->
            connection

        Err _ ->
            current


{-| Whether the banner counts down (the host lost, or a takeover under way
with a deadline), so the page needs the time now.
-}
needsClock : Connection -> Bool
needsClock connection =
    connection.deadlineMs /= Nothing
