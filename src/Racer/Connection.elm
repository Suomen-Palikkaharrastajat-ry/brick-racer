module Racer.Connection exposing
    ( PadAction(..)
    , clockStarts
    , forBanner
    , fromPort
    , needsClock
    , padAction
    )

{-| The connection of a resilient multiplayer room (`Game.Multiplayer.Connection`,
from the `multiplayerConnectionChanged` port) as Brick Racer keeps it: the
banner over the race and the garage reads it, a clock ticks while it counts
down to a deadline, and a controller can press its buttons.
-}

import Game.Gamepad as Gamepad
import Game.Multiplayer as Multiplayer exposing (Connection, ConnectionState(..))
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


{-| Whether the page must read the time at once on going from `previous` to
`next`: the countdown has just begun, or the page has never read the time
(`nowMs` 0). The 250 ms tick only follows.
-}
clockStarts : Float -> Connection -> Connection -> Bool
clockStarts nowMs previous next =
    needsClock next && (not (needsClock previous) || nowMs <= 0)


{-| The connection to show at `nowMs`: without the deadline until the page
has read the time, so the banner never counts down from the epoch.
-}
forBanner : Float -> Connection -> Connection
forBanner nowMs connection =
    if nowMs <= 0 then
        { connection | deadlineMs = Nothing }

    else
        connection


{-| What a controller does with the banner: Continue solo, or leave the room.
-}
type PadAction
    = PadContinueSolo
    | PadLeave


{-| The banner's buttons on a controller while they show: Start (Menu) is
Continue solo and Back (View) is Leave while the host is lost or the room is
being taken over. A and B stay the driving and menu controls.
-}
padAction : Connection -> Gamepad.Edges -> Maybe PadAction
padAction connection edges =
    case connection.state of
        HostLost ->
            if edges.start then
                Just PadContinueSolo

            else if edges.back then
                Just PadLeave

            else
                Nothing

        Migrating ->
            if edges.start then
                Just PadContinueSolo

            else if edges.back then
                Just PadLeave

            else
                Nothing

        _ ->
            Nothing
