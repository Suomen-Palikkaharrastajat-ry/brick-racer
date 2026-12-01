module Racer.Room exposing (RoomUpdate(..), fromPort, scannedRoomCode)

{-| Multiplayer room update decoding and QR-scanned room-code validation for
Brick Racer (`Game.Room`).
-}

import Game.Multiplayer exposing (RoomState)
import Game.Room as SharedRoom
import Json.Decode as Decode
import Racer.QrShare as QrShare


{-| A room this page is in, no room, or an unreadable port payload.
-}
type RoomUpdate
    = InRoom RoomState
    | NoRoom
    | Unreadable


{-| Read a `multiplayerRoomStateChanged` port payload.
-}
fromPort : Decode.Value -> RoomUpdate
fromPort raw =
    case SharedRoom.fromPort raw of
        SharedRoom.InRoom room ->
            InRoom room

        SharedRoom.NoRoom ->
            NoRoom

        SharedRoom.Unreadable ->
            Unreadable


{-| Extract a room code from a scanned QR code (bare code or own-host link).
-}
scannedRoomCode : String -> Maybe String
scannedRoomCode =
    SharedRoom.scannedRoomCode ownHosts QrShare.scanConfig


ownHosts : List String
ownHosts =
    [ "pienajot.palikkaharrastajat.fi", "localhost" ]
