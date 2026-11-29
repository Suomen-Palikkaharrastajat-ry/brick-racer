module RoomScanTest exposing (suite)

{-| A room QR code scanned in the garage joins its room only when it is this
game's: a bare room code, or a room link with no host or with this game's own
host. Another game's room link (Brick Sails, Brick Play) or a car build link
holds no room of this game.
-}

import Expect
import Racer.Room as Room
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "The room code in a scanned QR code"
        [ test "a room link of the public site" <|
            \_ ->
                Expect.equal (Just "ABCD12") (Room.scannedRoomCode "https://pienajot.palikkaharrastajat.fi/#room=abcd12")
        , test "a room link of the public site under a path, without the scheme" <|
            \_ ->
                Expect.equal (Just "ABCD12") (Room.scannedRoomCode "pienajot.palikkaharrastajat.fi/racer/#room=ABCD12")
        , test "a join link of the dev server" <|
            \_ ->
                Expect.equal (Just "ROOM42") (Room.scannedRoomCode "http://localhost:5176/?join=room42")
        , test "a room link with no host" <|
            \_ ->
                Expect.equal (Just "XYZ789") (Room.scannedRoomCode "  #room=xyz789  ")
        , test "a bare room code" <|
            \_ ->
                Expect.equal (Just "QWER12") (Room.scannedRoomCode "qwer12")
        , test "a Brick Sails room link is not this game's" <|
            \_ ->
                Expect.equal Nothing (Room.scannedRoomCode "https://ohoi.palikkaharrastajat.fi/#room=ABCD12")
        , test "a Brick Play room link is not this game's" <|
            \_ ->
                Expect.equal Nothing (Room.scannedRoomCode "https://rakenna.palikkaharrastajat.fi/#/watch/ABCD12?room=ABCD12")
        , test "a link that only starts like this game's host is not this game's" <|
            \_ ->
                Expect.equal Nothing (Room.scannedRoomCode "https://pienajot.palikkaharrastajat.fi.example.org/#room=ABCD12")
        , test "a link with a userinfo part is refused" <|
            \_ ->
                Expect.equal Nothing (Room.scannedRoomCode "https://pienajot.palikkaharrastajat.fi:1@other.host/#room=ABCD12")
        , test "a car build link holds no room" <|
            \_ ->
                Expect.equal Nothing (Room.scannedRoomCode "https://pienajot.palikkaharrastajat.fi/#map=fell-autumn-fog-1234&b/eJzLSM3JyVcozy_KSQEAGgQEXQ")
        , test "a room code that is too short or too long is refused" <|
            \_ ->
                Expect.equal ( Nothing, Nothing )
                    ( Room.scannedRoomCode "#room=AB1"
                    , Room.scannedRoomCode "#room=ABCDEFGHIJKLM"
                    )
        , test "other text holds no room" <|
            \_ ->
                Expect.equal Nothing (Room.scannedRoomCode "hello world")
        ]
