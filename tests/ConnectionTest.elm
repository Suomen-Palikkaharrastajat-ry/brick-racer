module ConnectionTest exposing (suite)

{-| A resilient room's connection (`multiplayerConnectionChanged`) as Brick
Racer keeps it (`Racer.Connection`, `Main`), and a change of host in the
middle of a session: the role comes from every room state, so a player that
took the room over gets the host's controls and a host that found its room
taken over loses them.
-}

import Expect
import Game.Gamepad as Gamepad
import Game.Multiplayer as Multiplayer exposing (ConnectionState(..), Role(..), RoleChange(..))
import Json.Decode as Decode
import Json.Encode as Encode
import Main
import Pages.Garage as Garage
import Racer.Connection as RacerConnection exposing (PadAction(..))
import Racer.Types exposing (RaceMode(..))
import Test exposing (Test, describe, test)
import Time


initFlags : Main.Flags
initFlags =
    { ldrawBase = ""
    , ldrawFallbackBase = ""
    , indicesBase = ""
    , initialHash = ""
    , initialBytes = Nothing
    , predecodedInitialBytes = Nothing
    , coarsePointer = False
    , language = "en"
    , savedAudioMuted = False
    , savedLeaderboardJson = ""
    , baseUrl = "https://pienajot.palikkaharrastajat.fi/"
    , supportsPointerEvents = True
    }


initModel : Main.Model
initModel =
    Main.init initFlags |> Tuple.first


step : Main.Msg -> Main.Model -> Main.Model
step msg model =
    Main.update msg model |> Tuple.first


json : String -> Decode.Value
json str =
    Decode.decodeString Decode.value str
        |> Result.withDefault Encode.null


{-| A lobby room state of room ABC123 in which this page has `role` in seat 2.
-}
roomJson : String -> Decode.Value
roomJson role =
    json
        ("{\"roomId\":\"ABC123\",\"role\":\""
            ++ role
            ++ "\",\"mySlot\":2,\"status\":\"lobby\",\"countdown\":3,\"maxPlayers\":4,"
            ++ "\"players\":[],\"events\":[]}"
        )


leftRoomJson : Decode.Value
leftRoomJson =
    json "{\"roomId\":\"\",\"role\":\"\",\"mySlot\":1,\"status\":\"lobby\",\"countdown\":3,\"maxPlayers\":4,\"players\":[],\"events\":[]}"


hostLostJson : Decode.Value
hostLostJson =
    json
        ("{\"roomId\":\"ABC123\",\"state\":\"host_lost\",\"hostSlot\":1,\"hostName\":\"Racer 1\",\"deadlineMs\":1000000,"
            ++ "\"seats\":[{\"slot\":1,\"name\":\"Racer 1\",\"connected\":false},{\"slot\":2,\"name\":\"Racer 2\",\"connected\":true}],"
            ++ "\"change\":\"none\",\"changeName\":\"\"}"
        )


changeJson : String -> String -> Int -> Decode.Value
changeJson change name hostSlot =
    json
        ("{\"roomId\":\"ABC123\",\"state\":\"connected\",\"hostSlot\":"
            ++ String.fromInt hostSlot
            ++ ",\"hostName\":\""
            ++ name
            ++ "\",\"deadlineMs\":null,\"seats\":[],\"change\":\""
            ++ change
            ++ "\",\"changeName\":\""
            ++ name
            ++ "\"}"
        )


connectedPad : Gamepad.State
connectedPad =
    let
        empty =
            Gamepad.empty
    in
    { empty | connected = True }


{-| Press and release a button of the first controller.
-}
press : (Gamepad.State -> Gamepad.State) -> Main.Model -> Main.Model
press withButton model =
    model
        |> step (Main.GamepadUpdated connectedPad)
        |> step (Main.GamepadUpdated (withButton connectedPad))
        |> step (Main.GamepadUpdated connectedPad)


hostLost : Main.Model
hostLost =
    initModel
        |> step (Main.MultiplayerRoomChanged (roomJson "player"))
        |> step (Main.MultiplayerConnectionChanged hostLostJson)


edgesWith : (Gamepad.Edges -> Gamepad.Edges) -> Gamepad.Edges
edgesWith f =
    f Gamepad.noEdges


roleOf : Main.Model -> Maybe Role
roleOf model =
    Maybe.map .role model.multiplayer


suite : Test
suite =
    describe "Resilient room connection"
        [ describe "Racer.Connection"
            [ test "a host-lost payload decodes with its deadline and dropped seat" <|
                \_ ->
                    let
                        c =
                            RacerConnection.fromPort hostLostJson Multiplayer.emptyConnection
                    in
                    Expect.equal ( c.state, c.deadlineMs, Multiplayer.seatConnected c 1 )
                        ( HostLost, Just 1000000, False )
            , test "a payload of no room is no connection" <|
                \_ ->
                    let
                        current =
                            RacerConnection.fromPort hostLostJson Multiplayer.emptyConnection
                    in
                    RacerConnection.fromPort (json "{\"state\":\"none\"}") current
                        |> Expect.equal Multiplayer.emptyConnection
            , test "the clock runs only while there is a deadline" <|
                \_ ->
                    Expect.equal
                        ( RacerConnection.needsClock Multiplayer.emptyConnection
                        , RacerConnection.needsClock (RacerConnection.fromPort hostLostJson Multiplayer.emptyConnection)
                        )
                        ( False, True )
            , test "the clock is read at once when the countdown begins or was never read" <|
                \_ ->
                    let
                        lost =
                            RacerConnection.fromPort hostLostJson Multiplayer.emptyConnection
                    in
                    Expect.equal
                        ( RacerConnection.clockStarts 0 Multiplayer.emptyConnection lost
                        , RacerConnection.clockStarts 5000 lost lost
                        , RacerConnection.clockStarts 0 lost lost
                        )
                        ( True, False, True )
            , test "the banner hides the deadline until the time has been read" <|
                \_ ->
                    let
                        lost =
                            RacerConnection.fromPort hostLostJson Multiplayer.emptyConnection
                    in
                    Expect.equal
                        ( (RacerConnection.forBanner 0 lost).deadlineMs
                        , (RacerConnection.forBanner 5000 lost).deadlineMs
                        )
                        ( Nothing, Just 1000000 )
            , test "Start is Continue solo and Back is Leave while the host is lost" <|
                \_ ->
                    let
                        lost =
                            RacerConnection.fromPort hostLostJson Multiplayer.emptyConnection
                    in
                    Expect.equal
                        ( RacerConnection.padAction lost (edgesWith (\e -> { e | start = True }))
                        , RacerConnection.padAction lost (edgesWith (\e -> { e | back = True }))
                        , RacerConnection.padAction lost (edgesWith (\e -> { e | a = True, b = True }))
                        )
                        ( Just PadContinueSolo, Just PadLeave, Nothing )
            , test "only Back leaves while the room is taken over, nothing when all is well" <|
                \_ ->
                    let
                        migrating =
                            RacerConnection.fromPort (json "{\"state\":\"migrating\"}") Multiplayer.emptyConnection

                        startAndBack =
                            edgesWith (\e -> { e | start = True, back = True })
                    in
                    Expect.equal
                        ( RacerConnection.padAction migrating (edgesWith (\e -> { e | start = True }))
                        , RacerConnection.padAction migrating startAndBack
                        , RacerConnection.padAction Multiplayer.emptyConnection startAndBack
                        )
                        ( Nothing, Just PadLeave, Nothing )
            ]
        , describe "Main"
            [ test "the page starts with no connection" <|
                \_ ->
                    Expect.equal initModel.connection Multiplayer.emptyConnection
            , test "the connection port is kept in the model" <|
                \_ ->
                    let
                        model =
                            initModel
                                |> step (Main.MultiplayerRoomChanged (roomJson "player"))
                                |> step (Main.MultiplayerConnectionChanged hostLostJson)
                    in
                    Expect.equal ( model.connection.state, model.connection.hostName ) ( HostLost, "Racer 1" )
            , test "the clock gives the banner the time now" <|
                \_ ->
                    (step (Main.ConnectionClock (Time.millisToPosix 123456)) initModel).nowMs
                        |> Expect.within (Expect.Absolute 0.5) 123456
            , test "Continue solo stays in the room until the room says it is gone" <|
                \_ ->
                    let
                        inRoom =
                            initModel
                                |> step (Main.MultiplayerRoomChanged (roomJson "player"))
                                |> step (Main.MultiplayerConnectionChanged hostLostJson)

                        solo =
                            step Main.ContinueSolo inRoom
                    in
                    Expect.equal ( roleOf solo, solo.connection.state ) ( Just JoinedPlayer, HostLost )
            , test "Continue solo goes back to solo play" <|
                \_ ->
                    let
                        solo =
                            step Main.ContinueSolo hostLost
                    in
                    Expect.equal
                        ( hostLost.playMode, solo.playMode, solo.raceMode )
                        ( Garage.OnlineTwoPlayer, Garage.SoloPlay, SinglePlayer )
            , test "Continue solo puts the car and course in the URL in place of the room" <|
                \_ ->
                    case Main.continueSoloHash hostLost of
                        Just hash ->
                            Expect.equal ( String.contains "room=" (String.toLower hash), String.startsWith "#" hash ) ( False, True )

                        Nothing ->
                            Expect.fail "expected a hash on the garage"
            , test "Start on a controller is Continue solo while the host is lost, not the help" <|
                \_ ->
                    let
                        model =
                            press (\p -> { p | start = True }) hostLost
                    in
                    Expect.equal ( model.playMode, model.garageHelpOpen ) ( Garage.SoloPlay, False )
            , test "Back on a controller leaves the room while the host is lost, not the sound" <|
                \_ ->
                    let
                        model =
                            press (\p -> { p | back = True }) hostLost
                    in
                    Expect.equal ( model.multiplayer, model.audioMuted ) ( Nothing, hostLost.audioMuted )
            , test "Start on a controller opens the help when all is well" <|
                \_ ->
                    (press (\p -> { p | start = True }) initModel).garageHelpOpen
                        |> Expect.equal True
            , test "leaving the room clears the connection and the room" <|
                \_ ->
                    let
                        model =
                            initModel
                                |> step (Main.MultiplayerRoomChanged (roomJson "player"))
                                |> step (Main.MultiplayerConnectionChanged hostLostJson)
                                |> step Main.ContinueSolo
                                |> step (Main.MultiplayerRoomChanged leftRoomJson)
                    in
                    Expect.equal ( model.multiplayer, model.connection ) ( Nothing, Multiplayer.emptyConnection )
            , test "a player that takes the room over becomes its host" <|
                \_ ->
                    let
                        model =
                            initModel
                                |> step (Main.MultiplayerRoomChanged (roomJson "player"))
                                |> step (Main.MultiplayerConnectionChanged (changeJson "became_host" "Racer 2" 2))
                                |> step (Main.MultiplayerRoomChanged (roomJson "host"))
                    in
                    Expect.equal ( roleOf model, model.connection.change, model.connection.hostSlot )
                        ( Just HostCommentator, BecameHost, 2 )
            , test "a host whose room was taken over rejoins as a player" <|
                \_ ->
                    let
                        model =
                            initModel
                                |> step (Main.MultiplayerRoomChanged (roomJson "host"))
                                |> step (Main.MultiplayerConnectionChanged (changeJson "rejoined_as_player" "Racer 1" 1))
                                |> step (Main.MultiplayerRoomChanged (roomJson "player"))
                    in
                    Expect.equal ( roleOf model, model.connection.change, model.connection.changeName )
                        ( Just JoinedPlayer, RejoinedAsPlayer, "Racer 1" )
            , test "another player taking the room over is announced by name" <|
                \_ ->
                    let
                        model =
                            initModel
                                |> step (Main.MultiplayerRoomChanged (roomJson "player"))
                                |> step (Main.MultiplayerConnectionChanged (changeJson "host_changed" "Racer 3" 3))
                    in
                    Expect.equal ( model.connection.change, model.connection.changeName, roleOf model )
                        ( HostChanged, "Racer 3", Just JoinedPlayer )
            ]
        ]
