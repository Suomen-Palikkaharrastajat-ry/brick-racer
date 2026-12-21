port module Ports exposing
    ( buildHistoryLoaded
    , modelThumbnailLoaded
    , musicMutedLoaded
    , playSfx
    , requestModelThumbnails
    , requestThumbnails
    , safeModeChanged
    , saveBuildHistory
    , setMusicMuted
    , thumbnailLoaded
    , updateAudioState
    , windowBlurred
    )

{-| Ports of Brick Racer whose payload is its own: the procedural Web Audio
telemetry and one-shot sounds `audio.js` plays, the part pictures of the
car editor's dock, its saved build history, the safe mode after a crash
(`crash-guard.js`) and the window losing focus. Every other port the game uses is shared by the Brick Frame
games and lives in `Game.Ports`.
-}


{-| Stream continuous vehicle telemetry to the procedural Web Audio synthesizer.
-}
port updateAudioState :
    { active : Bool
    , windGain : Float
    , windHz : Float
    , rumbleGain : Float
    , rumbleHz : Float
    , clatterGain : Float
    , scrapeGain : Float
    }
    -> Cmd msg


{-| Trigger one-shot sound effects (`countdown`, `go`, `impact`, `landing`, `pop`, `checkpoint`, `finish`).
-}
port playSfx : { kind : String, intensity : Float } -> Cmd msg


{-| Ask the shared thumbnail pipeline (`initThumbnails` in `main.js`) for a
picture of each part in a colour, for the car editor's dock.
-}
port requestThumbnails : List { file : String, color : Int, rgb : List Float } -> Cmd msg


{-| A rendered part picture (a data URL) from the thumbnail pipeline.
-}
port thumbnailLoaded : ({ file : String, color : Int, url : String } -> msg) -> Sub msg


{-| Ask the shared thumbnail pipeline for a picture of a whole model (a
starter base, a saved build), see `Game.ModelPreview`.
-}
port requestModelThumbnails : List { key : String, text : String, colours : List { code : Int, rgb : List Float } } -> Cmd msg


{-| A rendered model picture (a data URL), under the key it was asked for.
-}
port modelThumbnailLoaded : ({ key : String, url : String } -> msg) -> Sub msg


{-| Save the car editor's build history (`Game.BuildHistory.toJson`) in
localStorage (`main.js`).
-}
port saveBuildHistory : String -> Cmd msg


{-| The saved build history, sent by `main.js` once the app has started (an
empty string when there is none or storage is blocked).
-}
port buildHistoryLoaded : (String -> msg) -> Sub msg


{-| The previous page did not end normally (iOS killed it, most likely for
memory, and reloaded it): `main.js` sends `True` once at start-up
(`crash-guard.js`), and this load draws the race view's canvas at a lower
resolution (`Racer.SafeMode`).
-}
port safeModeChanged : (Bool -> msg) -> Sub msg


{-| The window lost focus (`blur` on `window` in `main.js`): the key-ups of
keys held then go elsewhere, so the race lets go of its held controls.
-}
port windowBlurred : (() -> msg) -> Sub msg


{-| Mute or unmute only the background music (leaving sound effects untouched),
and save the choice in `localStorage` (`main.js`).
-}
port setMusicMuted : Bool -> Cmd msg


{-| The saved music-mute choice, sent once by `main.js` at start-up (`True`
by default when nothing is saved, so racer music starts off).
-}
port musicMutedLoaded : (Bool -> msg) -> Sub msg
