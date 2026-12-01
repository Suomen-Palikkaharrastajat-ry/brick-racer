module Racer.QrShare exposing
    ( QrCode
    , ScanRejection(..)
    , defaultShareBase
    , maxQrLength
    , parseScanned
    , qrCode
    , scanConfig
    , shareUrl
    )

{-| Showing and scanning build QR codes (`Game.QrShare`) for Brick Racer:
encodes a car build link up to `maxQrLength` and validates scanned QR codes,
turning away Brick Sails links (`SailsLink`), Brick Play links (`PlayLink`),
room invitations (`RoomLink`), and non-build text (`NotABuildLink`).
-}

import Game.QrShare as Shared


{-| Maximum link length drawn as a QR code: 1273 characters (version 25 Low).
-}
maxQrLength : Int
maxQrLength =
    Shared.maxQrLength


{-| The QR code of a link, or `TooLong` with its character count.
-}
type alias QrCode =
    Shared.QrCode


{-| The page the link opens when the app does not know its own address.
-}
defaultShareBase : String
defaultShareBase =
    "https://pienajot.palikkaharrastajat.fi/"


{-| Configuration for filtering scanned QR codes for Brick Racer.
-}
scanConfig : Shared.ScanConfig
scanConfig =
    { otherGameHosts = [ ( "ohoi.", "sails" ) ] }


{-| Why a scanned code is not opened as a car build.
-}
type ScanRejection
    = SailsLink
    | PlayLink
    | RoomLink
    | NotABuildLink


{-| The page link of a build hash (`#b/...`) on `base`. An empty base uses
`defaultShareBase`.
-}
shareUrl : String -> String -> String
shareUrl =
    Shared.shareUrl defaultShareBase


{-| Encode `link` as a QR code, unless it is too long to scan.
-}
qrCode : String -> QrCode
qrCode =
    Shared.qrCode


{-| Extract `#b/...` or `#model=...` (without `map=`) from a scanned QR code,
rejecting Brick Sails, Brick Play, room invitations, and other text.
-}
parseScanned : String -> Result ScanRejection String
parseScanned raw =
    case Shared.parseScanned scanConfig raw of
        Ok hash ->
            Ok hash

        Err (Shared.OtherGameLink _) ->
            Err SailsLink

        Err Shared.PlayLink ->
            Err PlayLink

        Err Shared.RoomLink ->
            Err RoomLink

        Err Shared.NotABuildLink ->
            Err NotABuildLink
