module Racer.QrShare exposing
    ( QrCode(..)
    , defaultShareBase
    , maxQrLength
    , qrCode
    , shareUrl
    )

{-| Showing a build as a QR code, so it moves from one device to another: the
car editor's share dialog shows the build link as a QR code (`qrCode`), and
the other device scans it (the garage's and the editor's camera button, or the
phone's own camera app).

The QR code holds the page link with the build, `https://.../#b/<base64url>`
(`shareUrl`), so the phone's own camera app opens it too. It is drawn with
`pablohirafuji/elm-qrcode` at error correction level Low, the level that holds
the most: the code is read off a screen, not a worn sticker.

A big build makes a dense code that a phone camera cannot read off a screen,
or no code at all. A link longer than `maxQrLength` characters is not drawn
(`TooLong`); the player copies the link instead.

The same as Brick Sails' `Sails.QrShare` (its showing half).

-}

import QRCode


{-| The longest link drawn as a QR code: 1273 characters, the byte-mode
capacity of a version 25 code (117 × 117 modules) at error correction level
Low (ISO/IEC 18004, the table of data capacities). The format goes up to
version 40 (2953 bytes at Low), but codes past version 25 are too dense to
read reliably with a phone camera pointed at a screen.
-}
maxQrLength : Int
maxQrLength =
    1273


{-| The page the link opens when the app does not know its own address.
-}
defaultShareBase : String
defaultShareBase =
    "https://pienajot.palikkaharrastajat.fi/"


{-| The QR code of a link, or why there is none: the link is longer than
`maxQrLength` (its length is given), or the encoder refused it.
-}
type QrCode
    = QrReady QRCode.QRCode
    | TooLong Int


{-| The page link of a build hash (`#b/...`, from `Racer.Ingest.encodeBuildLink`)
on the page at `base` (any old hash of `base` is dropped). An empty base is
the public site.
-}
shareUrl : String -> String -> String
shareUrl base hash =
    let
        page =
            case String.split "#" (String.trim base) of
                first :: _ ->
                    first

                [] ->
                    ""
    in
    (if String.isEmpty page then
        defaultShareBase

     else
        page
    )
        ++ hash


{-| The QR code of `link`, unless it is too long to scan.
-}
qrCode : String -> QrCode
qrCode link =
    let
        length =
            String.length link
    in
    if length > maxQrLength then
        TooLong length

    else
        case QRCode.fromStringWith QRCode.Low link of
            Ok code ->
                QrReady code

            Err _ ->
                TooLong length
