module ShareDialogTest exposing (suite)

{-| The car editor's share kit (`Pages.Build`, `Racer.QrShare`): the share
dialog (`ShareTab`, a modal) shows the build's link, a copy button, a
BrickLink Studio `.io` download and the link as a QR code; the shade, the
close (X) button and Escape close it. The open-build drawer reads a build
from the clipboard (`PasteFromClipboard`), through the same path as its text
field.
-}

import Expect
import Game.QrShare as GameQr
import Html.Attributes as Attr
import I18n exposing (Language(..))
import Json.Decode as Decode
import Json.Encode as Encode
import LDraw.Document as Document
import Pages.Build as Build exposing (BuilderTab(..), Msg(..))
import Racer.Editor as Editor
import Racer.I18n as RI18n
import Racer.Ingest as Ingest
import Racer.QrShare as QrShare exposing (ScanRejection(..))
import Test exposing (Test, describe, test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


opened : Build.Model
opened =
    let
        doc =
            Document.parse "0 Name: Custom\n1 4 0 0 0 1 0 0 0 1 0 0 0 1 3001.dat\n"
    in
    Build.init
        { ldrawBase = ""
        , ldrawFallbackBase = ""
        , supportsPointerEvents = True
        , language = En
        , width = 390
        , height = 844
        }
        Nothing
        doc
        |> Tuple.first
        |> Build.setShareBase "https://example.test/racer/"


step : Msg -> Build.Model -> Build.Model
step msg model =
    let
        ( next, _, _ ) =
            Build.update msg model
    in
    next


testId : String -> Selector.Selector
testId id =
    Selector.attribute (Attr.attribute "data-testid" id)


view : Build.Model -> Query.Single Msg
view model =
    Build.view model |> Query.fromHtml


sharing : Build.Model
sharing =
    step (SelectTab ShareTab) opened


suite : Test
suite =
    describe "Car editor share kit"
        [ describe "Racer.QrShare"
            [ test "the share link is the page with the build hash" <|
                \_ ->
                    QrShare.shareUrl "https://example.test/racer/#map=x&b/old" "#b/abc"
                        |> Expect.equal "https://example.test/racer/#b/abc"
            , test "without a page it is the public site" <|
                \_ ->
                    QrShare.shareUrl "" "#b/abc"
                        |> Expect.equal (QrShare.defaultShareBase ++ "#b/abc")
            , test "a short link makes a QR code" <|
                \_ ->
                    case QrShare.qrCode "https://pienajot.palikkaharrastajat.fi/#b/abc" of
                        GameQr.QrReady _ ->
                            Expect.pass

                        GameQr.TooLong _ ->
                            Expect.fail "expected a QR code"
            , test "a link past the limit is too long" <|
                \_ ->
                    case QrShare.qrCode (String.repeat (QrShare.maxQrLength + 1) "a") of
                        GameQr.TooLong length ->
                            Expect.equal (QrShare.maxQrLength + 1) length

                        GameQr.QrReady _ ->
                            Expect.fail "expected too long"
            ]
        , describe "share dialog"
            [ test "closed at the start" <|
                \_ ->
                    view opened |> Query.hasNot [ testId "share-dialog" ]
            , test "the share tab opens it with the link, copy, .io download and QR code" <|
                \_ ->
                    view sharing
                        |> Query.find [ testId "share-dialog" ]
                        |> Expect.all
                            [ Query.find [ testId "share-code" ]
                                >> Query.has [ Selector.attribute (Attr.value ("https://example.test/racer/" ++ Ingest.encodeBuildLink (Build.document opened))) ]
                            , Query.has [ testId "share-copy" ]
                            , Query.has [ testId "share-download-io" ]
                            , Query.has [ testId "share-qr-code" ]
                            ]
            , test "copying says so in the dialog" <|
                \_ ->
                    view (step CopyBuildCode sharing)
                        |> Query.find [ testId "share-copied" ]
                        |> Query.has [ Selector.text (RI18n.shareCopied En) ]
            , test "the close button closes it" <|
                \_ ->
                    view sharing
                        |> Query.find [ testId "modal-close" ]
                        |> Event.simulate Event.click
                        |> Event.expect CloseModal
            , test "a tap on the shade closes it" <|
                \_ ->
                    view sharing
                        |> Query.find [ testId "modal-backdrop" ]
                        |> Event.simulate Event.click
                        |> Event.expect CloseModal
            , test "Escape closes it, other keys do not" <|
                \_ ->
                    ( Decode.decodeValue Build.modalKeyDecoder (Encode.object [ ( "key", Encode.string "Escape" ) ]) == Ok CloseModal
                    , Decode.decodeValue Build.modalKeyDecoder (Encode.object [ ( "key", Encode.string "a" ) ]) |> Result.toMaybe
                    )
                        |> Expect.equal ( True, Nothing )
            , test "CloseModal goes back to building" <|
                \_ ->
                    (step CloseModal sharing).activeTab |> Expect.equal BuildBricksTab
            , test "the build stays as it was" <|
                \_ ->
                    Build.document (step CloseModal sharing) |> Expect.equal (Build.document opened)
            ]
        , describe "paste from the clipboard"
            [ test "the open-build drawer has a clipboard button" <|
                \_ ->
                    view (step (SelectTab ImportBuildTab) opened)
                        |> Query.find [ testId "paste-clipboard" ]
                        |> Event.simulate Event.click
                        |> Event.expect PasteFromClipboard
            , test "a build link on the clipboard opens as the build" <|
                \_ ->
                    case Editor.bases of
                        base :: _ ->
                            step (ClipboardPasted (Ingest.encodeBuildLink base.document)) opened
                                |> Build.document
                                |> Document.flattenedPlacements
                                |> List.length
                                |> Expect.equal (List.length (Document.flattenedPlacements base.document))

                        [] ->
                            Expect.fail "expected a starter base"
            , test "an empty clipboard says so" <|
                \_ ->
                    (step (ClipboardPasted "  ") opened).pasteError
                        |> Expect.equal (Just (RI18n.clipboardEmpty En))
            , test "unreadable clipboard text stays in the field with an error" <|
                \_ ->
                    step (ClipboardPasted "not a build") opened
                        |> (\m -> ( m.pasteText, m.pasteError /= Nothing ))
                        |> Expect.equal ( "not a build", True )
            , test "a refused clipboard says so" <|
                \_ ->
                    ( (step (ClipboardFailed "denied") opened).pasteError
                    , (step (ClipboardFailed "unsupported") opened).pasteError
                    )
                        |> Expect.equal ( Just (RI18n.clipboardDenied En), Just (RI18n.clipboardUnavailable En) )
            ]
        , describe "builder QR scan filter"
            [ test "parseScanned accepts car build links and drops map=" <|
                \_ ->
                    Expect.all
                        [ \_ -> QrShare.parseScanned "https://pienajot.palikkaharrastajat.fi/#b/abc_-09" |> Expect.equal (Ok "#b/abc_-09")
                        , \_ -> QrShare.parseScanned "https://pienajot.palikkaharrastajat.fi/#map=fell-autumn-fog-1&b/abc" |> Expect.equal (Ok "#b/abc")
                        , \_ -> QrShare.parseScanned "https://pienajot.palikkaharrastajat.fi/#model=1%204%200&parts=3001" |> Expect.equal (Ok "#model=1%204%200&parts=3001")
                        ]
                        ()
            , test "parseScanned rejects Brick Sails, Brick Play, rooms, and unrelated text" <|
                \_ ->
                    Expect.all
                        [ \_ -> QrShare.parseScanned "https://ohoi.palikkaharrastajat.fi/#b/abc" |> Expect.equal (Err SailsLink)
                        , \_ -> QrShare.parseScanned "https://rakenna.palikkaharrastajat.fi/#b/abc" |> Expect.equal (Err PlayLink)
                        , \_ -> QrShare.parseScanned "#/play/ROOM1/b/abc" |> Expect.equal (Err PlayLink)
                        , \_ -> QrShare.parseScanned "https://pienajot.palikkaharrastajat.fi/#room=ABCD" |> Expect.equal (Err RoomLink)
                        , \_ -> QrShare.parseScanned "hello racer" |> Expect.equal (Err NotABuildLink)
                        ]
                        ()
            , test "a scanned Sails link keeps the current car and shows a notice" <|
                \_ ->
                    opened
                        |> step (ScannedCode "https://ohoi.palikkaharrastajat.fi/#b/abc")
                        |> Expect.all
                            [ \m -> Expect.equal (Build.document opened) (Build.document m)
                            , \m -> Expect.equal (Just (RI18n.qrScanSailsLink En)) m.notice
                            ]
            , test "a scanned car link opens in the car editor" <|
                \_ ->
                    case Editor.bases of
                        base :: _ ->
                            let
                                link =
                                    QrShare.shareUrl QrShare.defaultShareBase (Ingest.encodeBuildLink base.document)
                            in
                            opened
                                |> step (ScannedCode link)
                                |> Expect.all
                                    [ \m -> Expect.equal (Ingest.encodeBuildLink base.document) (Ingest.encodeBuildLink (Build.document m))
                                    , \m -> Expect.equal (Just (RI18n.qrScanOpened En)) m.notice
                                    ]

                        [] ->
                            Expect.fail "expected a starter base"
            ]
        ]
