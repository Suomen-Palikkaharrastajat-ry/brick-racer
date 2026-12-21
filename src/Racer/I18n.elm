module Racer.I18n exposing
    ( audioMutedLabel
    , audioOffLabel
    , audioOnLabel
    , audioUnmutedLabel
    , baseLockCaption
    , baseLockedLabel
    , baseUnlockedLabel
    , basesTab
    , biomeName
    , bothPlayersReady
    , buildCarHeading
    , buildCarHint
    , buildCarModeHelp
    , buildControlsHelp
    , buildGamepadHelp
    , buildHelpTitle
    , buildHistoryAge
    , buildHistoryCurrent
    , buildHistoryEmpty
    , buildHistoryHeading
    , buildHistoryParts
    , buildHistoryRestored
    , buildTab
    , carsAndBasesTab
    , changeCarLabel
    , checkpointBanner
    , clipboardDenied
    , clipboardEmpty
    , clipboardUnavailable
    , closeDialog
    , configHeading
    , connectionLabels
    , copyBuildCodeButton
    , copyRoomLinkButton
    , copySeedLabel
    , copyShareLink
    , coursesHeading
    , crashHeadline
    , crashReasonText
    , createGridRoomButton
    , createTwoPlayerRoomButton
    , crewVisualLabel
    , damageBrakeCaption
    , damageBrakeLabel
    , damageLabel
    , damageOnLabel
    , defaultPresetSectionTitle
    , dropHintLabel
    , dropZoneButton
    , editCarButton
    , editSeedLabel
    , exitFullscreenLabel
    , exitRaceLabel
    , finishedHeadline
    , fullscreenLabel
    , garageClearanceLabel
    , garageHelpCars
    , garageHelpControls
    , garageHelpMultiplayer
    , garageHelpPrivacy
    , garageHelpTitle
    , garageHelpTrack
    , garageInspectTitle
    , garageMassLabel
    , garageReadyToRoll
    , garageResolveProgress
    , garageSteeringLabel
    , garageTab
    , garageTooFewWheelsHint
    , garageWheelsLabel
    , ghostCarOffLabel
    , ghostCarOnLabel
    , goBanner
    , graphicsBackToGarage
    , graphicsFailed
    , graphicsRestoring
    , groupDisabledLabel
    , groupLockedLabel
    , groupOpenLabel
    , handbrakeHint
    , helpLabel
    , hotSeatSingleDesc
    , hotSeatSplitDesc
    , hotSeatTabLabel
    , inspectCarButton
    , joinRoomButton
    , languageSwitchLabel
    , leaveRoomButton
    , leaveWithoutSaving
    , mapPickerLabels
    , mapTitle
    , menuCourseTab
    , menuSubtitle
    , menuTitle
    , menuWorldTab
    , metersToNextCheckpointLabel
    , musicLabel
    , musicOffLabel
    , musicOnLabel
    , needsFixBanner
    , needsPolishBanner
    , networkHostGridDesc
    , networkHostGridTitle
    , networkJoinTitle
    , networkTabLabel
    , networkTwoPlayersDesc
    , networkTwoPlayersTitle
    , newMapButton
    , newRecordBadge
    , noDamageLabel
    , openBuildTab
    , openBuilderButton
    , openBuilderSubtext
    , pasteButtonLabel
    , pasteErrorFallback
    , pasteFromClipboard
    , pastePlaceholder
    , playerOptionsHeading
    , qrScanNotABuild
    , qrScanNotACar
    , qrScanOpened
    , qrScanPlayLink
    , qrScanRoomLink
    , qrScanSailsLink
    , qrShareCaption
    , qrTooLarge
    , qualityAutoLabel
    , qualityBalancedLabel
    , qualityHighLabel
    , qualityLowLabel
    , qualityModeLabel
    , qualityStatusLabel
    , raceAgainButton
    , raceAnywayButton
    , racersHeading
    , randomWorldLabel
    , readyToRaceBanner
    , recoveryHint
    , resetCheckpointLabel
    , restoreBuildLabel
    , reviewTab
    , roomCodePlaceholder
    , scanQrButton
    , scanQrLabel
    , seasonName
    , seatReconnectingLabel
    , seedLabel
    , shareCodeLabel
    , shareCopied
    , shareDialogTitle
    , shareDownloadIo
    , shareRaceUrlButton
    , shareTab
    , shareUrlCopiedNotice
    , singlePlayerModeLabel
    , smashBanner
    , splitLabel
    , splitScreenModeLabel
    , startMultiplayerRaceButton
    , startRaceButton
    , steepnessLabel
    , steeringMechName
    , surfaceName
    , toTheGarageLabel
    , validationDetail
    , validationTitle
    , waitingForHostToStart
    , waitingForPlayerTwo
    , warningOffTrack
    , warningScraping
    , warningTipping
    , weatherName
    , wreckedHint
    )

{-| Bilingual (`En` / `Fi`) copy for Brick Racer menus, garage diagnostics, HUD, and overlays.
-}

import Game.MapParams exposing (Biome(..), MapParams, Season(..), WeatherKind(..))
import Game.MapPicker as MapPicker
import Game.MultiplayerUI as MultiplayerUI
import I18n exposing (Language(..))
import Racer.Course exposing (Steepness(..))
import Racer.Types exposing (CrashReason(..), SteeringMechanism(..), SurfaceType(..), ValidationCode(..))


{-| Main game title.
-}
menuTitle : Language -> String
menuTitle _ =
    "Mäkiautojen pienajot"


{-| Main game subtitle explaining the brick-family build-to-race workflow.
-}
menuSubtitle : Language -> String
menuSubtitle lang =
    case lang of
        Fi ->
            "Liitä linkki Brick Studiosta tai Brick Playsta ja ohjaa rakennelmasi alas jyrkkiä maalaisteitä painovoiman avulla."

        En ->
            "Paste a build link from Brick Studio or Brick Play and steer your soapbox down steep countryside lanes under gravity."


{-| Heading above the course selector.
-}
coursesHeading : Language -> String
coursesHeading lang =
    case lang of
        Fi ->
            "Maalaisradat"

        En ->
            "Countryside Courses"


{-| Short banner when the racer smashes a piece of roadside scenery.
-}
smashBanner : Language -> String
smashBanner lang =
    case lang of
        Fi ->
            "Kräsh!"

        En ->
            "Smash!"


{-| Name of a map biome.
-}
biomeName : Language -> Biome -> String
biomeName lang biome =
    case ( lang, biome ) of
        ( Fi, Farmland ) ->
            "Maaseutu"

        ( En, Farmland ) ->
            "Farmland"

        ( Fi, Boreal ) ->
            "Havumetsä"

        ( En, Boreal ) ->
            "Boreal"

        ( Fi, Fell ) ->
            "Tunturi"

        ( En, Fell ) ->
            "Fell"

        ( Fi, Desert ) ->
            "Aavikko"

        ( En, Desert ) ->
            "Desert"


{-| Name of a map season.
-}
seasonName : Language -> Season -> String
seasonName lang season =
    case ( lang, season ) of
        ( Fi, Spring ) ->
            "Kevät"

        ( En, Spring ) ->
            "Spring"

        ( Fi, Summer ) ->
            "Kesä"

        ( En, Summer ) ->
            "Summer"

        ( Fi, Autumn ) ->
            "Syksy"

        ( En, Autumn ) ->
            "Autumn"

        ( Fi, Winter ) ->
            "Talvi"

        ( En, Winter ) ->
            "Winter"


{-| Name of a map weather.
-}
weatherName : Language -> WeatherKind -> String
weatherName lang weather =
    case ( lang, weather ) of
        ( Fi, Clear ) ->
            "Selkeä"

        ( En, Clear ) ->
            "Clear"

        ( Fi, Overcast ) ->
            "Pilvinen"

        ( En, Overcast ) ->
            "Overcast"

        ( Fi, Rain ) ->
            "Sade"

        ( En, Rain ) ->
            "Rain"

        ( Fi, Storm ) ->
            "Ukkonen"

        ( En, Storm ) ->
            "Storm"

        ( Fi, Fog ) ->
            "Sumu"

        ( En, Fog ) ->
            "Fog"

        ( Fi, Snow ) ->
            "Lumi"

        ( En, Snow ) ->
            "Snow"


{-| Course title for a map, such as "Boreal · Winter · Snow #48213".
-}
mapTitle : Language -> MapParams -> String
mapTitle lang map =
    String.join " · " [ biomeName lang map.biome, seasonName lang map.season, weatherName lang map.weather ]
        ++ " #"
        ++ String.fromInt map.seed


{-| Main-menu tab that shows the course plan.
-}
menuCourseTab : Language -> String
menuCourseTab lang =
    case lang of
        Fi ->
            "Rata"

        En ->
            "Course"


{-| Main-menu tab that shows the world buttons.
-}
menuWorldTab : Language -> String
menuWorldTab lang =
    case lang of
        Fi ->
            "Maailma"

        En ->
            "World"


{-| Label of the dice button that rolls a new world.
-}
randomWorldLabel : Language -> String
randomWorldLabel lang =
    case lang of
        Fi ->
            "Arvo uusi maailma"

        En ->
            "Roll a new world"


{-| Label of the button that copies the seed.
-}
copySeedLabel : Language -> String
copySeedLabel lang =
    case lang of
        Fi ->
            "Kopioi siemen"

        En ->
            "Copy seed"


{-| Label of the small seed number that opens the seed editor.
-}
editSeedLabel : Language -> Int -> String
editSeedLabel lang seed =
    case lang of
        Fi ->
            "Siemen " ++ String.fromInt seed ++ ", muokkaa"

        En ->
            "Seed " ++ String.fromInt seed ++ ", edit"


{-| Label of the slope button: the course's steepness and average gradient.
-}
steepnessLabel : Language -> Steepness -> Int -> String
steepnessLabel lang steepness percent =
    case ( lang, steepness ) of
        ( Fi, Gentle ) ->
            "Rinne: loiva, " ++ String.fromInt percent ++ " %"

        ( Fi, Steep ) ->
            "Rinne: jyrkkä, " ++ String.fromInt percent ++ " %"

        ( En, Gentle ) ->
            "Slope: gentle, " ++ String.fromInt percent ++ " %"

        ( En, Steep ) ->
            "Slope: steep, " ++ String.fromInt percent ++ " %"


{-| Placeholder of the room code field.
-}
roomCodePlaceholder : Language -> String
roomCodePlaceholder lang =
    case lang of
        Fi ->
            "Huonekoodi"

        En ->
            "Room code"


{-| Label of the button that scans a room QR code with the camera.
-}
scanQrLabel : Language -> String
scanQrLabel lang =
    case lang of
        Fi ->
            "Lue QR-koodi kameralla"

        En ->
            "Scan QR code with camera"


{-| The words of the shared map picker.
-}
mapPickerLabels : Language -> MapPicker.Labels
mapPickerLabels lang =
    case lang of
        Fi ->
            { biome = "Maasto"
            , season = "Vuodenaika"
            , weather = "Sää"
            , seed = "Siemen"
            , random = "Arvo"
            , previous = "Edellinen kartta"
            , any = "Mikä vain"
            , code = "Karttakoodi"
            , biomeName = biomeName lang
            , seasonName = seasonName lang
            , weatherName = weatherName lang
            }

        En ->
            { biome = "Biome"
            , season = "Season"
            , weather = "Weather"
            , seed = "Seed"
            , random = "Random"
            , previous = "Previous map"
            , any = "Any"
            , code = "Map code"
            , biomeName = biomeName lang
            , seasonName = seasonName lang
            , weatherName = weatherName lang
            }


{-| Results button that rolls a new seed with the same picks.
-}
newMapButton : Language -> String
newMapButton lang =
    case lang of
        Fi ->
            "Uusi kartta"

        En ->
            "New map"


{-| Paste input placeholder text.
-}
pastePlaceholder : Language -> String
pastePlaceholder lang =
    case lang of
        Fi ->
            "Liitä #b/... tai #model=... linkki tai LDraw-teksti..."

        En ->
            "Paste #b/... or #model=... URL, or raw LDraw .ldr text..."


{-| Load pasted build CTA label.
-}
pasteButtonLabel : Language -> String
pasteButtonLabel lang =
    case lang of
        Fi ->
            "Avaa rakennelma"

        En ->
            "Load Build"


{-| Upload `.ldr` / `.mpd` / `.io` button label.
-}
dropZoneButton : Language -> String
dropZoneButton lang =
    case lang of
        Fi ->
            "Avaa .ldr / .mpd / .io"

        En ->
            "Open .ldr / .mpd / .io"


{-| Drag-and-drop caption below button.
-}
dropHintLabel : Language -> String
dropHintLabel lang =
    case lang of
        Fi ->
            "Tai pudota tiedosto tähän ruudulle"

        En ->
            "Or drag & drop any build file onto this window"


{-| Section title for built-in starter soapboxes.
-}
defaultPresetSectionTitle : Language -> String
defaultPresetSectionTitle lang =
    case lang of
        Fi ->
            "Valmiit mäkiautot"

        En ->
            "Starter Soapbox Racers"


{-| Track seed input label.
-}
seedLabel : Language -> String
seedLabel lang =
    case lang of
        Fi ->
            "Ratasiemen"

        En ->
            "Track Seed"


{-| Generic paste decode error fallback.
-}
pasteErrorFallback : Language -> String
pasteErrorFallback lang =
    case lang of
        Fi ->
            "Linkkiä tai mallia ei voitu lukea."

        En ->
            "Could not parse model URL hash or LDraw text."


{-| Garage header title.
-}
garageInspectTitle : Language -> String
garageInspectTitle lang =
    case lang of
        Fi ->
            "Varikkotarkastus & Mekaniikka"

        En ->
            "Garage Inspection & Chassis Spec"


{-| Garage primary drop button.
-}
startRaceButton : Language -> String
startRaceButton lang =
    case lang of
        Fi ->
            "Laske mäki alas"

        En ->
            "Roll downhill"


{-| Button to bypass non-blocking warnings cleanly.
-}
raceAnywayButton : Language -> String
raceAnywayButton lang =
    case lang of
        Fi ->
            "Aja varoituksista huolimatta"

        En ->
            "Race Anyway"


{-| Hint shown when too few wheels, or an odd number of them, block starting.
-}
garageTooFewWheelsHint : Language -> String
garageTooFewWheelsHint lang =
    case lang of
        Fi ->
            "Lisää malliin parillinen määrä renkaita (2, 4 tai 6) Brick Playssa tai Studiossa."

        En ->
            "Give the car an even number of wheels (2, 4 or 6) in Brick Studio or Brick Play to race."


{-| Telemetry card labels in Garage.
-}
garageWheelsLabel : Language -> String
garageWheelsLabel lang =
    case lang of
        Fi ->
            "Renkaat"

        En ->
            "Wheels"


{-| Telemetry card label for vehicle steering system.
-}
garageSteeringLabel : Language -> String
garageSteeringLabel lang =
    case lang of
        Fi ->
            "Ohjaus"

        En ->
            "Steering"


{-| Telemetry card label for vehicle mass.
-}
garageMassLabel : Language -> String
garageMassLabel lang =
    case lang of
        Fi ->
            "Massa (Mäkiauto / palikat)"

        En ->
            "Mass (Kart / bricks)"


{-| Telemetry card label for ground clearance.
-}
garageClearanceLabel : Language -> String
garageClearanceLabel lang =
    case lang of
        Fi ->
            "Maavara"

        En ->
            "Clearance"


{-| Ready status badge in Garage.
-}
garageReadyToRoll : Language -> String
garageReadyToRoll lang =
    case lang of
        Fi ->
            "Ajovalmis alusta!"

        En ->
            "Ready to Roll!"


{-| Part resolution progress string in Garage.
-}
garageResolveProgress : Language -> Int -> Int -> String
garageResolveProgress lang loaded total =
    case lang of
        Fi ->
            "Ladataan palikoita: " ++ String.fromInt loaded ++ " / " ++ String.fromInt total

        En ->
            "Resolving parts: " ++ String.fromInt loaded ++ " / " ++ String.fromInt total


{-| Share race hash button text.
-}
shareRaceUrlButton : Language -> String
shareRaceUrlButton lang =
    case lang of
        Fi ->
            "Kopioi kisalinkki"

        En ->
            "Copy Race Link"


{-| Confirmation flash after copying share link.
-}
shareUrlCopiedNotice : Language -> String
shareUrlCopiedNotice lang =
    case lang of
        Fi ->
            "Kisalinkki kopioitu leikepöydälle!"

        En ->
            "Shareable race link copied!"


{-| Human name for detected steering mechanism.
-}
steeringMechName : Language -> SteeringMechanism -> String
steeringMechName lang mech =
    case ( lang, mech ) of
        ( Fi, TurntableBogie _ ) ->
            "Kääntöpöytäohjaus (+25%)"

        ( En, TurntableBogie _ ) ->
            "Turntable Bogie (+25%)"

        ( Fi, TwinKnuckle _ ) ->
            "Nivelohjaus (+22%)"

        ( En, TwinKnuckle _ ) ->
            "Twin Knuckle (+22%)"

        ( Fi, FixedAxleFallback ) ->
            "Painonsiirto (Kiinteä akseli)"

        ( En, FixedAxleFallback ) ->
            "Weight Shift (Virtual Ackermann)"


{-| Localized headline for a `ValidationCode`.
-}
validationTitle : Language -> ValidationCode -> String
validationTitle lang code =
    case ( lang, code ) of
        ( Fi, EmptyModel ) ->
            "Tyhjä malli"

        ( En, EmptyModel ) ->
            "Empty build"

        ( Fi, TooFewWheels n ) ->
            "Liian vähän pyöriä (" ++ String.fromInt n ++ " / 2+)"

        ( En, TooFewWheels n ) ->
            "Too few wheels (" ++ String.fromInt n ++ " / 2+)"

        ( Fi, WheelCountNotEven n ) ->
            "Pariton määrä pyöriä (" ++ String.fromInt n ++ " / 2, 4, 6)"

        ( En, WheelCountNotEven n ) ->
            "Odd number of wheels (" ++ String.fromInt n ++ " / 2, 4, 6)"

        ( Fi, CollinearStance ) ->
            "Liian kapea tai yhden linjan akseliväli"

        ( En, CollinearStance ) ->
            "Wheels aligned on a single line"

        ( Fi, BellyScrape _ ) ->
            "Matala maavara: pohja raapii maata"

        ( En, BellyScrape _ ) ->
            "Low clearance: chassis scrapes ground"

        ( Fi, HighCenterOfMass _ ) ->
            "Korkea painopiste: herkkä kaatumaan"

        ( En, HighCenterOfMass _ ) ->
            "High Center of Mass: tippy in turns"

        ( Fi, LooseParts ids ) ->
            String.fromInt (List.length ids) ++ " irrallista osaa"

        ( En, LooseParts ids ) ->
            String.fromInt (List.length ids) ++ " loose part(s)"

        ( Fi, FixedAxleTip ) ->
            "Vinkki: lisää kääntöpöytä (3679/3680) terävämpään ohjaukseen"

        ( En, FixedAxleTip ) ->
            "Tip: add turntable (3679/3680) or hinges for sharper steering"

        ( Fi, MissingPartGeometry n ) ->
            String.fromInt n ++ " osaa käyttää varamallinnusta"

        ( En, MissingPartGeometry n ) ->
            String.fromInt n ++ " part(s) using procedural fallback geometry"

        ( Fi, RubberGripBonus ) ->
            "Kumirenkaat: täysi pito!"

        ( En, RubberGripBonus ) ->
            "Rubber Tires: full cornering grip bonus!"

        ( Fi, AeroWedgeBonus ) ->
            "Virtaviivainen kiila: pieni ilmanvastus!"

        ( En, AeroWedgeBonus ) ->
            "Aerodynamic Wedge: low drag bonus!"

        ( Fi, RealSteeringBonus ) ->
            "Mekaaninen ohjaus havaittu!"

        ( En, RealSteeringBonus ) ->
            "Articulated Mechanical Steering Detected!"

        ( Fi, WheelOffGround n ) ->
            String.fromInt n ++ " pyörää ei kosketa maata"

        ( En, WheelOffGround n ) ->
            String.fromInt n ++ " wheel(s) off the ground"

        ( Fi, NoseOverRisk _ ) ->
            "Painopiste lähellä akselia: voi keikahtaa"

        ( En, NoseOverRisk _ ) ->
            "Weight close to an axle: may nose over"

        ( Fi, CoMOutsideSupport ) ->
            "Painopiste pyörien ulkopuolella"

        ( En, CoMOutsideSupport ) ->
            "Centre of mass outside the wheels"

        ( Fi, SteeringNotLinked ) ->
            "Kääntöpöydässä ei ole pyöriä"

        ( En, SteeringNotLinked ) ->
            "Turntable has no wheels on it"

        ( Fi, DuplicateParts ids ) ->
            String.fromInt (List.length ids) ++ " päällekkäistä kopiota"

        ( En, DuplicateParts ids ) ->
            String.fromInt (List.length ids) ++ " duplicate part(s)"

        ( Fi, FarParts ids ) ->
            String.fromInt (List.length ids) ++ " osaa kaukana autosta"

        ( En, FarParts ids ) ->
            String.fromInt (List.length ids) ++ " part(s) far from the car"

        ( Fi, OffGrid ids ) ->
            String.fromInt (List.length ids) ++ " osaa irti nastaruudukosta"

        ( En, OffGrid ids ) ->
            String.fromInt (List.length ids) ++ " part(s) off the stud grid"

        ( Fi, ExtraWheels _ ) ->
            "Ylimääräisiä pyöriä samassa kulmassa"

        ( En, ExtraWheels _ ) ->
            "Extra wheels on one corner"


{-| Localized explanation for the validation codes that need one; `Nothing`
for codes whose title says enough.
-}
validationDetail : Language -> ValidationCode -> Maybe String
validationDetail lang code =
    case ( lang, code ) of
        ( Fi, TooFewWheels _ ) ->
            Just "Autossa pitää olla vähintään kaksi maata koskettavaa pyörää."

        ( En, TooFewWheels _ ) ->
            Just "The car needs at least two wheels touching the ground."

        ( Fi, WheelCountNotEven _ ) ->
            Just "Maata koskettavia pyöriä pitää olla parillinen määrä (2, 4 tai 6). Näytä valitsee pyörät, joilla ei ole paria toisella puolella: lisää niille pari tai poista ne."

        ( En, WheelCountNotEven _ ) ->
            Just "The car needs an even number of wheels on the ground (2, 4 or 6). Show selects the wheels with no partner on the other side: add a partner or remove them."

        ( Fi, WheelOffGround _ ) ->
            Just "Ilmassa roikkuvat pyörät eivät kanna autoa eikä niitä lasketa pyörien määrään."

        ( En, WheelOffGround _ ) ->
            Just "Wheels that hang in the air carry no weight and do not count toward the wheel total."

        ( Fi, NoseOverRisk _ ) ->
            Just "Siirrä painoa kauemmas akselista tai pidennä akseliväliä."

        ( En, NoseOverRisk _ ) ->
            Just "Move weight away from that axle or lengthen the wheelbase."

        ( Fi, CoMOutsideSupport ) ->
            Just "Auto kaatuu ennen kuin se lähtee rullaamaan. Lisää pyöriä painopisteen toiselle puolelle."

        ( En, CoMOutsideSupport ) ->
            Just "The car tips over before it rolls. Add wheels on the other side of the centre of mass."

        ( Fi, SteeringNotLinked ) ->
            Just "Kiinnitä etuakseli ja pyörät kääntöpöydän alle, jotta se ohjaa."

        ( En, SteeringNotLinked ) ->
            Just "Mount the front axle and wheels under the turntable so it steers."

        ( Fi, LooseParts _ ) ->
            Just "Nämä osat eivät kiinnity autoon nastoilla, tapeilla tai akseleilla, joten ne putoavat matkalla."

        ( En, LooseParts _ ) ->
            Just "These parts are not held by studs, pins or axles, so they fall off on the way down."

        ( Fi, DuplicateParts _ ) ->
            Just "Sama osa on kahdesti samassa kohdassa. Poista ylimääräiset kopiot."

        ( En, DuplicateParts _ ) ->
            Just "The same part sits twice in one spot. Remove the extra copies."

        ( Fi, FarParts _ ) ->
            Just "Osa on yli 80 LDU:n päässä autosta. Siirrä se autoon tai poista se."

        ( En, FarParts _ ) ->
            Just "A part lies more than 80 LDU away from the car. Move it onto the car or delete it."

        ( Fi, OffGrid _ ) ->
            Just "Osa ei ole nastaruudukossa tai se on käännetty vinoon. Siirrä se nastojen päälle."

        ( En, OffGrid _ ) ->
            Just "The part is off the stud grid or turned at an angle. Move it onto the studs."

        ( Fi, ExtraWheels grams ) ->
            Just ("Yhdessä kulmassa on useampi pyörä. Ylimääräisten poisto keventää autoa " ++ String.fromInt grams ++ " g.")

        ( En, ExtraWheels grams ) ->
            Just ("A corner has more than one wheel. Removing the extras saves " ++ String.fromInt grams ++ " g.")

        _ ->
            Nothing


{-| Surface name shown in HUD telemetry pill.
-}
surfaceName : Language -> SurfaceType -> String
surfaceName lang surf =
    case ( lang, surf ) of
        ( Fi, DirtRoad ) ->
            "Hiekkatie"

        ( En, DirtRoad ) ->
            "Dirt"

        ( Fi, GravelRoad ) ->
            "Sora"

        ( En, GravelRoad ) ->
            "Gravel"

        ( Fi, ForestTrack ) ->
            "Metsätie"

        ( En, ForestTrack ) ->
            "Forest track"

        ( Fi, GrassPath ) ->
            "Polku"

        ( En, GrassPath ) ->
            "Footpath"

        ( Fi, RoughVerge ) ->
            "Piennar"

        ( En, RoughVerge ) ->
            "Verge"

        ( Fi, MeadowGrass ) ->
            "Niitty"

        ( En, MeadowGrass ) ->
            "Meadow"


{-| Audio muted label.
-}
audioMutedLabel : Language -> String
audioMutedLabel lang =
    case lang of
        Fi ->
            "Ääni pois"

        En ->
            "Muted"


{-| Audio unmuted label.
-}
audioUnmutedLabel : Language -> String
audioUnmutedLabel lang =
    case lang of
        Fi ->
            "Ääni päällä"

        En ->
            "Sound On"


{-| Reset checkpoint label.
-}
resetCheckpointLabel : Language -> String
resetCheckpointLabel lang =
    case lang of
        Fi ->
            "Palauta (R)"

        En ->
            "Respawn (R)"


{-| Countdown GO word.
-}
goBanner : Language -> String
goBanner lang =
    case lang of
        Fi ->
            "MENOKSI!"

        En ->
            "ROLL!"


{-| Checkpoint reached banner.
-}
checkpointBanner : Language -> Int -> String
checkpointBanner lang idx =
    case lang of
        Fi ->
            "Tarkistuspiste " ++ String.fromInt (idx + 1)

        En ->
            "Checkpoint " ++ String.fromInt (idx + 1)


{-| Split label prefix.
-}
splitLabel : Language -> String
splitLabel lang =
    case lang of
        Fi ->
            "Väliaika"

        En ->
            "Split"


{-| Scraping warning badge.
-}
warningScraping : Language -> String
warningScraping lang =
    case lang of
        Fi ->
            "RAAPII"

        En ->
            "SCRAPING"


{-| Tipping hazard badge.
-}
warningTipping : Language -> String
warningTipping lang =
    case lang of
        Fi ->
            "KAATUU"

        En ->
            "TIPPING"


{-| Off-track warning badge.
-}
warningOffTrack : Language -> String
warningOffTrack lang =
    case lang of
        Fi ->
            "ULKONA"

        En ->
            "OFFROAD"


{-| Inspect car button label.
-}
inspectCarButton : Language -> String
inspectCarButton lang =
    case lang of
        Fi ->
            "Takaisin varikolle"

        En ->
            "Garage / Inspect"


{-| Simple car crash headline.
-}
crashHeadline : Language -> String
crashHeadline lang =
    case lang of
        Fi ->
            "Auts! Autosi hajosi kappaleiksi!"

        En ->
            "Ouch! Your car broke into pieces!"


{-| Crash reason headline.
-}
crashReasonText : Language -> CrashReason -> String
crashReasonText lang reason =
    case ( lang, reason ) of
        ( Fi, StructuralCollapse ) ->
            "Romuttui! Auto hajosi palikoiksi."

        ( En, StructuralCollapse ) ->
            "Wrecked! Your car broke into bricks."

        ( Fi, RolloverTumble ) ->
            "Mäkiauto kierähti ympäri!"

        ( En, RolloverTumble ) ->
            "Rollover Wipeout!"

        ( Fi, OffMountainDrop ) ->
            "Suistuit tieltä!"

        ( En, OffMountainDrop ) ->
            "Off the Road!"


{-| Crash recovery countdown hint.
-}
recoveryHint : Language -> String
recoveryHint lang =
    case lang of
        Fi ->
            "Palautetaan viimeisimmälle tarkistuspisteelle..."

        En ->
            "Recovering to last checkpoint (press R to skip)..."


{-| Shown under the wreck headline while the broken car is rebuilt.
-}
wreckedHint : Language -> String
wreckedHint lang =
    case lang of
        Fi ->
            "Liikaa kolhuja. Auto kootaan uudelleen viimeisimmällä tarkistuspisteellä..."

        En ->
            "Too many crashes. Rebuilding your car at the last checkpoint..."


{-| HUD label of the car's damage skeleton.
-}
damageLabel : Language -> String
damageLabel lang =
    case lang of
        Fi ->
            "Vahinko"

        En ->
            "Damage"


{-| Accessible label of the interactive damage panel when held to brake.
-}
damageBrakeLabel : Language -> String
damageBrakeLabel lang =
    case lang of
        Fi ->
            "Jarru — pidä painettuna"

        En ->
            "Brake — tap and hold"


{-| Short brake caption displayed on the damage panel pedal.
-}
damageBrakeCaption : Language -> String
damageBrakeCaption lang =
    case lang of
        Fi ->
            "JARRU"

        En ->
            "BRAKE"


{-| HUD line with the distance left to the next checkpoint.
-}
metersToNextCheckpointLabel : Language -> Int -> String
metersToNextCheckpointLabel lang metres =
    case lang of
        Fi ->
            String.fromInt metres ++ " m rastiin"

        En ->
            String.fromInt metres ++ " m to checkpoint"


{-| HUD button that leaves a race once the car has stopped.
-}
exitRaceLabel : Language -> String
exitRaceLabel lang =
    case lang of
        Fi ->
            "Poistu"

        En ->
            "Exit"


{-| Notice while the race waits for its lost 3D graphics (WebGL context)
to come back.
-}
graphicsRestoring : Language -> String
graphicsRestoring lang =
    case lang of
        Fi ->
            "Grafiikkaa palautetaan…"

        En ->
            "Restoring graphics…"


{-| Notice when the lost 3D graphics (WebGL context) could not be restored
after several tries.
-}
graphicsFailed : Language -> String
graphicsFailed lang =
    case lang of
        Fi ->
            "Grafiikkaa ei voitu palauttaa"

        En ->
            "Graphics could not be restored"


{-| Button under `graphicsFailed`: leave the race for the garage.
-}
graphicsBackToGarage : Language -> String
graphicsBackToGarage lang =
    case lang of
        Fi ->
            "Takaisin talliin"

        En ->
            "Back to the garage"


{-| Finish overlay headline.
-}
finishedHeadline : Language -> String
finishedHeadline lang =
    case lang of
        Fi ->
            "Maali saavutettu!"

        En ->
            "Finish Line Crossed!"


{-| New personal best badge.
-}
newRecordBadge : Language -> String
newRecordBadge lang =
    case lang of
        Fi ->
            "UUSI RATAENNÄTYS!"

        En ->
            "NEW PERSONAL BEST!"


{-| Race again CTA.
-}
raceAgainButton : Language -> String
raceAgainButton lang =
    case lang of
        Fi ->
            "Laske uudelleen"

        En ->
            "Race Again"


{-| Swap car or track button.
-}
changeCarButtonFallback : String
changeCarButtonFallback =
    "Change Car"


{-| Swap car or track CTA.
-}
changeCarLabel : Language -> String
changeCarLabel lang =
    case lang of
        Fi ->
            "Vaihda auto tai rata"

        En ->
            changeCarButtonFallback


{-| Handbrake pill button label.
-}
handbrakeHint : Language -> String
handbrakeHint lang =
    case lang of
        Fi ->
            "Liuku"

        En ->
            "DRIFT"


{-| Heading of the menu card that opens the car editor.
-}
buildCarHeading : Language -> String
buildCarHeading lang =
    case lang of
        Fi ->
            "Rakenna oma auto"

        En ->
            "Build your own car"


{-| Hint under the car editor heading: pick a base to build on.
-}
buildCarHint : Language -> String
buildCarHint lang =
    case lang of
        Fi ->
            "Valitse alusta. Pyörät ovat valmiina, rakenna korin palikoista ja väritä se."

        En ->
            "Pick a base. The wheels are on already: build the body and colour it."


{-| Garage button that opens the car in the car editor again.
-}
editCarButton : Language -> String
editCarButton lang =
    case lang of
        Fi ->
            "Muokkaa autoa"

        En ->
            "Edit car"


{-| Open builder button on setup screen.
-}
openBuilderButton : Language -> String
openBuilderButton lang =
    case lang of
        Fi ->
            "Rakenna oma mäkiauto"

        En ->
            "Build your own soapbox"


{-| Subtext under open builder button.
-}
openBuilderSubtext : Language -> String
openBuilderSubtext lang =
    case lang of
        Fi ->
            "Vaihda alustaa, lisää palikoita tai tee varikkotarkastus"

        En ->
            "Change chassis, add bricks or run garage inspection"


{-| 1 Player mode label.
-}
singlePlayerModeLabel : Language -> String
singlePlayerModeLabel lang =
    case lang of
        Fi ->
            "Yksinpeli (1P)"

        En ->
            "Single Player (1P)"


{-| 2 Player split-screen mode label.
-}
splitScreenModeLabel : Language -> String
splitScreenModeLabel lang =
    case lang of
        Fi ->
            "Jaettu ruutu (2P)"

        En ->
            "Split Screen (2P)"


{-| Heading for bottom player options section.
-}
playerOptionsHeading : Language -> String
playerOptionsHeading lang =
    case lang of
        Fi ->
            "Pelaajat & Moninpeli"

        En ->
            "Players & Multiplayer"


{-| Tab label for car presets and starter bases in builder.
-}
carsAndBasesTab : Language -> String
carsAndBasesTab lang =
    case lang of
        Fi ->
            "Autot & alustat"

        En ->
            "Cars & chassis"


{-| Tab label for opening builds in builder.
-}
copyBuildCodeButton : Language -> String
copyBuildCodeButton lang =
    case lang of
        Fi ->
            "Kopioi rakennelman koodi"

        En ->
            "Copy build code"


openBuildTab : Language -> String
openBuildTab lang =
    case lang of
        Fi ->
            "Avaa malli"

        En ->
            "Open build"


{-| Tab label for garage inspection in builder.
-}
garageTab : Language -> String
garageTab lang =
    reviewTab lang


{-| Tab label for evaluation/review in builder.
-}
reviewTab : Language -> String
reviewTab lang =
    case lang of
        Fi ->
            "Arvostele"

        En ->
            "Review"


{-| Tab label for starter bases in builder.
-}
basesTab : Language -> String
basesTab lang =
    case lang of
        Fi ->
            "Alustat"

        En ->
            "Bases"


readyToRaceBanner : Language -> String
readyToRaceBanner lang =
    case lang of
        Fi ->
            "⭐⭐⭐ VALMIS MÄKEEN"

        En ->
            "⭐⭐⭐ READY TO RACE"


needsFixBanner : Language -> String
needsFixBanner lang =
    case lang of
        Fi ->
            "⚠️ VAATII KORJAUSTA"

        En ->
            "⚠️ NEEDS FIX"


needsPolishBanner : Language -> String
needsPolishBanner lang =
    case lang of
        Fi ->
            "ℹ️ VIIMEISTELTÄVISSÄ"

        En ->
            "ℹ️ CAN BE POLISHED"


{-| Tab label for brick palette / parts in builder.
-}
buildTab : Language -> String
buildTab lang =
    case lang of
        Fi ->
            "Palikat"

        En ->
            "Bricks"


{-| Hot seat tab label.
-}
hotSeatTabLabel : Language -> String
hotSeatTabLabel lang =
    case lang of
        Fi ->
            "Paikallispeli (Hot seat)"

        En ->
            "Local Play (Hot seat)"


{-| Network play tab label.
-}
networkTabLabel : Language -> String
networkTabLabel lang =
    case lang of
        Fi ->
            "Verkkopeli (Multiplayer)"

        En ->
            "Network Play (Multiplayer)"


{-| Single player description.
-}
hotSeatSingleDesc : Language -> String
hotSeatSingleDesc lang =
    case lang of
        Fi ->
            "Yksinpeli: aja kelloa vastaan ja paranna radan ennätysaikaa."

        En ->
            "Solo time trial: race against the clock and beat track records."


{-| Split screen description.
-}
hotSeatSplitDesc : Language -> String
hotSeatSplitDesc lang =
    case lang of
        Fi ->
            "Jaettu ruutu tällä laitteella kahdelle pelaajalle (P1: Nuolinäppäimet / P2: WASD)."

        En ->
            "Split-screen on this device for 2 players (P1: Arrows / P2: WASD)."


{-| Network 2 players section title.
-}
networkTwoPlayersTitle : Language -> String
networkTwoPlayersTitle lang =
    case lang of
        Fi ->
            "2 Pelaajan verkkokisa"

        En ->
            "2-Player Network Race"


{-| Network 2 players description.
-}
networkTwoPlayersDesc : Language -> String
networkTwoPlayersDesc lang =
    case lang of
        Fi ->
            "Luo kahden pelaajan huone. Toinen pelaaja skannaa QR-koodin puhelimellaan ja liittyy kisaan."

        En ->
            "Create a 2-player room. The second player scans the QR code with their phone to join."


{-| Network host grid section title.
-}
networkHostGridTitle : Language -> String
networkHostGridTitle lang =
    case lang of
        Fi ->
            "Isännöi moninpeliä (Ruudukko / max 8)"

        En ->
            "Host Multiplayer (Grid / max 8)"


{-| Network host grid description.
-}
networkHostGridDesc : Language -> String
networkHostGridDesc lang =
    case lang of
        Fi ->
            "Isännöi kisaa isolla ruudulla (äly-TV / PC). Pelaajat liittyvät puhelimillaan ja isäntä näyttää live-ruudukkonäkymän."

        En ->
            "Host on a big screen (Smart TV / PC). Players join on phones; host displays the live multi-camera grid."


{-| Network join section title.
-}
networkJoinTitle : Language -> String
networkJoinTitle lang =
    case lang of
        Fi ->
            "Liity peliin"

        En ->
            "Join Room"


{-| Create 2-player room button label.
-}
createTwoPlayerRoomButton : Language -> String
createTwoPlayerRoomButton lang =
    case lang of
        Fi ->
            "Luo 2P-peli"

        En ->
            "Create 2P Race"


{-| Create grid session button label.
-}
createGridRoomButton : Language -> String
createGridRoomButton lang =
    case lang of
        Fi ->
            "Luo ruudukkohuone"

        En ->
            "Create Grid Room"


{-| Join room button label.
-}
joinRoomButton : Language -> String
joinRoomButton lang =
    case lang of
        Fi ->
            "Liity"

        En ->
            "Join"


{-| Scan QR button label.
-}
scanQrButton : Language -> String
scanQrButton lang =
    case lang of
        Fi ->
            "Lue QR-koodi"

        En ->
            "Scan QR"


{-| Copy room link button label.
-}
copyRoomLinkButton : Language -> String
copyRoomLinkButton lang =
    case lang of
        Fi ->
            "Kopioi linkki"

        En ->
            "Copy link"


{-| Waiting for second player status text.
-}
waitingForPlayerTwo : Language -> String
waitingForPlayerTwo lang =
    case lang of
        Fi ->
            "Odotetaan toista pelaajaa (1/2)..."

        En ->
            "Waiting for second player to join (1/2)..."


{-| Both players ready status text.
-}
bothPlayersReady : Language -> String
bothPlayersReady lang =
    case lang of
        Fi ->
            "Molemmat pelaajat liittyneet (2/2)!"

        En ->
            "Both players joined (2/2)!"


{-| Start multiplayer race button label.
-}
startMultiplayerRaceButton : Language -> String
startMultiplayerRaceButton lang =
    case lang of
        Fi ->
            "Aloita kisa!"

        En ->
            "Start Race!"


{-| Leave / cancel room button label.
-}
leaveRoomButton : Language -> String
leaveRoomButton lang =
    case lang of
        Fi ->
            "Poistu huoneesta"

        En ->
            "Leave Room"


{-| Words of the room connection banner (host lost, reconnecting, a change of
host) over the race and the garage, its Leave the lobby's `leaveRoomButton`.
-}
connectionLabels : Language -> MultiplayerUI.ConnectionLabels
connectionLabels lang =
    let
        shared =
            case lang of
                Fi ->
                    MultiplayerUI.finnishConnectionLabels

                En ->
                    MultiplayerUI.englishConnectionLabels
    in
    -- Leave says what the lobby's Leave button says.
    { shared | leave = leaveRoomButton lang }


{-| Shown beside a room seat whose player dropped out while the room keeps it.
-}
seatReconnectingLabel : Language -> String
seatReconnectingLabel lang =
    case lang of
        Fi ->
            "yhdistää…"

        En ->
            "reconnecting…"


{-| Waiting for host to start race status text.
-}
waitingForHostToStart : Language -> String
waitingForHostToStart lang =
    case lang of
        Fi ->
            "Odotetaan isännän käynnistävän kisan..."

        En ->
            "Waiting for host to start the race..."



-- BUILD HISTORY (the car editor's bases drawer)


{-| Heading of the saved builds in the bases drawer.
-}
buildHistoryHeading : Language -> String
buildHistoryHeading lang =
    case lang of
        Fi ->
            "Aiemmat rakennelmat"

        En ->
            "Previous builds"


{-| Shown in place of the saved builds before there are any.
-}
buildHistoryEmpty : Language -> String
buildHistoryEmpty lang =
    case lang of
        Fi ->
            "Rakennelmasi tallentuvat tähän, kun rakennat."

        En ->
            "Your builds are saved here as you build."


{-| Badge of the saved build that is open in the editor.
-}
buildHistoryCurrent : Language -> String
buildHistoryCurrent lang =
    case lang of
        Fi ->
            "Työn alla"

        En ->
            "In progress"


{-| Notice after a saved build was opened again.
-}
buildHistoryRestored : Language -> String
buildHistoryRestored lang =
    case lang of
        Fi ->
            "↺ Aiempi rakennelma palautettu"

        En ->
            "↺ Earlier build restored"


{-| The part count of a saved build.
-}
buildHistoryParts : Language -> Int -> String
buildHistoryParts lang n =
    case lang of
        Fi ->
            String.fromInt n ++ " osaa"

        En ->
            String.fromInt n ++ " parts"


{-| How long ago a build was saved, from its age in milliseconds.
-}
buildHistoryAge : Language -> Int -> String
buildHistoryAge lang ms =
    let
        minutes =
            ms // 60000

        hours =
            minutes // 60

        days =
            hours // 24

        say fi en =
            case lang of
                Fi ->
                    fi

                En ->
                    en
    in
    if minutes < 1 then
        say "juuri nyt" "just now"

    else if hours < 1 then
        String.fromInt minutes ++ say " min sitten" " min ago"

    else if days < 1 then
        String.fromInt hours ++ say " t sitten" " h ago"

    else
        String.fromInt days ++ say " pv sitten" " d ago"


{-| Label of a saved build's card, which opens it again.
-}
restoreBuildLabel : Language -> String -> String
restoreBuildLabel lang name =
    case lang of
        Fi ->
            "Palauta rakennelma: " ++ name

        En ->
            "Restore build: " ++ name



-- GROUPING LOCK AND BASE LOCK (the car editor's palette row)


{-| Grouping lock button when the selection is exactly one group.
-}
groupLockedLabel : Language -> String
groupLockedLabel lang =
    case lang of
        Fi ->
            "Ryhmä lukittu (paina vapauttaaksesi palikat)"

        En ->
            "Group locked (press to release the bricks)"


{-| Grouping lock button when the selection can be merged into one group.
-}
groupOpenLabel : Language -> String
groupOpenLabel lang =
    case lang of
        Fi ->
            "Ryhmä auki (paina lukitaksesi valitut palikat yhdeksi ryhmäksi)"

        En ->
            "Group open (press to lock the selected bricks into one group)"


{-| Grouping lock button when nothing is selected.
-}
groupDisabledLabel : Language -> String
groupDisabledLabel lang =
    case lang of
        Fi ->
            "Valitse palikoita ryhmitelläksesi ne"

        En ->
            "Select bricks to group them"


{-| Base lock button while the starter base is locked.
-}
baseLockedLabel : Language -> String
baseLockedLabel lang =
    case lang of
        Fi ->
            "Alusta lukittu (paina avataksesi alustan muokkaus)"

        En ->
            "Base locked (press to unlock and edit the chassis)"


{-| Base lock button while the starter base is unlocked.
-}
baseUnlockedLabel : Language -> String
baseUnlockedLabel lang =
    case lang of
        Fi ->
            "Alusta avattu (paina lukitaksesi alusta)"

        En ->
            "Base unlocked (press to lock the chassis)"


{-| Short caption under the base lock icon.
-}
baseLockCaption : Language -> String
baseLockCaption lang =
    case lang of
        Fi ->
            "Alusta"

        En ->
            "Base"


{-| Builder tab that opens the share dialog.
-}
shareTab : Language -> String
shareTab lang =
    case lang of
        Fi ->
            "Jaa"

        En ->
            "Share"


{-| Title of the car editor's share dialog.
-}
shareDialogTitle : Language -> String
shareDialogTitle lang =
    case lang of
        Fi ->
            "Jaa auto"

        En ->
            "Share your car"


{-| Label of a dialog's close (X) button.
-}
closeDialog : Language -> String
closeDialog lang =
    case lang of
        Fi ->
            "Sulje"

        En ->
            "Close"


{-| Label of the share dialog's read-only build link.
-}
shareCodeLabel : Language -> String
shareCodeLabel lang =
    case lang of
        Fi ->
            "Auton rakennuslinkki"

        En ->
            "The car's build link"


{-| Share dialog button that copies the build link.
-}
copyShareLink : Language -> String
copyShareLink lang =
    case lang of
        Fi ->
            "Kopioi linkki"

        En ->
            "Copy link"


{-| Status after the share dialog copied the build link.
-}
shareCopied : Language -> String
shareCopied lang =
    case lang of
        Fi ->
            "Linkki kopioitu leikepöydälle"

        En ->
            "Link copied to the clipboard"


{-| Share dialog button that downloads the build as a BrickLink Studio file.
-}
shareDownloadIo : Language -> String
shareDownloadIo lang =
    case lang of
        Fi ->
            "Lataa BrickLink Studio -tiedostona (.io)"

        En ->
            "Download as a BrickLink Studio file (.io)"


{-| Caption under the share dialog's QR code.
-}
qrShareCaption : Language -> String
qrShareCaption lang =
    case lang of
        Fi ->
            "Skannaa puhelimella ja jatka rakentamista siellä."

        En ->
            "Scan with your phone to keep building there."


{-| Open-build drawer button that opens a build from the clipboard.
-}
pasteFromClipboard : Language -> String
pasteFromClipboard lang =
    case lang of
        Fi ->
            "Liitä leikepöydältä"

        En ->
            "Paste from the clipboard"


{-| Paste error when the clipboard holds no text.
-}
clipboardEmpty : Language -> String
clipboardEmpty lang =
    case lang of
        Fi ->
            "Leikepöydällä ei ole tekstiä."

        En ->
            "The clipboard holds no text."


{-| Paste error when the browser has no clipboard API.
-}
clipboardUnavailable : Language -> String
clipboardUnavailable lang =
    case lang of
        Fi ->
            "Leikepöytää ei voi lukea tässä selaimessa. Liitä linkki tekstikenttään."

        En ->
            "This browser cannot read the clipboard. Paste the link into the text field."


{-| Paste error when reading the clipboard was refused.
-}
clipboardDenied : Language -> String
clipboardDenied lang =
    case lang of
        Fi ->
            "Leikepöydän lukeminen estettiin. Salli leikepöytä selaimen asetuksista tai liitä linkki tekstikenttään."

        En ->
            "Reading the clipboard was blocked. Allow clipboard access in the browser settings or paste the link into the text field."


{-| Share dialog note for a build too big for a QR code: its link's
`length` and the `limit` (`Racer.QrShare.maxQrLength`).
-}
qrTooLarge : Language -> Int -> Int -> String
qrTooLarge lang length limit =
    case lang of
        Fi ->
            "Auto on liian iso QR-koodiksi (linkissä " ++ String.fromInt length ++ " merkkiä, enintään " ++ String.fromInt limit ++ "). Kopioi linkki ja avaa se puhelimella."

        En ->
            "This car is too big for a QR code (its link has " ++ String.fromInt length ++ " characters, at most " ++ String.fromInt limit ++ "). Copy the link and open it on your phone."


{-| Notice after a scanned car build was opened in the editor.
-}
qrScanOpened : Language -> String
qrScanOpened lang =
    case lang of
        Fi ->
            "Skannattu auto avattu"

        En ->
            "Scanned car opened"


{-| A scanned code is a Brick Sails link.
-}
qrScanSailsLink : Language -> String
qrScanSailsLink lang =
    case lang of
        Fi ->
            "Tämä QR-koodi on Maata näkyvissä! -pelin linkki, ei auto. Skannaa Pienajoista jaettu auto."

        En ->
            "This QR code is a Brick Sails link, not a car. Scan a car shared from Brick Racers."


{-| A scanned code is a Brick Play link.
-}
qrScanPlayLink : Language -> String
qrScanPlayLink lang =
    case lang of
        Fi ->
            "Tämä QR-koodi on Rakenna-sovelluksen linkki, ei auto. Skannaa Pienajoista jaettu auto."

        En ->
            "This QR code is a Brick Play link, not a car. Scan a car shared from Brick Racers."


{-| A scanned code is a room invitation, not a car build.
-}
qrScanRoomLink : Language -> String
qrScanRoomLink lang =
    case lang of
        Fi ->
            "Tämä QR-koodi on huoneen kutsu, ei auto. Liity huoneeseen tallista."

        En ->
            "This QR code is a room invitation, not a car. Join rooms from the garage."


{-| A scanned code holds no car build link.
-}
qrScanNotABuild : Language -> String
qrScanNotABuild lang =
    case lang of
        Fi ->
            "QR-koodissa ei ole auton rakennuslinkkiä."

        En ->
            "That QR code holds no car build link."


{-| A scanned build link that cannot be decoded as a car.
-}
qrScanNotACar : Language -> String
qrScanNotACar lang =
    case lang of
        Fi ->
            "Skannattua autoa ei voitu lukea."

        En ->
            "The scanned build could not be read as a car."


{-| Tooltip / aria-label for the fullscreen toggle button when windowed.
-}
fullscreenLabel : Language -> String
fullscreenLabel lang =
    case lang of
        Fi ->
            "Koko näyttö"

        En ->
            "Fullscreen"


{-| Tooltip / aria-label for the fullscreen toggle button when in fullscreen.
-}
exitFullscreenLabel : Language -> String
exitFullscreenLabel lang =
    case lang of
        Fi ->
            "Poistu koko näytöstä"

        En ->
            "Exit fullscreen"


{-| Tooltip / aria-label for the help button in the builder top bar.
-}
helpLabel : Language -> String
helpLabel lang =
    case lang of
        Fi ->
            "Ohje"

        En ->
            "Help"


{-| Title of the car builder help modal.
-}
buildHelpTitle : Language -> String
buildHelpTitle lang =
    case lang of
        Fi ->
            "Auton rakentaminen"

        En ->
            "Building a car"


{-| Overview paragraph in the car builder help modal.
-}
buildCarModeHelp : Language -> String
buildCarModeHelp lang =
    case lang of
        Fi ->
            "Rakenna mäkiauto alustan päälle. Hyvässä autossa on pyörät, istuin, ohjauspyörä ja tasapainoinen painopiste."

        En ->
            "Build a soapbox car on the starter base. A good car has wheels, a seat, a steering wheel and a balanced centre of mass."


{-| Builder help row on mouse, touch and keyboard controls.
-}
buildControlsHelp : Language -> String
buildControlsHelp lang =
    case lang of
        Fi ->
            "Vedä palikkaa siirtääksesi, tyhjää tilaa liikuttaaksesi kameraa, kahdella sormella tai oikealla napilla kierrä, nipistä/rullaa zoomaa, kaksoisnapauta siirtotilaa varten. Näppäimet: Ctrl+Z/Y kumoa/uudelleen, Ctrl+C/X/V/D/A, WASD/QE, nuolet, Delete/Backspace, Esc."

        En ->
            "Drag a brick to move, empty space to pan, two fingers or right drag to orbit, pinch/wheel to zoom, double-tap for Move Mode. Keys: Ctrl+Z/Y undo/redo, Ctrl+C/X/V/D/A, WASD/QE, Arrows, Delete/Backspace, Esc."


{-| Builder help row on Xbox / standard gamepad controls.
-}
buildGamepadHelp : Language -> String
buildGamepadHelp lang =
    case lang of
        Fi ->
            "Peliohjain (Xbox): RS kamera, R3 sovita/lukko, LT/RT zoom tai laske/nosta, LS siirrä tai selaa palikoita & ryhmiä, D-Pad osa & väri, A lisää, B poista valinta, X poista/tee uudelleen, Y käännä (+suunta: 4-suuntakääntö) tai valitse viimeisin, View monista/kumoa, L3 askel, LB/RB välilehdet, Start ohje"

        En ->
            "Controller (Xbox): RS orbit, R3 fit/lock, LT/RT zoom or lower/raise, LS nudge or cycle bricks & categories, D-Pad part & colour, A add, B deselect, X delete/redo, Y turn (+dir: 4-way turn/tip) or reselect, View duplicate/undo, L3 step, LB/RB tabs, Start help"


{-| Builder help modal button to leave the editor without saving.
-}
leaveWithoutSaving : Language -> String
leaveWithoutSaving lang =
    case lang of
        Fi ->
            "Poistu tallentamatta"

        En ->
            "Leave without saving"


{-| Builder action label for saving and returning to the garage.
-}
toTheGarageLabel : Language -> String
toTheGarageLabel lang =
    case lang of
        Fi ->
            "Talliin"

        En ->
            "To the garage"


{-| Vertical heading for the main menu game settings card.
-}
configHeading : Language -> String
configHeading lang =
    case lang of
        Fi ->
            "Asetukset"

        En ->
            "Settings"


{-| Vertical heading for the main menu racers / crew card.
-}
racersHeading : Language -> String
racersHeading lang =
    case lang of
        Fi ->
            "Kilpailijat"

        En ->
            "Racers"


{-| Accessible label for the SVG race-mode preview graphic.
-}
crewVisualLabel : Language -> String
crewVisualLabel lang =
    case lang of
        Fi ->
            "Kilpailutilan esikatselu"

        En ->
            "Race mode preview"


{-| Toggle label for Sturdy / No-Damage car mode when active.
-}
noDamageLabel : Language -> String
noDamageLabel lang =
    case lang of
        Fi ->
            "Kestävä auto (ei vaurioita)"

        En ->
            "Sturdy car (no damage)"


{-| Status label when car damage is enabled.
-}
damageOnLabel : Language -> String
damageOnLabel lang =
    case lang of
        Fi ->
            "Vauriot päällä"

        En ->
            "Car damage on"


{-| Toggle/status label when PB pace ghost comparison is enabled.
-}
ghostCarOnLabel : Language -> String
ghostCarOnLabel lang =
    case lang of
        Fi ->
            "Haamuvertailu päällä"

        En ->
            "Pace ghost on"


{-| Toggle/status label when PB pace ghost comparison is disabled.
-}
ghostCarOffLabel : Language -> String
ghostCarOffLabel lang =
    case lang of
        Fi ->
            "Haamuvertailu pois"

        En ->
            "Pace ghost off"


{-| Status label when sound effects are enabled.
-}
audioOnLabel : Language -> String
audioOnLabel lang =
    case lang of
        Fi ->
            "Äänet päällä"

        En ->
            "Sound on"


{-| Status label when sound effects are muted.
-}
audioOffLabel : Language -> String
audioOffLabel lang =
    case lang of
        Fi ->
            "Äänet pois"

        En ->
            "Sound muted"


{-| Action label for the music mute toggle button.
-}
musicLabel : Language -> Bool -> String
musicLabel lang muted =
    if muted then
        case lang of
            Fi ->
                "Musiikki päälle"

            En ->
                "Music on"

    else
        case lang of
            Fi ->
                "Musiikki pois"

            En ->
                "Music off"


{-| Status label when background music is enabled.
-}
musicOnLabel : Language -> String
musicOnLabel lang =
    case lang of
        Fi ->
            "Musiikki päällä"

        En ->
            "Music on"


{-| Status label when background music is muted.
-}
musicOffLabel : Language -> String
musicOffLabel lang =
    case lang of
        Fi ->
            "Musiikki pois"

        En ->
            "Music off"


{-| Tooltip / aria-label for the header language toggle button.
-}
languageSwitchLabel : Language -> String
languageSwitchLabel lang =
    case lang of
        Fi ->
            "Vaihda kieleksi englanti (EN)"

        En ->
            "Switch language to Finnish (FI)"


{-| Title of the main menu help modal.
-}
garageHelpTitle : Language -> String
garageHelpTitle lang =
    case lang of
        Fi ->
            "Pienajot — Ohje"

        En ->
            "Brick Racers — Help"


{-| Garage help row explaining car building and 2P car slots.
-}
garageHelpCars : Language -> String
garageHelpCars lang =
    case lang of
        Fi ->
            "Rakenna oma mäkiauto palikoista tai valitse valmis alusta. Kaksinpelissä P1 ja P2 voivat muokata omia autojaan."

        En ->
            "Build your own soapbox car from bricks or pick a starter base. In 2-player mode, P1 and P2 can each edit their own car."


{-| Garage help row explaining track axes, steepness, preview and seed code.
-}
garageHelpTrack : Language -> String
garageHelpTrack lang =
    case lang of
        Fi ->
            "Valitse radan maasto, vuodenaika, sää ja jyrkkyys tai arvo uusi rata. Napsauta radan koodia muokataksesi sitä tai kopioi se kopiointipainikkeella."

        En ->
            "Pick the track biome, season, weather and steepness, or roll a new random seed. Click the track code to edit it, or use the copy button to copy it."


{-| Garage help row explaining solo, 2-gamepad split-screen and online rooms.
-}
garageHelpMultiplayer : Language -> String
garageHelpMultiplayer lang =
    case lang of
        Fi ->
            "Valitse 1P, 2P jaettu ruutu tai 2–8P verkkohuone. Toisen peliohjaimen kytkeminen käynnistää jaetun ruudun automaattisesti!"

        En ->
            "Pick 1P, 2P split screen, or a 2–8P online room. Connecting a second gamepad automatically enables split screen!"


{-| Garage help row summarizing keyboard, touch/tilt and Xbox controller bindings.
-}
garageHelpControls : Language -> String
garageHelpControls lang =
    case lang of
        Fi ->
            "Näppäimistö (1P): A/D tai ←/→ ohjaa, W/↑ kyyristy, S/↓ jarru, Space käsijarru, R palaa, 2 vaihtaa 1P/2P. 2P: P1 WASD+Space, P2 nuolet+Enter/Shift. Kosketus: kallista ohjataksesi/jarruttaaksesi tai käytä näytön nappeja. Xbox (valikko): D-Pad/LS, A valitse, X auto, Y rata, LB/RB P1/P2, View mykistä, Start ohje. Kisassa: LS ohjaa, RT/A kyyristy, LT/X jarru, B/LB/RB käsijarru, Y palaa, L3 mykistä, R3 kamera, Start uusi yritys, View valikkoon."

        En ->
            "Keyboard (1P): A/D or ←/→ steer, W/↑ tuck, S/↓ brake, Space handbrake, R respawn, 2 toggles 1P/2P. 2P: P1 WASD+Space, P2 Arrows+Enter/Shift. Touch: tilt to steer/brake or use on-screen buttons. Xbox (menu): D-Pad/LS, A select, X car, Y track, LB/RB P1/P2, View mute, Start help. Race: LS steer, RT/A tuck, LT/X brake, B/LB/RB handbrake, Y respawn, L3 mute, R3 camera, Start restart, View menu."


{-| Garage help row explaining local storage, link sharing and WebRTC signaling privacy.
-}
garageHelpPrivacy : Language -> String
garageHelpPrivacy lang =
    case lang of
        Fi ->
            "Tietosuoja: Yksinpeli ja tallennetut autot pysyvät omalla laitteellasi, ja jakolinkit pakkaavat auton osoitteen #-osaan. Verkkohuoneissa Cloudflaren välityspalvelin välittää vain salatun vertaisyhteyden (WebRTC, tarvittaessa salattu TURN) muodostuksen — mitään ei tallenneta palvelimelle, ja huone tyhjenee kun pelaajat poistuvat (tai 15 min kuluttua ilman isäntää)."

        En ->
            "Privacy: Solo play and saved cars stay on your device, and share links pack the car into the URL # fragment. Online rooms use Cloudflare signaling only to establish encrypted peer-to-peer WebRTC connections (and encrypted TURN if needed) — nothing is stored on the server, and rooms clear when players leave (or after 15 min without a host)."


{-| Label for the graphics quality cycling control.
-}
qualityModeLabel : Language -> String
qualityModeLabel lang =
    case lang of
        Fi ->
            "Grafiikka"

        En ->
            "Graphics"


{-| Label for automatic adaptive graphics quality.
-}
qualityAutoLabel : Language -> String
qualityAutoLabel lang =
    case lang of
        Fi ->
            "Automaattinen"

        En ->
            "Auto"


{-| Label for the High graphics quality tier.
-}
qualityHighLabel : Language -> String
qualityHighLabel lang =
    case lang of
        Fi ->
            "Korkea"

        En ->
            "High"


{-| Label for the Balanced graphics quality tier.
-}
qualityBalancedLabel : Language -> String
qualityBalancedLabel lang =
    case lang of
        Fi ->
            "Tasapainoinen"

        En ->
            "Balanced"


{-| Label for the Low graphics quality tier.
-}
qualityLowLabel : Language -> String
qualityLowLabel lang =
    case lang of
        Fi ->
            "Kevyt"

        En ->
            "Low"


{-| Combined status text for the active graphics quality mode (plus the active
tier in parentheses when `auto` is selected).
-}
qualityStatusLabel : Language -> String -> String -> String
qualityStatusLabel lang modeLabel activeTierLabel =
    if modeLabel == qualityAutoLabel lang then
        qualityModeLabel lang ++ ": " ++ modeLabel ++ " (" ++ activeTierLabel ++ ")"

    else
        qualityModeLabel lang ++ ": " ++ modeLabel
