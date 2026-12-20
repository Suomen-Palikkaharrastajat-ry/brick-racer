module Racer.Render exposing
    ( QualityOptions
    , RenderCarSlot
    , buildCarWorldMatrix
    , carPlacedParts
    , carStyleFor
    , renderCarWithStyleAndSpins
    , renderGarageViewport
    , renderRaceViewport
    , renderRaceViewportMulti
    , renderRaceViewportMultiWithQuality
    , renderVehicle
    , subAssemblyParentMatrix
    )

{-| WebGL rendering compositor for Brick Racer's Garage Inspector and 3D Race View.

Combines the brick sky, chunked countryside terrain in the brick look
(`Racer.TerrainMesh`), frustum culling (`Render.Instanced.frustumFromMatrix`),
brick-built scenery, arches and debris from catalog models (`Racer.Scenery`),
articulated brick sub-assemblies (`Render.Scene.renderSceneWithTransform`) and
ground contact shadows.

Every canvas is marked `data-webgl-release`, so `webgl-release.js` frees its
WebGL context once Elm has dropped it from the page.

-}

import Array
import Game.MapParams exposing (MapParams)
import Game.Quality as Quality exposing (QualityTier(..))
import Html exposing (Html)
import Html.Attributes as Attr
import Math.Matrix4 as Mat4 exposing (Mat4)
import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Racer.Analyze exposing (CarMeshBundle, CarSubAssembly(..), DynamicSubMesh)
import Racer.Debris exposing (DebrisPiece, PlacedPart)
import Racer.Precipitation as Rain
import Racer.Scenery as Scenery exposing (Props)
import Racer.TerrainMesh exposing (TrackChunk, TrackRenderBundle)
import Racer.TerrainShader as TerrainShader exposing (TerrainVertex)
import Racer.Track as Track
import Racer.Types exposing (GeneratedTrack, PhysicsState, SteeringMechanism(..), VehicleSpec, WheelSpec, lduPerMeter, lduToMeters)
import Racer.World as World
import Render.Camera as Camera exposing (Camera)
import Render.Instanced as Instanced
import Render.Scene as Scene
import Render.Style as Style
import WebGL


{-| Scale matrix converting normalized Car Space (`1 unit = 1 LDU`) into world meters (`160 LDU = 1 m`).
-}
lduToMetersMatrix : Mat4
lduToMetersMatrix =
    let
        s =
            1.0 / lduPerMeter
    in
    Mat4.makeScale3 s s s


{-| Match brick plastic lighting direction and vibrance to each course's sky palette.
-}
carStyleFor : MapParams -> Style.Style
carStyleFor map =
    let
        pal =
            TerrainShader.paletteFor map

        base =
            Style.defaultStyle
    in
    { base
        | lightDirection = pal.sunDir
        , ambientStrength = 0.72
        , lightStrength = 0.42
        , specularStrength = 0.16
        , specularPower = 24.0
        , rimStrength = 0.12
        , vibrance = 0.25
        , edgeWidth = 1.4
    }


{-| Compose world transform matrix for the soapbox rigid body (`T * Ry * Rz * Rx`).
-}
buildCarWorldMatrix : PhysicsState -> Mat4
buildCarWorldMatrix physics =
    let
        pitchMat =
            Mat4.makeRotate physics.pitch (vec3 1 0 0)

        rollMat =
            Mat4.makeRotate physics.roll (vec3 0 0 1)

        yawMat =
            Mat4.makeRotate physics.yaw (vec3 0 1 0)

        transMat =
            Mat4.makeTranslate physics.position
    in
    transMat
        |> (\m -> Mat4.mul m yawMat)
        |> (\m -> Mat4.mul m rollMat)
        |> (\m -> Mat4.mul m pitchMat)


steeringWheelAxis : Vec3
steeringWheelAxis =
    Vec3.normalize (vec3 0 0.65 0.75)


wheelWorldMatrix : Mat4 -> Float -> Maybe DynamicSubMesh -> WheelSpec -> Float -> Mat4
wheelWorldMatrix carInMeters visualYaw steeringBogie wheel spinAngle =
    let
        steerTransform =
            if wheel.isSteerable then
                Mat4.makeRotate visualYaw (vec3 0 1 0)

            else
                Mat4.identity

        -- Roll each wheel about its own axle. The mesh is centred on
        -- its hub in car space, so the spin is applied before the
        -- steering and hub transforms. A fixed X axis made wheels whose
        -- axle is not along X wobble and shake as they turned.
        spinTransform =
            Mat4.makeRotate spinAngle wheel.spinAxis
    in
    case ( wheel.isSteerable, steeringBogie ) of
        ( True, Just bogie ) ->
            carInMeters
                |> (\m -> Mat4.mul m (Mat4.makeTranslate bogie.pivotLdu))
                |> (\m -> Mat4.mul m steerTransform)
                |> (\m -> Mat4.mul m (Mat4.makeTranslate (Vec3.sub wheel.localHubPosLdu bogie.pivotLdu)))
                |> (\m -> Mat4.mul m spinTransform)

        _ ->
            carInMeters
                |> (\m -> Mat4.mul m (Mat4.makeTranslate wheel.localHubPosLdu))
                |> (\m -> Mat4.mul m steerTransform)
                |> (\m -> Mat4.mul m spinTransform)


{-| Live parent world matrix (mapping Y-up model-space LDU to world meters) for
an articulated car sub-assembly, matching `renderVehicle` vertex-for-vertex
including steering yaw and per-wheel spin angles.
-}
subAssemblyParentMatrix : PhysicsState -> VehicleSpec -> CarMeshBundle -> CarSubAssembly -> Mat4
subAssemblyParentMatrix physics spec meshes subAssembly =
    let
        carInMeters =
            Mat4.mul (buildCarWorldMatrix physics) lduToMetersMatrix

        visualYaw =
            -physics.steerAngle

        chassisMat =
            Mat4.mul carInMeters spec.modelToCarMatrix

        dynamicMat maybeSub rotMat =
            case maybeSub of
                Just sub ->
                    carInMeters
                        |> (\m -> Mat4.mul m (Mat4.makeTranslate sub.pivotLdu))
                        |> (\m -> Mat4.mul m rotMat)
                        |> (\m -> Mat4.mul m (Mat4.makeTranslate (Vec3.negate sub.pivotLdu)))
                        |> (\m -> Mat4.mul m spec.modelToCarMatrix)

                Nothing ->
                    chassisMat
    in
    case subAssembly of
        Chassis ->
            chassisMat

        Bogie ->
            dynamicMat meshes.steeringBogie (Mat4.makeRotate visualYaw (vec3 0 1 0))

        LeftKnuckle ->
            dynamicMat meshes.steeringLeftKnuckle (Mat4.makeRotate visualYaw (vec3 0 1 0))

        RightKnuckle ->
            dynamicMat meshes.steeringRightKnuckle (Mat4.makeRotate visualYaw (vec3 0 1 0))

        SteeringWheel ->
            dynamicMat meshes.steeringWheel (Mat4.makeRotate (visualYaw * 2.2) steeringWheelAxis)

        Wheel idx ->
            let
                paddedSpins =
                    padSpins (List.length meshes.wheelMeshes) physics.wheelSpinAngles

                maybeWheel =
                    List.map2 Tuple.pair (List.map .wheel meshes.wheelMeshes) paddedSpins
                        |> List.drop idx
                        |> List.head
            in
            case maybeWheel of
                Just ( wheel, spinAngle ) ->
                    wheelWorldMatrix carInMeters visualYaw meshes.steeringBogie wheel spinAngle
                        |> (\m -> Mat4.mul m (Mat4.makeTranslate (Vec3.negate wheel.localHubPosLdu)))
                        |> (\m -> Mat4.mul m spec.modelToCarMatrix)

                Nothing ->
                    chassisMat


{-| Pair every constituent part of a vehicle with its live world parent matrix
(including steering and wheel spin), ready for `Racer.Debris.spawnFromPlacedParts`.
-}
carPlacedParts : PhysicsState -> VehicleSpec -> CarMeshBundle -> List PlacedPart
carPlacedParts physics spec meshes =
    List.map
        (\p ->
            { part =
                { file = p.file
                , color = p.color
                , localToParent = p.localToParent
                }
            , parentWorld = subAssemblyParentMatrix physics spec meshes p.subAssembly
            }
        )
        meshes.debrisParts


{-| Render the static and articulated brick sub-assemblies of a vehicle in world space.
-}
renderVehicle :
    Mat4
    -> Float
    -> List Float
    -> Camera
    -> Style.Style
    -> CarMeshBundle
    -> Int
    -> Int
    -> List WebGL.Entity
renderVehicle worldMat steerRad wheelSpins camera style meshes width height =
    let
        carInMeters =
            Mat4.mul worldMat lduToMetersMatrix

        visualYaw =
            -steerRad

        chassisEntities =
            Scene.renderSceneWithTransform carInMeters meshes.chassis camera style width height

        renderDynamic maybeSub rotMat =
            case maybeSub of
                Nothing ->
                    []

                Just sub ->
                    let
                        pivotWorld =
                            carInMeters
                                |> (\m -> Mat4.mul m (Mat4.makeTranslate sub.pivotLdu))
                                |> (\m -> Mat4.mul m rotMat)
                    in
                    Scene.renderSceneWithTransform pivotWorld sub.scene camera style width height

        bogieEntities =
            renderDynamic meshes.steeringBogie (Mat4.makeRotate visualYaw (vec3 0 1 0))

        leftKnuckleEntities =
            renderDynamic meshes.steeringLeftKnuckle (Mat4.makeRotate visualYaw (vec3 0 1 0))

        rightKnuckleEntities =
            renderDynamic meshes.steeringRightKnuckle (Mat4.makeRotate visualYaw (vec3 0 1 0))

        steeringWheelEntities =
            renderDynamic meshes.steeringWheel (Mat4.makeRotate (visualYaw * 2.2) steeringWheelAxis)

        paddedSpins =
            padSpins (List.length meshes.wheelMeshes) wheelSpins

        wheelEntities =
            List.map2
                (\{ wheel, scene } spinAngle ->
                    let
                        wheelWorld =
                            wheelWorldMatrix carInMeters visualYaw meshes.steeringBogie wheel spinAngle
                    in
                    Scene.renderSceneWithTransform wheelWorld scene camera style width height
                )
                meshes.wheelMeshes
                paddedSpins
                |> List.concat
    in
    chassisEntities
        ++ bogieEntities
        ++ leftKnuckleEntities
        ++ rightKnuckleEntities
        ++ steeringWheelEntities
        ++ wheelEntities


{-| Render the vehicle with style and wheel spins.
Synonym for `renderVehicle`.
-}
renderCarWithStyleAndSpins :
    Mat4
    -> Float
    -> List Float
    -> Camera
    -> Style.Style
    -> CarMeshBundle
    -> Int
    -> Int
    -> List WebGL.Entity
renderCarWithStyleAndSpins =
    renderVehicle


{-| Render the interactive Garage 3D plinth inspection viewport.
-}
renderGarageViewport :
    MapParams
    -> WebGL.Mesh TerrainVertex
    -> WebGL.Mesh TerrainVertex
    -> Float
    -> VehicleSpec
    -> CarMeshBundle
    -> Camera
    -> Int
    -> Int
    -> List (Html.Attribute msg)
    -> Html msg
renderGarageViewport map plinthMesh shadowMesh wheelPreviewSpin spec meshes camera w h attrs =
    let
        safeW =
            max 1 w

        safeH =
            max 1 h

        widthF =
            max 1.0 (lduToMeters (Vec3.getX spec.boundsMaxLdu - Vec3.getX spec.boundsMinLdu))

        lengthF =
            max 1.0 (lduToMeters (Vec3.getZ spec.boundsMaxLdu - Vec3.getZ spec.boundsMinLdu))

        shadowMat =
            Mat4.mul
                (Mat4.makeTranslate (vec3 0 0.005 0))
                (Mat4.makeScale3 (widthF * 0.68) 1.0 (lengthF * 0.68))

        steerPreview =
            sin (wheelPreviewSpin * 0.45) * 0.34

        style =
            carStyleFor map

        entities =
            [ TerrainShader.skyEntity camera map 0 safeW safeH
            , TerrainShader.terrainEntity Mat4.identity plinthMesh map camera safeW safeH
            , TerrainShader.shadowEntity shadowMat shadowMesh camera safeW safeH 0.0
            ]
                ++ renderVehicle
                    Mat4.identity
                    steerPreview
                    (List.repeat (List.length meshes.wheelMeshes) wheelPreviewSpin)
                    camera
                    style
                    meshes
                    safeW
                    safeH
    in
    WebGL.toHtmlWith
        [ WebGL.alpha False
        , WebGL.depth 1
        , WebGL.antialias
        , WebGL.clearColor 0.78 0.89 0.96 1.0
        ]
        ([ Attr.width safeW
         , Attr.height safeH
         , Attr.style "display" "block"
         , Attr.style "width" "100%"
         , Attr.style "height" "100%"
         , Attr.style "touch-action" "pan-y"
         , Attr.attribute "data-webgl-release" ""
         ]
            ++ attrs
        )
        entities


{-| Vehicle state and geometry slot rendered in the 3D race view.
-}
type alias RenderCarSlot =
    { spec : VehicleSpec
    , meshes : CarMeshBundle
    , physics : PhysicsState
    }


{-| Render the full-viewport WebGL racing scene for one vehicle. The `Float`
after the debris is the race clock in seconds, which times the rain and snow.
-}
renderRaceViewport :
    TrackRenderBundle
    -> GeneratedTrack
    -> VehicleSpec
    -> CarMeshBundle
    -> Props
    -> WebGL.Mesh TerrainVertex
    -> PhysicsState
    -> List DebrisPiece
    -> Float
    -> Camera
    -> Int
    -> Int
    -> List (Html.Attribute msg)
    -> Html msg
renderRaceViewport bundle track spec meshes props shadowMesh physics debris raceTimeS camera w h attrs =
    renderRaceViewportMulti
        bundle
        track
        [ { spec = spec, meshes = meshes, physics = physics } ]
        props
        shadowMesh
        debris
        raceTimeS
        camera
        w
        h
        attrs


{-| Adaptive quality tier and dynamic resolution scale for race rendering.
-}
type alias QualityOptions =
    { quality : QualityTier
    , renderScale : Float
    }


{-| Render the 3D racing viewport with support for multiple simultaneous vehicles
(e.g. Player 1 + Player 2 in split-screen racing). The `Float` after the
debris is the race clock in seconds, which times the rain and snow.
-}
renderRaceViewportMulti :
    TrackRenderBundle
    -> GeneratedTrack
    -> List RenderCarSlot
    -> Props
    -> WebGL.Mesh TerrainVertex
    -> List DebrisPiece
    -> Float
    -> Camera
    -> Int
    -> Int
    -> List (Html.Attribute msg)
    -> Html msg
renderRaceViewportMulti bundle track cars props shadowMesh debris raceTimeS camera w h attrs =
    renderRaceViewportMultiWithQuality
        { quality = High, renderScale = 1.0 }
        bundle
        track
        cars
        props
        shadowMesh
        debris
        raceTimeS
        camera
        w
        h
        attrs


{-| Render the 3D racing viewport with adaptive `QualityOptions` (chunk
lookahead, debris distance culling, edge-shader & MSAA gating).
-}
renderRaceViewportMultiWithQuality :
    QualityOptions
    -> TrackRenderBundle
    -> GeneratedTrack
    -> List RenderCarSlot
    -> Props
    -> WebGL.Mesh TerrainVertex
    -> List DebrisPiece
    -> Float
    -> Camera
    -> Int
    -> Int
    -> List (Html.Attribute msg)
    -> Html msg
renderRaceViewportMultiWithQuality qualityOpts bundle track cars props shadowMesh debris raceTimeS camera w h attrs =
    let
        safeW =
            max 1 w

        safeH =
            max 1 h

        aspect =
            toFloat safeW / toFloat safeH

        viewProj =
            Mat4.mul
                (Camera.projectionMatrix aspect (Camera.nearPlane camera) (Camera.farPlane camera))
                (Camera.viewMatrix camera)

        frustum =
            Instanced.frustumFromMatrix viewProj

        primaryProgress =
            cars
                |> List.head
                |> Maybe.map (.physics >> .progressS)
                |> Maybe.withDefault 0.0

        currentChunk =
            max 0 (floor (primaryProgress / bundle.chunkSizeM))

        chunkLookahead =
            case qualityOpts.quality of
                High ->
                    4

                Balanced ->
                    3

                Low ->
                    2

        chunkIndices =
            List.range (max 0 (currentChunk - 1)) (min (Array.length bundle.chunks - 1) (currentChunk + chunkLookahead))

        -- A storm's lightning, timed by how far the leading car has come.
        flash =
            World.lightningFlash bundle.map primaryProgress

        propView =
            TerrainShader.propView camera bundle.map flash safeW safeH

        inView center radius =
            Instanced.sphereInFrustum frustum center radius

        visibleChunks =
            chunkIndices
                |> List.filterMap (\idx -> Array.get idx bundle.chunks)
                |> List.filter (\c -> Instanced.sphereInFrustum frustum c.boundsCenter c.boundsRadius)

        groundEntities =
            List.map (\c -> TerrainShader.groundEntity c.mesh bundle.map flash camera safeW safeH) visibleChunks

        enableEdges =
            Quality.edgeShaderEnabled qualityOpts.quality qualityOpts.renderScale

        sceneryOpts =
            { enableEdges = enableEdges
            , reachScale =
                case qualityOpts.quality of
                    High ->
                        1.0

                    Balanced ->
                        0.75

                    Low ->
                        0.55
            }

        propEntities =
            List.concatMap
                (\c ->
                    Scenery.archEntitiesWith sceneryOpts propView inView props c.arches
                        ++ Scenery.obstacleEntitiesWith sceneryOpts bundle.map.season propView inView props c.scenery
                )
                visibleChunks

        baseStyle =
            carStyleFor bundle.map

        style =
            if enableEdges then
                baseStyle

            else
                { baseStyle | edgeWidth = 0.0 }

        renderOneCar { spec, meshes, physics } =
            let
                groundBelowCar =
                    Track.sampleAtHinted physics.progressS track (Vec3.getX physics.position) (Vec3.getZ physics.position)

                clearance =
                    max 0.0 (Vec3.getY physics.position - groundBelowCar.height)

                carWidthM =
                    max 0.55 (lduToMeters (Vec3.getX spec.boundsMaxLdu - Vec3.getX spec.boundsMinLdu))

                carLenM =
                    max 0.8 (lduToMeters (Vec3.getZ spec.boundsMaxLdu - Vec3.getZ spec.boundsMinLdu))

                shadowPos =
                    vec3 (Vec3.getX physics.position) (groundBelowCar.height + 0.03) (Vec3.getZ physics.position)

                shadowScale =
                    max 0.6 (1.0 - clearance * 0.08)

                shadowMat =
                    Mat4.makeTranslate shadowPos
                        |> (\m -> Mat4.mul m (Mat4.makeRotate physics.yaw (vec3 0 1 0)))
                        |> (\m -> Mat4.mul m (Mat4.makeScale3 (carWidthM * 0.72 * shadowScale) 1.0 (carLenM * 0.65 * shadowScale)))

                carWorldMat =
                    buildCarWorldMatrix physics

                carEntities =
                    renderVehicle
                        carWorldMat
                        physics.steerAngle
                        physics.wheelSpinAngles
                        camera
                        style
                        meshes
                        safeW
                        safeH

                speed =
                    Vec3.length physics.velocity

                driftIntensity =
                    clamp 0.0 1.0 ((abs physics.steerAngle - 0.08) * 3.2 * clamp 0.0 1.0 (speed / 4.0))

                skidEntities =
                    if driftIntensity > 0.05 then
                        let
                            skidMat sideX =
                                Mat4.makeTranslate (vec3 (Vec3.getX physics.position) (groundBelowCar.height + 0.02) (Vec3.getZ physics.position))
                                    |> (\m -> Mat4.mul m (Mat4.makeRotate physics.yaw (vec3 0 1 0)))
                                    |> (\m -> Mat4.mul m (Mat4.makeTranslate3 sideX 0.0 (carLenM * 0.25)))
                                    |> (\m -> Mat4.mul m (Mat4.makeScale3 (carWidthM * 0.16) 1.0 (carLenM * 0.45 * (1.0 + driftIntensity))))

                            fade =
                                1.0 - driftIntensity * 0.4
                        in
                        [ TerrainShader.shadowEntity (skidMat (-carWidthM * 0.38)) shadowMesh camera safeW safeH fade
                        , TerrainShader.shadowEntity (skidMat (carWidthM * 0.38)) shadowMesh camera safeW safeH fade
                        ]

                    else
                        []
            in
            TerrainShader.shadowEntity shadowMat shadowMesh camera safeW safeH clearance :: skidEntities ++ carEntities

        -- A car out of health has broken apart into its bricks (now debris):
        -- draw nothing for it until it is rebuilt.
        carsEntities =
            cars
                |> List.filter (\car -> car.physics.integrity > 0.0)
                |> List.concatMap renderOneCar

        visibleDebris =
            case qualityOpts.quality of
                High ->
                    debris

                Balanced ->
                    List.filter (\d -> Vec3.distance camera.target d.position <= 65.0) debris

                Low ->
                    List.filter (\d -> Vec3.distance camera.target d.position <= 40.0) debris

        debrisEntities =
            Scenery.debrisEntities propView props visibleDebris

        precipitationEntities =
            case cars of
                first :: _ ->
                    Rain.entities camera safeW safeH bundle.map { timeS = raceTimeS, velocity = first.physics.velocity }

                [] ->
                    []

        allEntities =
            [ TerrainShader.skyEntity camera bundle.map flash safeW safeH ]
                ++ groundEntities
                ++ carsEntities
                ++ propEntities
                ++ debrisEntities
                ++ precipitationEntities

        useAntialias =
            Quality.antialiasEnabled qualityOpts.quality qualityOpts.renderScale

        webglOptions =
            if useAntialias then
                [ WebGL.alpha False
                , WebGL.depth 1
                , WebGL.antialias
                , WebGL.clearColor 0.78 0.89 0.96 1.0
                ]

            else
                [ WebGL.alpha False
                , WebGL.depth 1
                , WebGL.clearColor 0.78 0.89 0.96 1.0
                ]
    in
    WebGL.toHtmlWith
        webglOptions
        ([ Attr.width safeW
         , Attr.height safeH
         , Attr.style "display" "block"
         , Attr.style "width" "100%"
         , Attr.style "height" "100%"
         , Attr.style "touch-action" "pan-y"
         , Attr.attribute "data-webgl-release" ""
         ]
            ++ attrs
        )
        allEntities


padSpins : Int -> List Float -> List Float
padSpins needed existing =
    let
        len =
            List.length existing
    in
    if len >= needed then
        List.take needed existing

    else
        existing ++ List.repeat (needed - len) 0.0
