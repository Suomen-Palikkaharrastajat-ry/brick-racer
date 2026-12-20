module Racer.Camera exposing
    ( chaseDistance
    , chaseLookAhead
    , chaseLookAheadFor
    , cycleMode
    , initGarageCamera
    , initRaceCamera
    , smartChaseDistance
    , smartChaseElevation
    , updateGarageCamera
    , updateRaceCamera
    , updateRaceCameraForViewport
    , updateRaceCameraWithStick
    )

{-| Camera controllers bridging `Racer.Types` and `Render.Camera.Camera`.

Maintains a single `Render.Camera.Camera` record (`sceneRadius = 450.0 m`) so
`Render.Shader`, `Render.EdgeShader`, `Render.Scene.renderSceneWithTransform`,
and custom terrain shaders share identical view & projection matrices.

-}

import Math.Vector3 as Vec3 exposing (Vec3, vec3)
import Racer.Physics as Physics
import Racer.Types exposing (CameraMode(..), PhysicsState, VehicleSpec, lduToMeters)
import Render.Camera as Camera exposing (Camera)


{-| Initialize an orbital inspection camera centered on the soapbox in Garage view (in meters).
-}
initGarageCamera : Int -> VehicleSpec -> Camera
initGarageCamera viewportHeight spec =
    let
        extent =
            Vec3.sub spec.boundsMaxLdu spec.boundsMinLdu

        radiusM =
            max 0.7 (lduToMeters (Vec3.length extent * 0.5))

        centerM =
            Vec3.scale 0.5
                (Vec3.add
                    (Vec3.scale (1.0 / 160.0) spec.boundsMinLdu)
                    (Vec3.scale (1.0 / 160.0) spec.boundsMaxLdu)
                )
    in
    Camera.init
        |> Camera.setViewportHeight (toFloat (max 1 viewportHeight))
        |> Camera.setSceneRadius 220.0
        |> Camera.setZoomRange (max 1.2 (radiusM * 1.3)) (max 8.0 (radiusM * 7.5))
        |> (\c ->
                { c
                    | azimuth = 0.65
                    , elevation = 0.36
                    , distance = clamp 2.2 6.8 (radiusM * 3.1)
                    , target = centerM
                }
           )


{-| Gently auto-rotate Garage inspection camera when the user is not dragging.
-}
updateGarageCamera : Float -> Camera -> Camera
updateGarageCamera dt cam =
    if cam.dragging then
        cam

    else
        Camera.orbitBy (dt * 0.28) 0.0 cam


{-| Initialize race camera positioned cleanly behind the car on the starting ramp.
-}
initRaceCamera : Int -> PhysicsState -> VehicleSpec -> Camera
initRaceCamera viewportHeight physics spec =
    let
        extent =
            Vec3.sub spec.boundsMaxLdu spec.boundsMinLdu

        radiusM =
            max 0.7 (lduToMeters (Vec3.length extent * 0.5))

        carCenterHeight =
            max 0.35 (lduToMeters (Vec3.getY spec.boundsMaxLdu))

        target =
            chaseAimPoint physics carCenterHeight
    in
    Camera.init
        |> Camera.setViewportHeight (toFloat (max 1 viewportHeight))
        |> Camera.setSceneRadius 450.0
        |> Camera.setZoomRange 1.5 18.0
        |> (\c ->
                { c
                    | azimuth = physics.yaw + pi
                    , elevation = smartChaseElevation defaultViewportWidth defaultViewportHeight physics spec
                    , distance = smartChaseDistance defaultViewportWidth defaultViewportHeight radiusM 0.0 + lookAheadDistanceCompensation physics
                    , target = target
                }
           )


{-| Cycle between `ChaseCam` and `OrbitCam`.
-}
cycleMode : CameraMode -> CameraMode
cycleMode mode =
    case mode of
        ChaseCam ->
            OrbitCam

        OrbitCam ->
            ChaseCam


{-| Update race camera according to active `CameraMode`, car velocity, and terrain slope.
-}
updateRaceCamera : Float -> CameraMode -> PhysicsState -> VehicleSpec -> Camera -> Camera
updateRaceCamera dt mode physics spec cam =
    updateRaceCameraForViewport dt defaultViewportWidth defaultViewportHeight mode { rightX = 0, rightY = 0 } physics spec cam


{-| Update race camera with optional right-stick look/orbit input (`rightX`, `rightY` in `-1..1`).

In `OrbitCam`, the right stick orbits freely around the car. In `ChaseCam`,
pushing the right stick pans and tilts around the car while held, and
releasing it lets the chase spring smoothly recenter behind the car.

-}
updateRaceCameraWithStick : Float -> CameraMode -> { rightX : Float, rightY : Float } -> PhysicsState -> VehicleSpec -> Camera -> Camera
updateRaceCameraWithStick dt mode stick physics spec cam =
    updateRaceCameraForViewport dt defaultViewportWidth defaultViewportHeight mode stick physics spec cam


{-| Update race camera accounting for viewport aspect ratio, car height, terrain
grade, nose-down pitch, and optional right-stick look/orbit input (`rightX`,
`rightY` in `-1..1`).

On narrow/portrait viewports and taller builds the chase camera lifts higher
and pulls back slightly so both the player's car and the road ahead stay clear.

-}
updateRaceCameraForViewport : Float -> Int -> Int -> CameraMode -> { rightX : Float, rightY : Float } -> PhysicsState -> VehicleSpec -> Camera -> Camera
updateRaceCameraForViewport dt width height mode stick physics spec cam =
    let
        stickActive =
            abs stick.rightX > 0.05 || abs stick.rightY > 0.05

        extent =
            Vec3.sub spec.boundsMaxLdu spec.boundsMinLdu

        radiusM =
            max 0.7 (lduToMeters (Vec3.length extent * 0.5))

        speed =
            Vec3.length physics.velocity

        carCenterHeight =
            max 0.35 (lduToMeters (Vec3.getY spec.boundsMaxLdu))

        baseCam =
            Camera.setSceneRadius 450.0 cam
    in
    case mode of
        ChaseCam ->
            let
                -- Round a loop, keep the camera directly behind the car and slightly backed off,
                -- following altitude tightly without disorienting sideways swings.
                onLoop =
                    physics.loopRide /= Nothing

                desiredAz =
                    if onLoop then
                        physics.yaw + pi

                    else
                        physics.yaw + pi - physics.yawRate * 0.09

                -- Lift higher for taller builds, narrow/portrait screens, steep grades,
                -- and nose-down crests so the car and the road ahead stay clear.
                desiredEl =
                    smartChaseElevation width height physics spec

                desiredDist =
                    if onLoop then
                        smartChaseDistance width height radiusM speed + 1.2

                    else
                        smartChaseDistance width height radiusM speed + lookAheadDistanceCompensation physics

                -- The aim leads towards the way the nose is turning, so the car sits
                -- off-centre in the turn and the road ahead of it stays in view.
                turnLead =
                    clamp -chaseTurnLeadM chaseTurnLeadM (physics.yawRate * chaseTurnLeadGain)

                lookAheadTarget =
                    if onLoop then
                        Vec3.add physics.position (vec3 0 (carCenterHeight * 0.5) 0)

                    else
                        chaseAimPoint physics carCenterHeight
                            |> Vec3.add (Vec3.scale turnLead (Physics.forwardVector (physics.yaw + pi / 2)))

                alpha =
                    clamp 0.0 1.0 (dt * 9.0)

                nextAz =
                    if stickActive then
                        baseCam.azimuth

                    else
                        lerpAngle baseCam.azimuth desiredAz alpha

                nextEl =
                    if stickActive then
                        baseCam.elevation

                    else
                        lerp baseCam.elevation desiredEl (clamp 0.0 1.0 (dt * 6.0))

                nextDist =
                    lerp baseCam.distance desiredDist (clamp 0.0 1.0 (dt * 5.0))

                targetLerpRate =
                    if onLoop then
                        clamp 0.0 1.0 (dt * 18.0)

                    else
                        clamp 0.0 1.0 (dt * 8.5)

                nextTarget =
                    vec3Lerp targetLerpRate baseCam.target lookAheadTarget

                updatedCam =
                    { baseCam
                        | azimuth = nextAz
                        , elevation = nextEl
                        , distance = nextDist
                        , target = nextTarget
                    }
            in
            if stickActive then
                Camera.orbitBy (-stick.rightX * dt * 2.4) (stick.rightY * dt * 1.5) updatedCam

            else
                updatedCam

        OrbitCam ->
            let
                targetPt =
                    Vec3.add physics.position (vec3 0 (carCenterHeight * 0.5) 0)

                deltaMove =
                    Vec3.sub targetPt baseCam.target

                movedCam =
                    { baseCam
                        | target = Vec3.add baseCam.target deltaMove
                    }
            in
            if stickActive then
                Camera.orbitBy (-stick.rightX * dt * 2.2) (stick.rightY * dt * 1.4) movedCam

            else
                movedCam


{-| Point the chase camera aims at: part way up the car and ahead of it,
scaling with speed and downhill grade so the road ahead stays in view while
the car remains framed on screen.
-}
chaseAimPoint : PhysicsState -> Float -> Vec3
chaseAimPoint physics carCenterHeight =
    let
        fwd =
            Physics.forwardVector physics.yaw

        lookAhead =
            chaseLookAheadFor physics
    in
    physics.position
        |> Vec3.add (vec3 0 (carCenterHeight * chaseAimHeight + 0.08 - lookAhead * physics.gradeRatio) 0)
        |> Vec3.add (Vec3.scale lookAhead fwd)


{-| Default reference viewport dimensions used by `updateRaceCamera` and
`updateRaceCameraWithStick` when callers do not pass explicit dimensions.
-}
defaultViewportWidth : Int
defaultViewportWidth =
    1280


defaultViewportHeight : Int
defaultViewportHeight =
    720


{-| Physical car height in metres derived from its LDraw bounds.
-}
carHeightMeters : VehicleSpec -> Float
carHeightMeters spec =
    max 0.35 (lduToMeters (Vec3.getY spec.boundsMaxLdu - Vec3.getY spec.boundsMinLdu))


{-| Target chase elevation (rad) accounting for car height, viewport aspect
ratio, terrain grade, nose-down pitch, and speed.
-}
smartChaseElevation : Int -> Int -> PhysicsState -> VehicleSpec -> Float
smartChaseElevation width height physics spec =
    let
        speed =
            Vec3.length physics.velocity

        carHeightM =
            carHeightMeters spec

        aspect =
            toFloat (max 1 width) / toFloat (max 1 height)

        heightBoost =
            clamp 0.0 0.14 ((carHeightM - 0.6) * 0.16)

        portraitBoost =
            if aspect < 1.1 then
                clamp 0.0 0.12 ((1.1 - aspect) * 0.18)

            else
                0.0

        noseDownBoost =
            max 0.0 -physics.pitch * 0.15

        speedDrop =
            clamp 0.0 chaseSpeedDropRad (speed * 0.0015)
    in
    clamp 0.28 0.62 (0.34 + heightBoost + portraitBoost + physics.gradeRatio * 0.34 + noseDownBoost - speedDrop)


{-| Chase camera distance (m) behind its target for viewport `(width, height)`,
car bounding radius `radiusM`, and `speedMps`.
-}
smartChaseDistance : Int -> Int -> Float -> Float -> Float
smartChaseDistance width height radiusM speedMps =
    let
        aspect =
            toFloat (max 1 width) / toFloat (max 1 height)

        portraitDistBoost =
            if aspect < 1.1 then
                clamp 0.0 0.65 ((1.1 - aspect) * 0.85)

            else
                0.0
    in
    chaseDistance radiusM speedMps + portraitDistBoost


{-| Forward look-ahead distance (m) ahead of the car, scaling gently with
speed and downhill grade.
-}
chaseLookAheadFor : PhysicsState -> Float
chaseLookAheadFor physics =
    let
        speed =
            Vec3.length physics.velocity
    in
    0.45 + clamp 0.0 0.9 (speed * 0.028) + clamp 0.0 0.6 (physics.gradeRatio * 1.4)


{-| Extra camera pull-back (m) that compensates when `chaseLookAheadFor` shifts
the aim point ahead of the baseline `chaseLookAhead`, preventing the camera
from moving into the rear of the car at high speed or on steep slopes.
-}
lookAheadDistanceCompensation : PhysicsState -> Float
lookAheadDistanceCompensation physics =
    max 0.0 (chaseLookAheadFor physics - chaseLookAhead) * 1.55


{-| Chase camera distance (m) behind its target for a car of bounding radius
`radiusM` at `speedMps`.

Close enough that the player's own build fills a good part of the view, far
enough that the whole car stays in frame on a phone. Speed only pulls the
camera back a little (at most `chaseSpeedPullbackM`), so the car does not
shrink on fast stretches.

-}
chaseDistance : Float -> Float -> Float
chaseDistance radiusM speedMps =
    let
        base =
            clamp 2.1 4.0 (1.35 + radiusM * 1.5)

        pullback =
            clamp 0.0 chaseSpeedPullbackM (max 0.0 speedMps * 0.012)
    in
    base + pullback


{-| Most the chase camera backs off with speed (m).
-}
chaseSpeedPullbackM : Float
chaseSpeedPullbackM =
    0.45


{-| Most the chase camera sinks with speed (rad of elevation), for a lower,
faster-feeling view without the car getting smaller.
-}
chaseSpeedDropRad : Float
chaseSpeedDropRad =
    0.04


{-| Sideways aim lead in metres at most, and metres of lead per rad/s of yaw rate.
-}
chaseTurnLeadM : Float
chaseTurnLeadM =
    0.5


chaseTurnLeadGain : Float
chaseTurnLeadGain =
    0.35


{-| Share of the car's height the chase camera aims at (plus a few cm), so
the car sits in the middle of the view rather than low in it.
-}
chaseAimHeight : Float
chaseAimHeight =
    0.3


{-| How far (m) ahead of the car the chase camera aims. Small, so the car sits
near the middle of the view instead of low in it.
-}
chaseLookAhead : Float
chaseLookAhead =
    0.35


lerp : Float -> Float -> Float -> Float
lerp a b t =
    a + (b - a) * t


vec3Lerp : Float -> Vec3 -> Vec3 -> Vec3
vec3Lerp t a b =
    vec3
        (lerp (Vec3.getX a) (Vec3.getX b) t)
        (lerp (Vec3.getY a) (Vec3.getY b) t)
        (lerp (Vec3.getZ a) (Vec3.getZ b) t)


lerpAngle : Float -> Float -> Float -> Float
lerpAngle from to t =
    let
        diff =
            wrapPi (to - from)
    in
    wrapPi (from + diff * t)


wrapPi : Float -> Float
wrapPi a =
    let
        twoPi =
            2.0 * pi
    in
    if a > pi then
        wrapPi (a - twoPi)

    else if a < -pi then
        wrapPi (a + twoPi)

    else
        a
