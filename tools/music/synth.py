"""Shared NumPy + FluidSynth DSP toolkit for Brick Racer audio generation.

Provides circular-buffer mixing, FFT filtering, convolution reverb, circular
peak limiting, FluidSynth MIDI stem rendering, and physical SFX primitives so
every music track loops seamlessly without clicks and every SFX is crisp and
click-free.
"""
import pathlib
import subprocess
import wave

import mido
import numpy as np

SR = 44100
TWO_PI = 2.0 * np.pi
TPB = 480


def mtof(m):
    return 440.0 * 2.0 ** ((m - 69.0) / 12.0)


def db(x):
    return 20.0 * np.log10(max(float(x), 1e-12))


def adsr(n_hold, a, d, s, r, n_total=None):
    na, nd, nr = int(a * SR) + 1, int(d * SR) + 1, int(r * SR) + 1
    n_hold = max(n_hold, 1)
    env = np.full(n_hold + nr, s, dtype=np.float64)
    att = np.linspace(0.0, 1.0, na, endpoint=False) ** 1.5
    dec = 1.0 - (1.0 - s) * (1.0 - np.exp(-np.linspace(0.0, 5.0, nd)))
    head = np.concatenate([att, dec])
    k = min(len(head), n_hold)
    env[:k] = head[:k]
    level = env[n_hold - 1]
    env[n_hold:] = level * np.exp(-np.linspace(0.0, 7.0, nr))
    if n_total is not None:
        env = env[:n_total] if len(env) >= n_total else np.pad(env, (0, n_total - len(env)))
    return env


def fft_filter(x, lo=None, hi=None, order=2, peak=None):
    """Zero-phase frequency-domain filter for one-shots."""
    n = len(x)
    nfft = 1 << int(np.ceil(np.log2(max(n, 2))))
    X = np.fft.rfft(x, nfft)
    f = np.fft.rfftfreq(nfft, 1.0 / SR)
    H = np.ones_like(f)
    if hi is not None:
        H /= np.sqrt(1.0 + (f / hi) ** (2 * order))
    if lo is not None:
        H /= np.sqrt(1.0 + (lo / np.maximum(f, 1e-3)) ** (2 * order))
    if peak is not None:
        pf, pg, pq = peak
        H *= 1.0 + (pg - 1.0) * np.exp(-0.5 * ((np.log2(np.maximum(f, 1.0) / pf)) * pq) ** 2)
    return np.fft.irfft(X * H, nfft)[:n]


def circular_filter(x, lo=None, hi=None, order=2):
    """Zero-phase circular filter (preserves loop seam)."""
    X = np.fft.rfft(x)
    f = np.fft.rfftfreq(len(x), 1.0 / SR)
    H = np.ones_like(f)
    if hi is not None:
        H /= np.sqrt(1.0 + (f / hi) ** (2 * order))
    if lo is not None:
        H /= np.sqrt(1.0 + (lo / np.maximum(f, 1e-3)) ** (2 * order))
    return np.fft.irfft(X * H, len(x))


def make_ir(seconds=1.8, rt60=1.3, seed=11, bright=0.55):
    rng = np.random.default_rng(seed)
    n = int(seconds * SR)
    t = np.arange(n) / SR
    ir = np.zeros((2, n))
    for ch in range(2):
        w = rng.standard_normal(n)
        dark = fft_filter(w, hi=2400)
        brt = fft_filter(w, hi=8500)
        decay = np.exp(-6.9 * t / rt60)
        mix = brt * np.exp(-t / 0.22) * bright + dark * (1.0 - bright * np.exp(-t / 0.22))
        ir[ch] = mix * decay * np.clip((t - 0.01) / 0.018, 0.0, 1.0)
        for d, g in ((0.015, 0.48), (0.027, 0.34), (0.039, 0.28), (0.054, 0.2)):
            k = int((d + 0.0028 * ch) * SR)
            if k < n:
                ir[ch, k] += g * (1.0 if rng.random() > 0.5 else -1.0)
    ir /= np.sqrt(np.sum(ir ** 2) / 2.0) + 1e-12
    return ir


def circular_convolve(x, ir):
    n = x.shape[1]
    out = np.zeros_like(x)
    for ch in range(2):
        h = np.zeros(n)
        m = min(n, ir.shape[1])
        h[:m] = ir[ch, :m]
        out[ch] = np.fft.irfft(np.fft.rfft(x[ch]) * np.fft.rfft(h), n)
    return out


def circular_delay(x, delay_s, feedback=0.22, repeats=3, pingpong=True):
    d = int(delay_s * SR)
    out = np.zeros_like(x)
    g = 1.0
    for i in range(1, repeats + 1):
        g *= feedback
        shifted = np.roll(x, d * i, axis=1)
        if pingpong and i % 2 == 1:
            shifted = shifted[::-1]
        out += shifted * g
    return out


def fold(x, n):
    """Fold tail samples beyond loop length `n` back onto the start."""
    out = np.zeros((2, n))
    for k in range(0, x.shape[1], n):
        seg = x[:, k : k + n]
        out[:, : seg.shape[1]] += seg
    return out


def circular_limiter(x, ceil, block=128, look=3):
    """Smooth look-around peak limiter operating circularly across loop seam."""
    n = x.shape[1]
    nb = int(np.ceil(n / block))
    a = np.zeros(nb * block)
    a[:n] = np.max(np.abs(x), axis=0)
    bp = a.reshape(nb, block).max(axis=1)
    gb = np.minimum(1.0, ceil / np.maximum(bp, 1e-9))
    gm = gb.copy()
    for s in range(-look, look + 1):
        gm = np.minimum(gm, np.roll(gb, s))
    for _ in range(2):
        for i in range(-nb, nb):
            j = i % nb
            prev = gm[(j - 1) % nb]
            if gm[j] > prev:
                gm[j] = min(gm[j], prev + 0.08 * (gm[j] - prev) + 0.004)
    centers = (np.arange(nb) + 0.5) * block
    xs = np.arange(n)
    g = np.interp(
        xs,
        np.concatenate([[centers[-1] - nb * block], centers, [centers[0] + nb * block]]),
        np.concatenate([[gm[-1]], gm, [gm[0]]]),
    )
    y = x * g
    y *= min(1.0, ceil / (np.max(np.abs(y)) + 1e-12))
    return y, float(db(np.min(g)))


def room(x, wet=0.1, seconds=0.45, rt60=0.35, seed=21):
    """Short room reverb tail for one-shot SFX."""
    ir = make_ir(seconds, rt60=rt60, seed=seed, bright=0.68)
    n = x.shape[1]
    w = np.vstack([np.convolve(x[c], ir[c])[:n] for c in range(2)])
    return x + wet * w / (np.max(np.abs(w)) + 1e-12) * (np.max(np.abs(x)) + 1e-12)


def place_stereo(buf, sig, t, pan=0.0, gain=1.0):
    k = int(round(t * SR))
    if k < 0 or k >= buf.shape[1]:
        return
    if sig.ndim == 1:
        ang = (pan + 1.0) * np.pi / 4.0
        m = min(len(sig), buf.shape[1] - k)
        buf[0, k : k + m] += sig[:m] * np.cos(ang) * gain
        buf[1, k : k + m] += sig[:m] * np.sin(ang) * gain
    else:
        m = min(sig.shape[1], buf.shape[1] - k)
        buf[:, k : k + m] += sig[:, :m] * gain


def abs_brick_clack(rng, pitch=1350.0, dur=0.048, vel=1.0):
    """Crisp hollow ABS plastic LEGO brick knock/clack."""
    n = int(dur * SR)
    t = np.arange(n) / SR
    f1 = pitch * rng.uniform(0.92, 1.08)
    f2 = f1 * rng.uniform(1.62, 1.88)
    f3 = f1 * rng.uniform(2.6, 3.1)
    tone = (
        0.75 * np.sin(TWO_PI * f1 * t) * np.exp(-t / 0.008)
        + 0.42 * np.sin(TWO_PI * f2 * t) * np.exp(-t / 0.005)
        + 0.22 * np.sin(TWO_PI * f3 * t) * np.exp(-t / 0.003)
    )
    snap = fft_filter(rng.standard_normal(n), lo=1800, hi=7500) * np.exp(-t / 0.0035) * 0.65
    return (tone + snap) * np.clip(t / 0.0008, 0.0, 1.0) * vel


def oneshot(sig_stereo, peak_db=-3.0, fade_in=0.002, fade_out=0.03):
    """Normalize a non-looping sound effect with click-free edge fades."""
    x = np.array(sig_stereo, dtype=np.float64)
    if x.ndim == 1:
        x = np.vstack([x, x])
    n = x.shape[1]
    fi = min(int(fade_in * SR), n // 4)
    fo = min(int(fade_out * SR), n // 2)
    if fi > 0:
        x[:, :fi] *= np.linspace(0.0, 1.0, fi)
    if fo > 0:
        x[:, n - fo :] *= np.linspace(1.0, 0.0, fo) ** 1.5
    x -= x.mean(axis=1, keepdims=True)
    x *= 10.0 ** (peak_db / 20.0) / (np.max(np.abs(x)) + 1e-12)
    return x


def write_wav(path, stereo):
    x = np.clip(stereo, -1.0, 1.0)
    pcm = (x.T * 32767.0).astype("<i2")
    with wave.open(str(path), "wb") as w:
        w.setnchannels(2)
        w.setsampwidth(2)
        w.setframerate(SR)
        w.writeframes(pcm.tobytes())


class Events:
    """Beat-timed MIDI event list with circular pickup wrapping."""

    def __init__(self, total_beats, seed=5):
        self.ev = []
        self.total = float(total_beats)
        self.rng = np.random.default_rng(seed)

    def note(self, ch, beat, beats, key, vel, legato=0.92, jitter=0.005):
        j = self.rng.normal(0.0, jitter) if jitter > 0 else 0.0
        v = vel * (1.0 + self.rng.normal(0.0, 0.04))
        on = (beat + j) % self.total
        velocity = int(np.clip(round(v * 100.0), 1, 127))
        self.ev.append((on, on + max(0.04, beats * legato), ch, int(key), velocity))

    def hit(self, key, beat, vel, jitter=0.004):
        self.note(9, beat, 0.2, key, vel, legato=1.0, jitter=jitter)


def write_midi(path, events, total_beats, chans, cfg, bpm, ts, title, tail_s=5.0):
    spb = 60.0 / bpm
    mid = mido.MidiFile(type=0, ticks_per_beat=TPB)
    tr = mido.MidiTrack()
    mid.tracks.append(tr)
    msgs = [
        (0, mido.MetaMessage("set_tempo", tempo=mido.bpm2tempo(bpm))),
        (0, mido.MetaMessage("time_signature", numerator=ts[0], denominator=ts[1])),
        (0, mido.MetaMessage("track_name", name=title)),
    ]
    for c in chans:
        _stem, prog, _name, pan = cfg[c]
        if prog is not None:
            msgs.append((0, mido.Message("program_change", channel=c, program=prog)))
        msgs += [
            (0, mido.Message("control_change", channel=c, control=10, value=int(round(64 + 63 * pan)))),
            (0, mido.Message("control_change", channel=c, control=7, value=110)),
            (0, mido.Message("control_change", channel=c, control=91, value=0)),
            (0, mido.Message("control_change", channel=c, control=93, value=0)),
        ]
    for on, off, c, key, vel in events:
        if c not in chans:
            continue
        msgs.append((int(round(on * TPB)), mido.Message("note_on", channel=c, note=key, velocity=vel)))
        msgs.append((int(round(off * TPB)), mido.Message("note_off", channel=c, note=key, velocity=0)))
    end_tick = int(round((total_beats + tail_s / spb) * TPB))
    msgs.append((end_tick, mido.MetaMessage("marker", text="tail end")))
    msgs.sort(key=lambda m: (m[0], 0 if m[1].type == "note_off" else 1))
    last = 0
    for t, m in msgs:
        tr.append(m.copy(time=t - last))
        last = t
    tr.append(mido.MetaMessage("end_of_track", time=0))
    mid.save(str(path))


def fluid_render(sf2, mid, wav, gain=0.6):
    subprocess.run(
        [
            "fluidsynth",
            "-ni",
            "-q",
            "-R",
            "0",
            "-C",
            "0",
            "-g",
            str(gain),
            "-r",
            str(SR),
            "-O",
            "s16",
            "-T",
            "wav",
            "-F",
            str(wav),
            str(sf2),
            str(mid),
        ],
        check=True,
        stdout=subprocess.DEVNULL,
    )
    with wave.open(str(wav)) as w:
        x = np.frombuffer(w.readframes(w.getnframes()), "<i2").astype(np.float64) / 32768.0
    return x.reshape(-1, 2).T


def fluid_oneshot(sf2, events, cfg, bpm, duration_s, tmp_dir, name="sfx"):
    """Render a short non-looping MIDI cue via FluidSynth to stereo float64."""
    tmp = pathlib.Path(tmp_dir)
    mid = tmp / f"{name}.mid"
    wav = tmp / f"{name}.wav"
    total_beats = duration_s * bpm / 60.0
    write_midi(mid, events, total_beats, list(cfg), cfg, bpm, (4, 4), name, tail_s=1.5)
    x = fluid_render(sf2, mid, wav, gain=0.7)
    n = int(round(duration_s * SR))
    if x.shape[1] < n:
        x = np.pad(x, ((0, 0), (0, n - x.shape[1])))
    return x[:, :n]
