#!/usr/bin/env python3
"""Render the Brick Racer soundtrack and pre-rendered sound effects.

Original compositions rendered via FluidSynth (FluidR3_GM2-2.sf2, MIT) on
circular stem buffers with circular reverb, delay, and look-around limiting so
every loop plays gaplessly without clicks, plus layered FluidSynth + NumPy
physical sound effects.

Usage:
    tools/music/build.sh
    python3 tools/music/render.py --sf2 PATH.sf2 --wav-dir DIR
"""
import argparse
import json
import pathlib
import sys
import tempfile
import zlib

import numpy as np

HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import synth as S  # noqa: E402
from synth import SR, TWO_PI, mtof  # noqa: E402

TARGET_RMS_DB = -17.5
PEAK_CEIL_DB = -1.8

# GM programs (0-based)
MARIMBA = 12
GLOCK = 9
ACCORDION = 21
NYLON_GTR = 24
STEEL_GTR = 25
AC_BASS = 32
EL_BASS = 33
VIOLIN = 40
TRUMPET = 56
TROMBONE = 57
TUBA = 58
FRENCH_HORN = 60
BRASS = 61
FLUTE = 73
BANJO = 105

# GM drum keys (channel 9)
KICK = 36
SIDESTICK = 37
SNARE = 38
CLAP = 39
TOM_LO = 43
HAT = 42
OPEN_HAT = 46
TOM_MID = 47
CRASH = 49
TOM_HI = 50
RIDE = 51
TAMB = 54
COWBELL = 56
SHAKER = 70
WOOD_HI = 76
WOOD_LO = 77


def seq(notes, start=0.0):
    out, t = [], float(start)
    for p, d in notes:
        if p is not None:
            out.append((t, d, p))
        t += d
    return out


def line(E, ch, notes, base=0.0, transpose=0, vel=0.9, legato=0.9):
    for on, du, p in notes:
        accent = 1.07 if abs(on - round(on)) < 1e-6 else 0.94
        E.note(ch, base + on, du, p + transpose, vel * accent, legato)


def bass_note(pc, low=36, high=48):
    n = low + ((pc - low) % 12)
    return n if n < high else n - 12


def triad_voicing(root_pc, quality, center=64):
    intervals = (0, 4, 7) if quality == "maj" else (0, 3, 7) if quality == "min" else (0, 4, 7, 10)
    base = [root_pc + i for i in intervals]
    best = None
    for octv in range(3, 7):
        for inv in range(len(intervals)):
            notes = sorted(base[inv:] + [x + 12 for x in base[:inv]])
            notes = [x + 12 * octv for x in notes]
            dist = abs(sum(notes) / len(notes) - center)
            if best is None or dist < best[0]:
                best = (dist, notes)
    return best[1]


# ========================================================= music-racer-sprint
# Original sunny downhill soapbox derby theme (G major, 144 BPM, 4/4, 32 bars).
SPRINT_A1 = [
    (74, 0.5), (76, 0.5), (79, 1.0), (76, 0.5), (74, 0.5), (71, 1.0),
    (72, 0.5), (74, 0.5), (76, 1.0), (74, 0.5), (72, 0.5), (71, 1.0),
    (69, 0.5), (71, 0.5), (72, 1.0), (74, 0.5), (76, 0.5), (78, 1.0),
    (79, 1.5), (76, 0.5), (74, 1.5), (None, 0.5),
]
SPRINT_A2 = [
    (74, 0.5), (76, 0.5), (79, 1.0), (81, 0.5), (79, 0.5), (76, 1.0),
    (74, 0.5), (76, 0.5), (79, 1.0), (83, 1.0), (81, 1.0),
    (79, 0.5), (78, 0.5), (76, 0.5), (74, 0.5), (72, 1.0), (74, 1.0),
    (79, 2.0), (None, 2.0),
]
SPRINT_B1 = [
    (76, 1.0), (79, 0.5), (76, 0.5), (74, 1.0), (71, 1.0),
    (72, 1.0), (76, 0.5), (74, 0.5), (72, 1.0), (67, 1.0),
    (69, 0.5), (71, 0.5), (72, 0.5), (74, 0.5), (76, 1.0), (79, 1.0),
    (78, 1.5), (76, 0.5), (74, 1.5), (None, 0.5),
]
SPRINT_B2 = [
    (83, 0.5), (81, 0.5), (79, 1.0), (76, 0.5), (79, 0.5), (81, 1.0),
    (79, 0.5), (76, 0.5), (74, 1.0), (71, 1.0), (74, 1.0),
    (76, 0.5), (78, 0.5), (79, 0.5), (81, 0.5), (83, 1.0), (81, 1.0),
    (79, 1.5), (None, 0.5), (74, 0.5), (76, 0.5), (78, 1.0),
]

# 8-bar chord progressions (one chord per bar)
SPRINT_CHORDS_A = [
    (7, "maj"), (0, "maj"), (9, "min"), (2, "dom7"),
    (7, "maj"), (0, "maj"), (2, "dom7"), (7, "maj"),
]
SPRINT_CHORDS_B = [
    (4, "min"), (0, "maj"), (9, "min"), (2, "dom7"),
    (4, "min"), (0, "maj"), (9, "min"), (2, "dom7"),
]


def arrange_sprint():
    bpm = 144
    total = 128.0  # 32 bars of 4/4 = 53.33 s
    E = S.Events(total, seed=101)
    FI, BJ, TR, BR, GTR, BASS = 0, 1, 2, 3, 4, 5

    # Melody across 4x 8-bar sections
    line(E, FI, seq(SPRINT_A1, 0.0), vel=0.92)
    line(E, FI, seq(SPRINT_A2, 16.0), vel=0.95)
    line(E, BJ, seq(SPRINT_A1, 0.0), transpose=-12, vel=0.58, legato=0.75)

    # Section 2 (bars 8..15): full band lift + brass punctuations
    line(E, FI, seq(SPRINT_A1, 32.0), vel=0.95)
    line(E, FI, seq(SPRINT_A2, 48.0), vel=1.0)
    line(E, TR, seq(SPRINT_A1, 32.0), vel=0.72, legato=0.82)
    line(E, TR, seq(SPRINT_A2, 48.0), vel=0.82, legato=0.85)

    # Section 3 (bars 16..23): breakdown bridge (banjo lead + claps + fiddle answers)
    line(E, BJ, seq(SPRINT_B1, 64.0), vel=0.92, legato=0.78)
    line(E, FI, seq(SPRINT_B2, 80.0), vel=0.92)
    line(E, BR, seq([(76, 1.0), (None, 3.0), (72, 1.0), (None, 3.0)], 64.0), transpose=-12, vel=0.65)

    # Section 4 (bars 24..31): high-octane climax (fiddle + trumpet + brass)
    line(E, FI, seq(SPRINT_A1, 96.0), vel=1.0)
    line(E, FI, seq(SPRINT_A2, 112.0), vel=1.0)
    line(E, TR, seq(SPRINT_A1, 96.0), vel=0.88, legato=0.85)
    line(E, TR, seq(SPRINT_A2, 112.0), vel=0.95, legato=0.88)
    line(E, BR, seq(SPRINT_A2, 112.0), transpose=-12, vel=0.65, legato=0.8)

    chords = SPRINT_CHORDS_A + SPRINT_CHORDS_A + SPRINT_CHORDS_B + SPRINT_CHORDS_A
    for bar, (root_pc, qual) in enumerate(chords):
        b0 = bar * 4.0
        section = bar // 8
        root = bass_note(root_pc, 36, 48)
        fifth = root + 7 if root + 7 <= 52 else root - 5
        vo = triad_voicing(root_pc, qual, 62)

        # Driving downhill bass: 1, 2&, 3, 4
        E.note(BASS, b0 + 0.0, 0.85, root, 0.96)
        E.note(BASS, b0 + 1.5, 0.45, root + 12, 0.72)
        E.note(BASS, b0 + 2.0, 0.85, fifth, 0.88)
        E.note(BASS, b0 + 3.0, 0.85, root + (2 if bar % 2 == 1 else 0), 0.78)

        # Steel-string acoustic guitar strums on offbeats + accents
        for off, v in ((0.5, 0.56), (1.0, 0.42), (1.5, 0.54), (2.5, 0.58), (3.5, 0.52)):
            for i, p in enumerate(vo):
                E.note(GTR, b0 + off + i * 0.012, 0.35, p, v * (0.85 if section == 2 else 1.0), legato=0.85)

        # Banjo rolling arpeggio bed in full sections
        if section in (1, 3):
            arp = [vo[0], vo[1], vo[2], vo[1] + 12, vo[0], vo[2], vo[1], vo[2]]
            for s, p in enumerate(arp):
                E.note(BJ, b0 + s * 0.5, 0.4, p, 0.48 if s % 2 == 0 else 0.36, legato=0.72)

        # Brass hits on downbeat of every 2nd bar in climax
        if section == 3 and bar % 2 == 0:
            for p in triad_voicing(root_pc, qual, 60):
                E.note(BR, b0, 0.5, p, 0.62, legato=0.85)

        # Drums: energetic train-beat downhill groove
        if section == 2 and bar < 20:
            # Breakdown: kick + handclaps + shaker
            E.hit(KICK, b0 + 0.0, 0.95)
            E.hit(CLAP, b0 + 1.0, 0.85)
            E.hit(KICK, b0 + 2.0, 0.9)
            E.hit(CLAP, b0 + 3.0, 0.88)
            for s in range(8):
                E.hit(SHAKER, b0 + s * 0.5, 0.6 if s % 2 == 0 else 0.38)
        else:
            E.hit(KICK, b0 + 0.0, 1.0)
            E.hit(SNARE, b0 + 1.0, 0.85)
            E.hit(KICK, b0 + 2.0, 0.92)
            E.hit(KICK, b0 + 2.5, 0.68)
            E.hit(SNARE, b0 + 3.0, 0.88)
            if section in (1, 3):
                E.hit(CLAP, b0 + 1.0, 0.55)
                E.hit(CLAP, b0 + 3.0, 0.58)
            for s in range(8):
                E.hit(RIDE if section == 3 else HAT, b0 + s * 0.5, 0.52 if s % 2 == 0 else 0.32)
            if section >= 1:
                E.hit(TAMB, b0 + 1.0, 0.52)
                E.hit(TAMB, b0 + 3.0, 0.56)

        if bar in (0, 8, 16, 24):
            E.hit(CRASH, b0, 0.72)
        if bar in (7, 15, 23):
            for s, key in enumerate((TOM_HI, TOM_MID, TOM_MID, TOM_LO)):
                E.hit(key, b0 + 3.0 + s * 0.25, 0.62 + 0.06 * s)
        if bar == 31:
            # Crisp snare + tom pickup rolling cleanly back to bar 0
            for s in range(6):
                E.hit(SNARE, b0 + 2.5 + s * 0.25, 0.42 + 0.08 * s)

    cfg = {
        FI: ("lead", VIOLIN, "Violin (fiddle lead)", 0.16),
        BJ: ("banjo", BANJO, "Banjo (rolls & bridge lead)", -0.28),
        TR: ("brass", TRUMPET, "Trumpet (lift & climax)", 0.22),
        BR: ("brass", BRASS, "Brass Section (stabs)", -0.18),
        GTR: ("chords", STEEL_GTR, "Steel Acoustic Guitar (strums)", 0.32),
        BASS: ("bass", EL_BASS, "Electric Finger Bass", 0.0),
        9: ("drums", None, "GM Kit (kick, snare, hats, ride, claps, toms, tamb)", 0.0),
    }
    meta = dict(
        song="Original downhill derby theme — Sprint (Brick Racer)",
        key="G major",
        meter="4/4",
        bpm=bpm,
        bars=32,
    )
    return E, total, cfg, bpm, (4, 4), meta


# ========================================================= music-racer-alpine
# Original joyful alpine-pass race groove (D major, 136 BPM, 4/4, 32 bars).
ALPINE_A1 = [
    (74, 0.5), (76, 0.5), (78, 1.0), (81, 0.5), (78, 0.5), (74, 1.0),
    (79, 0.5), (78, 0.5), (76, 1.0), (74, 0.5), (73, 0.5), (71, 1.0),
    (76, 0.5), (78, 0.5), (79, 1.0), (81, 0.5), (79, 0.5), (76, 1.0),
    (78, 1.5), (76, 0.5), (74, 1.5), (None, 0.5),
]
ALPINE_A2 = [
    (81, 0.5), (83, 0.5), (86, 1.0), (83, 0.5), (81, 0.5), (78, 1.0),
    (79, 0.5), (81, 0.5), (83, 1.0), (81, 1.0), (79, 1.0),
    (78, 0.5), (76, 0.5), (74, 0.5), (73, 0.5), (76, 1.0), (73, 1.0),
    (74, 2.0), (None, 2.0),
]
ALPINE_B1 = [
    (71, 1.0), (74, 0.5), (78, 0.5), (79, 1.0), (78, 1.0),
    (76, 1.0), (74, 0.5), (73, 0.5), (74, 1.0), (69, 1.0),
    (71, 0.5), (74, 0.5), (78, 0.5), (81, 0.5), (83, 1.0), (81, 1.0),
    (79, 1.0), (78, 1.0), (76, 1.5), (None, 0.5),
]
ALPINE_B2 = [
    (83, 1.0), (81, 0.5), (79, 0.5), (78, 1.0), (74, 1.0),
    (79, 1.0), (78, 0.5), (76, 0.5), (78, 1.0), (74, 1.0),
    (76, 0.5), (78, 0.5), (79, 0.5), (81, 0.5), (79, 1.0), (76, 1.0),
    (73, 1.0), (76, 1.0), (81, 1.5), (None, 0.5),
]

ALPINE_CHORDS_A = [
    (2, "maj"), (7, "maj"), (9, "dom7"), (2, "maj"),
    (2, "maj"), (7, "maj"), (4, "min"), (9, "dom7"),
]
ALPINE_CHORDS_B = [
    (11, "min"), (7, "maj"), (2, "maj"), (9, "dom7"),
    (7, "maj"), (2, "maj"), (4, "min"), (9, "dom7"),
]


def arrange_alpine():
    bpm = 136
    total = 128.0  # 32 bars = 56.47 s
    E = S.Events(total, seed=202)
    ACC, MAR, FI, HORN, GTR, BASS = 0, 1, 2, 3, 4, 5

    # Section 1: bright marimba + accordion alpine theme
    line(E, MAR, seq(ALPINE_A1, 0.0), vel=0.92, legato=0.82)
    line(E, MAR, seq(ALPINE_A2, 16.0), vel=0.95, legato=0.82)
    line(E, ACC, seq(ALPINE_A1, 0.0), transpose=-12, vel=0.65)
    line(E, ACC, seq(ALPINE_A2, 16.0), transpose=-12, vel=0.68)

    # Section 2: fiddle takes melody + french horn counter-fanfare
    line(E, FI, seq(ALPINE_A1, 32.0), vel=0.94)
    line(E, FI, seq(ALPINE_A2, 48.0), vel=0.98)
    line(E, MAR, seq(ALPINE_A1, 32.0), vel=0.55, legato=0.78)
    line(E, HORN, seq([(69, 2.0), (71, 2.0), (73, 2.0), (74, 2.0)], 32.0), vel=0.68)
    line(E, HORN, seq([(74, 2.0), (71, 2.0), (76, 2.0), (73, 2.0)], 48.0), vel=0.72)

    # Section 3: alpine valley bridge (accordion + flute/fiddle lift)
    line(E, ACC, seq(ALPINE_B1, 64.0), vel=0.88)
    line(E, FI, seq(ALPINE_B2, 80.0), vel=0.92)
    line(E, HORN, seq(ALPINE_B1, 64.0), transpose=-12, vel=0.62)

    # Section 4: joyful full-ensemble finale
    line(E, FI, seq(ALPINE_A1, 96.0), vel=0.98)
    line(E, FI, seq(ALPINE_A2, 112.0), vel=1.0)
    line(E, MAR, seq(ALPINE_A1, 96.0), vel=0.78, legato=0.8)
    line(E, MAR, seq(ALPINE_A2, 112.0), vel=0.82, legato=0.8)
    line(E, HORN, seq(ALPINE_A2, 112.0), transpose=-12, vel=0.75)

    chords = ALPINE_CHORDS_A + ALPINE_CHORDS_A + ALPINE_CHORDS_B + ALPINE_CHORDS_A
    for bar, (root_pc, qual) in enumerate(chords):
        b0 = bar * 4.0
        section = bar // 8
        root = bass_note(root_pc, 36, 48)
        fifth = root + 7 if root + 7 <= 52 else root - 5
        vo = triad_voicing(root_pc, qual, 63)

        # Bouncy alpine oom-pah bass
        E.note(BASS, b0 + 0.0, 0.85, root, 0.95)
        E.note(BASS, b0 + 1.0, 0.7, fifth, 0.72)
        E.note(BASS, b0 + 2.0, 0.85, root, 0.88)
        E.note(BASS, b0 + 3.0, 0.7, fifth, 0.76)

        # Off-beat nylon guitar chops
        for off in (0.5, 1.5, 2.5, 3.5):
            for i, p in enumerate(vo):
                E.note(GTR, b0 + off + i * 0.01, 0.34, p, 0.56 if off in (0.5, 2.5) else 0.46)

        # Crisp drums + woodblock alpine snap
        E.hit(KICK, b0 + 0.0, 0.95)
        E.hit(SNARE if section != 2 else SIDESTICK, b0 + 1.0, 0.8)
        E.hit(KICK, b0 + 2.0, 0.9)
        E.hit(SNARE if section != 2 else SIDESTICK, b0 + 3.0, 0.84)
        for s in range(8):
            E.hit(SHAKER if section in (0, 2) else HAT, b0 + s * 0.5, 0.48 if s % 2 == 0 else 0.28)
        if section in (1, 3):
            E.hit(TAMB, b0 + 1.0, 0.46)
            E.hit(TAMB, b0 + 3.0, 0.5)
        if bar % 4 == 3 and section != 2:
            E.hit(WOOD_HI, b0 + 3.5, 0.65)
        if bar in (0, 8, 16, 24):
            E.hit(CRASH, b0, 0.68)
        if bar == 31:
            for s in range(4):
                E.hit(SNARE, b0 + 3.0 + s * 0.25, 0.5 + 0.1 * s)

    cfg = {
        ACC: ("chords", ACCORDION, "Accordion (melody & bridge)", -0.24),
        MAR: ("lead", MARIMBA, "Marimba (alpine lead)", 0.24),
        FI: ("lead", VIOLIN, "Violin (soaring lead)", -0.14),
        HORN: ("brass", FRENCH_HORN, "French Horn (alpine harmony)", 0.28),
        GTR: ("chords", NYLON_GTR, "Nylon Guitar (off-beat chops)", 0.32),
        BASS: ("bass", AC_BASS, "Acoustic Bass (bouncy groove)", 0.0),
        9: ("drums", None, "GM Kit (kick, snare, sidestick, hats, shaker, woodblock)", 0.0),
    }
    meta = dict(
        song="Original alpine soapbox race theme — Alpine (Brick Racer)",
        key="D major",
        meter="4/4",
        bpm=bpm,
        bars=32,
    )
    return E, total, cfg, bpm, (4, 4), meta


def render_music_track(name, arrangement, sf2, wav_dir, gains, sends, reverb):
    E, total, cfg, bpm, ts, meta = arrangement()
    spb = 60.0 / bpm
    n = int(round(total * spb * SR))
    stems = {}
    with tempfile.TemporaryDirectory() as tmp:
        tmp = pathlib.Path(tmp)
        for stem in sorted({v[0] for v in cfg.values()}):
            chans = [c for c, v in cfg.items() if v[0] == stem]
            S.write_midi(tmp / f"{stem}.mid", E.ev, total, chans, cfg, bpm, ts, stem, tail_s=5.0)
            x = S.fluid_render(sf2, tmp / f"{stem}.mid", tmp / f"{stem}.wav")
            stems[stem] = S.fold(x, n) * gains.get(stem, 1.0)
    if "lead" in stems:
        lead = stems["lead"]
        stems["lead"] = lead + S.circular_delay(lead, 0.5 * spb, feedback=0.16, repeats=3)
    dry = sum(stems.values())
    wet_in = sum(stems[k] * sends.get(k, 0.18) for k in stems)
    wet = S.circular_convolve(wet_in, S.make_ir(rt60=reverb, seed=17)) * 0.28
    out = dry + wet
    for c in range(2):
        out[c] = S.circular_filter(out[c], lo=35.0)
    out -= out.mean(axis=1, keepdims=True)
    g = 10.0 ** (TARGET_RMS_DB / 20.0) / (np.sqrt(np.mean(out ** 2)) + 1e-12)
    out, gr = S.circular_limiter(out * g, 10.0 ** (PEAK_CEIL_DB / 20.0))
    S.write_wav(pathlib.Path(wav_dir) / f"{name}.wav", out)
    info = dict(
        meta,
        samples=n,
        seconds=round(n / SR, 4),
        beats=total,
        stem_rms_dbfs={k: round(S.db(np.sqrt(np.mean((v * g) ** 2))), 1) for k, v in stems.items()},
        limiter_max_gain_reduction_db=round(gr, 2),
        rms_dbfs=round(S.db(np.sqrt(np.mean(out ** 2))), 2),
        peak_dbfs=round(S.db(np.max(np.abs(out))), 2),
    )
    print(f"  {name}: {n / SR:.2f}s RMS={info['rms_dbfs']}dBFS peak={info['peak_dbfs']}dBFS", flush=True)
    return info


# ===================================================================== SFX
def sfx_countdown(sf2, rng, tmp):
    """Crisp race-start countdown pip: marimba + woodblock + warm A4 bell."""
    dur = 0.42
    ev = [
        (0.0, 0.22, 0, 69, 108),  # A4 marimba
        (0.0, 0.12, 9, WOOD_HI, 102),
    ]
    cfg = {
        0: ("a", MARIMBA, "Marimba", 0.0),
        9: ("d", None, "Woodblock", 0.0),
    }
    x = S.fluid_oneshot(sf2, ev, cfg, 120, dur, tmp, "countdown")
    t = np.arange(x.shape[1]) / SR
    tone = np.sin(TWO_PI * 440.0 * t) * np.exp(-t / 0.09) * 0.28
    S.place_stereo(x, tone, 0.0, 0.0, 1.0)
    return S.oneshot(S.room(x, wet=0.09, seed=31), -3.0, fade_out=0.04)


def sfx_go(sf2, rng, tmp):
    """Exhilarating race launch: bright A5 brass+glock burst + starter pop."""
    dur = 0.85
    ev = [
        (0.0, 0.55, 0, 81, 118),  # A5 trumpet
        (0.0, 0.55, 1, 69, 100),  # A4 brass
        (0.0, 0.55, 1, 76, 95),   # E5 brass
        (0.0, 0.5, 2, 81, 112),   # A5 glockenspiel
        (0.0, 0.15, 9, SNARE, 108),
        (0.0, 0.25, 9, CRASH, 88),
    ]
    cfg = {
        0: ("a", TRUMPET, "Trumpet", 0.1),
        1: ("b", BRASS, "Brass", -0.1),
        2: ("c", GLOCK, "Glockenspiel", 0.0),
        9: ("d", None, "Drums", 0.0),
    }
    x = S.fluid_oneshot(sf2, ev, cfg, 120, dur, tmp, "go")
    n = x.shape[1]
    t = np.arange(n) / SR
    pop = S.fft_filter(rng.standard_normal(n), lo=600, hi=4200) * np.exp(-t / 0.014) * 0.25
    S.place_stereo(x, pop, 0.0, 0.0, 1.0)
    return S.oneshot(S.room(x, wet=0.14, seconds=0.6, rt60=0.45, seed=32), -2.5, fade_out=0.08)


def sfx_checkpoint(sf2, rng, tmp):
    """Sparkling rising D-major checkpoint split chime + airy sweep."""
    dur = 0.72
    ev = [
        (0.0, 0.2, 0, 74, 106),    # D5
        (0.14, 0.22, 0, 78, 112),  # F#5
        (0.28, 0.32, 0, 81, 118),  # A5
        (0.42, 0.55, 1, 86, 115),  # D6 sparkle
    ]
    cfg = {
        0: ("a", MARIMBA, "Marimba", -0.12),
        1: ("b", GLOCK, "Glockenspiel", 0.16),
    }
    x = S.fluid_oneshot(sf2, ev, cfg, 150, dur, tmp, "checkpoint")
    n = x.shape[1]
    t = np.arange(n) / SR
    whoosh = S.fft_filter(rng.standard_normal(n), lo=1200, hi=5000) * np.sin(np.pi * np.clip(t / 0.35, 0, 1)) ** 2 * 0.06
    S.place_stereo(x, whoosh, 0.0, 0.0, 1.0)
    return S.oneshot(S.room(x, wet=0.14, seconds=0.55, rt60=0.4, seed=33), -3.0, fade_out=0.07)


def sfx_finish(sf2, rng, tmp):
    """Checkered-flag crossing chime + cymbal splash (pairs cleanly with fanfare)."""
    dur = 1.15
    ev = [
        (0.0, 0.16, 0, 72, 110),   # C5
        (0.16, 0.16, 0, 76, 112),  # E5
        (0.32, 0.16, 0, 79, 115),  # G5
        (0.48, 0.75, 0, 84, 122),  # C6
        (0.48, 0.75, 1, 84, 110),
        (0.48, 0.6, 9, CRASH, 92),
        (0.48, 0.3, 9, TAMB, 96),
    ]
    cfg = {
        0: ("a", MARIMBA, "Marimba", -0.1),
        1: ("b", GLOCK, "Glockenspiel", 0.15),
        9: ("d", None, "Drums", 0.0),
    }
    x = S.fluid_oneshot(sf2, ev, cfg, 150, dur, tmp, "finish")
    return S.oneshot(S.room(x, wet=0.16, seconds=0.75, rt60=0.55, seed=34), -3.0, fade_out=0.14)


def sfx_fanfare(sf2, rng, tmp):
    """Celebratory podium brass fanfare in C major with snare roll & crash."""
    dur = 2.45
    ev = [
        # Snare pickup into triumphant brass cadence
        (0.0, 0.1, 9, SNARE, 55),
        (0.12, 0.1, 9, SNARE, 70),
        (0.24, 0.1, 9, SNARE, 88),
        (0.36, 0.24, 0, 72, 115),   # C5
        (0.62, 0.24, 0, 76, 118),   # E5
        (0.88, 0.24, 0, 79, 120),   # G5
        (1.16, 0.34, 0, 76, 112),   # E5
        (1.52, 1.8, 0, 84, 125),    # C6 held
        # Brass chord harmony
        (0.36, 0.24, 1, 60, 95),
        (0.62, 0.24, 1, 64, 98),
        (0.88, 0.24, 1, 67, 100),
        (1.52, 1.8, 1, 60, 105),
        (1.52, 1.8, 1, 64, 100),
        (1.52, 1.8, 1, 67, 102),
        (1.52, 1.8, 1, 72, 105),
        (1.52, 1.8, 2, 84, 108),
        (1.52, 0.5, 9, KICK, 118),
        (1.52, 1.2, 9, CRASH, 104),
        (1.52, 0.6, 9, TAMB, 92),
    ]
    cfg = {
        0: ("a", TRUMPET, "Trumpet", 0.1),
        1: ("b", BRASS, "Brass Section", -0.15),
        2: ("c", GLOCK, "Glockenspiel", 0.2),
        9: ("d", None, "Drums", 0.0),
    }
    x = S.fluid_oneshot(sf2, ev, cfg, 130, dur, tmp, "fanfare")
    return S.oneshot(S.room(x, wet=0.2, seconds=1.1, rt60=0.85, seed=35), -2.5, fade_out=0.28)


def sfx_landing(_sf2, rng, _tmp):
    """Rubber-tire & wooden chassis landing thump with subtle axle rattle."""
    dur = 0.42
    n = int(dur * SR)
    t = np.arange(n) / SR
    out = np.zeros((2, n))
    f = 40.0 + 95.0 * np.exp(-t / 0.032)
    thump = np.sin(TWO_PI * np.cumsum(f) / SR) * np.exp(-t / 0.095) * np.clip(t / 0.002, 0.0, 1.0)
    squash = S.fft_filter(rng.standard_normal(n), lo=60, hi=520) * np.exp(-t / 0.075) * 0.55
    S.place_stereo(out, thump * 0.95 + squash, 0.0, 0.0, 1.0)
    for t0, p, pan in ((0.02, 950, -0.35), (0.048, 1180, 0.35), (0.085, 820, -0.15)):
        S.place_stereo(out, S.abs_brick_clack(rng, p, 0.04, 0.22), t0, pan, 1.0)
    return S.oneshot(S.room(out, wet=0.07, seed=36), -3.0, fade_out=0.05)


def sfx_pop(_sf2, rng, _tmp):
    """Crisp ABS LEGO brick detaching / popping off."""
    dur = 0.24
    n = int(dur * SR)
    t = np.arange(n) / SR
    out = np.zeros((2, n))
    f = 560.0 + 520.0 * np.exp(-t / 0.012)
    pop = np.sin(TWO_PI * np.cumsum(f) / SR) * np.exp(-t / 0.025) * np.clip(t / 0.001, 0.0, 1.0)
    S.place_stereo(out, pop * 0.7, 0.0, 0.0, 1.0)
    S.place_stereo(out, S.abs_brick_clack(rng, 1650, 0.045, 0.95), 0.004, -0.18, 1.0)
    S.place_stereo(out, S.abs_brick_clack(rng, 1280, 0.04, 0.45), 0.055, 0.28, 1.0)
    return S.oneshot(S.room(out, wet=0.06, seed=37), -3.0, fade_out=0.03)


def sfx_smash(_sf2, rng, _tmp):
    """LEGO car or roadside build shattering into flying plastic bricks."""
    dur = 0.82
    n = int(dur * SR)
    t = np.arange(n) / SR
    out = np.zeros((2, n))
    # Heavy low crunch + splinter transient
    f = 42.0 + 135.0 * np.exp(-t / 0.038)
    sub = np.sin(TWO_PI * np.cumsum(f) / SR) * np.exp(-t / 0.14) * np.clip(t / 0.0015, 0.0, 1.0)
    crack = S.fft_filter(rng.standard_normal(n), lo=900, hi=6800) * np.exp(-t / 0.035) * 0.85
    crunch = S.fft_filter(rng.standard_normal(n), lo=140, hi=1400) * np.exp(-t / 0.12) * 0.72
    S.place_stereo(out, sub * 0.95 + crunch, 0.0, 0.0, 1.0)
    S.place_stereo(out, crack, 0.0, 0.05, 0.9)
    # Wide stereo cascade of tumbling ABS bricks
    times = [0.008, 0.024, 0.042, 0.068, 0.095, 0.13, 0.17, 0.21, 0.26, 0.32, 0.39, 0.46, 0.54, 0.62]
    for i, t0 in enumerate(times):
        pitch = rng.uniform(980, 2600) * (1.0 - 0.18 * i / len(times))
        vel = (0.78 - 0.45 * i / len(times)) * rng.uniform(0.75, 1.15)
        pan = rng.uniform(-0.8, 0.8)
        S.place_stereo(out, S.abs_brick_clack(rng, pitch, 0.055, vel), t0, pan, 0.8)
    out = S.room(out, wet=0.11, seconds=0.5, rt60=0.38, seed=38)
    out /= np.max(np.abs(out)) + 1e-12
    out = np.tanh(1.35 * out) / np.tanh(1.35)
    return S.oneshot(out, -2.5, fade_out=0.08)


def sfx_impact(_sf2, rng, _tmp):
    """Solid chassis/barrier bump: low punch + hollow knock + brief brick rattle."""
    dur = 0.44
    n = int(dur * SR)
    t = np.arange(n) / SR
    out = np.zeros((2, n))
    f = 48.0 + 115.0 * np.exp(-t / 0.03)
    sub = np.sin(TWO_PI * np.cumsum(f) / SR) * np.exp(-t / 0.11) * np.clip(t / 0.0015, 0.0, 1.0)
    knock = np.sin(TWO_PI * (240.0 + 120.0 * np.exp(-t / 0.015)) * t) * np.exp(-t / 0.045) * 0.55
    grit = S.fft_filter(rng.standard_normal(n), lo=220, hi=2600) * np.exp(-t / 0.055) * 0.62
    S.place_stereo(out, sub * 0.9 + knock + grit, 0.0, 0.0, 1.0)
    for t0, p, pan, v in ((0.014, 1450, -0.3, 0.55), (0.045, 1120, 0.35, 0.42), (0.09, 1620, -0.15, 0.3), (0.14, 980, 0.2, 0.22)):
        S.place_stereo(out, S.abs_brick_clack(rng, p, 0.045, v), t0, pan, 0.85)
    return S.oneshot(S.room(out, wet=0.08, seed=39), -3.0, fade_out=0.05)


def sfx_click(_sf2, rng, _tmp):
    """Soft crisp ABS stud tap for UI buttons."""
    dur = 0.09
    n = int(dur * SR)
    out = np.zeros((2, n))
    S.place_stereo(out, S.abs_brick_clack(rng, 1750, 0.038, 1.0), 0.002, 0.0, 1.0)
    return S.oneshot(S.room(out, wet=0.05, seconds=0.08, rt60=0.06, seed=40), -4.0, fade_in=0.001, fade_out=0.02)


MUSIC = {
    "music-racer-sprint": (
        arrange_sprint,
        {"lead": 1.0, "banjo": 0.78, "brass": 0.72, "chords": 0.55, "bass": 0.78, "drums": 0.88},
        {"lead": 0.24, "banjo": 0.2, "brass": 0.26, "chords": 0.22, "bass": 0.05, "drums": 0.1},
        1.35,
    ),
    "music-racer-alpine": (
        arrange_alpine,
        {"lead": 1.0, "brass": 0.68, "chords": 0.56, "bass": 0.78, "drums": 0.84},
        {"lead": 0.24, "brass": 0.28, "chords": 0.22, "bass": 0.05, "drums": 0.1},
        1.45,
    ),
}

SFX = {
    "sfx-countdown": sfx_countdown,
    "sfx-go": sfx_go,
    "sfx-checkpoint": sfx_checkpoint,
    "sfx-finish": sfx_finish,
    "sfx-fanfare": sfx_fanfare,
    "sfx-landing": sfx_landing,
    "sfx-pop": sfx_pop,
    "sfx-smash": sfx_smash,
    "sfx-impact": sfx_impact,
    "sfx-click": sfx_click,
}


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--sf2", required=True)
    ap.add_argument("--wav-dir", required=True)
    ap.add_argument("--only", nargs="*")
    args = ap.parse_args()
    wav_dir = pathlib.Path(args.wav_dir)
    wav_dir.mkdir(parents=True, exist_ok=True)
    info = {"soundfont": "FluidR3_GM2-2.sf2 (Frank Wen, MIT; nixpkgs soundfont-fluid)"}
    for name, (arr, gains, sends, rev) in MUSIC.items():
        if args.only and name not in args.only:
            continue
        print("rendering", name, flush=True)
        info[name] = render_music_track(name, arr, args.sf2, wav_dir, gains, sends, rev)
    with tempfile.TemporaryDirectory() as tmp:
        for name, fn in SFX.items():
            if args.only and name not in args.only:
                continue
            print("rendering", name, flush=True)
            rng = np.random.default_rng(zlib.crc32(name.encode()))
            audio = fn(args.sf2, rng, tmp)
            S.write_wav(wav_dir / f"{name}.wav", audio)
            info[name] = {
                "seconds": round(audio.shape[1] / SR, 4),
                "rms_dbfs": round(S.db(np.sqrt(np.mean(audio ** 2))), 2),
                "peak_dbfs": round(S.db(np.max(np.abs(audio))), 2),
            }
    (wav_dir / "render-info.json").write_text(json.dumps(info, indent=2) + "\n")


if __name__ == "__main__":
    main()
