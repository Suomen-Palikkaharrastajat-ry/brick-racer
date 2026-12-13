# tools/music: Brick Racer soundtrack & SFX generator

Generates all pre-rendered `.ogg` (Vorbis) and `.m4a` (AAC fallback for older Safari/iOS) audio assets shipped in `public/audio/`.

## Regenerate

From the repository root (requires only Nix):

```sh
tools/music/build.sh
```

## Assets

### Music Loops (seamless circular renders, `-q:a 2` OGG / `96k` M4A)
- `music-racer-sprint`: Original downhill soapbox derby theme (G major, 144 BPM, 4/4, ~53s) — fiddle, banjo, steel guitar, trumpet/brass, finger bass, kit drums.
- `music-racer-alpine`: Original sunny alpine-pass race groove (D major, 136 BPM, 4/4, ~56s) — marimba, accordion, violin, French horn, nylon guitar, acoustic bass, kit drums.

### Sound Effects (`-q:a 4` OGG / `128k` M4A)
- `sfx-countdown`, `sfx-go`, `sfx-checkpoint`, `sfx-finish`, `sfx-fanfare`
- `sfx-landing`, `sfx-pop`, `sfx-smash`, `sfx-impact`, `sfx-click`

## Sources & Credit

All melodies and arrangements are original compositions for Brick Racer.
Rendered with the Fluid (R3) GM SoundFont by Frank Wen (MIT; nixpkgs `soundfont-fluid`) and NumPy physical synthesis.
