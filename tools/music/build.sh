#!/usr/bin/env bash
# Regenerate every file in public/audio/ (.ogg + .m4a) from scratch and verify.
# Needs only Nix: numpy, mido, ffmpeg, fluidsynth and soundfont-fluid come from nixpkgs.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
if [[ "${1:-}" != "--inside" ]]; then
  exec nix shell --impure --expr \
    'with import (builtins.getFlake "nixpkgs") {}; buildEnv { name = "brick-racer-audio"; paths = [ (python3.withPackages (ps: [ ps.numpy ps.mido ])) ffmpeg-headless fluidsynth soundfont-fluid ]; }' \
    --command bash "$0" --inside
fi
sf2="$(dirname "$(command -v fluidsynth)")/../share/soundfonts/FluidR3_GM2-2.sf2"
[[ -f "$sf2" ]] || { echo "soundfont not found: $sf2" >&2; exit 1; }
wav="$(mktemp -d)"
trap 'rm -rf "$wav"' EXIT
python3 "$here/render.py" --sf2 "$sf2" --wav-dir "$wav"
out="$repo/public/audio"
mkdir -p "$out"
rm -f "$out"/*.ogg "$out"/*.m4a
for f in "$wav"/*.wav; do
  name="$(basename "$f" .wav)"
  case "$name" in
    music-*) q=2; aac=96k ;;
    *)       q=4; aac=128k ;;
  esac
  ffmpeg -loglevel error -y -i "$f" -c:a libvorbis -q:a "$q" -ac 2 -ar 44100 \
    -map_metadata -1 "$out/$name.ogg"
  ffmpeg -loglevel error -y -i "$f" -c:a aac -b:a "$aac" -ac 2 -ar 44100 \
    -map_metadata -1 -movflags +faststart "$out/$name.m4a"
done
cp "$wav/render-info.json" "$here/render-info.json"
python3 "$here/verify.py" "$out"
