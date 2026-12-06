#!/usr/bin/env bash
# Make public/sounds/footstep_<material>_00{0-4}.mp3 from the "Free Footsteps Pack"
# wavs: each is cut to a single step, brought to the same peak level, and made
# into 5 variations by shifting the pitch a little.
#
#   nix shell nixpkgs#ffmpeg -c tools/footsteps.sh "path/to/Free Footsteps Pack"
set -euo pipefail
src=$1
out=$(dirname "$0")/../public/sounds
mkdir -p "$out"
pitches=(1.0 0.94 1.06 0.97 1.03)

# material  file(s, alternated)  start(s)  length(s)
make() {
  local material=$1 start=$2 length=$3; shift 3
  local files=("$@")
  for i in 0 1 2 3 4; do
    local f="$src/${files[$((i % ${#files[@]}))]}.wav"
    local max
    max=$(ffmpeg -hide_banner -ss "$start" -t "$length" -i "$f" -af volumedetect -f null - 2>&1 |
      sed -n 's/.*max_volume: \([-0-9.]*\) dB/\1/p')
    local gain
    gain=$(awk -v m="$max" 'BEGIN { print -3 - m }')
    ffmpeg -loglevel error -y -ss "$start" -t "$length" -i "$f" -ac 1 -af \
      "volume=${gain}dB,asetrate=44100*${pitches[$i]},aresample=44100,afade=t=out:st=$(awk -v l="$length" 'BEGIN { print l - 0.08 }'):d=0.08" \
      -b:a 96k "$out/footstep_${material}_00$i.mp3"
  done
}

make forest 0.04 0.3 "Forest 1" "Forest 2"
make sand 0 0.35 "Sand"
make gravel 0 0.35 "Gravel - Run"
make snow 0 0.3 "Snow"
make concrete 0 0.3 "Concrete 1" "Concrete 2"
