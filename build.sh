#!/usr/bin/env bash
# Builds yt-dlp-gui.com: one executable that runs on Linux, macOS and Windows, x86_64 and ARM64.
#   ./build.sh [out]          default out: out/yt-dlp-gui.com
# Needs scalino >= 0.0.40 (https://github.com/lolgab/scalino).
set -euo pipefail
cd "$(dirname "$0")"
out=${1:-out/yt-dlp-gui.com}
mkdir -p "$(dirname "$out")"
scalino package . -o "$out" --native-target-triple cosmo
