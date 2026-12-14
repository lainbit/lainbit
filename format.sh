#!/bin/sh
set -e
cd "$(dirname "$0")"
git ls-files '*.hs' ':!core/src/Lainbit/Lessons.hs' ':!core/src/Lainbit/Parts.hs' |
  xargs "${FOURMOLU:-fourmolu}" --quiet --mode "${1:-inplace}"
