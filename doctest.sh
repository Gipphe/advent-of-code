#!/usr/bin/env bash
# Run doctest on one internal library, e.g. ./doctest.sh y2026
# (`cabal repl --with-compiler=doctest` fails: cabal passes --interactive, which doctest 0.25 rejects.)
set -euo pipefail
lib=${1:?usage: doctest.sh <lib: aoc-lib|y2020|y2021|...>}
shift
dir=src/${lib#aoc-}
cabal build "$lib" -v0
mapfile -t files < <(find "$dir" -name '*.hs' | sort)
exec cabal exec -v0 -- doctest "-i$dir" -isrc/lib \
  -XBlockArguments -XDataKinds -XDeriveAnyClass -XDerivingStrategies -XDerivingVia \
  -XDuplicateRecordFields -XFlexibleContexts -XGADTs -XLambdaCase -XMultiWayIf \
  -XOverloadedLabels -XOverloadedRecordDot -XOverloadedStrings -XStrictData \
  -XTemplateHaskell -XTypeFamilies -XViewPatterns "$@" "${files[@]}"
