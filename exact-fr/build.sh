#!/bin/bash
# Build (and optionally test) exact-fr: ./build.sh [build|test|install DIR] [stack args...]
# FLINT_PREFIX: the folder with include/ and lib/ of FLINT 3.5 and GMP, if the compiler does not find them by itself.
set -euo pipefail
cd "$(dirname "$0")"
what=${1:-build}; shift || true
flags=()
if [ -n "${FLINT_PREFIX:-}" ]; then
  flags=(--extra-include-dirs="$FLINT_PREFIX/include" --extra-lib-dirs="$FLINT_PREFIX/lib"
         --ghc-options="-optl-Wl,-rpath,$FLINT_PREFIX/lib")
fi
case "$what" in
  build) stack build "${flags[@]}" "$@" ;;
  test)  stack test "${flags[@]}" "$@" ;;
  install) dest=$1; shift; stack build "${flags[@]}" --copy-bins --local-bin-path "$dest" "$@" ;;
  *) echo "usage: $0 [build|test|install DIR]" >&2; exit 2 ;;
esac
