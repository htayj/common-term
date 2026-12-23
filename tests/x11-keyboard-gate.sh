#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
if [[ -z ${XKBCOMP:-} ]] && ! command -v xkbcomp >/dev/null; then
 XKBCOMP="$(nix build --no-link --print-out-paths nixpkgs#xkbcomp)/bin/xkbcomp"
 export XKBCOMP
fi
exec scripts/sbcl --script tests/x11-keyboard-gate.lisp
