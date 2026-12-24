#!/usr/bin/env bash
# Modes 2026 and 2048, OSC 52, titles and window reports against a real window on a private display,
# with xclip or wl-clipboard as the other client.
set -euo pipefail
cd "$(dirname "$0")/.."
backend=${1:-x11}
[[ $backend == x11 || $backend == wayland ]] || { echo "Usage: $0 [x11|wayland]" >&2; exit 2; }
unset DISPLAY XAUTHORITY WAYLAND_DISPLAY WAYLAND_SOCKET
export LC_ALL=C.UTF-8
if [[ -d .build/test-tools/bin ]]; then export PATH="$PWD/.build/test-tools/bin:$PATH"; fi
mkdir -p .build/modern-mode
artifacts=$(mktemp -d "$PWD/.build/modern-mode/$backend.XXXXXX")
need() { command -v "$1" >/dev/null || { echo "modern-mode prerequisite: missing $1" >&2; exit 1; }; }
holder='' server=''
finish() {
  [[ -z $holder ]] || kill "$holder" 2>/dev/null || true
  [[ -z $server ]] || kill "$server" 2>/dev/null || true
  [[ $backend != wayland ]] || tests/wayland-gate.sh stop "$artifacts/compositor"
}
trap finish EXIT
if [[ $backend == x11 ]]; then
  for tool in Xvfb xdotool xclip xprop; do need "$tool"; done
  display=$(tests/free-display)
  Xvfb "$display" -displayfd 3 -screen 0 1280x1024x24 -nolisten tcp -ac -noreset \
    3> "$artifacts/display" 2> "$artifacts/xvfb.log" & server=$!
  for ((i=0;i<100;i++)); do [[ -s $artifacts/display ]] && break; sleep .05; done
  DISPLAY=:$(cat "$artifacts/display"); export DISPLAY
else
  for tool in sway swaymsg jq wtype wl-copy wl-paste; do need "$tool"; done
  tests/wayland-gate.sh start "$artifacts/compositor"
  # shellcheck disable=SC1091
  source "$artifacts/compositor/env.sh"
  # Claiming a selection needs a keyboard serial, so keep a keyboard present.
  wtype -s 120000 & holder=$!
fi
scripts/sbcl --script tests/modern-mode-gate.lisp "$backend"
