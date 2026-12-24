#!/usr/bin/env bash
# bin/common-term in private Xvfb and headless Sway servers: the pixels of a
# window follow init.lisp at start, on SIGUSR1 and on Ctrl+Shift+F5.
# Usage: tests/configuration-gate.sh [x11-cpu] [x11-gpu] [wayland-cpu] [wayland-gpu]
set -euo pipefail
cd "$(dirname "$0")/.."
root=$PWD
unset DISPLAY WAYLAND_DISPLAY WAYLAND_SOCKET SWAYSOCK COMTERM_NO_INIT
work=$(mktemp -d "${TMPDIR:-/tmp}/common-term-configuration.XXXXXX")
terminal='' server='' checks=0
stop() {
  if [[ -n $terminal ]]; then kill "$terminal" 2>/dev/null || true; wait "$terminal" 2>/dev/null || true; fi
  if [[ -n $server ]]; then kill "$server" 2>/dev/null || true; wait "$server" 2>/dev/null || true; fi
  terminal='' server=''
}
trap 'stop; rm -rf "$work"' EXIT
export COMTERM_CONFIG_DIR=$work/config XDG_RUNTIME_DIR=$work/runtime
mkdir -p "$COMTERM_CONFIG_DIR"
mkdir -m 700 "$XDG_RUNTIME_DIR"

fail() { echo "configuration gate: $case: $*" >&2; cat "$work/stderr" >&2; exit 1; }
eventually() {
  for _ in $(seq 600); do if "$@"; then return 0; fi; sleep .1; done
  return 1
}
configure() { printf '%s\n' "$1" > "$COMTERM_CONFIG_DIR/init.lisp"; }
output() { printf "$1" > "$work/output"; }

# The pixel X Y of the window, as rrggbb.
pixel() {
  if [[ $case == x11-* ]]; then
    import -window "$window" -crop "1x1+$1+$2" -depth 8 rgb:- 2>/dev/null
  else
    grim -g "$1,$2 1x1" -t ppm - 2>/dev/null | tail -c 3
  fi | od -An -tx1 | tr -d ' \n'
}
shows() { [[ $(pixel "$1" "$2") == "$3" ]]; }
expect() {
  local name=$1; shift
  eventually shows "$@" || fail "$name: pixel $1,$2 is $(pixel "$1" "$2"), not $3"
  checks=$((checks + 1)); echo "(:configuration-gate $case $name :pass T)"
}

start_server() {
  if [[ $case == x11-* ]]; then
    rm -f "$work/display"
    Xvfb "$(tests/free-display)" -displayfd 3 -screen 0 1024x768x24 -nolisten tcp -noreset 3> "$work/display" 2> "$work/server" &
    server=$!
    eventually test -s "$work/display" || fail "Xvfb did not start"
    DISPLAY=:$(cat "$work/display"); export DISPLAY
  else
    printf 'xwayland disable\noutput * resolution 805x611\ndefault_border none\n' > "$work/sway"
    WLR_BACKENDS=headless WLR_LIBINPUT_NO_DEVICES=1 sway -c "$work/sway" 2> "$work/server" &
    server=$!
    eventually compgen -G "$XDG_RUNTIME_DIR/wayland-?" > /dev/null || fail "Sway did not start"
    WAYLAND_DISPLAY=$(basename "$(compgen -G "$XDG_RUNTIME_DIR/wayland-?" | head -1)"); export WAYLAND_DISPLAY
  fi
}

find_window() { window=$(xdotool search --name "^configuration-gate$" 2>/dev/null | tail -1); [[ -n $window ]]; }

run_case() {
  case=$1
  : > "$work/stderr"
  start_server
  configure '(common-term:configure :background "#112233" :cursor-color "#ff8000")'
  rm -f "$work/output"; mkfifo "$work/output"
  bin/common-term --backend "${case%-*}" --renderer "${case#*-}" --title configuration-gate \
    -- sh -c "exec 3<>'$work/output'; exec cat <&3" 2> "$work/stderr" &
  terminal=$!
  if [[ $case == x11-* ]]; then
    eventually find_window || fail "no window"
    xdotool windowsize --sync "$window" 805 611
  fi
  expect background 400 300 112233
  expect outside-the-grid 804 610 112233
  expect cursor 0 0 ff8000
  output '\033]11;#abcdef\007\033]12;#00ff00\007'
  expect application-background 804 610 abcdef
  expect application-cursor 0 0 00ff00
  output '\033]111\007\033]112\007'
  expect background-reset 400 300 112233
  expect cursor-reset 0 0 ff8000
  configure '(common-term:configure :theme :solarized-light :settings (quote (:cursor-shape :bar)))'
  kill -USR1 "$terminal"
  expect signal-reloads 400 300 fdf6e3
  expect outside-the-grid-reloads 804 610 fdf6e3
  expect bar-cursor 0 0 586e75
  expect bar-cursor-is-narrow 7 0 fdf6e3
  configure '(common-term:configure :background "#445566") (error "broken on purpose")'
  kill -USR1 "$terminal"
  eventually grep -q 'broken on purpose' "$work/stderr" || fail "a broken init.lisp is not reported"
  expect broken-file-changes-nothing 400 300 fdf6e3
  configure '(common-term:configure :background "#778899")'
  if [[ $case == x11-* ]]; then
    xdotool windowfocus --sync "$window" key ctrl+shift+F5
    expect key-reloads 400 300 778899
  else
    kill -USR1 "$terminal"
    expect signal-reloads-again 400 300 778899
  fi
  kill -0 "$terminal" || fail "the terminal is gone"
  stop
  unset DISPLAY WAYLAND_DISPLAY
}

[[ $# -gt 0 ]] || set -- x11-cpu x11-gpu wayland-cpu wayland-gpu
for name in "$@"; do run_case "$name"; done
echo "configuration gate PASS $checks checks: $*"
