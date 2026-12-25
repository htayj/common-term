#!/usr/bin/env bash
# A real window, tiled on the private headless Sway: a page size it cannot take is
# given back, and the program is told the window's size again.
set -euo pipefail
cd "$(dirname "$0")/.."
exec </dev/null
unset DISPLAY XAUTHORITY WAYLAND_DISPLAY WAYLAND_SOCKET SWAYSOCK
mkdir -p .build/wayland-refused-size
art=$(mktemp -d "$PWD/.build/wayland-refused-size/run.XXXXXX")
printf 'Wayland refused size artifacts: %s\n' "$art"
terminal=''
cleanup() {
  [[ -z $terminal ]] || kill -- "-$terminal" 2>/dev/null || true
  tests/wayland-gate.sh stop "$art/sway" || true
}
trap cleanup EXIT
tests/wayland-gate.sh start "$art/sway"
# shellcheck disable=SC1091
source "$art/sway/env.sh"
fail() { echo "wayland-refused-size FAIL: $*" >&2; tail -5 "$art/terminal.log" >&2 || true; exit 1; }
wait_for() {
  for ((i=0;i<600;i++)); do [[ -e $1 ]] && return; kill -0 "$terminal" 2>/dev/null || fail "terminal exited"; sleep .05; done
  fail "timed out waiting for ${1##*/}"
}
COMTERM_NO_INIT=1 setsid bin/common-term --backend wayland --renderer cpu --rows 24 --columns 80 \
  -- bash tests/fixtures/wayland-refused-size-child.sh "$art" > "$art/terminal.log" 2>&1 &
terminal=$!
check() {
  local phase=$1 asked=$2 mode=$3 end columns
  wait_for "$art/$phase.done"
  start=$(cat "$art/$phase.start") end=$(cat "$art/$phase.end") columns=${start#* }
  ((columns != asked)) || fail "$phase: the window already has $asked columns"
  [[ -s $art/$phase.winch ]] || fail "$phase: no SIGWINCH"
  [[ $end == "$start" ]] || fail "$phase: stty size says $end in a window of $start"
  [[ $(tail -1 "$art/$phase.winch") == "$start" ]] || fail "$phase: last SIGWINCH saw $(tail -1 "$art/$phase.winch")"
  [[ $(cat "$art/$phase.mode") == "[?3;$mode\$" ]] || fail "$phase: DECRQM answered $(cat -v "$art/$phase.mode")"
  [[ $(cat "$art/$phase.cursor") == '[1;1' ]] || fail "$phase: cursor at $(cat -v "$art/$phase.cursor")"
  printf '%s: window %s, asked for %s columns, sizes seen at SIGWINCH: %s; ends at %s\n' \
    "$phase" "$start" "$asked" "$(paste -sd, "$art/$phase.winch")" "$end"
}
check narrower 80 2
"$LISPTERM_SWAYMSG" output HEADLESS-1 mode 800x600 > /dev/null
touch "$art/resized"
check wider 132 1
((${start#* } < 132)) || fail "wider: the window has ${start#* } columns, not fewer than 132"
echo 'WAYLAND REFUSED SIZE PASS'
