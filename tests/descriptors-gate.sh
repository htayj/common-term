#!/usr/bin/env bash
# bin/common-term in private Xvfb and headless Sway servers: the program in the
# window has its terminal as descriptors 0 to 2 and no other descriptor.
# Usage: tests/descriptors-gate.sh [x11-cpu] [x11-gpu] [wayland-cpu] [wayland-gpu]
set -euo pipefail
cd "$(dirname "$0")/.."
unset DISPLAY WAYLAND_DISPLAY WAYLAND_SOCKET SWAYSOCK
export COMTERM_NO_INIT=1
work=$(mktemp -d "${TMPDIR:-/tmp}/common-term-descriptors.XXXXXX")
export XDG_RUNTIME_DIR=$work/runtime
mkdir -m 700 "$XDG_RUNTIME_DIR"
terminal='' server='' checks=0
stop() {
  if [[ -n $terminal ]]; then kill "$terminal" 2>/dev/null || true; wait "$terminal" 2>/dev/null || true; fi
  if [[ -n $server ]]; then kill "$server" 2>/dev/null || true; wait "$server" 2>/dev/null || true; fi
  terminal='' server=''
}
trap 'stop; rm -rf "$work"' EXIT

fail() { echo "descriptors gate: $case: $*" >&2; cat "$work/stderr" >&2; exit 1; }
pass() { checks=$((checks + 1)); echo "(:descriptors-gate $case $1 :pass T)"; }
eventually() {
  for _ in $(seq 600); do if "$@"; then return 0; fi; sleep .1; done
  return 1
}
descriptors() {
  local link
  for link in /proc/"$1"/fd/*; do printf '%s %s\n' "${link##*/}" "$(readlink "$link")"; done | sort -n
}
holds() { grep -Eq "$1" <<< "$(descriptors "$terminal")"; }

start_server() {
  if [[ $case == x11-* ]]; then
    rm -f "$work/display"
    Xvfb "$(tests/free-display)" -displayfd 3 -screen 0 1024x768x24 -nolisten tcp -noreset 3> "$work/display" 2> "$work/server" &
    server=$!
    eventually test -s "$work/display" || fail "Xvfb did not start"
    DISPLAY=:$(cat "$work/display"); export DISPLAY
  else
    printf 'xwayland disable\noutput * resolution 805x611\n' > "$work/sway"
    WLR_BACKENDS=headless WLR_LIBINPUT_NO_DEVICES=1 sway -c "$work/sway" 2> "$work/server" &
    server=$!
    eventually compgen -G "$XDG_RUNTIME_DIR/wayland-?" > /dev/null || fail "Sway did not start"
    WAYLAND_DISPLAY=$(basename "$(compgen -G "$XDG_RUNTIME_DIR/wayland-?" | head -1)"); export WAYLAND_DISPLAY
  fi
}

run_case() {
  case=$1
  : > "$work/stderr"; rm -f "$work/child"
  start_server
  : > "$work/inherited"
  bin/common-term --backend "${case%-*}" --renderer "${case#*-}" \
    -- sh -c "echo \$\$ > '$work/child.new'; mv '$work/child.new' '$work/child'; exec sleep 600" \
    9< "$work/inherited" 2> "$work/stderr" &
  terminal=$!
  eventually test -s "$work/child" || fail "no child"
  local child found
  child=$(cat "$work/child")
  # What must not leak has to be there first, in the terminal itself.
  eventually holds '^[0-9]+ socket:' || fail "the terminal shows no display connection"
  holds '^9 .*/inherited$' || fail "the terminal did not inherit descriptor 9"
  if [[ $case == *-gpu ]]; then
    eventually holds ' /dev/(dri|nvidia)' || fail "the terminal shows no GPU device"
  fi
  descriptors "$terminal" > "$work/$case"
  pass "terminal-holds-$(wc -l < "$work/$case")"
  found=$(descriptors "$child")
  [[ $(cut -d' ' -f1 <<< "$found" | tr '\n' ' ') == '0 1 2 ' ]] || fail "the child holds:"$'\n'"$found"
  [[ $(cut -d' ' -f2 <<< "$found" | sort -u) == /dev/pts/* ]] || fail "the child holds:"$'\n'"$found"
  pass child-holds-its-terminal-only
  stop
  unset DISPLAY WAYLAND_DISPLAY
}

[[ $# -gt 0 ]] || set -- x11-cpu x11-gpu wayland-cpu wayland-gpu
for name in "$@"; do run_case "$name"; done
echo "descriptors gate PASS $checks checks: $*"
