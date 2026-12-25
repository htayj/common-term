#!/usr/bin/env bash
# Asks for a page size in a window that cannot take it and writes down what it is told.
out=$1
stty -echo -icanon
trap 'stty size >> "$out/$phase.winch"' WINCH
await() { for ((i=0;i<200;i++)); do "$@" && return; sleep .05; done; return 1; }
given_back() { [[ -s $out/$phase.winch && $(stty size) == "$(cat "$out/$phase.start")" ]]; }
ask() {
  phase=$1
  stty size > "$out/$phase.start"
  : > "$out/$phase.winch"
  printf '\033[5;10r\033[8;8Hbefore%s' "$2"
  await given_back
  stty size > "$out/$phase.end"
  printf '\033[?3$p'; IFS= read -rs -d y -t 3 reply; printf '%s' "${reply#?}" > "$out/$phase.mode"
  printf '\033[6n'; IFS= read -rs -d R -t 3 reply; printf '%s' "${reply#?}" > "$out/$phase.cursor"
  touch "$out/$phase.done"
}
tiled() { [[ $(stty size) != '24 80' ]]; }
await tiled
sleep .5
ask narrower $'\033[?3l'
resized() { [[ -e $out/resized && $(stty size) != "$(cat "$out/narrower.start")" ]]; }
await resized
sleep .5
ask wider $'\033[?3h'
sleep 60
