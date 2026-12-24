#!/usr/bin/env bash
# Install into a private prefix, which builds the image, and compare what the
# image does with what a source load of the same files does.
# Usage: tests/image-gate.sh [SECTION...], from: options selection environment x11 wayland
set -euo pipefail
cd "$(dirname "$0")/.."
root=$PWD
seed=${COMTERM_IMAGE_SEED:-$RANDOM}
sections=("$@"); ((${#sections[@]})) || sections=(options selection environment x11 wayland)
export PATH="$root/.build/test-tools/bin:$PATH"
unset COMTERM_FONT COMTERM_FONT_SIZE COMTERM_NO_INIT COMTERM_SBCL LISPTERM_SBCL DISPLAY WAYLAND_DISPLAY
runtime=$(realpath .build/deps)
mkdir -p .build/evidence
work=$(mktemp -d "$root/.build/image-gate.XXXXXX")
fixtures=()
cleanup() {
 for pid in "${fixtures[@]}"; do kill "$pid" 2>/dev/null || true; done
 [[ ! -d $work/sway ]] || tests/wayland-gate.sh stop "$work/sway"
 rm -rf "$work"
}
trap cleanup EXIT
checks=0
pass() { checks=$((checks + 1)); printf 'PASS %s\n' "$*"; }
fail() { printf 'FAIL %s\n' "$*" >&2; exit 1; }
expect() { local name=$1; shift; "$@" || fail "$name"; pass "$name"; }

prefix="$work/a prefix"
export XDG_CACHE_HOME=$work/cache COMTERM_CONFIG_DIR=$work/config
mkdir -p "$COMTERM_CONFIG_DIR"
# The builder's locale must not be the one an image starts with.
LC_ALL=C scripts/install --prefix "$prefix" >"$work/install.log" 2>&1 || { cat "$work/install.log"; exit 1; }
tree=$prefix/lib/common-term core=$tree/.build/common-term.core
with_source() { mv "$core" "$core.aside"; "$@"; local code=$?; mv "$core.aside" "$core"; return $code; }

options() {
 local name
 lisp() { "$tree/scripts/sbcl" "$@" --load tests/image-options.lisp --end-toplevel-options "$seed" 1000; }
 lisp --core "$core" --non-interactive >"$work/image.options"
 lisp --non-interactive --load "$tree/scripts/bootstrap.lisp" \
  --eval '(asdf:load-system "common-term/launcher")' >"$work/source.options"
 expect "options: 1000 cases ran" test "$(grep -c '=> (:VALUES' "$work/image.options")" == 1000
 expect "options: image and source agree on 1000 argument lists, seed $seed" \
  cmp "$work/image.options" "$work/source.options"

 "$prefix/bin/common-term" --help >"$work/image.help"
 with_source "$prefix/bin/common-term" --help >"$work/source.help"
 expect 'help: image and source agree' cmp "$work/image.help" "$work/source.help"
 expect 'help: is the usage text' grep -q '^Usage: common-term' "$work/image.help"

 # Whole launches that must fail: same exit code and the same message.
 launch_error() {
  local code=0
  "$prefix/bin/common-term" "$@" >"$work/out" 2>"$work/err" || code=$?
  printf '%s\n' "$code"; sed -n '/^Unhandled/,/^$/{/^ *{/d;s/tid=[0-9]*//;p}' "$work/err"
 }
 for name in '--bogus' '--title' '--rows 0' '--set λ=端末' '--backend quartz -- a'; do
  for locale in C C.UTF-8; do
   export LC_ALL=$locale
   launch_error $name >"$work/image.error"
   with_source launch_error $name >"$work/source.error"
   unset LC_ALL
   expect "error ($locale): $name" cmp "$work/image.error" "$work/source.error"
   expect "error ($locale): $name exits 1" test "$(head -n 1 "$work/image.error")" == 1
  done
 done
}

# Which image bin/common-term would pick, with the given environment settings.
selected() { env root="$tree" "$@" bash -c 'source "$root/scripts/select-image"; printf %s "$image"'; }
selection() {
 local file
 expect 'selection: fresh image' test "$(selected)" == "$core"
 while IFS= read -r file; do
  touch -d '+1 hour' "$tree/$file"
  [[ -z $(selected) ]] || fail "selection: stale after a change to $file"
  touch -r "$core" "$tree/$file"
  [[ $(selected) == "$core" ]] || fail "selection: current again after $file"
 done < <(cd "$tree" && { find src engine/nerimux/src vendor/xclhb -name '*.lisp' | shuf -n 40 --random-source=<(yes "$seed" 2>/dev/null)
  echo common-term.asd; echo lispterm.asd; echo scripts/bootstrap.lisp; })
 pass "selection: every sampled source counts, seed $seed"
 cp "$runtime/bin/sbcl" "$work/other-sbcl"
 expect 'selection: another SBCL' test -z "$(selected COMTERM_SBCL="$work/other-sbcl")"
 mv "$core.sbcl" "$core.sbcl.aside"
 expect 'selection: unfinished build' test -z "$(selected)"
 mv "$core.sbcl.aside" "$core.sbcl"
 expect 'selection: missing image' test -z "$(with_source selected)"
 # Autolith has an SBCL of its own, so it loads the sources.
 sed 's/^exec .*/printf "%s\\n" "$@"; exit/' "$tree/scripts/autolith-runtime" |
  sed '/^\[\[ -x \$runtime/,/^}/d' >"$work/autolith-runtime"
 cp "$tree/scripts/autolith-runtime" "$work/autolith-runtime.original"
 cat "$work/autolith-runtime" >"$tree/scripts/autolith-runtime"
 "$prefix/bin/common-term" --autolith --rows 9 >"$work/autolith.arguments"
 cat "$work/autolith-runtime.original" >"$tree/scripts/autolith-runtime"
 expect 'selection: --autolith does not use the image' test "$(grep -c -e --core "$work/autolith.arguments")" == 0
 expect 'selection: --autolith loads the sources' grep -q 'load-system "common-term/launcher"' "$work/autolith.arguments"
}

cat >"$work/child" <<'CHILD'
#!/usr/bin/env bash
# Show fixed text, then report on the terminal that runs this and wait for the gate.
out=$1; shift
exec 2>"$out/child.err"
stty raw -echo
printf '\033P+q544E\033\\'
IFS= read -r -t 5 -d '\' reply; printf '%s\\' "$reply" >"$out/tn"
stty sane
printf '\033[?25l\033[2J\033[H\033[1;31mred \033[0;42mgreen\033[0m plain \342\224\214\342\224\200\342\224\220 xyz\r\n'
printf '%s\n' "$TERM" >"$out/term"
printf '%s' "${TERMINFO_DIRS-}" >"$out/terminfo-dirs"
tr '\0' '\n' <"/proc/$PPID/cmdline" >"$out/cmdline"
echo "$PPID" >"$out/pid"
for ((i = 0; i < 1200; i++)); do [[ ! -e $out/finish ]] || exit 0; sleep .05; done
exit 1
CHILD
chmod +x "$work/child"

wait_until() { local i; for ((i = 0; i < 400; i++)); do ! "$@" 2>/dev/null || return 0; sleep .05; done; return 1; }
capture() {
 if [[ $1 == x11 ]]; then import -window root "$2.png"; else grim "$2.png"; fi
 convert "$2.png" -depth 8 "rgb:$2"
}
# A picture that has text in it and has stopped changing.
settled() {
 capture "$1" "$2/a" && (($(convert "$2/a.png" -unique-colors -format %w info:) > 3)) &&
  sleep .15 && capture "$1" "$2/b" && cmp -s "$2/a" "$2/b"
}
mapped() { grep -qF "$(realpath "$runtime/lib/$2")" "/proc/$1/maps"; }

launch() {
 local backend=$1 renderer=$2 from=$3 out code=0 pid launcher library
 out=$work/$backend-$renderer-$from; mkdir "$out"; shift 3
 "$prefix/bin/common-term" --backend "$backend" --renderer "$renderer" --rows 10 --columns 40 "$@" \
  -- "$work/child" "$out" >"$out/log" 2>&1 &
 launcher=$!; fixtures+=("$launcher")
 wait_until test -s "$out/pid" || { cat "$out/log" >&2; fail "$backend $renderer $from: no child"; }
 pid=$(<"$out/pid")
 wait_until settled "$backend" "$out" || { cat "$out/log" >&2; fail "$backend $renderer $from: no picture"; }
 [[ $from != image ]] || expect "$backend $renderer $from: runs the image" grep -qxF "$core" "$out/cmdline"
 [[ $from != source ]] || expect "$backend $renderer $from: loads the sources" grep -q load-system "$out/cmdline"
 expect "$backend $renderer $from: FreeType from the runtime" mapped "$pid" libfreetype.so.6
 if [[ $backend == wayland ]]; then
  expect "$backend $renderer $from: xkbcommon from the runtime" wait_until mapped "$pid" libxkbcommon.so.0
 fi
 if [[ $renderer == gpu ]]; then
  for library in libEGL.so.1 libGLESv2.so.2 libgbm.so.1; do
   expect "$backend $renderer $from: $library from the runtime" mapped "$pid" "$library"
  done
 fi
 touch "$out/finish"
 wait "$launcher" || code=$?
 expect "$backend $renderer $from: exits 0" test "$code" == 0
}

backend_checks() {
 local backend=$1 renderer
 local font=("--font" "$(realpath .build/test-tools/share/fonts/truetype/DejaVuSansMono.ttf)")
 for renderer in cpu gpu; do
  launch "$backend" "$renderer" image "${font[@]}"
  with_source launch "$backend" "$renderer" source "${font[@]}"
  expect "$backend $renderer: image and source draw the same" \
   cmp "$work/$backend-$renderer-image/a" "$work/$backend-$renderer-source/a"
 done
 expect "$backend: CPU and GPU draw the same" cmp "$work/$backend-cpu-image/a" "$work/$backend-gpu-image/a"
 expect "$backend: TERM by default" grep -qxF xterm-256color "$work/$backend-cpu-image/term"
 expect "$backend: TN by default" grep -qiF "$(printf '\033P1+r544E=787465726D2D323536636F6C6F72\033')" "$work/$backend-cpu-image/tn"
 expect "$backend: TERMINFO_DIRS by default" test "$(<"$work/$backend-cpu-image/terminfo-dirs")" == "${TERMINFO_DIRS-}"
 printf '(common-term:configure :term "common-term" :font "%s")\n' "${font[1]}" >"$COMTERM_CONFIG_DIR/init.lisp"
 launch "$backend" auto image
 rm "$COMTERM_CONFIG_DIR/init.lisp"
 expect "$backend: TERM from init.lisp" grep -qxF common-term "$work/$backend-auto-image/term"
 expect "$backend: TN from init.lisp" grep -qiF "$(printf '\033P1+r544E=636F6D6D6F6E2D7465726D\033')" "$work/$backend-auto-image/tn"
 expect "$backend: terminfo entry reachable" \
  test -f "$(cut -d: -f1 "$work/$backend-auto-image/terminfo-dirs")/c/common-term"
}

# What the shell, the bell command and the notification command find in their
# environment is what the caller had, but for what the terminal means to tell them.
own_variables='TERM|COLORTERM|TERMINFO_DIRS|COMTERM_PROGRAM'
variables() { tr '\n\0' '\001\n' <"$1" | LC_ALL=C grep -avE "^($own_variables|_|SHLVL|PWD|OLDPWD)=" | LC_ALL=C sort; }
children() {
 local name=$1 locale=$2 program=$3 out kind value launcher code=0; shift 3
 out=$work/environment-$name; mkdir "$out"
 cat >"$out/record" <<'RECORD'
#!/usr/bin/env bash
env -0 >"$1.new" && mv "$1.new" "$1"
RECORD
 chmod +x "$out/record"
 printf '(common-term:configure :term "common-term" :bell-command (list "%s" "%s") :notification-command (list "%s" "%s"))\n' \
  "$out/record" "$out/bell" "$out/record" "$out/notification" >"$COMTERM_CONFIG_DIR/init.lisp"
 (
  unset "${!LISPTERM_@}" COMTERM_RUNTIME COMTERM_CALLER_ENVIRONMENT GBM_BACKENDS_PATH
  export LC_ALL=$locale LD_LIBRARY_PATH='/caller/a b:/caller/\n&\\é' LIBGL_DRIVERS_PATH=$'/caller\nsecond\n' \
   DRI_PRIME= __EGL_VENDOR_LIBRARY_FILENAMES=/caller/vendor.json CL_SOURCE_REGISTRY=/caller/lisp// \
   LISPTERM_FC_MATCH=/caller/fc-match COMTERM_TEST_BYTES=$'\377\001=' "$@"
  env -0 >"$out/caller.new" && mv "$out/caller.new" "$out/caller"
  exec "$program" --backend x11 --renderer cpu -- bash -c '
   "$1/record" "$1/shell"; printf "\a\033]9;text\a"
   for ((i = 0; i < 400; i++)); do [[ ! -e $1/finish ]] || exit 0; sleep .05; done' - "$out"
 ) >"$out/log" 2>&1 &
 launcher=$!; fixtures+=("$launcher")
 wait_until test -s "$out/caller" || fail "environment $name: not started"
 variables "$out/caller" >"$out/expected"
 for kind in shell bell notification; do
  wait_until test -s "$out/$kind" || { cat "$out/log" >&2; fail "environment $name: no $kind"; }
  variables "$out/$kind" >"$out/$kind.variables"
  # Lisp starts the others, and replaces what is not UTF-8.
  [[ $kind == shell ]] || sed -i 's/^COMTERM_TEST_BYTES=?/COMTERM_TEST_BYTES=\xff/' "$out/$kind.variables"
  LC_ALL=C sort -o "$out/$kind.variables" "$out/$kind.variables"
  diff -a "$out/expected" "$out/$kind.variables" >&2 || fail "environment $name: the $kind has another environment"
  pass "environment $name: the $kind has the caller's"
  for value in TERM=common-term COLORTERM=truecolor COMTERM_PROGRAM=/.*/bin/common-term 'TERMINFO_DIRS=/.*/terminfo:.*'; do
   tr '\0' '\n' <"$out/$kind" | grep -aqx "$value" || fail "environment $name: the $kind lacks $value"
  done
 done
 pass "environment $name: the terminal's own variables are there"
 touch "$out/finish"
 wait "$launcher" || code=$?
 expect "environment $name: exits 0" test "$code" == 0
 rm "$COMTERM_CONFIG_DIR/init.lisp"
}
environment() {
 start_xvfb
 children image C.UTF-8 "$prefix/bin/common-term"
 children image-in-c C "$prefix/bin/common-term"
 with_source children source C.UTF-8 "$prefix/bin/common-term"
 children checkout C.UTF-8 "$root/bin/common-term" COMTERM_RUNTIME="$runtime"
 unset DISPLAY
}

start_xvfb() {
 local n
 for n in $(seq 200 299); do [[ -e /tmp/.X11-unix/X$n || -e /tmp/.X$n-lock ]] || break; done
 Xvfb ":$n" -screen 0 1000x600x24 -noreset >"$work/xvfb.log" 2>&1 & fixtures+=("$!")
 wait_until test -S "/tmp/.X11-unix/X$n" || fail 'x11: no server'
 export DISPLAY=:$n
}
x11() {
 start_xvfb
 backend_checks x11
 unset DISPLAY
}
wayland() {
 tests/wayland-gate.sh start "$work/sway"
 source "$work/sway/env.sh"
 wtype -s 180000 & fixtures+=("$!")
 backend_checks wayland
}

expect 'install: compiled terminfo entry' test -f "$prefix/share/terminfo/c/common-term"
expect 'install: desktop entry' grep -qxF "Exec=\"$prefix/bin/common-term\"" "$prefix/share/applications/common-term.desktop"
for section in "${sections[@]}"; do
 case $section in
  options|selection|environment|x11|wayland) "$section" ;;
  *) echo "Unknown image gate section $section" >&2; exit 2 ;;
 esac
done
printf 'image PASS %d checks, seed %s: %s\n' "$checks" "$seed" "${sections[*]}"
