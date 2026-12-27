#!/usr/bin/env bash
# Offline root-confinement control for the native area launchers.
# Build, recorder, contract, server, hashing and runtime allocation are all
# intercepted before they can run: nothing is built, loaded or started.
# Usage: vttest-launcher-confinement-tests.sh NEW-WORK-DIR [LAUNCHER-DIR]
set -uo pipefail
[[ $# == 1 || $# == 2 ]] || { printf 'usage: NEW-WORK-DIR [LAUNCHER-DIR]\n' >&2; exit 2; }
mkdir -m700 -- "$1" || exit 2
work=$(cd -- "$1" && pwd -P) || exit 2
here=$(dirname -- "$(readlink -f -- "${BASH_SOURCE[0]}")")
src=$(cd -- "${2:-$here}" && pwd -P) || exit 2
bash_bin=/nix/store/kwyi4bq5s2qgwbhz6cs4gjy57c2zdxws-bash-interactive-5.3p20/bin/bash
sbcl_bin=/nix/store/rnyqmmrpp09r6rn7avh77bjkdaaxs0cm-sbcl-with-packages/bin/sbcl
xvfb_bin=/nix/store/lkbb5ra3h85qssrbc8p1fffr3f1i65j2-xorg-server-21.1.24/bin/Xvfb
archive_rel=.build/evidence/cursor-x11-first-screen-20261106-a/vttest-20251205.tgz
printf 'work=%s launchers=%s cwd=%s\n' "$work" "$src" "$(pwd -P)"

# The launchers find sha256sum and mktemp through PATH (double-size also via
# command -v), so these two are executable stubs rather than functions.
mkdir -m700 -- "$work/bin" || exit 2
{ printf '#!%s\n' "$bash_bin"; cat <<'EOF'
kind=${0##*/}
printf '%s pwd=%s\n' "$kind" "$(pwd -P)" >> "$STUB_LOG"
for a; do printf '%s arg=%s\n' "$kind" "$a" >> "$STUB_LOG"; done
[[ $kind != mktemp ]] || { mkdir -m700 -- "$STUB_RUNTIME" && printf '%s\n' "$STUB_RUNTIME"; }
EOF
} > "$work/bin/sha256sum" || exit 2
cp -- "$work/bin/sha256sum" "$work/bin/mktemp" && chmod 700 -- "$work/bin/sha256sum" "$work/bin/mktemp" || exit 2

record() {
    local kind=$1 a; shift
    printf '%s pwd=%s\n' "$kind" "$(pwd -P)" >> "$STUB_LOG"
    for a; do printf '%s arg=%s\n' "$kind" "$a" >> "$STUB_LOG"; done
}
stub_build() {  # --noprofile --norc SCRIPT BUILD-RUN ARCHIVE
    record build "$@"
    local b=$4/build/source/vttest-20251205
    mkdir -p -- "$b" && : > "$b/vttest" && chmod 700 -- "$b/vttest" && printf '%s\n' "$b/vttest" > "$4/build/binary.path"
}
stub_sbcl() {
    local a
    for a; do
        if [[ $a == --script ]]; then
            record recorder "$@"
            # An abort marker ends the launcher's first wait at once.
            mkdir -p -- "${LISPTERM_VTTEST_RUN_ROOT}recorder" && : > "${LISPTERM_VTTEST_RUN_ROOT}recorder/abort.sexp"
            sleep 5; return 0
        fi
    done
    record contract "$@"
}
stub_xvfb() { record server "$@"; printf '7\n' >&3; sleep 5; }
define_stubs() {
    eval "$bash_bin"'() { stub_build "$@"; }'
    eval "$sbcl_bin"'() { stub_sbcl "$@"; }'
    eval "$xvfb_bin"'() { stub_xvfb "$@"; }'
    # Only the abstract name matches, so no shared /tmp pathname is probed.
    screen_socket_owned() { [[ $2 == @* ]]; }
    double_size_socket_owned() { [[ $2 == @* ]]; }
}

failures=0
check() {
    if "${@:2}"; then printf 'PASS %s\n' "$1"; else printf 'FAIL %s\n' "$1"; failures=$((failures + 1)); fi
}
has() { grep -Fxq -- "$2" "$1"; }
pwds_are() {  # LOG TREE
    local line n=0
    while IFS= read -r line; do
        [[ $line == *' pwd='* ]] || continue
        n=$((n + 1)); [[ ${line#* pwd=} == "$2" ]] || return 1
    done < "$1"
    ((n > 0))
}
args_within() {  # LOG BASE; canonical containment, declared /tmp runtime template excluded
    local line v
    while IFS= read -r line; do
        [[ $line == *' arg=/'* && $line != mktemp\ * ]] || continue
        v=$(readlink -m -- "${line#* arg=}") || return 1
        [[ $v == /nix/store/* || $v == "$2"/* ]] || return 1
    done < "$1"
}
invoke() {  # CWD LAUNCHER MAIN RUN LOG
    ( cd -- "$1" && export STUB_LOG=$5 STUB_RUNTIME=$4.rt PATH=$work/bin:$PATH LISPTERM_VTTEST_SCALE=1 &&
      source "$2" && define_stubs && "$3" x11 "$4" "$4/MANIFEST.sexp" ) </dev/null
}
launcher_case() {  # NAME FILE MAIN RECORDER CONTRACT RUNTIME-TEMPLATE
    local name=$1 file=$2 base=$work/$1 t r status
    printf -- '--- %s (%s)\n' "$name" "$file"
    mkdir -m700 -- "$base" "$base/tree" "$base/tree/tests" "$base/link" "$base/misplaced" "$base/run" "$base/run-misplaced" || return 1
    cp -- "$src/$file" "$base/tree/tests/$file" && cp -- "$src/$file" "$base/misplaced/$file" || return 1
    cp -- "$src/free-display" "$base/tree/tests/free-display" || return 1
    ln -s -- "../tree/tests/$file" "$base/link/$file" || return 1
    # Inert placeholders for the double-size presence checks and run inputs.
    : > "$base/tree/tests/vttest-double-size-driver.lisp"; : > "$base/tree/tests/vttest-double-size-manifest.lisp"
    for r in run run-misplaced; do : > "$base/$r/MANIFEST.sexp"; : > "$base/$r/EXECUTION-INPUTS.sha256"; done
    t=$(cd -- "$base/tree" && pwd -P) || return 1
    : > "$base/linked.log"; status=0
    invoke "$base" "link/$file" "$3" "$base/run" "$base/linked.log" || status=$?
    printf 'linked status=%s\n' "$status"; sed 's/^/  /' "$base/linked.log"
    check "$name build script in tree" has "$base/linked.log" "build arg=$t/tests/vttest-screen-build.sh"
    check "$name archive in tree" has "$base/linked.log" "build arg=$t/$archive_rel"
    check "$name recorder in tree" has "$base/linked.log" "recorder arg=$t/tests/$4"
    check "$name contract helper in tree" has "$base/linked.log" "contract arg=$t/tests/$5"
    check "$name every child cwd is tree" pwds_are "$base/linked.log" "$t"
    check "$name absolute arguments contained" args_within "$base/linked.log" "$work"
    check "$name declared runtime exception" has "$base/linked.log" "mktemp arg=/tmp/$6"
    : > "$base/misplaced.log"; status=0
    invoke "$base" "misplaced/$file" "$3" "$base/run-misplaced" "$base/misplaced.log" || status=$?
    printf 'misplaced status=%s\n' "$status"; sed 's/^/  /' "$base/misplaced.log"
    check "$name misplaced script refused" test "$status" = 2
    check "$name misplaced script launched nothing" test ! -s "$base/misplaced.log"
}
launcher_case screen vttest-screen-native.sh screen_native_main vttest-screen-recorder.lisp vttest-screen-native-contract.lisp lt-screen.XXXXXX ||
    { printf 'FAIL screen setup\n'; failures=$((failures + 1)); }
launcher_case double-size vttest-double-size-native.sh double_size_native_main vttest-double-size-recorder.lisp vttest-double-size-native-contract.lisp lt-double.XXXXXX ||
    { printf 'FAIL double-size setup\n'; failures=$((failures + 1)); }
printf 'failures=%s\n' "$failures"
((failures == 0))
