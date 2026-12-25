#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
root=$PWD
# The X11 harness invokes packaged sbcl directly; avoid inherited wrapper state.
unset CL_SOURCE_REGISTRY ASDF_OUTPUT_TRANSLATIONS
# The user's init files and font must not decide what the gates see.
export COMTERM_NO_INIT=1
unset COMTERM_FONT COMTERM_FONT_SIZE
export LISPTERM_SBCL=${LISPTERM_SBCL:-$root/.build/deps/bin/sbcl}
if [[ -d $root/.build/test-tools/bin ]]; then
 export PATH="$root/.build/test-tools/bin:$PATH"
 export FASTFETCH=${FASTFETCH:-$root/.build/test-tools/bin/fastfetch}
fi
# Gates start X servers that choose their own display number. In the shared
# /tmp/.X11-unix one of them can take the number of the desktop's server and
# remove its socket on exit, so every gate gets a socket directory of its own.
if [[ -z ${COMTERM_PRIVATE_X11_SOCKETS:-} ]]; then
 command -v bwrap >/dev/null || {
  echo "tests/verify.sh needs bwrap to keep test X servers out of /tmp/.X11-unix; run scripts/bootstrap-deps --tests" >&2
  exit 1; }
 export COMTERM_PRIVATE_X11_SOCKETS=1
 exec bwrap --dev-bind / / --tmpfs /tmp/.X11-unix "$root/tests/verify.sh" "$@"
fi
gate=${1:-}; shift "$(( $# > 0 ? 1 : 0 ))"
# A gate whose Lisp runner is not written yet fails here, before any launch.
run_lisp_gate() {
 runner=$1; shift
 [[ -f $runner ]] || { echo "Verification gate $gate is not implemented: missing $runner" >&2; exit 1; }
 exec scripts/sbcl --script "$runner" "$@"
}
case $gate in
 gpu-shader|gpu-probe|gpu-software-control|gpu-atlas|gpu-offscreen|gpu-evidence|gpu-wayland-dmabuf|gpu-language|gpu-delivery|gpu-foundation|gpu-preservation|gpu-fixtures|gpu-first-frame|gpu-x11|gpu-wayland|gpu-lifecycle|gpu-dma-release|gpu-wayland-first-resize)
  exec scripts/sbcl --script tests/run-gpu-tests.lisp "$gate" "$@" ;;
 launcher) run_lisp_gate tests/run-launcher-tests.lisp "$@" ;;
 real-wayland-launch) run_lisp_gate tests/run-real-wayland-launch.lisp "$@" ;;
 deps) exec scripts/sbcl --non-interactive --load scripts/bootstrap.lisp \
  --eval '(dolist (name (quote ("sb-bsd-sockets" "babel" "cffi" "bordeaux-threads" "alexandria" "fiveam" "zpng" "cl-weave" "xclhb" "struct+"))) (asdf:load-system name) (format t "DEPENDENCY ~A OK~%" name))' ;;
 unit|self-check)
  scripts/sbcl --script tests/run-engine-tests.lisp
  scripts/sbcl --script tests/run-pty-tests.lisp
  scripts/sbcl --script tests/run-display-tests.lisp
  scripts/sbcl --script tests/run-font-tests.lisp
  scripts/sbcl --script tests/run-host-tests.lisp
  scripts/sbcl --script tests/run-modern-mode-tests.lisp
  scripts/sbcl --script tests/run-vt100-input-tests.lisp
  scripts/sbcl --script tests/run-key-event-tests.lisp
  scripts/sbcl --script tests/run-mouse-input-tests.lisp
  scripts/sbcl --script tests/run-platform-tests.lisp
  scripts/sbcl --script tests/run-input-method-tests.lisp
  scripts/sbcl --script tests/run-chrome-tests.lisp
  scripts/sbcl --script tests/run-view-tests.lisp
  scripts/sbcl --script tests/run-search-tests.lisp
  scripts/sbcl --script tests/run-bidi-conformance-tests.lisp
  scripts/sbcl --script tests/run-bidi-tests.lisp
  scripts/sbcl --script tests/run-configuration-tests.lisp
  scripts/sbcl --script tests/run-vt100-rendition-tests.lisp
  scripts/sbcl --script tests/run-cell-picture-tests.lisp
  scripts/sbcl --script tests/run-graphics-placement-tests.lisp
  scripts/sbcl --script tests/run-vt100-geometry-tests.lisp
  scripts/sbcl --script tests/run-flood-tests.lisp
  exec scripts/sbcl --script tests/run-host-input-tests.lisp ;;
 flood) exec scripts/sbcl --script tests/run-flood-tests.lisp ;;
 pty)
  scripts/sbcl --script tests/run-pty-tests.lisp
  exec scripts/sbcl --script tests/run-pty-close-tests.lisp ;;
 display)
  scripts/sbcl --script tests/run-display-tests.lisp
  scripts/sbcl --script tests/run-key-event-tests.lisp
  scripts/sbcl --script tests/run-xkb-tests.lisp
  scripts/sbcl --script tests/run-platform-tests.lisp
  scripts/sbcl --script tests/run-input-method-tests.lisp
  exec scripts/sbcl --script tests/run-x11-close-tests.lisp ;;
 fonts) exec scripts/sbcl --script tests/run-font-tests.lisp ;;
 bidi)
  scripts/sbcl --script tests/run-bidi-conformance-tests.lisp
  exec scripts/sbcl --script tests/run-bidi-tests.lisp ;;
 host) exec scripts/sbcl --script tests/run-host-tests.lisp ;;
 engine-differential) exec tests/engine-differential-gate.sh "$@" ;;
 configuration) exec scripts/sbcl --script tests/run-configuration-tests.lisp ;;
 configuration-window) exec tests/configuration-gate.sh "$@" ;;
 descriptors) exec tests/descriptors-gate.sh "$@" ;;
 lint) exec tests/lint-gate.sh "$@" ;;
 modern-modes) exec tests/modern-mode-gate.sh "$@" ;;
 geometry) exec scripts/sbcl --script tests/run-vt100-geometry-tests.lisp ;;
 native-geometry) exec tests/vt100-native-geometry.sh "$@" ;;
 pty-spike)
  log=$(mktemp)
  trap 'rm -f "$log"' EXIT
  scripts/sbcl --script tests/spike/pty-spike.lisp "$log"
  cat "$log"
  grep -q ':OWN-FDS :OK T' "$log" ;;
 x11) exec tests/x11-gate.sh "$@" ;;
 x11-mouse) exec scripts/sbcl --script tests/x11-mouse-gate.lisp ;;
 chrome) exec scripts/sbcl --script tests/run-chrome-tests.lisp ;;
 chrome-window) exec scripts/sbcl --script tests/run-chrome-gate.lisp "$@" ;;
 x11-drop) exec scripts/sbcl --script tests/run-x11-drop-gate.lisp ;;
 x11-input-method) exec scripts/sbcl --script tests/run-x11-input-method-gate.lisp ;;
 x11-selection) exec scripts/sbcl --script tests/x11-selection-gate.lisp ;;
 x11-keyboard) exec tests/x11-keyboard-gate.sh ;;
 x11-admission) exec tests/x11-admission-gate.sh "$@" ;;
 x11-deccolm) exec tests/x11-deccolm-gate.sh "$@" ;;
 wayland) exec tests/wayland-gate.sh "$@" ;;
 wayland-refused-size) exec tests/wayland-refused-size-gate.sh "$@" ;;
 wayland-platform) exec scripts/sbcl --script tests/run-wayland-platform-gate.lisp "$@" ;;
 same-heap|active-image) exec tests/autolith-gate.sh "${1:-wayland}" ;;
 recovery)
  tests/host-native.sh x11
  exec tests/host-native.sh wayland ;;
 integration)
  scripts/autolith-runtime --script tests/run-runtime-adoption-tests.lisp
  exec tests/checkpoint-gate.sh "$@" ;;
 fastfetch-x11) exec tests/fastfetch-gate.sh x11 ;;
 fastfetch-wayland) exec tests/fastfetch-gate.sh wayland ;;
 vttest-area) export LISPTERM_VTTEST_AREA_CLI=1; exec scripts/sbcl --script tests/vttest-area.lisp "$@" ;;
 vttest-area-controls) exec scripts/sbcl --script tests/run-vttest-area-tests.lisp "$@" ;;
 vttest-x11|vttest-wayland)
  # These are acceptance gates. Use vttest-gate.sh directly for baseline recording.
  export LISPTERM_VTTEST_MODE=accept LISPTERM_VTTEST_REQUIRE_GPU=1
  exec tests/vttest-gate.sh "${gate#vttest-}" ;;
 vttest-check) exec scripts/sbcl --script tests/vttest-protocol.lisp --vttest-check "$@" ;;
 vttest-harness) exec tests/vttest-harness-tests.sh ;;
 image) exec tests/image-gate.sh "$@" ;;
 packaging) exec tests/packaging-gate.sh "$@" ;;
 git) exec tests/git-gate.sh "$@" ;;
 latency-unit) run_lisp_gate tests/run-latency-unit-tests.lisp "$@" ;;
 latency-wayland) run_lisp_gate tests/run-latency-wayland.lisp "$@" ;;
 latency-controls) run_lisp_gate tests/run-latency-controls.lisp "$@" ;;
 latency-measurement-controls) run_lisp_gate tests/run-latency-measurement-controls.lisp "$@" ;;
 *) echo "Unknown verification gate: ${gate:-<none>}" >&2; exit 2 ;;
esac
