#!/usr/bin/env bash
# lint-gate.sh : Mallet finds nothing in our Lisp and could read all of it.
set -euo pipefail
cd "$(dirname "$0")/.."
mallet=${COMTERM_MALLET:-.build/test-tools/bin/mallet}
[[ -x $mallet ]] || { echo "No Mallet: run scripts/bootstrap-deps --tests" >&2; exit 1; }
work=$(mktemp -d "${TMPDIR:-/tmp}/common-term-lint.XXXXXX")
trap 'rm -r "$work"' EXIT

printf '(defpackage #:probe (:use #:cl))\n(in-package #:probe)\n(defun run (form) (eval form))\n' > "$work/probe.lisp"
if "$mallet" --format line "$work/probe.lisp" > "$work/probe" 2>&1 || ! grep -qF '[no-eval]' "$work/probe"; then
  echo "FAIL: this Mallet does not find a known fault:" >&2; cat "$work/probe" >&2; exit 1
fi

status=0
"$mallet" --config .mallet.lisp --fail-on info --format line --verbose --no-color \
  common-term.asd lispterm.asd src engine scripts tests > "$work/found" 2> "$work/unread" || status=$?
cat "$work/found" "$work/unread"
((status == 0)) || { echo "LINT FAIL"; exit 1; }
if grep -qE '\.(lisp|asd)' "$work/unread"; then
  echo "LINT FAIL: Mallet could not read the places above"; exit 1
fi
echo "LINT PASS"
