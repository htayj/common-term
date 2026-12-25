;;;; What `tests/verify.sh lint` checks. A rule is off only where the reason given here
;;;; holds; code that is right as it stands says so in place, with mallet:suppress.
(:mallet-config
 (:extends :default)
 (:ignore "vendor/**/*.lisp")
 ;; Its SHA-256 is recorded in vttest-double-size-manifest.lisp: not a byte may change.
 (:for-paths ("tests/vttest-double-size-oracle.lisp")
   (:disable :needless-let*))
 ;; Tests put stand-ins in place and read definitions out of sources with EVAL. They use
 ;; IGNORE-ERRORS to ask whether something fails, to look at processes that may be gone,
 ;; and to clean up.
 (:for-paths ("tests")
   (:disable :no-eval)
   (:disable :no-ignore-errors)))
