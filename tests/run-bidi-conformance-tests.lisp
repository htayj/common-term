(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm/engine")
(load (merge-pathnames "bidi-conformance-tests.lisp" *load-truename*))
(lispterm.bidi.conformance:run-tests)
