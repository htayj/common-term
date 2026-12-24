(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "bidi-tests.lisp" *load-truename*))
(lispterm.bidi.tests:run-tests)
