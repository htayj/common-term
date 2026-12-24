(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm/launcher")
(load (merge-pathnames "configuration-tests.lisp" *load-truename*))
(lispterm.configuration.tests:run-tests)
