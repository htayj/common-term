(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "input-method-tests.lisp" *load-truename*))
(lispterm.input-method.tests:run-tests)
