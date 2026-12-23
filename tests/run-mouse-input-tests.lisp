(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "mouse-input-tests.lisp" *load-truename*))
(lispterm.mouse-input.tests:run-tests)
