(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "graphics-placement-tests.lisp" *load-truename*))
(lispterm.graphics-placement.tests:run-tests)
