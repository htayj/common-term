(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "view-tests.lisp" *load-truename*))
(lispterm.view.tests:run-tests)
