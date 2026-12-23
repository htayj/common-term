(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "cell-picture-tests.lisp" *load-truename*))
(lispterm.cell-picture.tests:run-tests)
