(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "flood-tests.lisp" *load-truename*))
(lispterm.flood.tests:run)
