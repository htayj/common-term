(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "platform-tests.lisp" *load-truename*))
(lispterm.platform.tests:run-tests)
