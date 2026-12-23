(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "key-event-tests.lisp" *load-truename*))
(lispterm.key-event.tests:run-tests)
