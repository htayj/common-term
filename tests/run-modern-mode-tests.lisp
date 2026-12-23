(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "modern-mode-tests.lisp" *load-truename*))
(uiop:symbol-call :lispterm.modern-mode.tests :run-tests)
