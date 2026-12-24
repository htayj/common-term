(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm/launcher")
(load (merge-pathnames "display-font-tests.lisp" *load-truename*))
(load (merge-pathnames "font-window-tests.lisp" *load-truename*))
