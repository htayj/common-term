(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "x11-input-method-gate.lisp" *load-truename*))
(unless (lispterm.x11-input-method.gate:run) (uiop:quit 1))
