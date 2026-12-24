(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "x11-drop-gate.lisp" *load-truename*))
(unless (lispterm.x11-drop.gate:run) (uiop:quit 1))
