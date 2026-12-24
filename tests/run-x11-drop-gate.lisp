(load (merge-pathnames "x11-drop-gate.lisp" *load-truename*))
(unless (lispterm.x11-drop.gate:run) (uiop:quit 1))
