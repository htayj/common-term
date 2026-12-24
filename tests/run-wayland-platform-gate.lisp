(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "wayland-platform-gate.lisp" *load-truename*))
(unless (lispterm.wayland-platform.gate:run (uiop:command-line-arguments)) (uiop:quit 1))
