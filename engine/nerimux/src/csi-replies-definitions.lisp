(in-package #:nerimux/terminal/csi)

(defmacro define-fixed-reply-enqueuers (&rest specs)
  "Generate enqueuer functions for static (load-time) reply strings.
   Each SPEC is (fn-name reply-form docstring).
   REPLY-FORM is evaluated once at load time via load-time-value."
  `(progn
     ,@(mapcar
        (lambda (spec)
          (destructuring-bind (name reply doc) spec
            `(defun ,name (screen)
               ,doc
               (%enqueue-reply screen (load-time-value ,reply t)))))
        specs)))

(defconstant +xtwinops-text-area-query+
  18
  "XTWINOPS op 18: query text-area size in characters; reply uses code 8.")

(defconstant +xtwinops-screen-query+
  19
  "XTWINOPS op 19: query screen size in characters; reply uses code 9.")

(defconstant +xtwinops-text-area-reply+
  8
  "XTWINOPS reply code for op 18 (text-area query): ESC [ 8 ; rows ; cols t.")

(defconstant +xtwinops-screen-reply+
  9
  "XTWINOPS reply code for op 19 (screen query): ESC [ 9 ; rows ; cols t.")
