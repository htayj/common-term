;;;; Print what the launcher makes of generated argument lists. The image gate
;;;; runs this in the image and in a source load and compares the two texts.
;;;; Arguments: SEED COUNT
(defpackage #:lispterm.image-options (:use #:cl))
(in-package #:lispterm.image-options)

(defparameter *flags*
  '(("--autolith") ("--no-init")
    ("--backend" "auto" "x11" "wayland" "quartz") ("--renderer" "auto" "gpu" "cpu" "tty")
    ("--display" ":7" "wayland-3" "") ("--title" "a b" "λ—端末" "--" "") ("--class" "ct" "Ünï")
    ("--rows" "1" "24" "0" "-3" "x" "") ("--columns" "132" "80" "1e3") ("--font" "/f/a.ttf" "~/b.otb")
    ("--fallback-font" "DejaVu Sans Mono" "/f/b.ttf" "") ("--system-fallback") ("--emoji-font" "Noto Color Emoji" "/f/e.ttf" "")
    ("--font-feature" "ss01" "-liga" "cv02=2" "") ("--ligatures" "never" "cursor" "always" "sometimes")
    ("--font-size" "18" "0" "big") ("--profile" "xterm" "vt100" "vt220" "vt525" "vt999" "")
    ("--terminal-id" "100" "520" "7" "x")
    ("--set" "scroll-on-key=true" "scroll-on-key=nil" "c1-transmission=8bit" "terminal-id=421"
     "disallowed-window-ops=none" "no-such=1" "operating-level=64" "noequals" "=" "scrollback-keys=false")
    ("--") ("--help") ("-h") ("--bogus") ("") ("sh") ("--rows=3")))

(defun pick (list state) (nth (random (length list) state) list))

(defun generated-arguments (state)
  "Mostly well-formed options, with a missing value or a stray word now and then."
  (loop repeat (random 7 state)
        append (destructuring-bind (flag . values) (pick *flags* state)
                 (if (and values (plusp (random 12 state)))
                     (list flag (pick values state))
                     (list flag)))))

(defun readable (value)
  (typecase value
    (cons (cons (readable (car value)) (readable (cdr value))))
    (structure-object
     (list* (type-of value)
            (loop for slot in (sb-mop:class-slots (class-of value))
                  for name = (sb-mop:slot-definition-name slot)
                  collect name collect (readable (slot-value value name)))))
    (t value)))

(defun outcome (arguments)
  (let* ((values nil)
         (text (with-output-to-string (*standard-output*)
                 (setf values
                       (handler-case (multiple-value-list (lispterm::launcher-options arguments))
                         (error (condition)
                           (list :error (type-of condition) (princ-to-string condition))))))))
    (list :values (readable values) :printed text)))

(destructuring-bind (seed count) (mapcar #'parse-integer (uiop:command-line-arguments))
  (let ((state (sb-ext:seed-random-state seed)) (*package* (find-package '#:keyword)))
    (with-standard-io-syntax
      (let ((*package* (find-package '#:keyword)) (*print-readably* nil))
        (loop repeat count for arguments = (generated-arguments state)
              do (format t "~S => ~S~%" arguments (outcome arguments)))))))
