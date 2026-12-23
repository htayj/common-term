(in-package #:lispterm.engine)
(defparameter *stock-palette*
  (make-array 256 :initial-contents
              (loop for i below 256 collect (lispterm.colors:palette-color i))))

(defun make-profile (&optional (base :default) &rest overrides)
  "Build a terminal profile: BASE names one (keyword or string) or is one to
copy, and OVERRIDES is a plist of setting keywords and values."
  (apply #'nerimux/terminal:make-profile base overrides))
(defun profile-names () (nerimux/terminal:terminal-profile-names))
(defun profile-setting-names () (nerimux/terminal:profile-setting-names))
(defun profile-setting (profile setting) (nerimux/terminal:profile-setting profile setting))
(defun parse-profile-setting (name text)
  "Read the launcher text NAME and TEXT into a setting keyword and its value."
  (nerimux/terminal:parse-profile-setting name text))
(defun describe-profile-settings (&optional (stream *standard-output*))
  (nerimux/terminal:describe-profile-settings stream))

(defun make-screen (&key (columns 80) (rows 24) profile)
  "PROFILE is a terminal profile, the name of one, or NIL for the default."
  (check-type columns (integer 1)) (check-type rows (integer 1))
  (nerimux/terminal/types::%make-screen-with-colors columns rows
    :foreground lispterm.colors:+default-foreground+
    :background lispterm.colors:+default-background+
    :palette *stock-palette*
    :profile profile))
(defun profile (screen) (nerimux/terminal:screen-profile screen))
(defun feed (screen octets &key (start 0) defer-geometry)
  (nerimux/terminal:screen-process-bytes screen octets :start start :defer-geometry defer-geometry))
;; An eight-bit reply opens or closes with a C1 control.  UTF-8 would send it as
;; two bytes; the application expects one.
(defun reply-octets (reply)
  "The bytes to send the application for REPLY, one string of the response queue."
  (flet ((c1-p (index) (<= #x80 (char-code (char reply index)) #x9F))
         (c1-octet (index) (vector (char-code (char reply index)))))
    (let* ((length (length reply))
           (start (if (and (plusp length) (c1-p 0)) 1 0))
           (end (if (and (> length start) (c1-p (1- length))) (1- length) length)))
      (concatenate '(vector (unsigned-byte 8))
                   (if (= start 1) (c1-octet 0) #())
                   (lispterm.engine.compat:string-to-octets (subseq reply start end)
                                                            :encoding :utf-8)
                   (if (< end length) (c1-octet end) #())))))
(defun resize (screen rows columns)
  (check-type rows (integer 1)) (check-type columns (integer 1))
  (nerimux/terminal:screen-resize screen columns rows))
(defun rows (screen) (nerimux/terminal:screen-height screen))
(defun columns (screen) (nerimux/terminal:screen-width screen))
(defun cursor-row (screen) (nerimux/terminal:screen-cursor-y screen))
(defun cursor-column (screen) (nerimux/terminal:screen-cursor-x screen))
(defun cell-at (screen row column) (nerimux/terminal:screen-cell screen column row))
(defun cell-character (cell) (nerimux/terminal:cell-char cell))
(defun cell-width (cell) (nerimux/terminal:cell-width cell))
(defun palette-color (index)
  (check-type index (integer 0 255))
  (lispterm.colors:palette-color index))

(defun resolve-color (value screen default)
  (cond ((= value nerimux/terminal/types:+default-color+) default)
        ((logbitp 24 value) (logand value #xffffff))
        (screen (nerimux/terminal/types:screen-palette-color screen value))
        (t (palette-color value))))

(defun cell-foreground (cell &optional screen)
  "Resolve the foreground for SCREEN, or use stock indexed colors and NIL for default."
  (resolve-color (nerimux/terminal:cell-fg cell) screen
                 (when screen (nerimux/terminal/types:screen-osc-default-fg screen))))

(defun cell-background (cell &optional screen)
  "Resolve the background for SCREEN, or use stock indexed colors and NIL for default."
  (resolve-color (nerimux/terminal:cell-bg cell) screen
                 (when screen (nerimux/terminal/types:screen-osc-default-bg screen))))

(defun cell-bold-p (cell) (logtest nerimux/terminal/types:+attr-bold+ (nerimux/terminal:cell-attrs cell)))
(defun cell-inverse-p (cell) (logtest nerimux/terminal/types:+attr-reverse+ (nerimux/terminal:cell-attrs cell)))
(defun cell-underline-p (cell) (logtest nerimux/terminal/types:+attr-underline+ (nerimux/terminal:cell-attrs cell)))
(defun dirty-p (screen) (nerimux/terminal/types:screen-dirty-p screen))
(defun clear-damage (screen) (nerimux/terminal:screen-clear-dirty screen))

(defun line-size (screen row)
  "Return ROW's native rendition keyword; physical screen dimensions do not change."
  (case (gethash row (nerimux/terminal:screen-line-sizes screen))
    (#\3 :double-height-top) (#\4 :double-height-bottom)
    (#\6 :double-width) (otherwise :single)))
(defun logical-columns (screen row)
  "Addressable character positions in ROW, half the physical columns when doubled."
  (if (eq (line-size screen row) :single) (columns screen)
      (max 1 (floor (columns screen) 2))))
(defun reverse-screen-p (screen) (nerimux/terminal:screen-reverse-screen screen))
(defun cell-blink-p (cell)
  (logtest nerimux/terminal/types:+attr-blink+ (nerimux/terminal:cell-attrs cell)))
