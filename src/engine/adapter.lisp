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
(defun terminal-name ()
  "The terminfo entry to name in TERM, and what XTGETTCAP TN answers."
  nerimux/terminal:*terminal-name*)
(defun (setf terminal-name) (name) (setf nerimux/terminal:*terminal-name* name))
(defun profile (screen) (nerimux/terminal:screen-profile screen))
(defun change-profile (screen profile)
  "Put PROFILE, or the one it names, in force on SCREEN while it runs."
  (nerimux/terminal/actions:change-profile screen profile))
(defun parse-color (text)
  "The 0xRRGGBB value of a colour written as OSC 4 takes it, or NIL."
  (nerimux/terminal/parser::%parse-osc-color text))
(defun set-colors (screen &key foreground background cursor-color palette)
  "Give SCREEN the colours that the OSC resets return to. NIL, for any of them or
an element of the list PALETTE, is the stock colour, and for CURSOR-COLOR that of
the text the cursor is on."
  (nerimux/terminal/types:set-base-colors screen
    (or foreground lispterm.colors:+default-foreground+)
    (or background lispterm.colors:+default-background+)
    cursor-color
    (loop with colors = (copy-seq *stock-palette*)
          for color in palette for index from 0
          when color do (setf (aref colors index) color)
          finally (return colors))))
(defun default-foreground (screen) (nerimux/terminal/types:screen-osc-default-fg screen))
(defun default-background (screen) (nerimux/terminal/types:screen-osc-default-bg screen))
(defun cursor-color (screen)
  "The colour to draw the cursor in, or NIL for that of the text it is on."
  (nerimux/terminal/types:screen-osc-cursor-color screen))
(defun feed (screen octets &key (start 0) (end (length octets)) defer-geometry)
  (nerimux/terminal:screen-process-bytes screen octets :start start :end end
                                                       :defer-geometry defer-geometry))
;; An eight-bit reply opens or closes with a C1 control.  UTF-8 would send it as
;; two bytes; the application expects one.
(defun text-reply-octets (reply)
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
(defun reply-octets (reply)
  "The bytes to send the application for REPLY, one entry of the response queue.
Mouse reports are queued as octets, every other reply as text."
  (if (stringp reply) (text-reply-octets reply) reply))
(defun resize (screen rows columns &key (window-p t))
  "Give SCREEN a new size, wrapping its lines again if the profile says so and the
window changed, rather than the application asking for the size. Return NIL, or
a function from a line number and a column to where their text is now."
  (check-type rows (integer 1)) (check-type columns (integer 1))
  (cond (window-p (nerimux/terminal:resize-screen-window screen columns rows))
        (t (nerimux/terminal:screen-resize screen columns rows) nil)))
(defun rows (screen) (nerimux/terminal:screen-height screen))
(defun columns (screen) (nerimux/terminal:screen-width screen))
(defun cursor-row (screen) (nerimux/terminal:screen-cursor-y screen))
(defun cursor-column (screen) (nerimux/terminal:screen-cursor-x screen))
(defun cursor-shape (screen)
  "How DECSCUSR has the cursor drawn: :BLOCK, :UNDERLINE or :BAR."
  (ecase (nerimux/terminal/types:screen-cursor-style screen)
    ((1 2) :block)
    ((3 4) :underline)
    ((5 6) :bar)))
(defun cursor-blink-interval (screen)
  "How many seconds the cursor stays on, and then off, or NIL when it is steady."
  (let ((milliseconds (profile-setting (profile screen) :cursor-blink-interval)))
    (when (and (plusp milliseconds) (oddp (nerimux/terminal/types:screen-cursor-style screen)))
      (/ milliseconds 1000))))
(defun cell-at (screen row column) (nerimux/terminal:screen-cell screen column row))
(defun cell-character (cell) (nerimux/terminal:cell-char cell))
(defun cell-width (cell) (nerimux/terminal:cell-width cell))
(defun cell-combining (cell)
  "The characters that joined CELL-CHARACTER in its cluster, in order."
  (nerimux/terminal:cell-combining cell))
(defun cell-text-block (cell)
  "The sized text (OSC 66) that CELL is one cell of, or NIL: a list of its text as
clusters, each (STRING . WIDTH) with the width in scaled cells; its scale, which
is its rows; its columns; the numerator and denominator of the fraction to draw
it at; its vertical and horizontal alignment; and the column and row of CELL in it."
  (let* ((part (nerimux/terminal/types:cell-block cell))
         (block (and part (nerimux/terminal/types:block-part-block part))))
    (when block
      (list (nerimux/terminal/types:text-block-clusters block)
            (nerimux/terminal/types:text-block-scale block)
            (nerimux/terminal/types:text-block-columns block)
            (nerimux/terminal/types:text-block-numerator block)
            (nerimux/terminal/types:text-block-denominator block)
            (nerimux/terminal/types:text-block-vertical block)
            (nerimux/terminal/types:text-block-horizontal block)
            (nerimux/terminal/types:block-part-column part)
            (nerimux/terminal/types:block-part-row part)))))
(defun cell-glyph (cell)
  "The downloaded dot matrix that shows CELL, a bit array of rows and columns, or NIL."
  (nerimux/terminal:cell-glyph cell))
(defun cell-image (cell)
  "The part of a placed picture that CELL shows, or NIL.  The values are PIXELS,
the whole picture as octets of red, green, blue and alpha, rows from the top,
alpha not premultiplied, shared and never modified; its WIDTH and HEIGHT in
pixels; X and Y, the pixel of the picture at the top left corner of the cell;
and whether the picture lies below the text."
  (let* ((slice (nerimux/terminal:cell-image cell))
         (placement (and slice (nerimux/terminal:image-slice-placement slice)))
         (pixels (and placement (nerimux/terminal:graphics-placement-pixels placement))))
    (when pixels
      (values pixels
              (nerimux/terminal:graphics-placement-width placement)
              (nerimux/terminal:graphics-placement-height placement)
              (nerimux/terminal:image-slice-x slice)
              (nerimux/terminal:image-slice-y slice)
              (nerimux/terminal:graphics-placement-below-text-p placement)))))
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
  (let ((color (nerimux/terminal:cell-fg cell)))
    (resolve-color (if (and screen (<= 0 color 7) (cell-bold-p cell)
                            (nerimux/terminal/profile:profile-bold-is-bright (profile screen)))
                       (+ color 8)
                       color)
                   screen
                   (when screen (nerimux/terminal/types:screen-osc-default-fg screen)))))

(defun cell-background (cell &optional screen)
  "Resolve the background for SCREEN, or use stock indexed colors and NIL for default."
  (resolve-color (nerimux/terminal:cell-bg cell) screen
                 (when screen (nerimux/terminal/types:screen-osc-default-bg screen))))

(defun cell-default-foreground-p (cell)
  (= (nerimux/terminal:cell-fg cell) nerimux/terminal/types:+default-color+))
(defun cell-default-background-p (cell)
  (= (nerimux/terminal:cell-bg cell) nerimux/terminal/types:+default-color+))

(defun cell-bold-p (cell) (logtest nerimux/terminal/types:+attr-bold+ (nerimux/terminal:cell-attrs cell)))
(defun cell-inverse-p (cell) (logtest nerimux/terminal/types:+attr-reverse+ (nerimux/terminal:cell-attrs cell)))
(defun cell-underline-p (cell) (logtest nerimux/terminal/types:+attr-underline+ (nerimux/terminal:cell-attrs cell)))
(defun cell-italic-p (cell) (logtest nerimux/terminal/types:+attr-italic+ (nerimux/terminal:cell-attrs cell)))
(defun cell-faint-p (cell) (logtest nerimux/terminal/types:+attr-dim+ (nerimux/terminal:cell-attrs cell)))
(defun cell-concealed-p (cell) (logtest nerimux/terminal/types:+attr-conceal+ (nerimux/terminal:cell-attrs cell)))
(defun cell-strikethrough-p (cell)
  (logtest nerimux/terminal/types:+attr-strikethrough+ (nerimux/terminal:cell-attrs cell)))
(defun cell-overline-p (cell)
  (logtest nerimux/terminal/types:+attr2-overline+ (nerimux/terminal:cell-attrs2 cell)))
(defun cell-underline-style (cell)
  "How CELL is underlined: NIL, :SINGLE, :DOUBLE, :CURLY, :DOTTED or :DASHED."
  (let ((attrs2 (nerimux/terminal:cell-attrs2 cell)))
    (cond ((logtest nerimux/terminal/types:+attr2-curly-underline+ attrs2) :curly)
          ((logtest nerimux/terminal/types:+attr2-dotted-underline+ attrs2) :dotted)
          ((logtest nerimux/terminal/types:+attr2-dashed-underline+ attrs2) :dashed)
          ((logtest nerimux/terminal/types:+attr2-double-underline+ attrs2) :double)
          ((cell-underline-p cell) :single))))
(defun cell-underline-color (cell &optional screen)
  "The colour SGR 58 gave the underline of CELL, or NIL for that of its text."
  (resolve-color (nerimux/terminal:cell-ul-color cell) screen nil))
(defun dirty-p (screen) (nerimux/terminal/types:screen-dirty-p screen))
(defun look-stamp (screen)
  "A number that changes whenever what SCREEN shows may have changed otherwise than by
cells put into its rows, rows moved or line sizes changed."
  (nerimux/terminal/types:screen-look-stamp screen))
(defun row-cells (screen row)
  "The vector of the cells of ROW, which the engine keeps and changes: read it, and keep
no more of it than the cells, which are never changed once they are in a row."
  (nerimux/terminal/types:screen-row screen row))
(defun clear-damage (screen) (nerimux/terminal:screen-clear-dirty screen))

(defun size-name (size)
  (case size
    (#\3 :double-height-top) (#\4 :double-height-bottom)
    (#\6 :double-width) (otherwise :single)))
(defun line-size (screen row)
  "Return ROW's native rendition keyword; physical screen dimensions do not change."
  (size-name (gethash row (nerimux/terminal:screen-line-sizes screen))))
(defun logical-columns (screen row)
  "Addressable character positions in ROW, half the physical columns when doubled."
  (if (eq (line-size screen row) :single) (columns screen)
      (max 1 (floor (columns screen) 2))))

;;; Lines by number, in the scrollback and the grid alike. See
;;; engine/nerimux/src/screen-projection.lisp.
(defun first-line (screen) (nerimux/terminal:screen-first-line screen))
(defun top-line (screen) (nerimux/terminal:screen-top-line screen))
(defun text-line (screen line) (nerimux/terminal:screen-text-line screen line))
(defun text-lines (screen first)
  "The lines from number FIRST on, oldest first. Quicker than TEXT-LINE for each."
  (nerimux/terminal:screen-text-lines screen first))
(defun text-line-cells (line)
  "The cells of LINE. The vector is the same as long as a line of the scrollback is.
Once the scrollback drops the line, the vector may come to hold a later line."
  (nerimux/terminal:text-line-cells line))
(defun text-line-size (line) (size-name (nerimux/terminal:text-line-size line)))
(defun text-line-cell (line column) (nerimux/terminal:text-line-cell line column))
(defun text-line-wrapped-p (line) (nerimux/terminal:text-line-wrapped-p line))
(defun text-line-columns (screen line)
  (if (eq (text-line-size line) :single) (columns screen)
      (max 1 (floor (columns screen) 2))))
(defun text-line-last-column (screen line)
  "The last character position of LINE that was written to, or -1."
  (min (nerimux/terminal:text-line-last-column line) (1- (text-line-columns screen line))))

(defun reverse-screen-p (screen) (nerimux/terminal:screen-reverse-screen screen))
(defun cell-hyperlink (cell)
  "The URI of the OSC 8 link CELL was written under, or NIL. The cells of one link
hold the same string."
  (nerimux/terminal:cell-hyperlink cell))
(defun cell-blink-p (cell)
  (logtest nerimux/terminal/types:+attr-blink+ (nerimux/terminal:cell-attrs cell)))

(defun report-mouse-event (screen action button column row pixel-x pixel-y modifiers)
  "Octets to send the application for a pointer event, or NIL, and whether the
event is the application's. MODIFIERS is a list as in a key event."
  (nerimux/terminal:report-mouse-event screen action button column row pixel-x pixel-y
    :shift (and (member :shift modifiers) t)
    :alt (and (member :alt modifiers) t)
    :control (and (member :control modifiers) t)))

(defun encode-key-event (screen key &key modifiers text shifted-key base-key (action :press))
  "Octets to send the application for a key event, or NIL when the keyboard
state in force sends nothing for it. The arguments are those of
NERIMUX/TERMINAL:ENCODE-KEY-EVENT."
  (nerimux/terminal:encode-key-event screen (swap-arrow-key screen key)
    :modifiers modifiers :text text
    :shifted-key shifted-key :base-key base-key :action action))

(defun encode-text (screen text)
  "Octets to send the application for TEXT typed without a key, or NIL for none."
  (nerimux/terminal:encode-text screen text))
(defun reset-generation (screen)
  "How often SCREEN was reset."
  (nerimux/terminal/types:screen-reset-generation screen))

(defun synchronized-output-p (screen) (nerimux/terminal:screen-synchronized-output screen))
(defun end-synchronized-output (screen)
  "Reset mode 2026 on the application's behalf."
  (nerimux/terminal:change-mode screen :dec 2026 nil))
(defun on-synchronized-output (screen function)
  "Call FUNCTION with SCREEN just before each synchronized update begins."
  (setf (nerimux/terminal:screen-synchronize-hook screen) function))
(defun set-cell-pixels (screen width height)
  "Record the cell size in pixels, or NIL for an unknown one."
  (setf (nerimux/terminal:screen-cell-pixel-width screen) (or width 0)
        (nerimux/terminal:screen-cell-pixel-height screen) (or height 0)))
(defun set-window-state (screen state)
  "Record whether the window showing SCREEN is :OPEN or :ICONIFIED, or NIL without one."
  (setf (nerimux/terminal:screen-window-state screen) state))
(defun title (screen) (nerimux/terminal:screen-title screen))
(defun icon-label (screen) (nerimux/terminal:screen-icon-label screen))
(defun name-window (screen title icon-label)
  "Give SCREEN the names its window already has."
  (nerimux/terminal:set-screen-title screen title)
  (nerimux/terminal:set-screen-icon-label screen icon-label))
(defun report-size-change (screen) (nerimux/terminal:report-screen-size-change screen))

(defun own-selection (screen selection text)
  "Have the window claim SELECTION with the contents TEXT."
  (nerimux/terminal:own-selection screen selection text))
(defun owned-selection (screen selection)
  "The contents of SELECTION while SCREEN's window owns it, or NIL."
  (getf (nerimux/terminal:screen-selections screen) selection))
(defun request-selection (screen selection token)
  "Have the window read SELECTION, unless a read for TOKEN is already waiting."
  (pushnew (list :read selection token) (nerimux/terminal:screen-selection-requests screen)
           :test #'equal))
(defun release-selection (screen selection)
  (nerimux/terminal:release-selection screen selection))
(defun take-selection-requests (screen) (nerimux/terminal:take-selection-requests screen))
(defun discard-selection-reads (screen) (nerimux/terminal:discard-selection-reads screen))
(defun answer-selection-read (screen selectors text)
  (nerimux/terminal:answer-selection-read screen selectors text))

(defun mouse-tracking-p (screen)
  "Whether the application asked for mouse reports."
  (and (nerimux/terminal:screen-mouse-tracking screen) t))
(defun wheel-sends-keys-p (screen)
  "Whether the wheel stands for the cursor keys, as mode 1007 has it."
  (and (nerimux/terminal:screen-alternate-scroll screen)
       (nerimux/terminal:screen-alt-cells screen)
       (not (mouse-tracking-p screen))))
(defun bracketed-paste-p (screen) (nerimux/terminal:screen-bracketed-paste screen))
(defun consume-bell (screen)
  "Whether BEL came since the last call."
  (nerimux/terminal:screen-consume-bell screen))
(defun working-directory (screen)
  "The directory OSC 7 last named, or an empty string, and its host, or NIL."
  (values (nerimux/terminal:screen-cwd screen) (nerimux/terminal:screen-cwd-host screen)))

(defun prompt-lines (screen)
  "The numbers of the lines on which OSC 133 had a prompt begin, in ascending order."
  (nerimux/terminal:screen-prompt-lines screen))
(defun last-output (screen)
  "Where the output of the last command that wrote any starts and ends, each as
(LINE . COLUMN), or NIL."
  (nerimux/terminal:screen-last-output screen))

(defun take-notifications (screen)
  "What to do about desktop notifications, oldest first, as plists. See
engine/nerimux/src/parser-osc-notification.lisp."
  (nerimux/terminal:take-desktop-notifications screen))
(defun live-notifications (screen)
  "The identifiers of the notifications now shown, for the application to ask for."
  (nerimux/terminal:screen-live-notifications screen))
(defun (setf live-notifications) (identifiers screen)
  (setf (nerimux/terminal:screen-live-notifications screen) identifiers))
(defun (setf notification-reports-p) (value screen)
  "Record whether the window learns what becomes of a notification it showed."
  (setf (nerimux/terminal:screen-notification-reports-p screen) value))
(defun report-notification-activated (screen identifier)
  (nerimux/terminal:report-notification-activated screen identifier))
(defun report-notification-closed (screen identifier)
  (nerimux/terminal:report-notification-closed screen identifier))
