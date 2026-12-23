;;;; Lispterm cells. Native Lisp display implementation.

(in-package #:lispterm.display)

(defstruct cell
  "COMBINING lists the characters that joined CHAR in one cluster.  GLYPH, when set,
is a bit array of rows and columns, a whole cell's dots, to draw in place of CHAR."
  (char #\ ) (width 1) fg bg bold inverse underline blink
  (line-size :single) combining glyph)

(defstruct key-event key text modifiers shifted-key base-key (action :press))

(defstruct text-event text)

(defstruct resize-event
  (columns nil :read-only t) (rows nil :read-only t)
  (width nil :read-only t) (height nil :read-only t)
  (serial nil :read-only t) (states nil :read-only t)
  (scale 1 :read-only t) (interactive-p nil :read-only t))

(defstruct close-event)

(defstruct focus-event focused-p)

(defstruct mouse-event
  "ACTION is :press, :release or :motion. BUTTON is the X11 button number, or NIL
for motion. X and Y are text-area pixels in the units of the cell metrics, and
lie outside the window while a drag holds the pointer there."
  action button x y modifiers)

(defstruct paste-event text)

(defstruct selection-event token text)

(defstruct selection-lost-event selection)

(defun char-cell-width (char)
  (let ((c (char-code char)))
    (cond ((or (< c 32) (<= 768 c 879) (<= 65024 c 65039)) 0)
          ((or (<= 4352 c 4447) (<= 11904 c 42191) (<= 44032 c 55203) (<= 63744 c 64255)
               (<= 127744 c 129791) (<= 131072 c 262143))
           2)
          (t 1))))

(defparameter *default-foreground* lispterm.colors:+default-foreground+)
(defparameter *default-background* lispterm.colors:+default-background+)

(defun palette-color (index)
  (check-type index (integer 0 255))
  (lispterm.colors:palette-color index))
