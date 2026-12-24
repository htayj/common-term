;;;; Lispterm cells. Native Lisp display implementation.

(in-package #:lispterm.display)

(defstruct cell
  "COMBINING lists the characters that joined CHAR in one cluster.  GLYPH, when set,
is a bit array of rows and columns, a whole cell's dots, to draw in place of CHAR.
UNDERLINE is NIL, :SINGLE (or T), :DOUBLE, :CURLY, :DOTTED or :DASHED, and is drawn
in UNDERLINE-COLOR, or without one in the colour of the text.  BLOCK, when set,
makes this one cell of sized text, drawn in place of CHAR: a list of the text as
clusters, each (STRING . WIDTH) with the width in scaled cells; the scale, which
is the rows of the block; its columns; the numerator and denominator of the
fraction of the size to draw at, when the first is the smaller and not 0; where
such text lies from top to bottom and from left to right (0 near, 1 far, 2
between); the column and row of this cell in the block; and whether the text is
struck through.  RTL is true of a cell in a run that is read from right to left and
whose cells are given as they are seen, so that the cell to its right holds the
character before it; such cells are shaped together.  FG-DEFAULT-P and BG-DEFAULT-P
say that FG and BG are the default colours and not ones that were asked for, as they
are when NIL; only the default background is ever translucent.  SHAPE is set by the display
alone: the TILE that shows the cell when shaping changes its glyph."
  (char #\ ) (width 1) fg bg bold inverse underline blink
  (line-size :single) combining glyph image
  italic faint strike overline conceal underline-color block rtl shape
  fg-default-p bg-default-p)

(defun cell-underline-style (cell)
  (let ((underline (cell-underline cell)))
    (if (eq underline t) :single underline)))

(defstruct cell-image
  "The part of a picture that one cell shows.  PIXELS is the whole picture: WIDTH
by HEIGHT pixels of four octets each, red, green, blue and alpha, rows from the
top, alpha not premultiplied.  It is shared and never modified, so two slices
show the same picture exactly when their PIXELS are EQ.  The picture's pixel at
X, Y lies at the top left corner of the cell; a pixel of the cell that falls
outside the picture is drawn as if the cell had no image.  The picture covers
the background of the cell, and its character as well unless BELOW-TEXT."
  pixels (width 0) (height 0) (x 0) (y 0) below-text)

(defstruct (color-glyph (:include cell-image))
  "A coloured glyph, the picture of just the cells it is drawn in. Unlike the picture of
an application it is shown on lines of double size, as large as other glyphs there.")

(defun same-cell-image-p (a b)
  (or (eq a b)
      (and a b
           (eq (cell-image-pixels a) (cell-image-pixels b))
           (eql (cell-image-width a) (cell-image-width b))
           (eql (cell-image-height a) (cell-image-height b))
           (eql (cell-image-x a) (cell-image-x b))
           (eql (cell-image-y a) (cell-image-y b))
           (eq (not (cell-image-below-text a)) (not (cell-image-below-text b))))))

(defparameter *faint-ink* 170
  "How much of its colour faint text keeps, of 255; the rest is its background.")

(defstruct key-event key text modifiers shifted-key base-key (action :press))

(defstruct text-event
  "Text typed without a key that stands for it, as an input method commits it."
  text)

(defstruct preedit-event
  "The text an input method is still composing, empty once there is none. CARET is the
index of the character its caret is before, or NIL to show none, and the characters from
START to END, if START is not NIL, are the part being converted."
  (text "") caret start end)

(defstruct resize-event
  (columns nil :read-only t) (rows nil :read-only t)
  (width nil :read-only t) (height nil :read-only t)
  (serial nil :read-only t) (states nil :read-only t)
  (scale 1 :read-only t) (interactive-p nil :read-only t))

(defstruct close-event)

(defstruct focus-event focused-p)

(defstruct mouse-event
  "ACTION is :press, :release or :motion. BUTTON is the X11 button number, or NIL
for motion. X and Y are text-area pixels in the units of the cell metrics, counted
from the first cell, and lie outside the grid over the padding and while a drag holds
the pointer outside the window."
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
