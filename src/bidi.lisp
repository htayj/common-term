;;;; Right-to-left text in the window. The screen and the view keep cells and points
;;;; in the order the text was sent; this file turns that order into the one that
;;;; is drawn, and pixels back into it. A line with no right-to-left text has no
;;;; LINE-ORDER, and everything here leaves it alone.
(in-package #:lispterm)

;;; Drawing

(defun mirror-cell (cell)
  "Show the mirror image of a bracket or the like that reads right to left."
  (let ((mirror (and (null (ltd:cell-glyph cell))
                     (lispterm.engine.bidi:mirrored-character (ltd:cell-char cell)))))
    (when mirror (setf (ltd:cell-char cell) mirror))))

;;; The display joins the letters of adjacent cells that are marked as reading right
;;; to left. The mark is a slot of the display cell that the shaping work adds; until
;;; this file is built with it there is nothing to set, and Arabic is not joined.
(defparameter *mark-rtl*
  (let ((accessor (find-symbol "CELL-RTL" '#:lispterm.display)))
    (and accessor (fboundp `(setf ,accessor)) (fdefinition `(setf ,accessor))))
  "A function of T and a display cell that marks the cell as read right to left, or NIL.")

(defun reorder-row (grid row order)
  "Put the cells of ROW where they are drawn. The shaper, if there is one, then
sees the row as it is drawn, with the embedding level of each cell."
  (let* ((to-logical (lispterm.engine:line-order-to-logical order))
         (count (min (length to-logical) (array-dimension grid 1)))
         (cells (make-array count)) (levels (make-array count)))
    (dotimes (visual count)
      (let* ((column (aref to-logical visual)) (cell (aref grid row column))
             (level (aref (lispterm.engine:line-order-levels order) column)))
        (when (oddp level)
          (mirror-cell cell)
          (when *mark-rtl* (funcall *mark-rtl* t cell)))
        (setf (aref cells visual) cell (aref levels visual) level)))
    (when lispterm.engine.bidi:*shaper*
      (funcall lispterm.engine.bidi:*shaper* cells levels))
    (dotimes (visual count)
      (setf (aref grid row visual) (aref cells visual)))))

(defun reorder-grid (grid orders &optional kept-row)
  "Put the cells of GRID where they are drawn. ORDERS is what LINE-ORDERS gave for
its rows. KEPT-ROW, if any, does not show the screen and stays as it is."
  (when orders
    (dotimes (row (min (length orders) (array-dimension grid 0)))
      (let ((order (aref orders row)))
        (when (and order (not (eql row kept-row)))
          (reorder-row grid row order)))))
  grid)

(defun shown-cursor-column (screen)
  "The column the application's cursor is drawn in: that of its character."
  (lispterm.engine:visual-column
   (lispterm.engine:line-order screen (lispterm.engine:cursor-line screen))
   (lispterm.engine:cursor-column screen)))

;;; Pointing

(defun logical-pixel-x (screen x row cell-width)
  "Pixel X of ROW of the grid, moved onto the cell of the text that is drawn there.
Applications are told of the pointer in the order they sent the text."
  (let* ((number (+ (lispterm.engine:top-line screen) row))
         (order (lispterm.engine:line-order screen number)))
    (if order
        (let* ((scale (if (eq :single (lispterm.engine:line-size screen row)) 1 2))
               (physical (floor x cell-width))
               (column (lispterm.engine:logical-column order (floor physical scale))))
          (+ (* cell-width (+ (* column scale) (mod physical scale))) (mod x cell-width)))
        x)))

;;; Selecting

(defun selection-ends (screen anchor head plain-p)
  "The points a selection between ANCHOR and HEAD begins and ends at. A drag along
one line takes the cells the pointer went over, from where it began up to the one
it is on, and all the text between the first and the last of them. Unless PLAIN-P,
which is so when the points are cells that both belong to the selection, or corners."
  (let ((order (and (not plain-p) (= (car anchor) (car head))
                    (lispterm.engine:line-order screen (car anchor)))))
    (cond (order
           (let ((from (lispterm.engine:visual-column order (cdr anchor)))
                 (to (lispterm.engine:visual-column order (cdr head))))
             (if (= from to)
                 (values anchor anchor)
                 (let ((first (lispterm.engine:logical-column order (min from to)))
                       (last (lispterm.engine:logical-column order (1- (max from to)))))
                   (values (cons (car anchor) (min first last))
                           (cons (car anchor) (1+ (max first last))))))))
          ((point-before-p head anchor) (values head anchor))
          (t (values anchor head)))))

(defun block-order (screen number block-p)
  "The order of line NUMBER when a rectangle is selected, whose columns are those
drawn, or NIL when its columns are those of the text."
  (and block-p (lispterm.engine:line-order screen number)))

(defun block-orders (screen offset)
  "The orders of the rows of a view scrolled back by OFFSET, or NIL for none."
  (lispterm.engine:line-orders screen (- (lispterm.engine:top-line screen) offset)
                               (lispterm.engine:rows screen)))

(defun in-columns-p (order column from to)
  "Whether the cell at COLUMN is drawn from column FROM to before column TO."
  (let ((shown (lispterm.engine:visual-column order column)))
    (and (<= from shown) (< shown to))))

(defun whole-shown-column (screen line order column side)
  "COLUMN of the window, moved off the middle of a wide character to its SIDE."
  (whole-cell-column screen line column side
                     (if order (lispterm.engine:logical-column order column) column)))

(defun shown-cell-edges (screen point)
  "The columns of the window where the character at POINT begins and ends."
  (let ((shown (lispterm.engine:visual-column (lispterm.engine:line-order screen (car point))
                                              (cdr point))))
    (list shown (+ shown (point-width screen point)))))

(defun step-cell (screen point direction)
  "The cell drawn at the left of the one at POINT when DIRECTION is -1, or at its
right when it is 1."
  (let ((order (lispterm.engine:line-order screen (car point))))
    (if order
        (let* ((shown (lispterm.engine:visual-column order (cdr point)))
               (target (if (minusp direction) (1- shown) (+ shown (point-width screen point)))))
          (if (< -1 target (length (lispterm.engine:line-order-to-logical order)))
              (cons (car point) (lispterm.engine:logical-column order target))
              point))
        (cons (car point)
              (if (minusp direction) (1- (cdr point)) (cdr (after-cell screen point)))))))
