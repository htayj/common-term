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

(defun reorder-row (grid row order)
  "Put the cells of ROW where they are drawn. The shaper, if there is one, then
sees the row as it is drawn, with the embedding level of each cell."
  (let* ((to-logical (lispterm.engine:line-order-to-logical order))
         (count (min (length to-logical) (array-dimension grid 1)))
         (cells (make-array count)) (levels (make-array count)))
    (dotimes (visual count)
      (let* ((column (aref to-logical visual)) (cell (aref grid row column))
             (level (aref (lispterm.engine:line-order-levels order) column)))
        (when (oddp level) (mirror-cell cell))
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

(defun unit-bounds (line column)
  "The first column of the character that the cell at COLUMN belongs to, and how
many columns it takes."
  (let ((lead (loop for lead downfrom column
                    while (and (plusp lead)
                               (zerop (lispterm.engine:cell-width
                                       (lispterm.engine:text-line-cell line lead))))
                    finally (return lead))))
    (values lead
            (max (- (1+ column) lead)
                 (lispterm.engine:cell-width (lispterm.engine:text-line-cell line lead))))))

(defun pointer-edge (line order visual columns)
  "The edge between characters, as a column of the text, that lies at the left of
the cell drawn in column VISUAL, or at the right end of a line of COLUMNS cells.
The left edge of a character that reads right to left is where it ends."
  (flet ((left-edge (visual)
           (let ((column (lispterm.engine:logical-column order visual)))
             (if (lispterm.engine:column-rtl-p order column)
                 (multiple-value-bind (lead width) (unit-bounds line column)
                   (- (+ lead lead width) column))
                 column))))
    (cond ((null order) (min visual columns))
          ((< visual columns) (left-edge visual))
          ((lispterm.engine:column-rtl-p order (lispterm.engine:logical-column order (1- columns)))
           (1- (left-edge (1- columns))))
          (t (1+ (left-edge (1- columns)))))))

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

(defun block-order (screen number block-p)
  "The order of line NUMBER when a rectangle is selected, whose columns are those
drawn, or NIL when its columns are those of the text."
  (and block-p (lispterm.engine:line-order screen number)))

(defun in-columns-p (order column from to)
  "Whether the cell at COLUMN is drawn from column FROM to before column TO."
  (let ((shown (lispterm.engine:visual-column order column)))
    (and (<= from shown) (< shown to))))

(defun whole-shown-column (screen line order column side)
  "COLUMN of the window, moved off the middle of a wide character to its SIDE."
  (if (and order (< 0 column (lispterm.engine:text-line-columns screen line))
           (zerop (lispterm.engine:cell-width
                   (lispterm.engine:text-line-cell
                    line (lispterm.engine:logical-column order column)))))
      (if (eq side :start) (1- column) (1+ column))
      (whole-cell-column screen line column side)))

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
