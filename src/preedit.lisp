;;;; The text an input method is still composing, drawn at the cursor over the cells of
;;;; one row. The screen does not know of it. Call everything here under the session lock.
(in-package #:lispterm)

(defun preedit-cells (text)
  "The display cells of TEXT, without its control characters."
  (text-cells (remove-if-not (lambda (char) (ltd::text-code-p (char-code char))) text)))

(defun preedit-column (text index)
  "The column of TEXT that its character number INDEX begins in."
  (length (preedit-cells (subseq text 0 (min index (length text))))))

(defun preedit-span (length caret column columns)
  "Where to draw LENGTH cells for a cursor in COLUMN of a line of COLUMNS: the first
column, the first cell drawn and how many are. They begin at the cursor, or as far before
it as they need to fit with the caret, which may stand after the last. Of more than a line
holds, that part is drawn which has the caret or the end."
  (let* ((needed (max length (if caret (1+ caret) 0)))
         (first (if caret
                    (max 0 (min (- needed columns) (- (1+ caret) columns)))
                    (max 0 (- needed columns)))))
    (values (max 0 (min column (- columns needed)))
            first
            (min columns (- length first)))))

(defun half-cell-blank (cell)
  "CELL, half of a wide character of which the other half is covered, as a blank."
  (let ((cell (copy-structure cell)))
    (setf (ltd:cell-char cell) #\Space (ltd:cell-width cell) 1
          (ltd:cell-combining cell) nil (ltd:cell-glyph cell) nil)
    cell))

(defun draw-preedit (screen grid cursor preedit)
  "GRID with the text of the PREEDIT-EVENT PREEDIT at CURSOR, and the cursor to draw then:
a bar for the caret. Without PREEDIT, or where the cursor is out of view, both as they are."
  (destructuring-bind (row column &rest look) cursor
    (declare (ignore look))
    (if (not (and preedit (< -1 row (array-dimension grid 0)) (< -1 column (array-dimension grid 1))))
        (values grid cursor)
        (let* ((grid (copy-grid grid)) (text (ltd:preedit-event-text preedit))
               (size (ltd::cell-line-size (aref grid row 0)))
               (columns (if (eq size :single) (array-dimension grid 1)
                            (max 1 (floor (array-dimension grid 1) 2))))
               (cells (coerce (preedit-cells text) 'vector))
               (caret (and (ltd:preedit-event-caret preedit)
                           (preedit-column text (ltd:preedit-event-caret preedit))))
               (from (and (ltd:preedit-event-start preedit)
                          (preedit-column text (ltd:preedit-event-start preedit))))
               (to (and from (preedit-column text (ltd:preedit-event-end preedit)))))
          (multiple-value-bind (left first count)
              (preedit-span (length cells) caret (min column (1- columns)) columns)
            (when (plusp count)
              (cut-wide-cell grid row left)
              (when (< (+ left count) columns) (cut-wide-cell grid row (+ left count)))
              (loop for index from first repeat count
                    for shown from left
                    for cell = (aref cells index)
                    for last-p = (= shown (+ left count -1))
                    do (when (or (and (= index first) (zerop (ltd:cell-width cell)))
                                 (and last-p (= 2 (ltd:cell-width cell))))
                         (setf cell (half-cell-blank cell)))
                       (setf (ltd:cell-fg cell) (lispterm.engine:default-foreground screen)
                             (ltd:cell-bg cell) (lispterm.engine:default-background screen)
                             (ltd:cell-fg-default-p cell) t (ltd:cell-bg-default-p cell) t
                             (ltd:cell-underline cell) :single
                             (ltd:cell-inverse cell) (and from (<= from index) (< index to))
                             (ltd::cell-line-size cell) size
                             (aref grid row shown) cell)))
            (values grid (list row (if caret (+ left (- caret first)) left)
                               (and caret t) :bar)))))))

(defun copy-grid (grid)
  (let ((copy (make-array (array-dimensions grid))))
    (dotimes (index (array-total-size grid) copy)
      (setf (row-major-aref copy index) (row-major-aref grid index)))))

(defun cut-wide-cell (grid row column)
  "Blank both halves of a wide character in GRID that has its second half at COLUMN,
before the cells from there on, or those before, are covered."
  (let ((cell (aref grid row column)))
    (when (and (plusp column) (zerop (ltd:cell-width cell)))
      (dolist (column (list (1- column) column))
        (setf (aref grid row column) (half-cell-blank (aref grid row column)))))))
