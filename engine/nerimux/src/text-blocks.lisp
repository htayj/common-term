(in-package #:nerimux/terminal/types)

;;; Text blocks of the kitty text sizing protocol.  A block is whole or it is not
;;; there: after an edit, REPAIR-TEXT-BLOCKS blanks what is left of every block
;;; that lost a cell or had its rows or columns moved apart.

(defun text-block-text (block)
  "All the text of BLOCK."
  (apply #'concatenate 'string (mapcar #'car (text-block-clusters block))))

(defun note-text-blocks (screen)
  "Record that the grid may hold text blocks again, if SCREEN ever had one."
  (when (screen-text-blocks-used screen)
    (setf (screen-text-blocks-near screen) t)))

(defun %block-whole-p (cell-at block left top)
  "Whether every cell of BLOCK is in its place when its first cell is at LEFT, TOP."
  (loop for row below (text-block-scale block)
        always (loop for column below (text-block-columns block)
                     always (let* ((cell (funcall cell-at (+ left column) (+ top row)))
                                   (part (and cell (cell-block cell))))
                              (and part
                                   (eq block (block-part-block part))
                                   (= column (block-part-column part))
                                   (= row (block-part-row part)))))))

(defun repair-block-cells (cell-at blank first-row end-row columns)
  "Blank the cells of every text block that is not whole, in the rows from
   FIRST-ROW below END-ROW of COLUMNS columns.  CELL-AT returns the cell at a column
   and row, or NIL where there is none, and BLANK is called with a column, a row and
   the cell to blank there.  A block that ends above row 0 is left as it is.
   Return whether a block reaches row 0 or below."
  (let ((verdicts (make-hash-table :test 'equal))
        (found nil))
    (loop for row from first-row below end-row
          do (dotimes (column columns)
               (let* ((cell (funcall cell-at column row))
                      (part (and cell (cell-block cell))))
                 (when part
                   (let* ((block (block-part-block part))
                          (left (- column (block-part-column part)))
                          (top (- row (block-part-row part))))
                     (when (plusp (+ top (text-block-scale block)))
                       (let* ((key (list left top block))
                              (verdict (gethash key verdicts :unknown)))
                         (when (eq verdict :unknown)
                           (setf verdict (%block-whole-p cell-at block left top)
                                 (gethash key verdicts) verdict))
                         (if verdict
                             (setf found t)
                             (funcall blank column row cell)))))))))
    found))

(defun %history-line (screen row)
  "The cells of the scrollback line -ROW lines above the grid, or NIL."
  (unless (screen-alt-cells screen)
    (history-line (screen-history screen) (- -1 row))))

(defun repair-text-blocks (screen)
  "Blank what is left of every text block of SCREEN that is no longer whole.  A
   block may lie partly in the scrollback, on the lines that scrolled off last."
  (when (screen-text-blocks-near screen)
    (let ((width (screen-width screen))
          (height (screen-height screen)))
      (flet ((cell-at (column row)
               (cond ((not (< -1 column width)) nil)
                     ((>= row height) nil)
                     ((>= row 0) (screen-cell screen column row))
                     (t (let ((line (%history-line screen row)))
                          (and line (< column (length line)) (aref line column))))))
             (blank (column row cell)
               (let ((blank (make-cell :bg (cell-bg cell))))
                 (if (minusp row)
                     (setf (aref (%history-line screen row) column) blank)
                     (setf (screen-cell screen column row) blank))
                 (setf (screen-dirty-p screen) t))))
        (setf (screen-text-blocks-near screen)
              (repair-block-cells #'cell-at #'blank
                                  (if (screen-alt-cells screen)
                                      0
                                      (- (min 6 (history-count (screen-history screen)))))
                                  height width))))))
