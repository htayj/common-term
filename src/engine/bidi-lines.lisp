;;;; Where the cells of a line are shown when its paragraph holds right-to-left
;;;; text. The screen keeps cells in the order they were sent; a LINE-ORDER maps
;;;; the columns of one line to the columns they are drawn in, and back.
(in-package #:lispterm.engine)

(defparameter *bidi-paragraph-limit* 500
  "A paragraph of more lines than this is shown as it was sent.")

(defstruct (line-order (:constructor %make-line-order (to-visual to-logical levels rtl-p)))
  "TO-VISUAL holds the column each cell of a line is drawn in, TO-LOGICAL the cell
drawn in each column, and LEVELS the embedding level of each cell: an odd one is
right to left. RTL-P is the direction of the paragraph."
  (to-visual #() :type simple-vector :read-only t)
  (to-logical #() :type simple-vector :read-only t)
  (levels #() :type simple-vector :read-only t)
  (rtl-p nil :read-only t))

(defun bidi-p (screen)
  "Whether SCREEN puts right-to-left text in visual order at all."
  (profile-setting (profile screen) :bidi))

(defun arrow-key-swap-p (screen) (nerimux/terminal/types:screen-arrow-key-swap screen))

(defun visual-column (order column)
  "The column the cell at COLUMN is drawn in. ORDER may be NIL, for a line shown as sent."
  (if (and order (< -1 column (length (line-order-to-visual order))))
      (aref (line-order-to-visual order) column)
      column))

(defun logical-column (order column)
  "The cell drawn in COLUMN."
  (if (and order (< -1 column (length (line-order-to-logical order))))
      (aref (line-order-to-logical order) column)
      column))

(defun column-rtl-p (order column)
  "Whether the cell at COLUMN reads right to left."
  (and order (< -1 column (length (line-order-levels order)))
       (oddp (aref (line-order-levels order) column))))

;;; Paragraphs

(defun line-bidi-marks (line)
  (logand nerimux/terminal/types:+mark-bidi+
          (nerimux/terminal:cell-marks (text-line-cell line 0))))

(defun paragraph-lines (screen number)
  "The lines of the paragraph that line NUMBER is in, a line with those it wraps
from and onto, and the number of the first. NIL for a paragraph that is too long."
  (let* ((line (text-line screen number)) (lines (list line)) (tail lines) (first number))
    (flet ((too-long-p () (>= (length lines) *bidi-paragraph-limit*)))
      (loop for previous = (text-line screen (1- first))
            while (and previous (text-line-wrapped-p previous))
            do (when (too-long-p) (return-from paragraph-lines (values nil number)))
               (push previous lines)
               (decf first))
      (loop for last from number
            for next = (and (text-line-wrapped-p line) (text-line screen (1+ last)))
            while next
            do (when (too-long-p) (return-from paragraph-lines (values nil number)))
               (setf (cdr tail) (list next) tail (cdr tail) line next)))
    (values lines first)))

(defun continues-unit-p (cell)
  "Whether CELL is a later cell of a wide character or of sized text."
  (let ((part (nerimux/terminal/types:cell-block cell)))
    (if part
        (plusp (nerimux/terminal/types:block-part-column part))
        (zerop (cell-width cell)))))

(defun line-units (screen line)
  "The first column of each character of LINE and of what follows the last. A
character and the cells it continues in are one unit, never parted, and so is
sized text."
  (let ((columns (text-line-columns screen line)))
    (coerce (append (loop for column below columns
                          unless (and (plusp column)
                                      (continues-unit-p (text-line-cell line column)))
                            collect column)
                    (list columns))
            'simple-vector)))

(defun line-has-rtl-p (screen line)
  (loop for column below (text-line-columns screen line)
        thereis (lispterm.engine.bidi:strong-rtl-p
                 (cell-character (text-line-cell line column)))))

(defun unit-order (units levels rtl-p)
  "The LINE-ORDER of a line whose units have LEVELS, or NIL when it is shown as sent."
  (let* ((columns (aref units (1- (length units))))
         (to-visual (make-array columns)) (to-logical (make-array columns))
         (column-levels (make-array columns)) (visual 0) (moved-p nil))
    (loop for unit across (lispterm.engine.bidi:visual-order levels)
          do (loop for column from (aref units unit) below (aref units (1+ unit))
                   do (setf (aref to-visual column) visual
                            (aref to-logical visual) column
                            (aref column-levels column) (aref levels unit))
                      (unless (= column visual) (setf moved-p t))
                      (incf visual)))
    (when (or moved-p (find-if #'oddp levels))
      (%make-line-order to-visual to-logical column-levels rtl-p))))

(defun explicit-orders (screen lines)
  "Explicit right-to-left lines are shown in exactly the reverse order."
  (loop for line in lines
        for units = (line-units screen line)
        collect (unit-order units (make-array (1- (length units)) :initial-element 1) t)))

(defun paragraph-text (screen lines)
  "The characters of a paragraph, one for each unit, and the units of each line."
  (let* ((units (loop for line in lines collect (line-units screen line)))
         (characters (make-array (loop for line-units in units
                                       sum (1- (length line-units))))))
    (loop with index = 0
          for line in lines
          for line-units in units
          do (loop for at from 0 below (1- (length line-units))
                   do (setf (aref characters index)
                            (cell-character (text-line-cell line (aref line-units at))))
                      (incf index)))
    (values characters units)))

(defun paragraph-level (classes marks)
  "The level of a paragraph with MARKS: 0 is left to right and 1 right to left."
  (let ((fallback (if (logtest nerimux/terminal/types:+mark-bidi-rtl+ marks) 1 0)))
    (or (and (logtest nerimux/terminal/types:+mark-bidi-autodetect+ marks)
             (lispterm.engine.bidi:first-strong-level classes))
        fallback)))

(defun implicit-orders (screen lines marks)
  (multiple-value-bind (characters units) (paragraph-text screen lines)
    (let* ((classes (map 'simple-vector #'lispterm.engine.bidi:bidi-class characters))
           (base (paragraph-level classes marks))
           (levels (lispterm.engine.bidi:resolve-levels classes base characters)))
      (loop with start = 0
            for line-units in units
            for end = (+ start (1- (length line-units)))
            collect (unit-order line-units
                                (lispterm.engine.bidi:line-levels levels classes base start end)
                                (oddp base))
            do (setf start end)))))

(defun paragraph-orders (screen lines)
  "A LINE-ORDER or NIL for each of LINES, which make one paragraph, or NIL for none."
  (let* ((marks (line-bidi-marks (first lines)))
         (rtl-p (logtest nerimux/terminal/types:+mark-bidi-rtl+ marks)))
    (cond ((logtest nerimux/terminal/types:+mark-bidi-explicit+ marks)
           (when rtl-p (explicit-orders screen lines)))
          ((or rtl-p (some (lambda (line) (line-has-rtl-p screen line)) lines))
           (implicit-orders screen lines marks)))))

(defun grid-as-sent-p (screen first count)
  "Whether the COUNT lines from FIRST are rows of the grid that make whole
paragraphs and hold no right-to-left character and no cell written for the
right-to-left direction. It is the usual case, found without looking at paragraphs."
  (let* ((row (- first (top-line screen))) (end (+ row count))
         (width (nerimux/terminal/types:screen-width screen))
         (cells (nerimux/terminal/types:screen-grid screen)))
    (and (<= 0 row) (<= end (nerimux/terminal/types:screen-height screen))
         (nerimux/terminal/actions::%paragraph-start-p screen row)
         (or (= end (nerimux/terminal/types:screen-height screen))
             (not (nerimux/terminal/types:%line-wrapped-p screen (1- end))))
         (loop for line from row below end
               for start = (nerimux/terminal/types:row-start screen line)
               always (loop for index from start below (+ start width)
                            for cell = (svref cells index)
                            never (or (logtest nerimux/terminal/types:+mark-bidi-rtl+
                                               (nerimux/terminal:cell-marks cell))
                                      (lispterm.engine.bidi:strong-rtl-p
                                       (nerimux/terminal/types:cell-char cell))))))))

(defun line-orders (screen first count)
  "A vector of the LINE-ORDER, or NIL, of each of COUNT lines from the one numbered
FIRST, or NIL when all of them are shown as they were sent."
  (when (and (bidi-p screen) (not (grid-as-sent-p screen first count)))
    (let ((orders nil) (number first) (end (+ first count)))
      (loop while (< number end)
            do (multiple-value-bind (lines start) (paragraph-lines screen number)
                 (loop for order in (and lines (first lines) (paragraph-orders screen lines))
                       for line from start
                       do (when (and order (<= first line) (< line end))
                            (unless orders (setf orders (make-array count :initial-element nil)))
                            (setf (aref orders (- line first)) order)))
                 (setf number (max (1+ number) (+ start (length lines))))))
      orders)))

(defun line-order (screen number)
  "The LINE-ORDER of line NUMBER, or NIL when it is shown as it was sent."
  (when (text-line screen number)
    (let ((orders (line-orders screen number 1)))
      (and orders (aref orders 0)))))

(defun paragraph-rtl-p (screen number)
  "Whether the paragraph line NUMBER is in runs right to left."
  (and (bidi-p screen)
       (text-line screen number)
       (let ((lines (paragraph-lines screen number)))
         (and lines
              (let ((marks (line-bidi-marks (first lines))))
                (if (and (logtest nerimux/terminal/types:+mark-bidi-autodetect+ marks)
                         (not (logtest nerimux/terminal/types:+mark-bidi-explicit+ marks)))
                    (= 1 (paragraph-level
                          (map 'simple-vector #'lispterm.engine.bidi:bidi-class
                               (paragraph-text screen lines))
                          marks))
                    (logtest nerimux/terminal/types:+mark-bidi-rtl+ marks)))))))

(defun cursor-line (screen) (+ (top-line screen) (cursor-row screen)))

(defun swap-arrow-key (screen key)
  "KEY, or the opposite arrow when mode 1243 is set and the cursor is in a
right-to-left paragraph."
  (let ((opposite (case key
                    (:left :right) (:right :left) (:kp-left :kp-right) (:kp-right :kp-left))))
    (if (and opposite (arrow-key-swap-p screen) (paragraph-rtl-p screen (cursor-line screen)))
        opposite
        key)))
