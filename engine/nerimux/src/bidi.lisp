(in-package #:nerimux/terminal/actions)

;;; Bidirectional text.  The cells stay in the order the application sent them;
;;; the window puts each paragraph in visual order when it draws.  Whether a
;;; paragraph is implicit or explicit, its direction, and whether that is to be
;;; found from its text are properties of the paragraph.  They are kept as the
;;; +MARK-BIDI-...+ bits of its first cell, so they move with the text.

(defun %paragraph-start-p (screen row)
  "Whether ROW begins a paragraph: the line above it does not continue on it."
  (declare (type screen screen) (type fixnum row))
  (cond ((plusp row) (not (%line-wrapped-p screen (1- row))))
        ((screen-alt-cells screen) t)
        (t (not (history-wrapped-p (screen-history screen) 0)))))

(defun %mark-paragraph (screen row mask)
  "Give the paragraph that begins on ROW those marks in force that MASK selects."
  (let* ((cell (screen-cell screen 0 row))
         (marks (logior (logandc2 (cell-marks cell) mask)
                        (logand mask (screen-bidi-marks screen)))))
    (unless (= marks (cell-marks cell))
      (let ((marked (copy-cell cell)))
        (setf (cell-marks marked) marks
              (screen-cell screen 0 row) marked
              (screen-dirty-p screen) t)))))

(defun change-bidi-marks (screen mask set-p)
  "Put the marks of MASK in force or out of it.  A paragraph the cursor is at the
   very beginning of takes the change at once; any other keeps what it has."
  (setf (screen-bidi-marks screen)
        (if set-p
            (logior (screen-bidi-marks screen) mask)
            (logandc2 (screen-bidi-marks screen) mask)))
  (when (and (zerop (screen-cursor-x screen))
             (%paragraph-start-p screen (screen-cursor-y screen)))
    (%mark-paragraph screen (screen-cursor-y screen) mask)))

(defun select-character-path (screen direction)
  "SCP, CSI Ps1 ; Ps2 SP k: the direction of paragraphs.  0 is the default, which
   is left to right, 1 left to right and 2 right to left.  Ps2 is not used."
  (when (and (screen-setting screen :bidi) (<= 0 direction 2))
    (change-bidi-marks screen +mark-bidi-rtl+ (= direction 2))))

(declaim (inline enter-bidi-paragraph))

(defun enter-bidi-paragraph (screen)
  "After a line feed: a paragraph that begins on the cursor's row takes the marks
   in force."
  (declare (type screen screen))
  (let ((row (screen-cursor-y screen)))
    (unless (= (screen-bidi-marks screen)
               (logand +mark-bidi+ (cell-marks (screen-cell screen 0 row))))
      (when (%paragraph-start-p screen row)
        (%mark-paragraph screen row +mark-bidi+)))))
