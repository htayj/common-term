(in-package #:nerimux/terminal/actions)

(defun %shift-columns (screen row left right count)
  "Move the cells of ROW from LEFT to RIGHT left by COUNT columns, or right by a
   negative COUNT, and blank the columns left behind.  A wide character cut by
   the move is blanked."
  (let ((distance (min (abs count) (- right left -1))))
    (cond ((plusp count)
           (loop for x from left to (- right distance)
                 do (setf (screen-cell screen x row) (screen-cell screen (+ x distance) row)))
           (loop for x from (- right distance -1) to right
                 do (setf (screen-cell screen x row) (%erase-cell screen))))
          (t
           (loop for x from right downto (+ left distance)
                 do (setf (screen-cell screen x row) (screen-cell screen (- x distance) row)))
           (loop for x from left to (+ left distance -1)
                 do (setf (screen-cell screen x row) (%erase-cell screen)))))
    (repair-row screen row)
    (setf (screen-dirty-p screen) t)))

(defun %shift-cursor-line (screen count)
  (when (column-in-margins-p screen)
    (%shift-columns screen (screen-cursor-y screen) (screen-cursor-x screen)
                    (right-margin screen) count)
    (repair-text-blocks screen)))

(defun delete-chars (screen n)
  "DCH, delete N characters at the cursor, shifting the characters up to the
   right margin left and blanking the cells vacated there.  Ignored with the
   cursor outside the left and right margins."
  (%shift-cursor-line screen n))

(defun insert-chars (screen n)
  "ICH, insert N blank characters at the cursor, pushing the characters up to
   the right margin right; those pushed past it are lost.  Ignored with the
   cursor outside the left and right margins."
  (%shift-cursor-line screen (- n)))

(defun %shift-margin-columns (screen column count)
  "Shift the columns from COLUMN to the right margin on every line between the
   top and bottom margins, as %SHIFT-COLUMNS does one line."
  (loop for row from (screen-scroll-top screen) to (screen-scroll-bottom screen)
        do (%shift-columns screen row column (right-margin screen row) count))
  (repair-text-blocks screen))

(defun delete-columns (screen n)
  "DECDC, CSI Pn ' ~: delete N columns at the cursor column on every line of the
   scrolling region.  Ignored with the cursor outside the margins."
  (when (and (sequence-honoured-p screen :decic) (cursor-in-margins-p screen))
    (%shift-margin-columns screen (screen-cursor-x screen) n)))

(defun insert-columns (screen n)
  "DECIC, CSI Pn ' }: insert N blank columns at the cursor column on every line
   of the scrolling region.  Ignored with the cursor outside the margins."
  (when (and (sequence-honoured-p screen :decic) (cursor-in-margins-p screen))
    (%shift-margin-columns screen (screen-cursor-x screen) (- n))))

(defun %shift-cursor-lines (screen count)
  (when (cursor-in-margins-p screen)
    (%scroll-rows screen (screen-cursor-y screen) (screen-scroll-bottom screen) count)
    (shift-wrapped-lines screen (screen-cursor-y screen) (screen-scroll-bottom screen) count)
    (cursor-cr screen)))

(defun insert-lines (screen n)
  "IL, insert N blank lines at the cursor row, pushing the lines down to the
   bottom margin down between the left and right margins; those pushed past it
   are lost.  The cursor moves to the left margin.  Ignored with the cursor
   outside the margins."
  (%shift-cursor-lines screen (- n)))

(defun delete-lines (screen n)
  "DL, delete N lines at the cursor row, pulling the lines down to the bottom
   margin up between the left and right margins and blanking the lines vacated
   there.  The cursor moves to the left margin.  Ignored with the cursor outside
   the margins."
  (%shift-cursor-lines screen n))
