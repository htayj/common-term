(in-package #:nerimux/terminal/actions)

(defun row-columns (screen &optional (row (screen-cursor-y screen)))
  "Number of addressable character positions in ROW, independent of pixel size."
  (if (gethash row (screen-line-sizes screen))
      (max 1 (floor (screen-width screen) 2))
      (screen-width screen)))

(defun clamp-row-cursor (screen)
  (setf (screen-cursor-x screen)
        (min (screen-cursor-x screen) (1- (row-columns screen)))))

(defun repair-row (screen row)
  "Blank the wide characters an edit of ROW cut in half."
  (let ((start (* row (screen-width screen))))
    (repair-wide-cells (screen-cells screen) start (+ start (screen-width screen)))))

(defun designate-line-size (screen size)
  "Designate the current row, retaining physical cells hidden by double width."
  (let* ((row (screen-cursor-y screen)) (sizes (screen-line-sizes screen)))
    (if size (setf (gethash row sizes) size) (remhash row sizes))
    (clamp-row-cursor screen)
    (setf (screen-pending-wrap screen) nil (screen-dirty-p screen) t)))
(defun %copy-row (screen dst-row src-row)
  "Copy all cells from SRC-ROW to DST-ROW within SCREEN."
  (dotimes (col (screen-width screen))
    (setf (screen-cell screen col dst-row) (screen-cell screen col src-row)))
  (let* ((sizes (screen-line-sizes screen)) (size (gethash src-row sizes)))
    (if size (setf (gethash dst-row sizes) size) (remhash dst-row sizes))))

(defun %erase-cell (screen)
  "A blank cell carrying the current background colour (BCE, background colour
   erase).  Cells cleared by ED/EL/ECH, the blanks introduced by IL/DL/ICH/DCH,
   and lines exposed by scrolling take the current SGR background so a themed app
   that sets a background then clears renders that colour, not the default.  Only
   the background carries over; foreground and attributes reset to default."
  (make-cell :bg (screen-cur-bg screen)))

(defun %clear-row (screen row)
  "Fill every cell in ROW with a background-colour-erase blank (BCE)."
  (dotimes (col (screen-width screen))
    (setf (screen-cell screen col row) (%erase-cell screen)))
  (remhash row (screen-line-sizes screen)))

(defconstant +max-scrollback-lines+
  10000
  "Scrollback cap, in rows.")

(defun trim-scroll-history (screen)
  "Cap the scrollback buffer of SCREEN to +MAX-SCROLLBACK-LINES+.
   Called after every scroll-up."
  (let* ((cap +max-scrollback-lines+)
         (len (length (screen-scrollback screen))))
    (when (> len cap)
      (dolist (rows (list (screen-scrollback screen)
                          (screen-scrollback-wrapped screen)
                          (screen-scrollback-sizes screen)))
        (let ((tail (nthcdr (1- cap) rows)))
          (when tail (setf (cdr tail) nil))))
      (incf (screen-history-trimmed screen) (- len cap))
      (setf (screen-prompt-marks screen)
            (delete-if (lambda (m) (< m (screen-history-trimmed screen)))
                       (screen-prompt-marks screen))))))

(defun %push-row-to-scrollback (screen row)
  "Copy ROW of SCREEN into a new vector and prepend it to the scrollback list.
   Enforces the history cap via TRIM-SCROLL-HISTORY after the push.
   Used by SCROLL-UP-ONE and SCROLL-SCREEN-TO-HISTORY."
  (let* ((w (screen-width screen))
         (saved (make-array w)))
    (dotimes (col w) (setf (aref saved col) (screen-cell screen col row)))
    (push saved (screen-scrollback screen))
    (push (%line-wrapped-p screen row) (screen-scrollback-wrapped screen))
    (push (gethash row (screen-line-sizes screen)) (screen-scrollback-sizes screen))
    (trim-scroll-history screen)))

(defun scroll-screen-to-history (screen)
  "Push every visible row of SCREEN into the scrollback (so a full-screen clear keeps
   its content in history), then enforce the history cap.  No-op on the alternate
   screen, which has no scrollback.  Backs scroll-on-clear before an ED-2 erase.
   Rows are pushed top→bottom so the top row ends up oldest in the newest-first list."
  (unless (screen-alt-cells screen)
    (dotimes (row (screen-height screen))
      (%push-row-to-scrollback screen row))))

(defun scroll-up-one (screen)
  "Scroll the scroll region up one line; the displaced top row is pushed onto
   the scrollback buffer ONLY when the scroll region starts at the top of the
   screen (scroll-top = 0) and we are on the primary screen (not alt-screen).
   This is the correct scrollback rule: partial-region scrolling and
   alt-screen scrolling never add to the scrollback history.

   Scrollback cap note: the cap is enforced by trim-scroll-history which
   splices off the tail cons of the list, keeping the operation O(limit).
   The list is maintained newest-first so the tail is always the oldest entry."
  (let* ((top    (screen-scroll-top    screen))
         (bottom (screen-scroll-bottom screen)))
    (when (and (zerop top) (null (screen-alt-cells screen)))
      (%push-row-to-scrollback screen top))
    (loop for row from top below bottom
          do (%copy-row screen row (1+ row)))
    (%clear-row screen bottom)
    (%shift-line-wrapped-up screen top bottom)
    (clamp-row-cursor screen)
    (setf (screen-dirty-p screen) t)))

(defun clear-scrollback (screen)
  "Clear SCREEN's scrollback history; the visible grid is left intact.
   Backs the clear-history command: drops the accumulated scrollback while
   leaving the visible grid untouched."
  (incf (screen-history-trimmed screen) (length (screen-scrollback screen)))
  (setf (screen-scrollback screen) nil
        (screen-scrollback-wrapped screen) nil
        (screen-scrollback-sizes screen) nil
        (screen-prompt-marks screen) (delete-if
                                      (lambda (m)
                                        (< m (screen-history-trimmed screen)))
                                      (screen-prompt-marks screen))))

(defun trim-below-cursor (screen)
  "resize-pane -T: drop the rows below the cursor and pull rows out of the
   scrollback to refill the screen from the top, the surviving content shifts
   down so the cursor row becomes the bottom row, trimming all lines below the
   cursor position and pulling replacement lines out of the history.
   No-op when the cursor is already on the bottom row or on the alt screen
   (which has no history)."
  (unless (screen-alt-cells screen)
    (let* ((h    (screen-height screen))
           (w    (screen-width screen))
           (cy   (screen-cursor-y screen))
           (need (- h (1+ cy))))
      (when (plusp need)
        (loop for y from cy downto 0
              do (%copy-row screen (+ y need) y))
        (loop for y from (1- need) downto 0
              do (pop (screen-scrollback-wrapped screen))
                 (pop (screen-scrollback-sizes screen))
                 (let ((saved (pop (screen-scrollback screen))))
                   (if saved
                       (dotimes (col w)
                         (setf (screen-cell screen col y)
                               (if (< col (length saved))
                                   (aref saved col)
                                   (blank-cell))))
                       (%clear-row screen y))))
        (%clear-all-line-wrapped screen)
        (setf (screen-cursor-y screen) (1- h)
              (screen-dirty-p screen) t)))))

(defun scroll-down-one (screen)
  "Scroll the scroll region down one line; the new top line is cleared to blanks."
  (let ((top    (screen-scroll-top    screen))
        (bottom (screen-scroll-bottom screen)))
    (loop for row from bottom above top
          do (%copy-row screen row (1- row)))
    (%clear-row screen top)
    (%clear-all-line-wrapped screen)
    (clamp-row-cursor screen)
    (setf (screen-dirty-p screen) t)))

(defun decstbm (screen top bottom)
  "DECSTBM, set the vertical scroll region.
   TOP and BOTTOM are 0-based inclusive row indices.  After a valid set,
   home to column 0 and the top margin in origin mode, otherwise row 0."
  (let ((clamped-top (max 0 top))
        (clamped-bottom (min (1- (screen-height screen)) bottom)))
    (when (< clamped-top clamped-bottom)
      (setf (screen-scroll-top screen) clamped-top
            (screen-scroll-bottom screen) clamped-bottom)
      (set-cursor screen 0 (if (screen-origin-mode screen)
                               (screen-scroll-top screen)
                               0)))))
