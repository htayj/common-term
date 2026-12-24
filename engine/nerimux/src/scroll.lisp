(in-package #:nerimux/terminal/actions)

(defun repair-row (screen row)
  "Blank the wide characters an edit of ROW cut in half."
  (repair-wide-cells (screen-row screen row) 0 (screen-width screen)))

(defun designate-line-size (screen size)
  "Designate the current row, retaining physical cells hidden by double width."
  (unless (screen-left-right-margin-mode screen)
    (let* ((row (screen-cursor-y screen)) (sizes (screen-line-sizes screen)))
      (if size (setf (gethash row sizes) size) (remhash row sizes))
      (clamp-row-cursor screen)
      (setf (screen-pending-wrap screen) nil (screen-dirty-p screen) t))))

(declaim (inline %whole-row-p))

(defun %whole-row-p (screen left right)
  (declare (type screen screen) (type fixnum left right))
  (and (zerop left) (= right (1- (screen-width screen)))))

(defun %copy-row (screen dst-row src-row
                  &optional (left 0) (right (1- (screen-width screen))))
  "Copy the cells of SRC-ROW from LEFT to RIGHT to DST-ROW, and with a whole row
   its line size."
  (loop for col from left to right
        do (setf (screen-cell screen col dst-row) (screen-cell screen col src-row)))
  (when (%whole-row-p screen left right)
    (let* ((sizes (screen-line-sizes screen)) (size (gethash src-row sizes)))
      (if size (setf (gethash dst-row sizes) size) (remhash dst-row sizes)))))

(defun %erase-cell (screen)
  "A blank cell carrying the current background colour (BCE, background colour
   erase).  Cells cleared by ED/EL/ECH, the blanks introduced by IL/DL/ICH/DCH,
   and lines exposed by scrolling take the current SGR background so a themed app
   that sets a background then clears renders that colour, not the default.  Only
   the background carries over; foreground and attributes reset to default."
  (make-cell :bg (screen-cur-bg screen) :marks (screen-bidi-marks screen)))

(declaim (inline %row-blank))

(defun %row-blank (screen)
  "A cell as %ERASE-CELL makes it, for filling rows with.  It is shared between
   positions, so it must not be changed."
  (declare (type screen screen))
  (let ((blank (screen-row-blank screen)))
    (if (and blank
             (= (cell-bg blank) (screen-cur-bg screen))
             (= (cell-marks blank) (screen-bidi-marks screen)))
        blank
        (setf (screen-row-blank screen) (%erase-cell screen)))))

(defun %clear-row (screen row &optional (left 0) (right (1- (screen-width screen))))
  "Fill the cells of ROW from LEFT to RIGHT with background-colour-erase blanks
   (BCE).  A whole row becomes single width."
  (declare (type screen screen) (type fixnum row left right))
  (fill (screen-row screen row) (%row-blank screen) :start left :end (1+ right))
  (when (and (%whole-row-p screen left right)
             (not (plain-lines-p screen)))
    (remhash row (screen-line-sizes screen))))

(defun %move-line-sizes (screen top bottom count)
  "Make the line sizes of the rows TOP to BOTTOM follow a move up by COUNT rows, or
   down by a negative COUNT."
  (declare (type screen screen) (type fixnum top bottom count))
  (let ((sizes (screen-line-sizes screen)))
    (unless (plain-lines-p screen)
      (flet ((move (dst-row src-row)
               (let ((size (gethash src-row sizes)))
                 (if size (setf (gethash dst-row sizes) size) (remhash dst-row sizes)))))
        (if (plusp count)
            (loop for row from top to (- bottom count) do (move row (+ row count)))
            (loop for row from bottom downto (- top count) do (move row (+ row count))))))))

(defun %shift-rows (screen top bottom count)
  "Move the rows TOP to BOTTOM up by COUNT rows, or down by a negative COUNT,
   without moving a cell.  The rows that leave at one end come back at the other."
  (declare (type screen screen) (type fixnum top bottom count))
  (let ((distance (abs count)))
    (cond ((and (zerop top) (= bottom (1- (screen-height screen))))
           (rotate-rows screen count))
          ((plusp count)
           (let ((leaving (loop for row from top below (+ top distance)
                                collect (screen-row screen row))))
             (loop for row from top to (- bottom distance)
                   do (setf (screen-row screen row) (screen-row screen (+ row distance))))
             (loop for row from (- bottom distance -1) to bottom
                   do (setf (screen-row screen row) (pop leaving)))))
          (t
           (let ((leaving (loop for row from (- bottom distance -1) to bottom
                                collect (screen-row screen row))))
             (loop for row from bottom downto (+ top distance)
                   do (setf (screen-row screen row) (screen-row screen (- row distance))))
             (loop for row from top to (+ top distance -1)
                   do (setf (screen-row screen row) (pop leaving))))))))

(defun %scroll-rows (screen top bottom count)
  "Move what lies between the left and right margins on the rows TOP to BOTTOM up
   by COUNT rows, or down by a negative COUNT, and blank the rows left behind.  A
   wide character cut by a margin is blanked."
  (declare (type screen screen) (type fixnum top bottom count))
  (let ((left (screen-left-margin screen))
        (right (screen-right-margin screen))
        (distance (min (abs count) (- bottom top -1))))
    (cond ((%whole-row-p screen left right)
           (let ((shift (if (plusp count) distance (- distance))))
             (%move-line-sizes screen top bottom shift)
             (%shift-rows screen top bottom shift)
             (if (plusp count)
                 (loop for row from (- bottom distance -1) to bottom
                       do (%clear-row screen row))
                 (loop for row from top to (+ top distance -1)
                       do (%clear-row screen row)))))
          ((plusp count)
           (loop for row from top to (- bottom distance)
                 do (%copy-row screen row (+ row distance) left right))
           (loop for row from (- bottom distance -1) to bottom
                 do (%clear-row screen row left right)))
          (t
           (loop for row from bottom downto (+ top distance)
                 do (%copy-row screen row (- row distance) left right))
           (loop for row from top to (+ top distance -1)
                 do (%clear-row screen row left right))))
    (unless (full-width-margins-p screen)
      (loop for row from top to bottom
            do (repair-row screen row)))
    (repair-text-blocks screen)
    (screen-mark-rows-dirty screen)))

(defun shift-wrapped-lines (screen top bottom count)
  "Make the wrap flags follow what %SCROLL-ROWS moved.  Rows moved in part, between
   side margins, no longer continue one another."
  (if (full-width-margins-p screen)
      (%shift-line-wrapped screen top bottom count)
      (loop for row from top to bottom do (%clear-line-wrapped screen row)))
  (%end-line-above screen top))

(defconstant +max-scrollback-lines+
  (nerimux/terminal/profile:profile-setting-default :scrollback-lines)
  "Scrollback cap, in rows, unless the profile sets another.")

(declaim (inline trim-scroll-history))

(defun trim-scroll-history (screen)
  "Cap the scrollback buffer of SCREEN to its profile's SCROLLBACK-LINES.
   Called after every scroll-up."
  (declare (type screen screen))
  (let* ((lines (nerimux/terminal/profile::profile-scrollback-lines (screen-profile screen)))
         (cap (if (typep lines 'fixnum) lines most-positive-fixnum))
         (history (screen-history screen))
         (len (history-count history)))
    (declare (type fixnum cap len))
    (cond ((<= len cap))
          ((zerop cap)
           (setf (screen-spare-line screen) (history-line history 0))
           (clear-scrollback screen))
          (t
           (let ((excess (- len cap))
                 (trimmed (screen-history-trimmed screen)))
             (declare (type fixnum excess))
             (loop repeat excess
                   do (setf (screen-spare-line screen) (history-drop-oldest history)))
             ;; The count is a fixnum in any session that ends; adding to one needs no call.
             (setf (screen-history-trimmed screen)
                   (if (typep trimmed 'fixnum)
                       (+ (the fixnum trimmed) excess)
                       (+ trimmed excess))))))))

(defun %push-row-to-scrollback (screen row)
  "Copy ROW of SCREEN and make the copy the newest line of the scrollback.
   Enforces the history cap via TRIM-SCROLL-HISTORY after the push.
   Used by SCROLL-SCREEN-TO-HISTORY."
  (declare (type screen screen) (type fixnum row))
  (let ((saved (copy-seq (screen-row screen row))))
    (history-push (screen-history screen) saved
                  (and (not (plain-lines-p screen))
                       (gethash row (screen-line-sizes screen)))
                  (%line-wrapped-p screen row))
    (trim-scroll-history screen)))

(defun %move-row-to-scrollback (screen row)
  "Make ROW of SCREEN the newest line of the scrollback and enforce the history cap.
   The row keeps no cells of its own: it gets the vector of a line the scrollback
   has dropped, or a new one, and is to be cleared."
  (declare (type screen screen) (type fixnum row))
  (let ((cells (screen-row screen row))
        (width (screen-width screen)))
    (history-push (screen-history screen) cells
                  (and (not (plain-lines-p screen))
                       (gethash row (screen-line-sizes screen)))
                  (%line-wrapped-p screen row))
    (trim-scroll-history screen)
    (let ((spare (screen-spare-line screen)))
      (setf (screen-spare-line screen) nil
            (screen-row screen row)
            (if (and spare (= (length spare) width))
                spare
                (make-array width :initial-element (%row-blank screen)))))))

(defun scroll-screen-to-history (screen)
  "Push every visible row of SCREEN into the scrollback (so a full-screen clear keeps
   its content in history), then enforce the history cap.  No-op on the alternate
   screen, which has no scrollback.  Backs scroll-on-clear before an ED-2 erase.
   Rows are pushed top→bottom so the top row ends up oldest."
  (unless (screen-alt-cells screen)
    (dotimes (row (screen-height screen))
      (%push-row-to-scrollback screen row))))

(declaim (inline %scroll-screen-up-one))

(defun %scroll-screen-up-one (screen)
  "SCROLL-UP-ONE for margins at the edges of the screen, single-width lines and no
   text blocks: the whole screen moves up, and all its rows stay as they are."
  (declare (type screen screen))
  (let ((bottom (1- (screen-height screen)))
        (width (screen-width screen)))
    (unless (screen-alt-cells screen)
      (let ((history (screen-history screen))
            (cells (screen-row screen 0)))
        (history-push history cells nil (%line-wrapped-p screen 0))
        (trim-scroll-history screen)
        (let ((spare (screen-spare-line screen)))
          (setf (screen-spare-line screen) nil
                (screen-row screen 0)
                (if (and spare (= (length spare) width))
                    spare
                    (make-array width :initial-element (%row-blank screen)))))))
    (let ((base (1+ (screen-row-base screen))))
      (setf (screen-row-base screen) (if (>= base (length (screen-rows screen))) 0 base)))
    (fill (screen-row screen bottom) (%row-blank screen))
    (screen-mark-rows-dirty screen)
    (%shift-line-wrapped-up screen 0 bottom)
    (setf (screen-cursor-x screen) (min (screen-cursor-x screen) (1- width)))))

(defun scroll-up-one (screen)
  "Scroll the scroll region up one line; the displaced top row is pushed onto
   the scrollback buffer ONLY when the scroll region starts at the top of the
   screen (scroll-top = 0), spans the full width, and we are on the primary
   screen (not alt-screen).
   This is the correct scrollback rule: partial-region scrolling and
   alt-screen scrolling never add to the scrollback history.

   The cap is enforced by trim-scroll-history, which drops the oldest lines."
  (declare (type screen screen))
  (let* ((top    (screen-scroll-top    screen))
         (bottom (screen-scroll-bottom screen)))
    (when (and (zerop top) (= bottom (1- (screen-height screen)))
               (full-width-margins-p screen)
               (not (screen-text-blocks-near screen))
               (plain-lines-p screen))
      (return-from scroll-up-one (%scroll-screen-up-one screen)))
    (when (and (zerop top) (null (screen-alt-cells screen))
               (full-width-margins-p screen))
      (%move-row-to-scrollback screen top))
    (%scroll-rows screen top bottom 1)
    (%shift-line-wrapped-up screen top bottom)
    (when (and (full-width-margins-p screen) (or (plusp top) (screen-alt-cells screen)))
      (%end-line-above screen top))
    (clamp-row-cursor screen)))

(defun clear-scrollback (screen)
  "Clear SCREEN's scrollback history; the visible grid is left intact.
   Backs the clear-history command: drops the accumulated scrollback while
   leaving the visible grid untouched."
  (incf (screen-history-trimmed screen) (history-count (screen-history screen)))
  (history-clear (screen-history screen))
  (repair-text-blocks screen))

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
              do (let ((saved (history-pop (screen-history screen))))
                   (if saved
                       (dotimes (col w)
                         (setf (screen-cell screen col y)
                               (if (< col (length saved))
                                   (aref saved col)
                                   (blank-cell))))
                       (%clear-row screen y))))
        (%clear-all-line-wrapped screen)
        (note-text-blocks screen)
        (repair-text-blocks screen)
        (setf (screen-cursor-y screen) (1- h)
              (screen-dirty-p screen) t)))))

(defun scroll-down-one (screen)
  "Scroll the scroll region down one line; the new top line is cleared to blanks."
  (let ((top    (screen-scroll-top    screen))
        (bottom (screen-scroll-bottom screen)))
    (%scroll-rows screen top bottom -1)
    (shift-wrapped-lines screen top bottom -1)
    (clamp-row-cursor screen)))

(defun decstbm (screen top bottom)
  "DECSTBM, set the vertical scroll region.
   TOP and BOTTOM are 0-based inclusive row indices.  After a valid set,
   home to the top left of the margins in origin mode, otherwise of the page."
  (let ((clamped-top (max 0 top))
        (clamped-bottom (min (1- (screen-height screen)) bottom)))
    (when (< clamped-top clamped-bottom)
      (setf (screen-scroll-top screen) clamped-top
            (screen-scroll-bottom screen) clamped-bottom)
      (home-cursor screen))))

(defun change-profile (screen profile)
  "Put PROFILE in force on SCREEN while it runs.  What the application has chosen
   since the last reset stays, and so do the terminal SCREEN claims to be and its
   highest level, which the application has already asked about."
  (let* ((old (screen-profile screen))
         (new (make-profile profile :terminal-id (profile-setting old :terminal-id)
                                    :operating-level (profile-setting old :operating-level))))
    (setf (screen-profile screen) new)
    (when (= (screen-cursor-shape screen) (default-cursor-style old))
      (setf (screen-cursor-shape screen) (default-cursor-style new)))
    (when (eq (screen-alternate-scroll screen) (profile-setting old :alternate-scroll))
      (setf (screen-alternate-scroll screen) (profile-setting new :alternate-scroll)))
    (trim-scroll-history screen)
    (setf (screen-dirty-p screen) t)))
