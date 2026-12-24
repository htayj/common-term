(in-package #:nerimux/terminal/actions)

(declaim (inline %mark-dirty))

(defun %mark-dirty (screen)
  (screen-mark-rows-dirty screen))

(defun %advance-cursor (screen count)
  "Advance by COUNT columns, preserving VT100 deferred-wrap semantics."
  (let ((next-x (+ (screen-cursor-x screen) count))
        (last (rightmost-column screen)))
    (cond
      ((<= next-x last)
       (setf (screen-cursor-x screen) next-x))
      ((screen-autowrap screen)
       (setf (screen-cursor-x screen) last
             (screen-pending-wrap screen) t))
      (t
       (setf (screen-cursor-x screen) last)))))

(declaim (inline take-zone-marks))

(defun take-zone-marks (screen)
  "The OSC 133 marks for the character being written.  Only the first one of a zone
   carries +MARK-ZONE-START+."
  (let ((marks (screen-zone-marks screen)))
    (when (logtest +mark-zone-start+ marks)
      (setf (screen-zone-marks screen) (logand +mark-output+ marks)))
    marks))

(declaim (inline note-protection-written))

(defun note-protection-written (screen)
  "Record that a cell is being made with the protection in force."
  (unless (zerop (screen-cur-protection screen))
    (setf (screen-protection-written screen)
          (logior (screen-protection-written screen) (screen-cur-protection screen)))))

(defun %pen-cell (screen ch width &optional glyph)
  "A cell showing CH, drawn as GLYPH if given, over WIDTH columns in the current pen."
  (note-protection-written screen)
  (make-cell :char ch
             :glyph glyph
             :fg (screen-cur-fg screen)
             :bg (screen-cur-bg screen)
             :attrs (screen-cur-attrs screen)
             :attrs2 (screen-cur-attrs2 screen)
             :ul-color (screen-cur-ul-color screen)
             :hyperlink (screen-current-hyperlink screen)
             :width width
             :marks (logior +mark-occupied+ (screen-cur-protection screen)
                            (screen-bidi-marks screen) (take-zone-marks screen))))

(defun %blank-half (screen x y)
  "Blank the half of a wide character at X,Y, keeping its background."
  (setf (screen-cell screen x y)
        (make-cell :bg (cell-bg (screen-cell screen x y)))))

(defun %place-cell (screen x y cell)
  "Store CELL and its continuation at X,Y.  A wide character that loses one half
   to it loses the other half as well, even where a line of double width hides it."
  (let* ((last (min (1- (row-columns screen y)) (+ x (cell-width cell) -1)))
         (block-p (loop for column from x to last
                        thereis (cell-block (screen-cell screen column y)))))
    (when (and (plusp x) (wide-tail-p (screen-cell screen x y)))
      (%blank-half screen (1- x) y))
    (when (and (< (1+ last) (screen-width screen))
               (wide-tail-p (screen-cell screen (1+ last) y)))
      (%blank-half screen (1+ last) y))
    (setf (screen-cell screen x y) cell)
    (when (< x last)
      (let ((continuation (copy-cell cell)))
        (setf (cell-char continuation) #\Space
              (cell-combining continuation) nil
              (cell-glyph continuation) nil
              (cell-width continuation) 0
              (screen-cell screen last y) continuation)))
    (when block-p (repair-text-blocks screen))
    (%mark-dirty screen)))

(defun %note-cluster-position (screen cell x y)
  "Remember that the cluster being written is CELL at X,Y and ends at the cursor."
  (let ((cluster (screen-cluster screen)))
    (setf (cluster-cell cluster) cell
          (cluster-column cluster) x
          (cluster-row cluster) y
          (cluster-end-column cluster) (screen-cursor-x screen)
          (cluster-end-pending-wrap cluster) (screen-pending-wrap screen))))

(defun %write-cluster-cell (screen x cell)
  "Place CELL at column X of the cursor row and leave the cursor after it.  A line
   whose last character is replaced continues on the next only if it wraps again.
   On a line with no room for two columns CELL gets one."
  (let ((y (screen-cursor-y screen)))
    (when (> (+ x (cell-width cell)) (row-columns screen y))
      (setf (cell-width cell) 1))
    (%place-cell screen x y cell)
    (when (>= (+ x (cell-width cell) -1) (rightmost-column screen x))
      (%clear-line-wrapped screen y))
    (setf (screen-cursor-x screen) x
          (screen-pending-wrap screen) nil)
    (%advance-cursor screen (cell-width cell))
    (%note-cluster-position screen cell x y)))

(defun %open-cluster-p (screen)
  "True when the cluster last written is still in the grid with the cursor right
   after it, so that the next character may join it."
  (let* ((cluster (screen-cluster screen))
         (cell (cluster-cell cluster)))
    (and cell
         (= (cluster-row cluster) (screen-cursor-y screen))
         (= (cluster-end-column cluster) (screen-cursor-x screen))
         (eq (cluster-end-pending-wrap cluster) (screen-pending-wrap screen))
         (< (cluster-column cluster) (row-columns screen))
         (eq cell (screen-cell screen (cluster-column cluster) (cluster-row cluster))))))

(defun %wrap-line (screen)
  "Continue writing at the left margin of the next line.  As in xterm the line
   feed comes first, so that a wrap from outside the margins does not scroll."
  (%mark-line-wrapped screen (screen-cursor-y screen))
  (setf (screen-pending-wrap screen) nil)
  (cursor-down/scroll screen)
  (setf (screen-cursor-x screen) (screen-left-margin screen)))

(defun %wrap-padding-cell ()
  (make-cell :marks +mark-wrap-padding+))

(defun %widen-cluster (screen cell x)
  "Replace the one-column cluster at X by CELL over two columns, moving it to the
   next line when it no longer fits.  Without autowrap it stays one column wide."
  (cond ((< x (rightmost-column screen x))
         (when (screen-insert-mode screen)
           (insert-chars screen 1))
         (setf (cell-width cell) 2)
         (%write-cluster-cell screen x cell))
        ((and (screen-autowrap screen) (> x (leftmost-column screen x)))
         (%place-cell screen x (screen-cursor-y screen) (%wrap-padding-cell))
         (%wrap-line screen)
         (when (screen-insert-mode screen)
           (insert-chars screen 2))
         (setf (cell-width cell) 2)
         (%write-cluster-cell screen (screen-cursor-x screen) cell))
        (t (%replace-cluster-cell screen cell x))))

(defun %narrow-cluster (screen cell x)
  "Replace the two-column cluster at X by CELL over one column."
  (setf (cell-width cell) 1)
  (%write-cluster-cell screen x cell)
  (when (and (screen-insert-mode screen) (< (1+ x) (row-columns screen)))
    (delete-chars screen 1)))

(defun %replace-cluster-cell (screen cell x)
  (let ((y (screen-cursor-y screen)))
    (setf (screen-cell screen x y) cell)
    (%mark-dirty screen)
    (%note-cluster-position screen cell x y)))

(defun %cell-with-combining (cell ch)
  (let ((copy (copy-cell cell)))
    (setf (cell-combining copy) (append (cell-combining cell) (list ch)))
    copy))

(defun %join-open-cluster (screen ch)
  "Add CH to the cluster being written when the width policy joins them.
   Returns true when it did."
  (when (and (%open-cluster-p screen) (not (%control-char-p ch)))
    (let* ((cluster (screen-cluster screen))
           (old-width (cell-width (cluster-cell cluster)))
           (new-width (joined-width cluster ch old-width
                                    (screen-grapheme-clusters screen))))
      (when new-width
        (let ((cell (%cell-with-combining (cluster-cell cluster) ch))
              (x (cluster-column cluster)))
          (cond ((< old-width new-width) (%widen-cluster screen cell x))
                ((> old-width new-width) (%narrow-cluster screen cell x))
                (t (%replace-cluster-cell screen cell x))))
        (join-cluster cluster ch)
        t))))

(defun %combining-target-x (screen)
  "Return the lead-cell column to which a combining mark belongs."
  (let ((x (screen-cursor-x screen)))
    (cond
      ((zerop x) 0)
      ((screen-pending-wrap screen)
       (if (wide-tail-p (screen-cell screen x (screen-cursor-y screen)))
           (1- x)
           x))
      ((and (> x 1)
            (wide-tail-p (screen-cell screen (1- x) (screen-cursor-y screen))))
       (- x 2))
      (t (1- x)))))

(defun %append-combining-char (screen ch)
  "Append CH, which joins no cluster being written, to the cell before the cursor
   without advancing the cursor."
  (let ((x (%combining-target-x screen))
        (y (screen-cursor-y screen)))
    (if (cell-block (screen-cell screen x y))
        (%append-to-text-block screen x y ch)
        (setf (screen-cell screen x y) (%cell-with-combining (screen-cell screen x y) ch)))
    (end-cluster (screen-cluster screen))
    (%mark-dirty screen)))

(defun %make-room-for-wide-cell (screen)
  "Bring the cursor to a column where two columns fit before the right margin:
   the next line with autowrap, and otherwise the last two columns of this one."
  (let ((last (rightmost-column screen)))
    (when (>= (screen-cursor-x screen) last)
      (cond ((screen-autowrap screen)
             (%place-cell screen (screen-cursor-x screen) (screen-cursor-y screen)
                          (%wrap-padding-cell))
             (%wrap-line screen))
            (t (setf (screen-cursor-x screen) (max 0 (1- last))))))))

(defun %write-new-cluster (screen ch &optional glyph)
  "Write CH, drawn as GLYPH if given, at the cursor as the start of a cluster and
   advance past it."
  (let ((width (if (= (char-width ch) 2) 2 1)))
    (%skip-text-block-rows screen width)
    (when (= width 2)
      (%make-room-for-wide-cell screen))
    (when (screen-insert-mode screen)
      (insert-chars screen width))
    (begin-cluster (screen-cluster screen) ch)
    (%write-cluster-cell screen (screen-cursor-x screen) (%pen-cell screen ch width glyph))))
