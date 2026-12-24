(in-package #:nerimux/terminal/actions)

;;; Re-wrapping the primary screen when the window changes width.
;;;
;;; The scrollback, the grid and the rows hidden below it are one run of lines.
;;; Lines that wrapped onto each other make a paragraph, which is cut again at the
;;; new width. A paragraph has one track, a vector of cells, or two when it is the
;;; top and bottom halves of double-height text; both are cut at the same places
;;; and their rows stay in pairs.

(defparameter *wrap-padding-cell* (%wrap-padding-cell))

(defstruct paragraph
  "TAILS holds the blanks after the text of each track, which are never wrapped, and
   CONTINUED-P says that the last line wrapped onto one that stays apart.
   BREAKS holds the offsets at which the rows start, the first of them being line
   FIRST-LINE."
  (tracks nil :type list)
  (sizes nil :type list)
  (tails nil :type list)
  (continued-p nil)
  (breaks #(0) :type simple-vector)
  (first-line 0 :type fixnum))

(defstruct old-line
  "Where the text of a line went: it starts at OFFSET in track TRACK of PARAGRAPH.
   A line that wraps ends LIMIT cells later."
  paragraph (track 0 :type fixnum) (offset 0 :type fixnum) limit)

(defun %size-columns (size width)
  (if size (max 1 (floor width 2)) width))

(defun %line-columns (line)
  (%size-columns (text-line-size line) (length (text-line-cells line))))

(defun %vacant-cell-p (cell)
  "Whether CELL shows nothing but its background."
  (and (char= #\Space (cell-char cell))
       (= 1 (cell-width cell))
       (not (logtest +mark-occupied+ (cell-marks cell)))
       (null (cell-combining cell))
       (null (cell-image cell))))

(defun %wrap-padding-p (cell)
  (and (logtest +mark-wrap-padding+ (cell-marks cell)) (%vacant-cell-p cell)))

(defun %text-length (line)
  "The columns of LINE up to the blanks it ends with."
  (1+ (or (position-if-not #'%vacant-cell-p (text-line-cells line)
                           :end (%line-columns line) :from-end t)
          -1)))

(defun %blank-line-p (line)
  (and (not (text-line-wrapped-p line)) (zerop (%text-length line))))

(defun %empty-line-p (line)
  "Whether LINE is as a new screen has it."
  (and (null (text-line-size line))
       (%blank-line-p line)
       (every (lambda (cell) (= +default-color+ (cell-bg cell))) (text-line-cells line))))

;;; Joining

(defun %same-widths-p (line other)
  (loop for column below (min (%line-columns line) (%line-columns other))
        always (= (cell-width (aref (text-line-cells line) column))
                  (cell-width (aref (text-line-cells other) column)))))

(defun %double-height-pair-p (lines index end)
  "Whether two halves start at INDEX that can be cut at the same places."
  (and (< (1+ index) end)
       (eql #\3 (text-line-size (aref lines index)))
       (eql #\4 (text-line-size (aref lines (1+ index))))
       (not (text-line-wrapped-p (aref lines index)))
       (%same-widths-p (aref lines index) (aref lines (1+ index)))))

(defun %rigid-line-p (line)
  "Whether LINE holds a row of a text block more than one row high.  Such a line
   stays as it is, so that the rows of the block stay one above the other."
  (some (lambda (cell)
          (let ((part (cell-block cell)))
            (and part (> (text-block-scale (block-part-block part)) 1))))
        (text-line-cells line)))

(defun %row-continues-p (row next)
  "Whether NEXT holds more of the text of ROW, in the same size."
  (and (text-line-wrapped-p (car (last row)))
       (notany #'%rigid-line-p row)
       (notany #'%rigid-line-p next)
       (equal (mapcar #'text-line-size row) (mapcar #'text-line-size next))
       (notevery #'%blank-line-p next)))

(defun %paragraph-rows (lines start end)
  "The rows of the paragraph at START, each a list of one line or of a
   double-height pair."
  (let ((height (if (%double-height-pair-p lines start end) 2 1)))
    (flet ((row-at (index)
             (when (<= (+ index height) end)
               (coerce (subseq lines index (+ index height)) 'list))))
      (loop for index = (+ start height) then (+ index height)
            for row = (row-at start) then next
            for next = (row-at index)
            collect row
            while (and next (%row-continues-p row next)
                       (or (= height 1)
                           (%double-height-pair-p lines index end)))))))

(defun %unpadded-length (line)
  "The columns of LINE, which wraps, up to its wrap padding."
  (1+ (or (position-if-not #'%wrap-padding-p (text-line-cells line)
                           :end (%line-columns line) :from-end t)
          -1)))

(defun %starts-wide-p (line)
  (let ((cell (aref (text-line-cells line) 0)))
    (or (= 2 (cell-width cell)) (cell-block cell))))

(defun %row-length (row next)
  "How many cells of ROW belong to the text.  Padding does not, unless the wide
   character it made way for no longer starts the NEXT row."
  (cond ((and next (notany #'%starts-wide-p next))
         (reduce #'max row :key #'%line-columns))
        (t (reduce #'max row :key (lambda (line)
                                    (if (text-line-wrapped-p line)
                                        (%unpadded-length line)
                                        (%text-length line)))))))

(defun %join-track (rows lengths track)
  (let ((cells (make-array (reduce #'+ lengths) :initial-element *display-blank-cell*)))
    (loop with offset = 0
          for row in rows
          for line = (nth track row)
          for length in lengths
          do (replace cells (text-line-cells line)
                      :start1 offset :end2 (min length (%line-columns line)))
             (repair-wide-cells cells offset (+ offset length))
             (incf offset length))
    (nsubstitute-if *display-blank-cell* #'%wrap-padding-p cells)))

(defun %join-paragraph (rows)
  "The paragraph ROWS make, and the length of each of them in it."
  (let* ((lengths (loop for (row next) on rows collect (%row-length row next)))
         (length (car (last lengths)))
         (last (car (last rows)))
         (continued-p (text-line-wrapped-p (car (last last)))))
    (values (make-paragraph
             :tracks (loop for track below (length last)
                           collect (%join-track rows lengths track))
             :sizes (mapcar #'text-line-size last)
             :tails (mapcar (lambda (line)
                              (if continued-p
                                  (vector *wrap-padding-cell*)
                                  (let ((columns (%line-columns line)))
                                    (subseq (text-line-cells line) (min length columns) columns))))
                            last)
             :continued-p continued-p)
            lengths)))

;;; Cutting

(defun %without-wide-cells (cells)
  "CELLS for a line of one column, which cannot show a wide character."
  (map 'simple-vector (lambda (cell)
                        (if (= 1 (cell-width cell)) cell (make-cell :bg (cell-bg cell))))
       cells))

(defun %next-break (tracks start columns)
  "Where the row after the one at START starts."
  (loop for offset downfrom (+ start columns)
        while (and (> offset (1+ start))
                   (some (lambda (cells) (zerop (cell-width (aref cells offset)))) tracks))
        finally (return offset)))

(defun %break-paragraph (paragraph columns)
  "Choose where the rows of PARAGRAPH start, never inside a wide character."
  (when (= columns 1)
    (setf (paragraph-tracks paragraph)
          (mapcar #'%without-wide-cells (paragraph-tracks paragraph))))
  (let* ((tracks (paragraph-tracks paragraph))
         (length (length (first tracks)))
         (breaks (list 0)))
    (loop while (> (- length (first breaks)) columns)
          do (push (%next-break tracks (first breaks) columns) breaks))
    (setf (paragraph-breaks paragraph) (coerce (nreverse breaks) 'simple-vector))))

(defun %lay-tail (row tail start end)
  "Put TAIL in ROW from START to END, repeating its last cell when it is shorter."
  (replace row tail :start1 start :end1 end)
  (when (plusp (length tail))
    (fill row (aref tail (1- (length tail)))
          :start (min end (+ start (length tail))) :end end)))

(defun %paragraph-lines (paragraph width)
  "The rows of PARAGRAPH as lines WIDTH cells long."
  (loop with breaks = (paragraph-breaks paragraph)
        with length = (length (first (paragraph-tracks paragraph)))
        for index from 0 below (length breaks)
        for start = (aref breaks index)
        for last-p = (= (1+ index) (length breaks))
        for end = (if last-p length (aref breaks (1+ index)))
        nconc (loop for (cells . more) on (paragraph-tracks paragraph)
                    for size in (paragraph-sizes paragraph)
                    for tail in (paragraph-tails paragraph)
                    for row = (make-array width :initial-element *display-blank-cell*)
                    do (replace row cells :start2 start :end2 end)
                       (%lay-tail row (if last-p tail (vector *wrap-padding-cell*))
                                  (- end start) (%size-columns size width))
                    collect (%make-text-line
                             row size
                             (and (null more)
                                  (or (not last-p) (paragraph-continued-p paragraph)))))))

(defun %cut-line (line width)
  "LINE at WIDTH columns, losing what lies beyond them."
  (let ((cells (make-array width :initial-element *display-blank-cell*)))
    (replace cells (text-line-cells line))
    (repair-wide-cells cells 0 width)
    (%make-text-line cells (text-line-size line) (text-line-wrapped-p line))))

(defun %reflowed-lines (paragraph rows width)
  "The new lines of PARAGRAPH, which was ROWS.  A line that fits is kept as it is,
   and a rigid one is cut."
  (let ((line (first (first rows))))
    (cond ((and (null (rest rows)) (null (rest (first rows)))
                (null (text-line-size line))
                (<= (length (first (paragraph-tracks paragraph))) width)
                (= (length (text-line-cells line)) width))
           (list line))
          ((some #'%rigid-line-p (first rows))
           (mapcar (lambda (line) (%cut-line line width)) (first rows)))
          (t
           (%break-paragraph paragraph (%size-columns (first (paragraph-sizes paragraph)) width))
           (%paragraph-lines paragraph width)))))

(defun %repair-line-blocks (lines width)
  "Blank what is left in LINES, WIDTH columns long, of every text block that the
   new width cut or took apart."
  (repair-block-cells
   (lambda (column row)
     (and (< -1 column width) (< -1 row (length lines))
          (aref (text-line-cells (aref lines row)) column)))
   (lambda (column row cell)
     (setf (aref (text-line-cells (aref lines row)) column)
           (make-cell :bg (cell-bg cell))))
   0 (length lines) width))

(defun %reflow-lines (lines end width)
  "Wrap the first END of LINES again at WIDTH.  Return the new lines and a function
   from a line index and column to the new ones."
  (let ((new (make-array end :adjustable t :fill-pointer 0))
        (old (make-array end)))
    (loop with start = 0
          while (< start end)
          do (let* ((rows (%paragraph-rows lines start end))
                    (height (length (first rows))))
               (multiple-value-bind (paragraph lengths) (%join-paragraph rows)
                 (setf (paragraph-first-line paragraph) (length new))
                 (dolist (line (%reflowed-lines paragraph rows width))
                   (vector-push-extend line new))
                 (loop with offset = 0
                       for (length . more) on lengths
                       do (dotimes (track height)
                            (setf (aref old start)
                                  (make-old-line :paragraph paragraph :track track
                                                 :offset offset :limit (and more length)))
                            (incf start))
                          (incf offset length)))))
    (values new
            (lambda (line column)
              (cond ((minusp line) (values line column))
                    ((>= line end) (values (+ (length new) (- line end)) column))
                    (t (%new-place (aref old line) column)))))))

(defun %new-place (old-line column)
  (let* ((paragraph (old-line-paragraph old-line))
         (breaks (paragraph-breaks paragraph))
         (offset (+ (old-line-offset old-line)
                    (if (old-line-limit old-line)
                        (min column (old-line-limit old-line))
                        column)))
         (row (position offset breaks :test #'>= :from-end t)))
    (values (+ (paragraph-first-line paragraph)
               (* row (length (paragraph-tracks paragraph)))
               (old-line-track old-line))
            (- offset (aref breaks row)))))

;;; The screen as lines

(defun %primary-grid-lines (screen)
  "The grid of the primary screen, from where the alternate one put it aside if
   that is in view."
  (let* ((alternate-p (screen-alt-cells screen))
         (cells (or alternate-p (screen-cells screen)))
         (sizes (if alternate-p (screen-alt-line-sizes screen) (screen-line-sizes screen)))
         (wrapped (if alternate-p (screen-alt-wrapped-rows screen) (screen-wrapped-rows screen)))
         (width (screen-width screen)))
    (loop for row below (screen-height screen)
          collect (%make-text-line (subseq cells (* row width) (* (1+ row) width))
                                   (gethash row sizes)
                                   (and wrapped (gethash row wrapped) t)))))

(defun %primary-lines (screen)
  "Every line of the primary screen, from the oldest in the scrollback to the last
   one hidden below the grid."
  (concatenate 'simple-vector
               (nreverse (mapcar #'%make-text-line
                                 (screen-scrollback screen)
                                 (screen-scrollback-sizes screen)
                                 (screen-scrollback-wrapped screen)))
               (%primary-grid-lines screen)
               (screen-rows-below screen)))

(defun %install-scrollback (screen lines end)
  "Make the first END of LINES the scrollback."
  (let (cells sizes wrapped)
    (loop for index below end
          for line = (aref lines index)
          do (push (text-line-cells line) cells)
             (push (text-line-size line) sizes)
             (push (text-line-wrapped-p line) wrapped))
    (setf (screen-scrollback screen) cells
          (screen-scrollback-sizes screen) sizes
          (screen-scrollback-wrapped screen) wrapped)))

(defun %install-primary-grid (screen lines top)
  "Show LINES from TOP on in the primary grid and keep those that do not fit."
  (let* ((width (screen-width screen))
         (height (screen-height screen))
         (cells (%make-blank-cells (* width height)))
         (sizes (make-hash-table))
         (wrapped (make-hash-table)))
    (loop for row below height
          for index from top below (length lines)
          for line = (aref lines index)
          do (replace cells (text-line-cells line) :start1 (* row width))
             (when (text-line-size line)
               (setf (gethash row sizes) (text-line-size line)))
             (when (text-line-wrapped-p line)
               (setf (gethash row wrapped) t)))
    (setf (screen-rows-below screen)
          (when (< (+ top height) (length lines))
            (coerce (subseq lines (+ top height)) 'list)))
    (if (screen-alt-cells screen)
        (setf (screen-alt-cells screen) cells
              (screen-alt-line-sizes screen) sizes
              (screen-alt-wrapped-rows screen) wrapped)
        (setf (screen-cells screen) cells
              (screen-line-sizes screen) sizes
              (screen-wrapped-rows screen) wrapped))))

(defun %content-end (screen lines cursor-line)
  "The index after the last of LINES that holds anything or the cursor."
  (if (screen-rows-below screen)
      (length lines)
      (1+ (max cursor-line
               (or (position-if-not #'%empty-line-p lines :from-end t) 0)))))

(defun %grid-top (old-top full-p cursor-line count height)
  "The line to show in the first row.  A grid that was in use down to its last row
   stays so; otherwise its first line stays, unless the text now needs the room.
   The cursor is always shown."
  (min cursor-line
       (max (if full-p 0 old-top) (- count height))))

(defun %place-primary-cursor (screen row column after-text-p)
  "Put the cursor, of the primary screen, at COLUMN of ROW.  Right after text that
   ends in the last column it waits there to wrap."
  (let* ((alternate-p (and (screen-alt-cells screen) t))
         (sizes (if alternate-p (screen-alt-line-sizes screen) (screen-line-sizes screen)))
         (columns (%size-columns (gethash row sizes) (screen-width screen)))
         (x (min column (1- columns))))
    (if alternate-p
        (setf (screen-alt-cursor-x screen) x
              (screen-alt-cursor-y screen) row)
        (setf (screen-cursor-x screen) x
              (screen-cursor-y screen) row
              (screen-pending-wrap screen) (and after-text-p (= column columns)
                                                (screen-autowrap screen))))))

(defun %move-saved-cursor (screen place)
  "Move the cursor saved in the primary screen.  PLACE gives the new column and row
   of a cell of its old grid."
  (let ((saved (screen-saved-cursor screen)))
    (when saved
      (multiple-value-bind (x y) (funcall place (first saved) (second saved))
        (setf (screen-saved-cursor screen) (list* x y (cddr saved)))))))

(defun %occupied-before-p (cells column)
  (and (<= 1 column (length cells))
       (not (%vacant-cell-p (aref cells (1- column))))))

(defun reflow-screen (screen width height)
  "Resize SCREEN to WIDTH by HEIGHT, wrapping the lines of the primary screen and of
   the scrollback again.  The cursor stays on its character.  Rows below it that no
   longer fit are kept aside until the application writes again.  The alternate
   screen keeps its top left part.

   Return a function from the number and a column of a line, as in
   SCREEN-TEXT-LINE, to where that text is now."
  (let* ((alternate-p (and (screen-alt-cells screen) t))
         (lines (%primary-lines screen))
         (first-number (screen-history-trimmed screen))
         (old-top (length (screen-scrollback screen)))
         (old-height (screen-height screen))
         (cursor-x (if alternate-p (screen-alt-cursor-x screen) (screen-cursor-x screen)))
         (cursor-y (if alternate-p (screen-alt-cursor-y screen) (screen-cursor-y screen)))
         (after-text-p (or (and (not alternate-p) (screen-pending-wrap screen))
                           (%occupied-before-p
                            (text-line-cells (aref lines (+ old-top cursor-y))) cursor-x)))
         (cursor-line (+ old-top cursor-y))
         (saved (screen-saved-cursor screen))
         ;; One slot serves both screens.  In the alternate one it is this screen's
         ;; if it still holds what entering saved.
         (own-saved-p (and saved (or (not alternate-p)
                                     (and (= (first saved) cursor-x)
                                          (= (second saved) cursor-y)))))
         (end (%content-end screen lines cursor-line)))
    (multiple-value-bind (new move) (%reflow-lines lines end width)
      (when (screen-text-blocks-used screen)
        (%repair-line-blocks new width))
      (multiple-value-bind (new-cursor-line new-cursor-x)
          (funcall move cursor-line
                   (if (and (not alternate-p) (screen-pending-wrap screen))
                       (1+ cursor-x)
                       cursor-x))
        (let ((top (%grid-top (funcall move old-top 0)
                              (>= end (+ old-top old-height))
                              new-cursor-line (length new) height)))
          (screen-resize screen width height)
          (%install-scrollback screen new top)
          (%install-primary-grid screen new top)
          (note-text-blocks screen)
          (%place-primary-cursor screen (- new-cursor-line top) new-cursor-x after-text-p)
          (when own-saved-p
            (%move-saved-cursor screen
                                (lambda (x y)
                                  (multiple-value-bind (line column) (funcall move (+ old-top y) x)
                                    (values (min column (1- width))
                                            (clamp (- line top) 0 (1- height)))))))
          (setf (screen-prompt-marks screen)
                (remove-duplicates
                 (mapcar (lambda (mark)
                           (+ first-number (values (funcall move (- mark first-number) 0))))
                         (screen-prompt-marks screen))))
          (trim-scroll-history screen)
          (if alternate-p
              (lambda (number column) (values (+ number (- top old-top)) column))
              (lambda (number column)
                (multiple-value-bind (line column) (funcall move (- number first-number) column)
                  (values (+ first-number line) column)))))))))

(defun resize-screen-window (screen width height)
  "Give SCREEN the size its window changed to.  Return what REFLOW-SCREEN does if
   the text was wrapped again, and otherwise NIL."
  (cond ((and (= width (screen-width screen)) (= height (screen-height screen))) nil)
        ((profile-reflow-on-resize (screen-profile screen))
         (reflow-screen screen width height))
        (t (screen-resize screen width height) nil)))
