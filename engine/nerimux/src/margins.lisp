(in-package #:nerimux/terminal/actions)

(declaim (inline row-columns))

(defun row-columns (screen &optional (row (screen-cursor-y screen)))
  "Number of addressable character positions in ROW, independent of pixel size."
  (declare (type screen screen))
  (if (and (not (plain-lines-p screen)) (gethash row (screen-line-sizes screen)))
      (max 1 (floor (screen-width screen) 2))
      (screen-width screen)))

(declaim (inline clamp-row-cursor))

(defun clamp-row-cursor (screen)
  (declare (type screen screen))
  (setf (screen-cursor-x screen)
        (min (screen-cursor-x screen) (1- (row-columns screen)))))

(declaim (inline right-margin full-width-margins-p column-in-margins-p leftmost-column rightmost-column))

(defun right-margin (screen &optional (row (screen-cursor-y screen)))
  "The last column of ROW inside the left and right margins."
  (declare (type screen screen))
  (min (screen-right-margin screen) (1- (row-columns screen row))))

(defun full-width-margins-p (screen)
  (declare (type screen screen))
  (and (zerop (screen-left-margin screen))
       (= (screen-right-margin screen) (1- (screen-width screen)))))

(defun column-in-margins-p (screen &optional (column (screen-cursor-x screen)))
  (declare (type screen screen))
  (<= (screen-left-margin screen) column (right-margin screen)))

(defun row-in-margins-p (screen &optional (row (screen-cursor-y screen)))
  (declare (type screen screen))
  (<= (screen-scroll-top screen) row (screen-scroll-bottom screen)))

(defun cursor-in-margins-p (screen)
  "Whether the cursor is inside all four margins.  The editing and scrolling
   functions that the margins confine do nothing from outside them."
  (declare (type screen screen))
  (and (row-in-margins-p screen) (column-in-margins-p screen)))

(defun leftmost-column (screen &optional (column (screen-cursor-x screen)))
  "How far left a cursor at COLUMN may move: to the left margin, or to the edge
   of the page when it is already left of that margin."
  (declare (type screen screen))
  (if (< column (screen-left-margin screen)) 0 (screen-left-margin screen)))

(defun rightmost-column (screen &optional (column (screen-cursor-x screen)))
  "How far right a cursor at COLUMN may move or write: to the right margin, or to
   the edge of the page when it is already right of that margin."
  (declare (type screen screen))
  (if (> column (right-margin screen))
      (1- (row-columns screen))
      (right-margin screen)))

(defun origin-column (screen)
  (if (screen-origin-mode screen) (screen-left-margin screen) 0))

(defun origin-row (screen)
  (if (screen-origin-mode screen) (screen-scroll-top screen) 0))

(declaim (inline addressed-column addressed-row))

(defun addressed-column (screen column)
  "The column that the 0-based cursor address COLUMN names.  In origin mode it
   counts from the left margin and cannot pass the right one."
  (if (screen-origin-mode screen)
      (min (+ (screen-left-margin screen) column) (screen-right-margin screen))
      column))

(defun addressed-row (screen row)
  "The row that the 0-based cursor address ROW names.  In origin mode it counts
   from the top margin and cannot pass the bottom one."
  (if (screen-origin-mode screen)
      (min (+ (screen-scroll-top screen) row) (screen-scroll-bottom screen))
      row))

(defun home-cursor (screen)
  "Move the cursor to the origin: the top left of the margins in origin mode,
   and of the page otherwise."
  (set-cursor screen (origin-column screen) (origin-row screen)))

(defun set-left-right-margin-mode (screen on-p)
  "DECLRMM.  Setting it makes every line single width, as lines of other sizes
   cannot have side margins; resetting it removes the margins."
  (setf (screen-left-right-margin-mode screen) on-p
        (screen-dirty-p screen) t)
  (if on-p
      (clrhash (screen-line-sizes screen))
      (reset-left-right-margins screen)))

(defun decslrm (screen left right)
  "DECSLRM, CSI Pl ; Pr s: set the margins to the 1-based columns LEFT and RIGHT,
   where 0 stands for the edge of the page, and home the cursor.  Margins that do
   not leave two columns are ignored.  The profile says whether a right margin
   beyond the page is its last column or makes the request invalid."
  (let* ((columns (screen-width screen))
         (valid-p (or (<= right columns)
                      (eq (profile-margin-beyond-page (screen-profile screen)) :last-column)))
         (left (min columns (max 1 left)))
         (right (if (zerop right) columns (min right columns))))
    (when (and valid-p (< left right))
      (setf (screen-left-margin screen) (1- left)
            (screen-set-right-margin screen) (unless (= right columns) (1- right)))
      (home-cursor screen))))
