(in-package #:nerimux/terminal/actions)

(defconstant +tab-width+
  8
  "Standard terminal tab column interval: tab stops every 8 columns by default.")

(declaim (inline %cancel-wrap))

(defun %cancel-wrap (screen)
  "Cancel any pending (deferred) wrap.  Called by every explicit cursor movement:
   moving the cursor discards the VT100 last-column flag, so a subsequent write
   does not spuriously wrap.  See the screen-pending-wrap slot docstring.
   The cluster being written ends too: text after a movement starts a new one."
  (declare (type screen screen))
  (end-cluster (screen-cluster screen))
  (setf (screen-pending-wrap screen) nil))

(defmacro define-cursor-movements (&rest specs)
  "Build cursor movement functions from a Prolog-like fact table.
   Each SPEC is (name docstring slot-accessor clamped-new-value-expr)."
  `(progn
     ,@(mapcar
        (lambda (spec)
          (destructuring-bind (name docstring accessor limit-expr) spec
            `(defun ,name (screen n)
               ,docstring
               (%cancel-wrap screen)
               (setf (,accessor screen) ,limit-expr)
               (clamp-row-cursor screen))))
        specs)))

(declaim (inline set-cursor))

(defun set-cursor (screen x y)
  "Move the cursor to (X, Y), clamping both coordinates into bounds.
   Cancels a pending wrap (explicit positioning discards the last-column flag)."
  (%cancel-wrap screen)
  (setf (screen-cursor-y screen) (clamp y 0 (1- (screen-height screen)))
        (screen-cursor-x screen) (clamp x 0 (1- (row-columns screen)))))

(define-cursor-movements
 (cursor-up "Move up N rows, stopping at the top margin unless already above it."
            screen-cursor-y
            (max (if (< (screen-cursor-y screen) (screen-scroll-top screen))
                     0 (screen-scroll-top screen))
                 (- (screen-cursor-y screen) n)))
 (cursor-down
  "Move down N rows, stopping at the bottom margin unless already below it."
  screen-cursor-y
  (min (if (> (screen-cursor-y screen) (screen-scroll-bottom screen))
           (1- (screen-height screen)) (screen-scroll-bottom screen))
       (+ (screen-cursor-y screen) n)))
 (cursor-right "Move right N columns, stopping at the right margin unless already past it."
               screen-cursor-x
               (min (rightmost-column screen) (+ (screen-cursor-x screen) n)))
 (cursor-left "Move left N columns, stopping at the left margin unless already before it."
              screen-cursor-x
              (max (leftmost-column screen) (- (screen-cursor-x screen) n))))

(defun cursor-forward (screen n)
  "CUF (CSI N C) and HPR (CSI N a): move the cursor right N columns."
  (set-cursor screen
              (min (rightmost-column screen) (+ (screen-cursor-x screen) n))
              (screen-cursor-y screen)))

(declaim (inline cursor-down/scroll))

(defun cursor-down/scroll (screen)
  "Move cursor down one line.  At the bottom margin the scroll region scrolls
   instead, unless the cursor is outside the left and right margins.
   This is the internal helper used by write-char-at-cursor and the LF handler."
  (declare (type screen screen))
  (cond ((= (screen-cursor-y screen) (screen-scroll-bottom screen))
         (when (column-in-margins-p screen)
           (scroll-up-one screen)))
        ((< (screen-cursor-y screen) (1- (screen-height screen)))
         (incf (screen-cursor-y screen))))
  (clamp-row-cursor screen))

(declaim (inline cursor-lf))

(defun cursor-lf (screen)
  "Line feed: move cursor down, scrolling the scroll region if at the bottom."
  (declare (type screen screen))
  (%cancel-wrap screen)
  (cursor-down/scroll screen)
  (enter-bidi-paragraph screen))

(defun cursor-nl (screen)
  "Process a C0 line-feed control (LF / VT / FF): a line feed, plus a carriage
   return when LNM (newline mode, CSI 20 h) is on.  IND (ESC D) calls cursor-lf
   directly and is therefore never affected by LNM."
  (declare (type screen screen))
  (cursor-lf screen)
  (when (screen-newline-mode screen)
    (setf (screen-cursor-x screen) (%carriage-return-column screen))))

(defun %materialize-tab-stops (screen)
  "Return SCREEN's tab stops as a concrete sorted list of columns, expanding the
   :DEFAULT sentinel into the standard every-8-columns stops for the width."
  (let ((stops (screen-tab-stops screen)))
    (if (eq stops :default)
        (loop for c from 8 below (screen-width screen) by 8
              collect c)
        stops)))

(defun set-tab-stop (screen)
  "HTS (ESC H), set a horizontal tab stop at the current cursor column."
  (setf (screen-tab-stops screen) (sort
                                   (adjoin (screen-cursor-x screen)
                                           (%materialize-tab-stops screen))
                                   #'<)))

(defun clear-tab-stops (screen mode)
  "TBC: 0 clears the current horizontal stop, 3 clears all; other modes do nothing."
  (case mode
    (0 (setf (screen-tab-stops screen)
             (remove (screen-cursor-x screen) (%materialize-tab-stops screen))))
    (3 (setf (screen-tab-stops screen) nil))))

(defun reset-tab-stops (screen)
  "DECST8C, CSI ? 5 W: a stop every eight columns from column 9 and no others."
  (when (sequence-honoured-p screen :decst8c)
    (setf (screen-tab-stops screen) :default)))

(defun %next-tab-stop (stops x max-x)
  "Return the column of the next tab stop after X.
   When STOPS is :DEFAULT the standard every-+TAB-WIDTH+-column grid is used;
   otherwise STOPS is a custom sorted list.  The result is clamped to MAX-X."
  (if (eq stops :default)
      (min (* +tab-width+ (ceiling (1+ x) +tab-width+)) max-x)
      (or
       (find-if
        (lambda (c)
          (> c x))
        (sort (copy-list stops) #'<))
       max-x)))

(defun %prev-tab-stop (stops x)
  "Return the column of the previous tab stop before X.
   When STOPS is :DEFAULT the standard every-+TAB-WIDTH+-column grid is used;
   otherwise STOPS is a custom sorted list.  The result is clamped to 0."
  (if (eq stops :default)
      (* +tab-width+ (floor (max 0 (1- x)) +tab-width+))
      (or
       (find-if
        (lambda (c)
          (< c x))
        (sort (copy-list stops) #'>))
       0)))

(defun cursor-ht (screen)
  "Horizontal tab: advance the cursor to the next tab stop (default: every
   +TAB-WIDTH+ columns; HTS/TBC can customise the stops), stopping at the right
   margin, or at the last column from beyond that margin."
  (%cancel-wrap screen)
  (setf (screen-cursor-x screen) (%next-tab-stop (screen-tab-stops screen)
                                                 (screen-cursor-x screen)
                                                 (rightmost-column screen)))
  (clamp-row-cursor screen))

(defun cursor-cht (screen n)
  "CHT, cursor forward N tab stops (CSI N I).
   Advance the cursor to the Nth next tab stop, clamping to width-1."
  (dotimes (_ (max 1 n))
    (cursor-ht screen)))

(defun cursor-cbt (screen n)
  "CBT, cursor backward N tab stops (CSI N Z).
   Move the cursor back to the Nth previous tab stop, stopping at column 0, or
   as in xterm at the left margin in origin mode."
  (%cancel-wrap screen)
  (dotimes (_ (max 1 n))
    (setf (screen-cursor-x screen) (max (origin-column screen)
                                        (%prev-tab-stop (screen-tab-stops screen)
                                                        (screen-cursor-x screen))))))

(defun cursor-bs (screen)
  "Backspace: move cursor left one column if not already at the left margin or
   column 0, or onto the line above when a reverse-wraparound mode allows it."
  (let ((scope (%reverse-wrap-scope screen)))
    (cond (scope (%cursor-back-across-lines screen 1 scope))
          (t (%cancel-wrap screen)
             (when (> (screen-cursor-x screen) (leftmost-column screen))
               (decf (screen-cursor-x screen)))))))

(defun %reverse-wrap-scope (screen)
  "Which lines a backward movement may continue onto: :WRAPPED ones (mode 45),
   :ANY (mode 1045), or NIL for none."
  (when (screen-autowrap screen)
    (cond ((screen-extended-reverse-wrap screen) :any)
          ((screen-reverse-wrap screen) :wrapped))))

(defun %cursor-back-across-lines (screen n scope)
  "Move back N columns, continuing from the left margin onto the right margin of
   the lines above that SCOPE admits.  As in xterm, a pending wrap uses up one of
   them, and a cursor left of the left margin moves on to column 0."
  (let* ((start (screen-cursor-y screen))
         (top (if (< start (screen-scroll-top screen)) 0 (screen-scroll-top screen)))
         (bottom (if (> start (screen-scroll-bottom screen))
                     (1- (screen-height screen))
                     (screen-scroll-bottom screen)))
         (left (leftmost-column screen))
         (x (- (screen-cursor-x screen) left))
         (y start)
         (count (- (min n (* (screen-width screen) (screen-height screen)))
                   (if (screen-pending-wrap screen) 1 0))))
    (%cancel-wrap screen)
    (loop while (> count x)
          do (let ((above (if (= y top) bottom (1- y))))
               (unless (or (eq scope :any)
                           (and (/= y top) (%line-wrapped-p screen above)))
                 (setf count x)
                 (return))
               (decf count (1+ x))
               (setf y above
                     x (- (right-margin screen above) left))))
    (setf (screen-cursor-x screen) (+ left (- x count))
          (screen-cursor-y screen) y)))

(defun cursor-back (screen n)
  "CUB (CSI N D): move the cursor left N columns."
  (let ((scope (%reverse-wrap-scope screen)))
    (if scope
        (%cursor-back-across-lines screen n scope)
        (set-cursor screen
                    (max (leftmost-column screen) (- (screen-cursor-x screen) n))
                    (screen-cursor-y screen)))))

(defun cursor-ri (screen)
  "Reverse index (ESC M): move cursor up one line.  At the top margin the scroll
   region scrolls down instead, unless the cursor is outside the left and right
   margins."
  (%cancel-wrap screen)
  (cond ((= (screen-cursor-y screen) (screen-scroll-top screen))
         (when (column-in-margins-p screen)
           (scroll-down-one screen)))
        ((plusp (screen-cursor-y screen))
         (decf (screen-cursor-y screen))))
  (clamp-row-cursor screen))

(defun %carriage-return-column (screen)
  "The left margin, or column 0 from left of it unless origin mode holds the
   cursor inside the margins."
  (declare (type screen screen))
  (if (screen-origin-mode screen)
      (screen-left-margin screen)
      (leftmost-column screen)))

(defun cursor-cr (screen)
  "Carriage return: move the cursor to the left margin, or to column 0 from left
   of it."
  (declare (type screen screen))
  (%cancel-wrap screen)
  (setf (screen-cursor-x screen) (%carriage-return-column screen)))

(defun forward-index (screen)
  "DECFI, ESC 9: move the cursor right one column.  At the right margin the
   columns between the margins scroll left instead, and at the right edge of the
   page beyond it nothing happens."
  (when (sequence-honoured-p screen :decfi)
    (%cancel-wrap screen)
    (cond ((/= (screen-cursor-x screen) (right-margin screen))
           (when (< (screen-cursor-x screen) (1- (row-columns screen)))
             (incf (screen-cursor-x screen))))
          ((row-in-margins-p screen)
           (%shift-margin-columns screen (screen-left-margin screen) 1)))))

(defun back-index (screen)
  "DECBI, ESC 6: move the cursor left one column.  At the left margin the columns
   between the margins scroll right instead, and at the left edge of the page
   before it nothing happens."
  (when (sequence-honoured-p screen :decfi)
    (%cancel-wrap screen)
    (cond ((/= (screen-cursor-x screen) (screen-left-margin screen))
           (when (plusp (screen-cursor-x screen))
             (decf (screen-cursor-x screen))))
          ((row-in-margins-p screen)
           (%shift-margin-columns screen (screen-left-margin screen) -1)))))

(defun cursor-nel (screen)
  "NEL (ESC E), Next Line: carriage return then line feed, i.e. move the cursor
   to column 0 of the next row (scrolling at the bottom margin like LF)."
  (cursor-cr screen)
  (cursor-lf screen))
