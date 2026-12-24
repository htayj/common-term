;;;; What the window shows of a screen: how far it is scrolled back, and the text
;;;; selected with the mouse. Call everything here under the session lock.
(in-package #:lispterm)

;;; A point is (LINE . COLUMN), the left edge of a cell. LINE is a line number as
;;; in LISPTERM.ENGINE:TEXT-LINE, so points stay on their text as it scrolls.

(defstruct selection
  "ANCHOR and HEAD are where the drag began and is now. START and END bound the
text they select in units of UNIT, END excluded."
  (unit :character) anchor head start end columns)

(defstruct view
  ;; The number of the first line shown, or NIL to follow the bottom.
  top
  selection dragging-p
  (clicks 0) click-point click-ended-at
  ;; Keys whose press the window used, so that their release is not reported.
  claimed-keys)

(defparameter *multi-click-time* 1/4
  "Seconds within which another click at the same place selects a larger unit.")

;;; Scrolling

(defun view-offset (view screen)
  "How many lines VIEW is scrolled back."
  (if (view-top view)
      (let ((bottom (lispterm.engine:top-line screen)))
        (- bottom (max (lispterm.engine:first-line screen) (min bottom (view-top view)))))
      0))

(defun scroll-view (view screen lines)
  "Scroll LINES back, or forward when negative, within the scrollback."
  (let* ((bottom (lispterm.engine:top-line screen))
         (top (max (lispterm.engine:first-line screen)
                   (- bottom (max 0 (+ (view-offset view screen) lines))))))
    (setf (view-top view) (when (< top bottom) top))))

(defun half-page (screen) (max 1 (floor (lispterm.engine:rows screen) 2)))

(defparameter *wheel-lines* 3
  "How many lines one click of the mouse wheel scrolls.")

(defun wheel-lines (button)
  "How far wheel BUTTON scrolls back, or NIL for another button."
  (case button
    (4 *wheel-lines*)
    (5 (- *wheel-lines*))))

(defun plain-shift-p (modifiers)
  (equal '(:shift) (set-difference modifiers '(:caps-lock :num-lock))))

(defun scroll-key-lines (screen key)
  "How far KEY, pressed with Shift, scrolls back, or NIL for another key."
  (case key
    (:prior (half-page screen))
    (:next (- (half-page screen)))))

(defun claim-scroll-key (view screen key modifiers action)
  "Scroll if the key event is one the window keeps, and return whether it is."
  (let ((lines (scroll-key-lines screen key))
        (claimed-p (member key (view-claimed-keys view))))
    (cond ((null lines) nil)
          ((eq action :release)
           (setf (view-claimed-keys view) (remove key (view-claimed-keys view)))
           claimed-p)
          ((if (eq action :repeat) claimed-p
               (and (plain-shift-p modifiers)
                    (lispterm.engine:profile-setting (lispterm.engine:profile screen)
                                                     :scrollback-keys)))
           (pushnew key (view-claimed-keys view))
           (scroll-view view screen lines)
           t))))

;;; Text under points

(defun point-before-p (left right)
  (or (< (car left) (car right))
      (and (= (car left) (car right)) (< (cdr left) (cdr right)))))

(defun view-point (view screen x y cell-width cell-height)
  "The point under pixel X, Y. Past the right edge it is the end of the line."
  (let* ((row (max 0 (min (floor y cell-height) (1- (lispterm.engine:rows screen)))))
         (number (+ (- (lispterm.engine:top-line screen) (view-offset view screen)) row))
         (line (lispterm.engine:text-line screen number))
         (scale (if (eq :single (lispterm.engine:text-line-size line)) 1 2)))
    (cons number (max 0 (min (floor x (* cell-width scale))
                             (lispterm.engine:text-line-columns screen line))))))

(defun continuation-p (line column)
  (zerop (lispterm.engine:cell-width (lispterm.engine:text-line-cell line column))))

(defun text-point (screen point side)
  "POINT moved off the middle of a wide character, to its SIDE, :START or :END, or
to the next line when it is beyond the text of its own, as in xterm."
  (destructuring-bind (number . column) point
    (let ((line (lispterm.engine:text-line screen number)))
      (cond ((null line) point)
            ((> column (1+ (lispterm.engine:text-line-last-column screen line)))
             (cons (1+ number) 0))
            ((and (< 0 column (lispterm.engine:text-line-columns screen line))
                  (continuation-p line column))
             (cons number (if (eq side :start) (1- column) (1+ column))))
            (t point)))))

(defun character-class (char)
  "Characters of one class make a word, as in xterm's default charClass table."
  (let ((code (char-code char)))
    (cond ((member code '(0 9 32 #x3000)) :blank)
          ((or (< code 32) (<= 127 code 159)) :control)
          ((<= #x3040 code #x309f) :hiragana)
          ((<= #x30a0 code #x30ff) :katakana)
          ((or (<= #x3400 code #x9fff) (<= #xf900 code #xfaff) (<= #x20000 code #x3ffff))
           :ideograph)
          ((<= #xac00 code #xd7a3) :hangul)
          ((or (alphanumericp char) (char= char #\_)) :word)
          (t code))))

(defun point-class (screen point)
  (destructuring-bind (number . column) point
    (let ((line (lispterm.engine:text-line screen number)))
      (when (and (plusp column) (continuation-p line column)) (decf column))
      (character-class (lispterm.engine:cell-character
                        (lispterm.engine:text-line-cell line column))))))

(defun continued-p (screen number)
  "Whether line NUMBER exists and its text goes on in the next one."
  (let ((line (lispterm.engine:text-line screen number)))
    (and line (lispterm.engine:text-line-wrapped-p line)
         (lispterm.engine:text-line screen (1+ number)))))

(defun last-column (screen number)
  (1- (lispterm.engine:text-line-columns screen (lispterm.engine:text-line screen number))))

(defun previous-cell (screen point)
  (destructuring-bind (number . column) point
    (cond ((plusp column) (cons number (1- column)))
          ((continued-p screen (1- number)) (cons (1- number) (last-column screen (1- number)))))))

(defun next-cell (screen point)
  (destructuring-bind (number . column) point
    (cond ((< column (last-column screen number)) (cons number (1+ column)))
          ((continued-p screen number) (cons (1+ number) 0)))))

(defun word-edge (screen point step)
  "The last cell of the class of POINT's that STEP reaches from it."
  (loop with class = (point-class screen point)
        for edge = point then next
        for next = (funcall step screen edge)
        while (and next (eql class (point-class screen next)))
        finally (return edge)))

(defun word-points (screen point)
  (let* ((point (cons (car point) (min (cdr point) (last-column screen (car point)))))
         (last (word-edge screen point #'next-cell)))
    (values (word-edge screen point #'previous-cell) (cons (car last) (1+ (cdr last))))))

(defun line-points (screen point)
  "The whole line POINT is in, with those it wraps from and onto, and its newline."
  (values (cons (loop for number = (car point) then (1- number)
                      while (continued-p screen (1- number))
                      finally (return number))
                0)
          (cons (loop for number = (car point) then (1+ number)
                      while (continued-p screen number)
                      finally (return (1+ number)))
                0)))

(defun selected-text (screen start end)
  (with-output-to-string (out)
    (loop for number from (car start) to (car end)
          for line = (lispterm.engine:text-line screen number)
          when line
            do (loop for column from (if (= number (car start)) (cdr start) 0)
                       below (min (1+ (lispterm.engine:text-line-last-column screen line))
                                  (if (= number (car end)) (cdr end) most-positive-fixnum))
                     for cell = (lispterm.engine:text-line-cell line column)
                     unless (zerop (lispterm.engine:cell-width cell))
                       do (write-char (lispterm.engine:cell-character cell) out)
                          (mapc (lambda (char) (write-char char out))
                                (lispterm.engine:cell-combining cell)))
               (when (and (< number (car end)) (not (lispterm.engine:text-line-wrapped-p line)))
                 (terpri out)))))

;;; Selecting

(defun update-selection (selection screen)
  (with-accessors ((anchor selection-anchor) (head selection-head) (unit selection-unit)) selection
    (multiple-value-bind (low high)
        (if (point-before-p head anchor) (values head anchor) (values anchor head))
      (flet ((bounds (points)
               (values (funcall points screen low)
                       (nth-value 1 (funcall points screen high)))))
        (multiple-value-bind (start end)
            (ecase unit
              (:character (values low high))
              (:word (bounds #'word-points))
              (:line (bounds #'line-points)))
          (setf (selection-start selection) (text-point screen start :start)
                (selection-end selection) (text-point screen end :end)))))
    selection))

(defun line-kept-p (screen point)
  (>= (car point) (lispterm.engine:first-line screen)))

(defun begin-selection (view screen point now)
  "Start a drag at POINT. The second click in a row there takes words, the third lines."
  (let ((again-p (and (equal point (view-click-point view)) (view-click-ended-at view)
                      (<= (- now (view-click-ended-at view)) *multi-click-time*))))
    (setf (view-clicks view) (if again-p (1+ (mod (view-clicks view) 3)) 1)
          (view-click-point view) point
          (view-dragging-p view) t
          (view-selection view)
          (update-selection
           (make-selection :unit (ecase (view-clicks view) (1 :character) (2 :word) (3 :line))
                           :anchor point :head point :columns (lispterm.engine:columns screen))
           screen))))

(defun drag-selection (view screen point)
  (let ((selection (view-selection view)))
    (when (and selection (line-kept-p screen (selection-anchor selection)))
      (setf (selection-head selection) point)
      (update-selection selection screen))))

(defun end-selection (view screen point now)
  "Finish the drag at POINT and return the selected text, or NIL for none."
  (drag-selection view screen point)
  (setf (view-dragging-p view) nil (view-click-ended-at view) now)
  (multiple-value-bind (start end) (view-highlight view)
    (let ((text (if start (selected-text screen start end) "")))
      (if (string= text "")
          (setf (view-selection view) nil)
          text))))

(defun view-highlight (view)
  "The start and end of the text to highlight, or NIL."
  (let ((selection (view-selection view)))
    (when (and selection (point-before-p (selection-start selection) (selection-end selection)))
      (values (selection-start selection) (selection-end selection)))))

(defun view-appearance (view screen)
  "A value that differs, by EQUAL, when VIEW shows SCREEN differently."
  (multiple-value-bind (start end) (view-highlight view)
    (let ((offset (view-offset view screen)))
      (when (or start (plusp offset)) (list offset start end)))))

(defun forget-pointer-and-keys (view)
  "The window that would have seen the drag and the claimed keys end is gone."
  (setf (view-dragging-p view) nil (view-claimed-keys view) nil))

;;; Resizing

(defun move-view (view screen move)
  "Keep VIEW and the selection on their text after lines were wrapped again. MOVE is
what LISPTERM.ENGINE:RESIZE returned."
  (flet ((moved (point)
           (multiple-value-call #'cons (funcall move (car point) (cdr point)))))
    (when (view-top view)
      (setf (view-top view) (car (moved (cons (view-top view) 0)))))
    (when (zerop (view-offset view screen)) (setf (view-top view) nil))
    (let ((selection (view-selection view)))
      (when selection
        (setf (selection-anchor selection) (moved (selection-anchor selection))
              (selection-head selection) (moved (selection-head selection))
              (selection-start selection) (moved (selection-start selection))
              (selection-end selection) (moved (selection-end selection))
              (selection-columns selection) (lispterm.engine:columns screen))))))

;;; Output

(defun call-with-view-kept (view screen feed)
  "Call FEED, which gives SCREEN output, and keep VIEW in step with it. The
highlight goes when the text under it changes. Only the grid can change, so only
that much of the text is compared."
  (when (lispterm.engine:profile-setting (lispterm.engine:profile screen) :scroll-on-output)
    (setf (view-top view) nil))
  (let* ((selection (view-selection view))
         (start (and selection
                     (let ((top (cons (lispterm.engine:top-line screen) 0)))
                       (if (point-before-p (selection-start selection) top)
                           top (selection-start selection)))))
         (text (and start (selected-text screen start (selection-end selection)))))
    (multiple-value-prog1 (funcall feed)
      (when (and selection
                 (not (and (eql (selection-columns selection) (lispterm.engine:columns screen))
                           (line-kept-p screen (selection-start selection))
                           (string= text (selected-text screen start (selection-end selection))))))
        (setf (view-selection view) nil))
      ;; A view with nothing left above the grid follows the bottom again.
      (when (zerop (view-offset view screen)) (setf (view-top view) nil)))))
