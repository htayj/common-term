;;;; What the window shows of a screen: how far it is scrolled back, and the text
;;;; selected with the mouse or the keyboard. Call everything here under the
;;;; session lock.
(in-package #:lispterm)

;;; A point is (LINE . COLUMN), the left edge of a cell. LINE is a line number as
;;; in LISPTERM.ENGINE:TEXT-LINE, so points stay on their text as it scrolls.

(defstruct selection
  "ANCHOR and HEAD are where the selection began and is now: the edges of cells
or, when INCLUSIVE-P, cells that both belong to it. START and END bound the text
they select in units of UNIT, END excluded. The unit :BLOCK is the rectangle between
them: START is its top left corner, and END its bottom line and the column after it."
  (unit :character) anchor head inclusive-p start end columns)

(defun selection-block-p (selection) (eq :block (selection-unit selection)))

(defstruct view
  ;; The number of the first line shown, or NIL to follow the bottom.
  top
  selection dragging-p
  (clicks 0) click-point click-ended-at
  ;; The cell the keyboard is at while it selects, or NIL.
  keyboard-cursor
  ;; The (ROW . COLUMN) of the window the pointer is in, or NIL, and whether the
  ;; modifiers held now make a click there open a link.
  pointer pointing-p
  ;; The point and the URI of the link a button went down on, or NIL.
  pressed-link
  ;; The TEXT-SEARCH whose prompt is open, the pattern of the last one and whether it was
  ;; a regular expression, and whether the next begins as one.
  search last-search regexp-p
  ;; Whether to show a scrollbar, and how far below its top a drag holds it.
  scrollbar-p scrollbar-grip
  ;; Keys whose press the window used, so that their release is not reported, each
  ;; with the function to call when it repeats, or NIL.
  claimed-keys
  ;; The PREEDIT-EVENT of the text an input method is composing, or NIL.
  preedit)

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

(defun scroll-distance (screen unit)
  "How many lines scrolling by UNIT moves the view."
  (ecase unit
    (:line 1)
    (:half-page (half-page screen))
    (:page (lispterm.engine:rows screen))
    (:all (- (lispterm.engine:top-line screen) (lispterm.engine:first-line screen)))))

;;; Text under points

(defun point-before-p (left right)
  (or (< (car left) (car right))
      (and (= (car left) (car right)) (< (cdr left) (cdr right)))))

(defun view-point (view screen x y cell-width cell-height &optional shown-p)
  "The point under pixel X, Y. Past the right edge it is the end of the line. With
SHOWN-P its column is the one drawn there, as the corners of a rectangle are, and
not that of the text."
  (let* ((row (max 0 (min (floor y cell-height) (1- (lispterm.engine:rows screen)))))
         (number (+ (- (lispterm.engine:top-line screen) (view-offset view screen)) row))
         (line (lispterm.engine:text-line screen number))
         (scale (if (eq :single (lispterm.engine:text-line-size line)) 1 2))
         (columns (lispterm.engine:text-line-columns screen line))
         (shown (max 0 (min (floor x (* cell-width scale)) columns))))
    (cons number (if shown-p
                     shown
                     (lispterm.engine:logical-column
                      (lispterm.engine:line-order screen number) shown)))))

(defun continuation-p (line column)
  (zerop (lispterm.engine:cell-width (lispterm.engine:text-line-cell line column))))

(defun whole-cell-column (screen line column side &optional (cell column))
  "COLUMN of LINE, moved off the middle of a wide character to its SIDE. CELL is the
cell that is drawn there."
  (if (and (< 0 column (lispterm.engine:text-line-columns screen line))
           (continuation-p line cell))
      (if (eq side :start) (1- column) (1+ column))
      column))

(defun text-point (screen point side)
  "POINT moved off the middle of a wide character, to its SIDE, :START or :END, or
to the next line when it is beyond the text of its own, as in xterm."
  (destructuring-bind (number . column) point
    (let ((line (lispterm.engine:text-line screen number)))
      (cond ((null line) point)
            ((> column (1+ (lispterm.engine:text-line-last-column screen line)))
             (cons (1+ number) 0))
            (t (cons number (whole-cell-column screen line column side)))))))

(defun point-width (screen point)
  "How many columns the character at POINT takes."
  (let ((line (lispterm.engine:text-line screen (car point))))
    (if line
        (max 1 (lispterm.engine:cell-width (lispterm.engine:text-line-cell line (cdr point))))
        1)))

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

(defun selected-columns (screen number start end block-p)
  "The first column of line NUMBER in the text from START to END, and the one
after it. With BLOCK-P the text is the rectangle between them, whose columns are
those of the window."
  (let ((line (and block-p (lispterm.engine:text-line screen number))))
    (cond ((not (and start (<= (car start) number (car end)))) (values 0 0))
          (line (let ((order (block-order screen number t)))
                  (values (whole-shown-column screen line order (cdr start) :start)
                          (whole-shown-column screen line order (cdr end) :end))))
          (t (values (if (= number (car start)) (cdr start) 0)
                     (if (= number (car end)) (cdr end) most-positive-fixnum))))))

(defun selected-text (screen start end &optional block-p)
  (with-output-to-string (out)
    (loop for number from (car start) to (car end)
          for line = (lispterm.engine:text-line screen number)
          when line
            do (multiple-value-bind (from to) (selected-columns screen number start end block-p)
                 (loop with order = (block-order screen number block-p)
                       with last = (1+ (lispterm.engine:text-line-last-column screen line))
                       for column from (if order 0 from) below (if order last (min last to))
                       for cell = (lispterm.engine:text-line-cell line column)
                       unless (or (zerop (lispterm.engine:cell-width cell))
                                  (not (in-columns-p order column from to)))
                         do (write-char (lispterm.engine:cell-character cell) out)
                            (mapc (lambda (char) (write-char char out))
                                  (lispterm.engine:cell-combining cell))))
               (when (and (< number (car end))
                          (or block-p (not (lispterm.engine:text-line-wrapped-p line))))
                 (terpri out)))))

;;; Selecting

(defun after-cell (screen point)
  "The right edge of the cell at POINT."
  (cons (car point) (+ (cdr point) (point-width screen point))))

(defun block-corners (screen low high inclusive-p)
  "The top left and bottom right corners of the rectangle between two points. One
that is no wider than nothing has the same corner twice."
  (let* ((edges (if inclusive-p
                    (append (shown-cell-edges screen low) (shown-cell-edges screen high))
                    (list (cdr low) (cdr high))))
         (left (reduce #'min edges)) (right (reduce #'max edges))
         (start (cons (car low) left)))
    (values start (if (= left right) start (cons (car high) right)))))

(defun update-selection (selection screen)
  (with-accessors ((anchor selection-anchor) (head selection-head) (unit selection-unit)
                   (inclusive-p selection-inclusive-p))
      selection
    (multiple-value-bind (low high)
        (selection-ends screen anchor head (or inclusive-p (eq unit :block)))
      (flet ((bounds (points)
               (values (funcall points screen low)
                       (nth-value 1 (funcall points screen high)))))
        (multiple-value-bind (start end)
            (ecase unit
              (:character (values low (if inclusive-p (after-cell screen high) high)))
              (:word (bounds #'word-points))
              (:line (bounds #'line-points))
              (:block (block-corners screen low high inclusive-p)))
          (if (eq unit :block)
              (setf (selection-start selection) start (selection-end selection) end)
              (setf (selection-start selection) (text-point screen start :start)
                    (selection-end selection) (text-point screen end :end))))))
    selection))

(defun line-kept-p (screen point)
  (>= (car point) (lispterm.engine:first-line screen)))

(defun begin-selection (view screen point now &optional block-p)
  "Start a drag at POINT. The second click in a row there takes words, the third
lines. With BLOCK-P the first takes a rectangle."
  (let ((again-p (and (equal point (view-click-point view)) (view-click-ended-at view)
                      (<= (- now (view-click-ended-at view)) *multi-click-time*))))
    (when (view-search view) (close-search view))
    (setf (view-clicks view) (if again-p (1+ (mod (view-clicks view) 3)) 1)
          (view-click-point view) point
          (view-keyboard-cursor view) nil
          (view-dragging-p view) t
          (view-selection view)
          (update-selection
           (make-selection :unit (ecase (view-clicks view)
                                   (1 (if block-p :block :character)) (2 :word) (3 :line))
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
  (or (view-selected-text view screen)
      (setf (view-selection view) nil)))

(defun selection-bounds (selection)
  "The start and end of the text in SELECTION, and whether it is a rectangle, or NIL."
  (when (and selection (point-before-p (selection-start selection) (selection-end selection)))
    (values (selection-start selection) (selection-end selection)
            (selection-block-p selection))))

(defun view-selected-text (view screen)
  "The selected text, or NIL for none."
  (multiple-value-bind (start end block-p) (selection-bounds (view-selection view))
    (let ((text (if start (selected-text screen start end block-p) "")))
      (unless (string= text "") text))))

(defun view-highlight (view screen)
  "The start and end of the text to highlight, and whether it is a rectangle, or
NIL. Where no text is selected it is the cell the keyboard is at."
  (let ((cell (keyboard-point view screen)) (selection (view-selection view)))
    (if (and cell (not (selection-bounds selection)))
        (values cell (after-cell screen cell) nil)
        (selection-bounds selection))))

(defun view-appearance (view screen)
  "A value that differs, by EQUAL, when VIEW shows SCREEN differently."
  (multiple-value-bind (start end block-p) (view-highlight view screen)
    (let ((offset (view-offset view screen))
          (link (nth-value 1 (view-link view screen)))
          (search (and (view-search view) (search-appearance (view-search view))))
          (scrollbar (and (view-scrollbar-p view) (view-scrollbar view screen))))
      (when (or start (plusp offset) search scrollbar link)
        (list offset start end block-p search scrollbar link)))))

(defun forget-pointer-and-keys (view)
  "The window that would have seen the drag and the claimed keys end is gone."
  (setf (view-dragging-p view) nil (view-claimed-keys view) nil
        (view-search view) nil (view-scrollbar-grip view) nil
        (view-keyboard-cursor view) nil
        (view-pointer view) nil (view-pointing-p view) nil (view-pressed-link view) nil
        (view-preedit view) nil))

;;; Links

(defparameter *link-search-cells* 4096
  "How far the text around a point is searched, each way, for a link that wraps.")

(defun wrapped-lines-around (screen number)
  "The first and last of the lines that NUMBER is one text with, or of those near it."
  (let ((reach (ceiling *link-search-cells* (lispterm.engine:columns screen))))
    (values (loop for first = number then (1- first)
                  while (and (< (- number first) reach) (continued-p screen (1- first)))
                  finally (return first))
            (loop for last = number then (1+ last)
                  while (and (< (- last number) reach) (continued-p screen last))
                  finally (return last)))))

(defun text-link-at (screen point)
  "The URI in the text at POINT and its cells, as in LINK-AT, or NIL."
  (let ((text (make-string-output-stream)) (places '()) (count 0) (at nil))
    (multiple-value-bind (first last) (wrapped-lines-around screen (car point))
      (loop for number from first to last
            for line = (lispterm.engine:text-line screen number)
            do (loop for column to (lispterm.engine:text-line-last-column screen line)
                     for cell = (lispterm.engine:text-line-cell line column)
                     do (when (and (= number (car point)) (= column (cdr point)))
                          (setf at (if (zerop (lispterm.engine:cell-width cell)) (1- count) count)))
                        (unless (zerop (lispterm.engine:cell-width cell))
                          (write-char (lispterm.engine:cell-character cell) text)
                          (push (list number column (+ column (lispterm.engine:cell-width cell)))
                                places)
                          (incf count)))))
    (let* ((text (get-output-stream-string text))
           (span (and at (find-if (lambda (span) (and (<= (car span) at) (< at (cdr span))))
                                  (find-uris text)))))
      (when span
        (values (subseq text (car span) (cdr span))
                (joined-ranges (subseq (nreverse places) (car span) (cdr span))))))))

(defun joined-ranges (ranges)
  "RANGES, each (LINE FROM TO), with those that touch made one."
  (let ((joined '()))
    (loop for (number from to) in ranges
          for previous = (first joined)
          do (if (and previous (= number (first previous)) (= from (third previous)))
                 (setf (third previous) to)
                 (push (list number from to) joined)))
    (nreverse joined)))

(defun shown-link-cells (view screen link)
  "The cells in VIEW written under the OSC 8 link LINK, as in LINK-AT."
  (loop with first = (view-first-line view screen)
        for number from first below (+ first (lispterm.engine:rows screen))
        for line = (lispterm.engine:text-line screen number)
        append (joined-ranges
                (loop for column to (lispterm.engine:text-line-last-column screen line)
                      when (eq link (lispterm.engine:cell-hyperlink
                                     (lispterm.engine:text-line-cell line column)))
                        collect (list number column (1+ column))))))

(defun link-at (view screen point)
  "The URI of the link at POINT that may be opened, and the cells that show it, as a
list of (LINE FROM TO) with TO excluded, or NIL. An OSC 8 link counts before the text."
  (let* ((line (and point (lispterm.engine:text-line screen (car point))))
         (link (and line (lispterm.engine:cell-hyperlink
                          (lispterm.engine:text-line-cell line (cdr point))))))
    (multiple-value-bind (uri cells)
        (cond (link (values link (shown-link-cells view screen link)))
              (line (text-link-at screen point)))
      (let ((uri (and uri (openable-uri uri)))) (when uri (values uri cells))))))

(defun note-pointer (view screen x y cell-width cell-height)
  "Remember that the pointer is at pixel X, Y."
  (let ((row (floor y cell-height)) (column (floor x cell-width)))
    (setf (view-pointer view)
          (when (and (< -1 row (lispterm.engine:rows screen))
                     (< -1 column (lispterm.engine:columns screen)))
            (cons row column)))))

(defun pointer-point (view screen)
  "The cell of the text that is drawn under the pointer, or NIL."
  (when (view-pointer view)
    (destructuring-bind (row . column) (view-pointer view)
      (let* ((number (+ (view-first-line view screen) row))
             (line (lispterm.engine:text-line screen number)))
        (when line
          (cons number (lispterm.engine:logical-column
                        (lispterm.engine:line-order screen number)
                        (if (eq :single (lispterm.engine:text-line-size line)) column
                            (floor column 2)))))))))

(defun view-link (view screen)
  "The link a click would open now, as in LINK-AT, or NIL."
  (when (view-pointing-p view) (link-at view screen (pointer-point view screen))))

;;; Prompts and output that OSC 133 marked

(defun scroll-to-prompt (view screen direction)
  "Bring the prompt before the first line shown to the top, or with DIRECTION -1 the one
after it, or return to the bottom when there is none."
  (let* ((first (view-first-line view screen))
         (prompts (lispterm.engine:prompt-lines screen))
         (target (if (plusp direction)
                     (find first prompts :test #'> :from-end t)
                     (or (find first prompts :test #'<) (lispterm.engine:top-line screen)))))
    (when target (scroll-view-and-cursor view screen (- first target)))))

(defun select-last-output (view screen)
  "Select the output of the last command that wrote any, scroll to where it starts unless
that is in view, and return its text, or NIL for none."
  (multiple-value-bind (start end) (lispterm.engine:last-output screen)
    (when start
      (setf (view-keyboard-cursor view) nil (view-dragging-p view) nil
            (view-selection view)
            (update-selection
             (make-selection :anchor start :head end :columns (lispterm.engine:columns screen))
             screen))
      (let ((first (view-first-line view screen)))
        (unless (< (1- first) (car start) (+ first (lispterm.engine:rows screen)))
          (scroll-view view screen (- first (car start)))))
      (view-selected-text view screen))))

;;; Selecting with the keyboard

(defun last-line (screen)
  (+ (lispterm.engine:top-line screen) (1- (lispterm.engine:rows screen))))

(defun point-on-screen (screen point)
  "The cell nearest to POINT that SCREEN has, the first column of it when it is wide."
  (let* ((number (max (lispterm.engine:first-line screen) (min (car point) (last-line screen))))
         (line (lispterm.engine:text-line screen number)))
    (cons number (whole-cell-column screen line
                                    (max 0 (min (cdr point) (last-column screen number)))
                                    :start))))

(defun keyboard-point (view screen)
  "The cell the keyboard is at, or NIL while it does not select."
  (and (view-keyboard-cursor view) (point-on-screen screen (view-keyboard-cursor view))))

(defun view-first-line (view screen)
  (- (lispterm.engine:top-line screen) (view-offset view screen)))

(defun place-keyboard-cursor (view screen point)
  "Go to POINT, scroll it into view and extend the selection to it."
  (let* ((point (point-on-screen screen point)) (selection (view-selection view))
         (first (view-first-line view screen))
         (last (+ first (1- (lispterm.engine:rows screen)))))
    (setf (view-keyboard-cursor view) point)
    (scroll-view view screen (cond ((< (car point) first) (- first (car point)))
                                   ((> (car point) last) (- last (car point)))
                                   (t 0)))
    (when selection (drag-selection view screen point))))

(defun scroll-view-and-cursor (view screen lines)
  "Scroll as SCROLL-VIEW does, and keep the cell the keyboard is at in view."
  (scroll-view view screen lines)
  (let ((point (keyboard-point view screen)) (first (view-first-line view screen)))
    (when point
      (place-keyboard-cursor view screen
                             (cons (max first (min (car point)
                                                   (+ first (1- (lispterm.engine:rows screen)))))
                                   (cdr point))))))

(defun begin-keyboard-selection (view screen)
  "Start at the application's cursor, or at the bottom of the view when that is not shown."
  (let ((last (+ (view-first-line view screen) (1- (lispterm.engine:rows screen))))
        (cursor (cons (+ (lispterm.engine:top-line screen) (lispterm.engine:cursor-row screen))
                      (lispterm.engine:cursor-column screen))))
    (setf (view-selection view) nil (view-dragging-p view) nil)
    (place-keyboard-cursor view screen (if (<= (car cursor) last) cursor (cons last 0)))))

(defun end-keyboard-selection (view)
  "Stop, and return to the bottom."
  (setf (view-keyboard-cursor view) nil (view-selection view) nil (view-top view) nil))

(defun toggle-keyboard-selection (view screen unit)
  "Select in units of UNIT from here on, or select nothing if that is so already."
  (let ((selection (view-selection view)) (point (keyboard-point view screen)))
    (cond ((null point) nil)
          ((null selection)
           (setf (view-selection view)
                 (update-selection
                  (make-selection :unit unit :anchor point :head point :inclusive-p t
                                  :columns (lispterm.engine:columns screen))
                  screen)))
          ((eq unit (selection-unit selection)) (setf (view-selection view) nil))
          (t (setf (selection-unit selection) unit)
             (update-selection selection screen)))))

(defun move-keyboard-cursor (view screen motion)
  (let ((point (keyboard-point view screen)))
    (when point
      (destructuring-bind (number . column) point
        (place-keyboard-cursor
         view screen
         (ecase motion
           (:left (step-cell screen point -1))
           (:right (step-cell screen point 1))
           (:up (cons (1- number) column))
           (:down (cons (1+ number) column))
           (:page-up (cons (- number (lispterm.engine:rows screen)) column))
           (:page-down (cons (+ number (lispterm.engine:rows screen)) column))
           (:line-start (cons number 0))
           (:line-end (cons number (lispterm.engine:text-line-last-column
                                    screen (lispterm.engine:text-line screen number))))
           (:top (cons (lispterm.engine:first-line screen) 0))
           (:bottom (cons (last-line screen) 0))))))))

;;; Resizing

(defun move-view (view screen move)
  "Keep VIEW and the selection on their text after lines were wrapped again. MOVE is
what LISPTERM.ENGINE:RESIZE returned. A rectangle covers other text now, so it goes."
  (flet ((moved (point)
           (multiple-value-bind (number column) (funcall move (car point) (cdr point))
             (let ((line (lispterm.engine:text-line screen number)))
               (when line
                 (cons number (min column (lispterm.engine:text-line-columns screen line))))))))
    (when (view-top view)
      (setf (view-top view) (values (funcall move (view-top view) 0))))
    (when (zerop (view-offset view screen)) (setf (view-top view) nil))
    (when (view-keyboard-cursor view)
      (setf (view-keyboard-cursor view) (or (moved (view-keyboard-cursor view))
                                            (cons (last-line screen) 0))))
    (when (view-search view) (move-search (view-search view) #'moved))
    (let ((selection (view-selection view)))
      (when selection
        (let ((anchor (moved (selection-anchor selection)))
              (head (moved (selection-head selection))))
          (cond ((or (selection-block-p selection) (null anchor) (null head))
                 (setf (view-selection view) nil))
                (t (setf (selection-anchor selection) anchor
                         (selection-head selection) head
                         (selection-columns selection) (lispterm.engine:columns screen))
                   (update-selection selection screen))))))))

;;; Output

(defun call-with-view-kept (view screen feed)
  "Call FEED, which gives SCREEN output, and keep VIEW in step with it. The
highlight goes when the text under it changes. Only the grid can change, so only
that much of the text is compared. The view stays put during a search and while the
keyboard selects."
  (cond ((or (view-keyboard-cursor view) (view-search view))
         (setf (view-top view) (view-first-line view screen)))
        ((lispterm.engine:profile-setting (lispterm.engine:profile screen) :scroll-on-output)
         (setf (view-top view) nil)))
  (let* ((selection (view-selection view)) (block-p (and selection (selection-block-p selection)))
         (start (and selection
                     (let ((top (lispterm.engine:top-line screen))
                           (start (selection-start selection)))
                       (if (< (car start) top)
                           (cons top (if block-p (cdr start) 0))
                           start))))
         (text (and start (selected-text screen start (selection-end selection) block-p))))
    (multiple-value-prog1 (funcall feed)
      (when (and selection
                 (not (and (eql (selection-columns selection) (lispterm.engine:columns screen))
                           (line-kept-p screen (selection-start selection))
                           (string= text (selected-text screen start (selection-end selection)
                                                        block-p)))))
        (setf (view-selection view) nil))
      (when (view-search view) (refresh-search view screen))
      ;; A view with nothing left above the grid follows the bottom again.
      (when (zerop (view-offset view screen)) (setf (view-top view) nil)))))
