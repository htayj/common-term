;;;; Shaped cells in the CPU rasterizer, with no display connection.
(in-package #:lispterm.display)

(defparameter *shape-font* (shaping-test-font-file "common-term/CommonTermShape.ttf")
  "Boxes with two kinds of ligature, a stylistic set and marks; see tests/fonts/make-fonts.py.")
(defparameter *plain-font* (shaping-test-font-file "common-term/CommonTermPlain.ttf")
  "The same boxes with nothing to shape them.")
(defparameter *fira-font* (shaping-test-font-file "truetype/FiraCode-Regular.ttf"))
(defparameter *dejavu-font* (shaping-test-font-file "truetype/DejaVuSansMono.ttf"))
(defparameter *lohit-font* (shaping-test-font-file "truetype/Lohit-Devanagari.ttf"))
(defparameter *terminus-font* (shaping-test-font-file "terminus/ter-u16n.otb"))

(defparameter *shaping-test-fonts*
  `((,*shape-font* 16)
    (,*fira-font* 15 :fallbacks (,*dejavu-font* ,*lohit-font*))
    (,*fira-font* 14 :bold ,(shaping-test-font-file "truetype/FiraCode-Bold.ttf"))
    (,*dejavu-font* 14 :fallbacks (,*lohit-font*))
    (,*terminus-font* 16 :fallbacks (,*fira-font* ,*lohit-font*)))
  "The fonts the generated rows are drawn with, as arguments of LOAD-FONT.")

(defun shaping-test-cells (text &rest fields)
  "A cell for each character of TEXT, a mark joining the cell before it."
  (let ((cells '()))
    (loop for char across text
          do (if (and cells (mark-p char))
                 (setf (cell-combining (first cells))
                       (append (cell-combining (first cells)) (list char)))
                 (push (apply #'make-cell :char char (append fields '(:fg #xffffff :bg 0))) cells)))
    (nreverse cells)))

(defun shaping-test-display (font columns &optional (rows 1))
  (let ((d (make-display :font font :owner sb-thread:*current-thread*)))
    (resize-display d (* columns (font-width font)) (* rows (font-height font)))
    d))

(defun shaping-test-grid (rows)
  "A grid of the lists of cells ROWS, which are equally long."
  (let ((grid (make-array (list (length rows) (length (first rows))))))
    (loop for row in rows for index from 0
          do (loop for cell in row for column from 0
                   do (setf (aref grid index column) cell)))
    grid))

(defun shaping-test-frame (font cells &rest arguments)
  "The pixels of CELLS drawn as the one row of a new display."
  (let ((d (shaping-test-display font (length cells))))
    (apply #'draw-frame d (shaping-test-grid (list cells)) arguments)
    (copy-seq (display-framebuffer d))))

(defun ink-p (pixels width x y) (/= #xff000000 (aref pixels (+ x (* y width)))))

(defun inked-columns (pixels width)
  (loop for x below width
        when (loop for y below (floor (length pixels) width) thereis (ink-p pixels width x y))
          collect x))

(defun inked-rows (pixels width from to)
  "The rows with ink between the columns FROM and TO."
  (loop for y below (floor (length pixels) width)
        when (loop for x from from below to thereis (ink-p pixels width x y))
          collect y))

(defun differing-columns (a b width cell-width)
  "The cells in which the pixels A and B, WIDTH across, differ."
  (remove-duplicates
   (loop for index below (length a)
         unless (= (aref a index) (aref b index))
           collect (floor (mod index width) cell-width))))

(defun shaped-columns (font cells)
  "The columns of CELLS that shaping gives a tile, with both halves of a wide cell."
  (let ((shapes (row-shapes font (coerce cells 'vector) nil)))
    (when shapes
      (loop for cell in cells for column from 0
            when (aref shapes column)
              append (loop for part below (max 1 (cell-width cell)) collect (+ column part))))))

;;; The shaper: direction and script.
(let ((shaper (open-shaper *dejavu-font* 0 20))
      (salam (coerce (mapcar #'code-char '(#x633 #x644 #x627 #x645)) 'string)))
  (let ((joined (shape-text shaper salam :direction :rtl))
        (named (shape-text shaper salam :direction :rtl :script "Arab"))
        (forward (shape-text shaper salam :direction :ltr)))
    ;; Read from right to left the glyph of the last letter comes first, and lam and
    ;; alef are one glyph.
    (assert (equal '(3 1 0) (mapcar #'shaped-glyph-cluster joined)))
    (assert (equal (mapcar #'shaped-glyph-index joined) (mapcar #'shaped-glyph-index named)))
    (assert (equal '(0 1 2 3) (mapcar #'shaped-glyph-cluster forward)))
    (assert (notany (lambda (glyph) (= (shaped-glyph-index glyph) (shaper-glyph shaper (char salam 0))))
                    joined))
    ;; A script that does not join takes no joined forms.
    (assert (equal (list (shaper-glyph shaper #\a) (shaper-glyph shaper #\b))
                   (mapcar #'shaped-glyph-index
                           (shape-text shaper "ab" :direction :ltr :script "Latn")))))
  (assert (shaper-substitutes-p shaper))
  (close-shaper shaper))
(let ((shaper (open-shaper *plain-font* 0 20)))
  (assert (not (shaper-substitutes-p shaper)))
  (assert (zerop (hash-table-count (substituted-glyphs shaper nil))))
  (close-shaper shaper))
(let ((shaper (open-shaper *shape-font* 0 20)))
  (flet ((inputs (&rest features)
           (let ((glyphs (substituted-glyphs shaper features)))
             (remove-if-not (lambda (char) (gethash (shaper-glyph shaper char) glyphs)) "abcfix->=01"))))
    (assert (equal "fix->" (inputs)))
    (assert (equal "fi" (inputs "-calt")))
    (assert (equal "" (inputs "-calt" "-liga")))
    (assert (equal "afix->" (inputs "ss01"))))
  (close-shaper shaper))
(assert (handler-case (progn (load-font *shape-font* 16 :features '("not a feature!")) nil)
          (error () t)))
(assert (handler-case (progn (load-font *shape-font* 16 :ligatures :sometimes) nil)
          (error () t)))
(format t "DISPLAY SHAPER DIRECTIONS AND FEATURES PASS~%")

;;; Ligatures are drawn across their cells, and broken up by the cursor.
(let* ((font (load-font *shape-font* 20)) (plain (load-font *plain-font* 20))
       (cw (font-width font)) (ch (font-height font)))
  (assert (= cw (font-width plain)))
  (flet ((frame (font text &rest arguments)
           (apply #'shaping-test-frame font (shaping-test-cells text) arguments)))
    (let* ((text "a->b fi 1x0") (width (* cw (length text)))
           (shaped (frame font text)) (unshaped (frame plain text)))
      ;; The arrow crosses from the cell of the hyphen into that of the greater sign,
      ;; and the one glyph of f and i fills the gap between their cells.
      (assert (inked-rows shaped width (1- (* 2 cw)) (1+ (* 2 cw))))
      (assert (null (inked-rows unshaped width (1- (* 2 cw)) (1+ (* 2 cw)))))
      (assert (inked-rows shaped width (1- (* 6 cw)) (1+ (* 6 cw))))
      (assert (null (inked-rows unshaped width (1- (* 6 cw)) (1+ (* 6 cw)))))
      ;; Only the cells of the ligatures and of the letter between digits change.
      (assert (equal '(1 2 5 6 9) (sort (differing-columns shaped unshaped width cw) #'<)))
      (assert (equal '(1 2 5 6 9) (shaped-columns font (shaping-test-cells text))))
      ;; The cursor on either cell of a ligature gives its characters back, and
      ;; nothing else changes.
      (dolist (column '(1 2))
        (let ((broken (frame font text :cursor-row 0 :cursor-col column :cursor-visible nil)))
          (assert (equal '(5 6 9) (sort (differing-columns broken unshaped width cw) #'<)))))
      (assert (equalp shaped (frame font text :cursor-row 0 :cursor-col 0 :cursor-visible nil)))
      (assert (equalp shaped (frame font text :cursor-row 0 :cursor-col 3 :cursor-visible nil)))
      (assert (equalp shaped (frame font text :cursor-row 1 :cursor-col 1 :cursor-visible nil)))
      (assert (equal '(1 2 5 6) (sort (differing-columns (frame font text :cursor-row 0 :cursor-col 9
                                                                          :cursor-visible nil)
                                                         unshaped width cw)
                                      #'<)))
      ;; A change of look ends a run, and a blank does.
      (let ((cells (shaping-test-cells "->")))
        (setf (cell-bold (second cells)) t)
        (assert (null (shaped-columns font cells))))
      (assert (null (shaped-columns font (shaping-test-cells "- >"))))
      ;; Without shaping at all the font draws as the one that has nothing to shape with.
      (assert (equalp unshaped (let ((*shape-cells* nil)) (frame font text))))))
  (close-font font) (close-font plain))
(let* ((never (load-font *shape-font* 20 :ligatures :never))
       (always (load-font *shape-font* 20 :ligatures :always))
       (cursor (load-font *shape-font* 20)) (plain (load-font *plain-font* 20))
       (set (load-font *shape-font* 20 :features '("ss01")))
       (off (load-font *shape-font* 20 :features '("-calt")))
       (cells (shaping-test-cells "a->b fi 1x0")) (cw (font-width plain))
       (width (* cw (length cells))))
  (flet ((frame (font &rest arguments) (apply #'shaping-test-frame font cells arguments)))
    (assert (equalp (frame plain) (frame never)))
    (assert (null (shaped-columns never cells)))
    (assert (equalp (frame cursor) (frame always)))
    (assert (equalp (frame always) (frame always :cursor-row 0 :cursor-col 2 :cursor-visible nil)))
    (assert (not (equalp (frame cursor) (frame cursor :cursor-row 0 :cursor-col 2 :cursor-visible nil))))
    ;; A feature turned off leaves its ligature apart and the others joined; a
    ;; stylistic set changes its letter where nothing else would.
    (assert (equal '(5 6) (sort (differing-columns (frame off) (frame plain) width cw) #'<)))
    (assert (equal '(0 1 2 5 6 9) (sort (differing-columns (frame set) (frame plain) width cw) #'<))))
  (mapc #'close-font (list never always cursor plain set off)))
;;; A change of font takes the ligature mode and the features with it, and another
;;; size keeps them.
(let* ((cells (shaping-test-cells "a->b fi 1x0"))
       (d (shaping-test-display (load-font *shape-font* 20) (length cells)))
       (grid (shaping-test-grid (list cells))))
  (flet ((shaped ()
           (draw-frame d grid)
           (loop for column below (display-columns d)
                 when (cell-shape (aref (display-grid d) 0 column)) collect column)))
    (assert (equal '(1 2 5 6 9) (shaped)))
    (change-font d :font-path *shape-font* :font-size 20 :ligatures :never)
    (assert (null (shaped)))
    (change-font d :font-path *shape-font* :font-size 20 :font-features '("-liga"))
    (assert (equal '(1 2 9) (shaped)))
    ;; A size larger the window holds a column less, and the letter that changed
    ;; between two digits has lost the second.
    (change-font-size d :up)
    (assert (= 10 (display-columns d)))
    (assert (equal '(1 2) (shaped)))
    (assert (equal '("-liga") (font-features (display-font d)))))
  (close-font (display-font d)))
(format t "DISPLAY LIGATURES ACROSS CELLS PASS~%")

;;; Marks sit where the font puts them, not at the origin.
(let* ((font (load-font *shape-font* 40)) (cw (font-width font)) (ch (font-height font))
       (acute (code-char #x301)) (below (code-char #x323)))
  (flet ((rows (text) (inked-rows (shaping-test-frame font (shaping-test-cells text)) cw 0 cw))
         (columns (text) (inked-columns (shaping-test-frame font (shaping-test-cells text)) cw)))
    (let ((letter (rows "c")) (marked (rows (coerce (list #\c acute) 'string)))
          (under (rows (coerce (list #\c below) 'string))))
      ;; The mark of the font lies 600 to 700 units up; its anchor lifts it 120 more,
      ;; clear of the letter, which ends at 400.
      (assert (subsetp letter marked))
      (let ((mark (set-difference marked letter)))
        (assert mark)
        (assert (< (reduce #'max mark) (reduce #'min letter))))
      (assert (> (reduce #'max (set-difference under letter)) (reduce #'max letter)))
      ;; A mark does not move the letter, and stays within its cell.
      (assert (equal (columns "c") (columns (coerce (list #\c acute) 'string))))))
  (assert (equal '(0) (shaped-columns font (shaping-test-cells (coerce (list #\c acute #\b) 'string)))))
  (assert (< ch 60))
  (close-font font))
(format t "DISPLAY MARKS PLACED BY THE FONT PASS~%")

;;; Letters that join: only in a run read from right to left, each in its cell.
(let* ((font (load-font *dejavu-font* 20)) (cw (font-width font))
       (seen (coerce (mapcar #'code-char '(#x645 #x627 #x644 #x633)) 'string)))
  (flet ((cells (rtl) (shaping-test-cells seen :rtl rtl)))
    (let ((joined (shaping-test-frame font (cells t)))
          (apart (shaping-test-frame font (cells nil)))
          (width (* 4 cw)))
      ;; Seen from the left: mim, then lam and alef as one glyph at the right of their
      ;; two cells, then sin, which the lam reaches.
      (assert (equal '(0 1 2 3) (shaped-columns font (cells t))))
      (assert (not (equalp joined apart)))
      (assert (inked-rows joined width (1- (* 3 cw)) (1+ (* 3 cw))))
      (assert (null (inked-rows joined width cw (* 2 cw))))
      (assert (inked-rows joined width 0 cw))
      ;; Not marked as read from right to left, each letter stands alone in its cell.
      (dotimes (column 4) (assert (inked-rows apart width (* column cw) (* (1+ column) cw))))
      ;; The cursor does not break up letters that join.
      (assert (equal '(0 1 2 3)
                     (let ((d (shaping-test-display font 4)))
                       (draw-frame d (shaping-test-grid (list (cells t)))
                                   :cursor-row 0 :cursor-col 2 :cursor-visible nil)
                       (loop for column below 4
                             when (cell-shape (aref (display-grid d) 0 column)) collect column))))))
  ;; A bracket in such a run is left to the code that mirrored it.
  (assert (null (shaped-columns font (shaping-test-cells "(" :rtl t))))
  (close-font font))
;;; A script that reorders, from a fallback of a bitmap font: the vowel sign that is
;;; written after its consonant is drawn before it, across the cells of both.
(let* ((font (load-font *terminus-font* 16 :fallbacks (list *lohit-font*)))
       (ki (shaping-test-cells (coerce (mapcar #'code-char '(#x915 #x93f)) 'string)))
       (ka (shaping-test-cells (string (code-char #x915)))))
  (assert (font-may-shape-p font))
  (assert (equal '(0 1) (shaped-columns font ki)))
  (assert (equal '(0) (shaped-columns font ka)))
  (assert (null (shaped-columns font (shaping-test-cells "plain text -> !== fi"))))
  (let ((frame (shaping-test-frame font ki)) (cw (font-width font)))
    (assert (inked-rows frame (* 2 cw) 0 cw))
    (assert (inked-rows frame (* 2 cw) cw (* 2 cw))))
  (close-font font))
;;; Text the terminal lays out from right to left reaches the display marked so, and
;;; is joined; a bracket in it was mirrored already and is left alone.
(let ((screen (lispterm.engine:make-screen :columns 12 :rows 2))
      (font (load-font *dejavu-font* 16)))
  (lispterm.engine:feed
   screen (babel:string-to-octets
           (format nil "ab ~A (~A) cd" (coerce (mapcar #'code-char '(#x633 #x644 #x627 #x645)) 'string)
                   (code-char #x628))
           :encoding :utf-8))
  (let* ((grid (lispterm::reorder-grid
                (lispterm::screen-grid screen)
                (lispterm.engine:line-orders screen (lispterm.engine:top-line screen)
                                             (lispterm.engine:rows screen))))
         (cells (loop for column below 12 collect (aref grid 0 column))))
    (assert (equal '(#x61 #x62 #x20 #x28 #x628 #x29 #x20 #x645 #x627 #x644 #x633 #x20)
                   (mapcar (lambda (cell) (char-code (cell-char cell))) cells)))
    (assert (equal '(3 4 5 6 7 8 9 10)
                   (loop for cell in cells for column from 0 when (cell-rtl cell) collect column)))
    (assert (equal '(4 7 8 9 10) (shaped-columns font cells)))
    ;; The four letters are drawn as the same letters marked by hand.
    (let ((cw (font-width font)) (ch (font-height font))
          (frame (shaping-test-frame font cells))
          (word (shaping-test-frame
                 font (shaping-test-cells (coerce (mapcar #'code-char '(#x645 #x627 #x644 #x633)) 'string)
                                          :rtl t))))
      (dotimes (y ch)
        (dotimes (x (* 4 cw))
          (assert (eq (ink-p frame (* 12 cw) (+ x (* 7 cw)) y) (ink-p word (* 4 cw) x y)))))))
  (close-font font))
(assert (not (font-may-shape-p (load-font *terminus-font* 16))))
(format t "DISPLAY JOINED AND REORDERED SCRIPTS PASS~%")

;;; A font with nothing to shape with, and plain text in one that has, cost no shaping.
(let ((count *shaped-run-count*)
      (text "The quick brown fox jumps over 0123456789 lazy dogs () [] {} <= -> != fi"))
  (dolist (arguments `((,*plain-font* 16) (,*terminus-font* 16)
                       (,*terminus-font* 16 :fallbacks (,*dejavu-font*))))
    (let* ((font (apply #'load-font arguments)) (d (shaping-test-display font 72 30))
           (grid (shaping-test-grid (loop repeat 30 collect (shaping-test-cells text)))))
      (draw-frame d grid :cursor-row 3 :cursor-col 4)
      (draw-frame d grid :cursor-row 4 :cursor-col 9)
      (close-font font)))
  (assert (= count *shaped-run-count*))
  ;; A font that has substitutions shapes a word that could take one, once, however
  ;; often and wherever it is drawn: DejaVu Sans Mono has other forms of i and j, to go
  ;; under marks, and Fira Code has ligatures.
  (loop for (name most) in `((,*dejavu-font* 3) (,*fira-font* 15))
        do (let* ((font (load-font name 16)) (d (shaping-test-display font 72 30))
                  (grid (shaping-test-grid (loop repeat 30 collect (shaping-test-cells text))))
                  (count *shaped-run-count*))
             (draw-frame d grid :cursor-row 3 :cursor-col 4)
             (let ((shaped (- *shaped-run-count* count)))
               (assert (<= 1 shaped most))
               (draw-frame (shaping-test-display font 72 30) grid :cursor-row 7 :cursor-col 70)
               (draw-frame d grid :cursor-row 9 :cursor-col 1)
               (assert (= shaped (- *shaped-run-count* count))))
             (close-font font))))
(format t "DISPLAY NO SHAPING OF PLAIN TEXT PASS~%")

;;; Generated rows.
(defun call-with-shaping-fonts (function)
  "Call FUNCTION with each of *SHAPING-TEST-FONTS* and its place among them."
  (loop for arguments in *shaping-test-fonts* for index from 0
        do (let ((font (apply #'load-font arguments)))
             (unwind-protect (funcall function font index) (close-font font)))))

(defmacro with-seed ((state seed) &body body)
  "Run BODY with a random STATE of SEED, naming the seed when it fails."
  `(let ((,state (sb-ext:seed-random-state ,seed)))
     (handler-case (progn ,@body)
       (error (condition) (error "With seed ~D: ~A" ,seed condition)))))

;;; Shaping changes pixels only in the cells of what it shaped, and a tile is as large
;;; as its cells.
(let ((rows 0) (shaped 0))
  (call-with-shaping-fonts
   (lambda (font index)
     (dotimes (iteration 120)
       (let ((seed (+ iteration (* 1000 index))))
         (with-seed (state seed)
           (let* ((cells (generated-shaping-row state (+ 4 (random 28 state))))
                  (cw (font-width font)) (width (* cw (length cells)))
                  (columns (shaped-columns font cells))
                  (drawn (shaping-test-frame font cells))
                  (unshaped (let ((*shape-cells* nil)) (shaping-test-frame font cells)))
                  (shapes (row-shapes font (coerce cells 'vector) nil)))
             (incf rows)
             (when columns (incf shaped))
             (assert (subsetp (differing-columns drawn unshaped width cw) columns))
             (loop for cell in cells for column from 0
                   for tile = (and shapes (aref shapes column))
                   when tile
                     do (assert (plusp (cell-width cell)))
                        (assert (= (length (tile-coverage tile))
                                   (* (cell-width cell) cw (font-height font)))))
             ;; Drawn again, in another display, the row is the same.
             (assert (equalp drawn (shaping-test-frame font cells)))))))))
  (assert (> shaped (floor rows 2)))
  (format t "DISPLAY ~D GENERATED ROWS SHAPED WITHIN THEIR CELLS PASS (~D with shaped cells)~%"
          rows shaped))

;;; With ligatures turned off, text of single characters is drawn as without shaping.
(let ((rows 0))
  (dolist (arguments `((,*shape-font* 16) (,*fira-font* 15) (,*fira-font* 22 :features ("-ss01"))
                       (,*terminus-font* 16 :fallbacks (,*fira-font*))))
    (let ((font (apply #'load-font (append arguments '(:ligatures :never))))
          (joining (apply #'load-font arguments)) (differing 0))
      (dotimes (iteration 100)
        (with-seed (state (+ iteration (* 1000 rows)))
          (let* ((cells (generated-shaping-row state (+ 4 (random 28 state)) :plain t))
                 (unshaped (let ((*shape-cells* nil)) (shaping-test-frame font cells))))
            (incf rows)
            (assert (equalp unshaped (shaping-test-frame font cells)))
            (unless (equalp unshaped (shaping-test-frame joining cells)) (incf differing)))))
      ;; The rows do have ligatures to turn off.
      (assert (or (> differing 50) (bitmap-font-p font)))
      (close-font font) (close-font joining)))
  (format t "DISPLAY ~D GENERATED ROWS WITHOUT LIGATURES AS UNSHAPED PASS~%" rows))

;;; However the cursor moves and the cells change, the window shows what one drawing
;;; of the whole frame would.
(defun changed-shaping-grid (grid state)
  "GRID with a few of its cells replaced by others of the same row."
  (let ((new (make-array (array-dimensions grid))))
    (dotimes (index (array-total-size grid))
      (setf (row-major-aref new index) (row-major-aref grid index)))
    (loop repeat (random 4 state)
          do (let ((row (random (array-dimension grid 0) state))
                   (column (random (array-dimension grid 1) state)))
               (unless (or (zerop (cell-width (aref new row column)))
                           (= 2 (cell-width (aref new row column))))
                 (setf (aref new row column)
                       (make-cell :char (char "=->!fi x" (random 8 state))
                                  :fg (cell-fg (aref new row column))
                                  :bg (cell-bg (aref new row column)))))))
    new))

(let ((steps 0) (broken 0))
  (call-with-shaping-fonts
   (lambda (font index)
     (dotimes (iteration 40)
       (with-seed (state (+ iteration (* 1000 index)))
         (let* ((columns (+ 6 (random 20 state))) (rows 3)
                (grid (shaping-test-grid (loop repeat rows
                                               collect (generated-shaping-row state columns
                                                                              :plain (zerop (random 2 state))))))
                (d (shaping-test-display font columns rows))
                (cursor (list :cursor-row 0 :cursor-col 0 :cursor-visible t)))
           (draw-frame d grid)
           (dotimes (step 10)
             (setf cursor (list :cursor-row (random rows state) :cursor-col (random columns state)
                                :cursor-visible (plusp (random 4 state))
                                :cursor-shape (nth (random 3 state) '(:block :underline :bar))))
             (if (zerop (random 3 state))
                 (progn (setf grid (changed-shaping-grid grid state))
                        (apply #'draw-frame d grid cursor))
                 (set-cursor d (getf cursor :cursor-row) (getf cursor :cursor-col)
                             :visible (getf cursor :cursor-visible)
                             :shape (getf cursor :cursor-shape)))
             (let ((whole (shaping-test-display font columns rows)))
               (apply #'draw-frame whole grid cursor)
               (assert (equalp (display-framebuffer d) (display-framebuffer whole)))
               (let ((row (getf cursor :cursor-row)))
                 (unless (equal (loop for column below columns
                                      when (cell-shape (aref (display-grid whole) row column))
                                        collect column)
                                (loop for column below columns
                                      when (aref (or (row-shapes font
                                                                 (coerce (loop for column below columns
                                                                               collect (aref grid row column))
                                                                         'vector)
                                                                 nil)
                                                     (make-array columns :initial-element nil))
                                                 column)
                                        collect column))
                   (incf broken))))
             (incf steps)))))))
  (assert (> broken 20))
  (format t "DISPLAY ~D GENERATED MOVES OF THE CURSOR LEAVE NOTHING STALE PASS (~D broke a ligature)~%"
          steps broken))

;;; A row drawn in pieces is the row drawn whole.
(let ((rows 0))
  (call-with-shaping-fonts
   (lambda (font index)
     (dotimes (iteration 50)
       (with-seed (state (+ iteration (* 1000 index)))
         (let* ((columns (+ 6 (random 24 state)))
                (cells (generated-shaping-row state columns))
                (d (shaping-test-display font columns))
                (whole (shaping-test-display font columns)))
           (draw-cells whole 0 0 cells)
           (loop with done = (make-array columns :initial-element nil)
                 until (every #'identity done)
                 do (let* ((start (random columns state))
                           (end (min columns (+ start 1 (random 6 state)))))
                      (draw-cells d 0 start (subseq cells start end))
                      (fill done t :start start :end end)))
           (assert (equalp (display-framebuffer d) (display-framebuffer whole)))
           (incf rows))))))
  (format t "DISPLAY ~D GENERATED ROWS DRAWN IN PIECES PASS~%" rows))

;;; The caches stay within their limits, and what was forgotten is drawn again alike.
(let ((*shaped-runs-kept* 40) (*shaped-groups-kept* 25) (emptied 0) (rows 0))
  (call-with-shaping-fonts
   (lambda (font index)
     (let ((kept '()) (most 0))
       (dotimes (iteration 150)
         (with-seed (state (+ iteration (* 1000 index)))
           (let* ((cells (generated-shaping-row state (+ 4 (random 28 state))))
                  (frame (shaping-test-frame font cells)))
             (when (< (length kept) 12) (push (cons cells frame) kept))
             (incf rows)
             (loop for drawer in (remove-duplicates
                                  (list* font
                                         (append (loop for (nil face) on (font-faces font) by #'cddr
                                                       unless (deferred-font-p face) collect face)
                                                 (loop for fallback in (font-fallbacks font)
                                                       when (and (deferred-font-p fallback)
                                                                 (deferred-font-font fallback))
                                                         collect (deferred-font-font fallback)))))
                   for shaping = (font-shaping drawer)
                   when (face-shaping-p shaping)
                     do (let ((runs (hash-table-count (face-shaping-runs shaping)))
                              (groups (hash-table-count (face-shaping-groups shaping))))
                          (assert (<= runs *shaped-runs-kept*))
                          (assert (<= groups *shaped-groups-kept*))
                          (when (< runs most) (incf emptied))
                          (when (eq drawer font) (setf most runs)))))))
       (loop for (cells . frame) in kept
             do (assert (equalp frame (shaping-test-frame font cells)))))))
  (assert (plusp emptied))
  (format t "DISPLAY ~D GENERATED ROWS IN BOUNDED CACHES PASS (emptied ~D times)~%" rows emptied))
