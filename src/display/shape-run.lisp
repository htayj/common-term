;;;; Shaping the cells of a row: ligatures, the joined and reordered letters of scripts
;;;; that have them, and marks placed where the font says. The cells of a run are shaped
;;;; together, the glyphs that differ from the plain ones are drawn into one strip of
;;;; coverage, and each cell shows its piece of the strip, so that both renderers compose
;;;; the same dots and every character keeps its cell.

(in-package #:lispterm.display)

(defvar *shaping-count* 0
  "The number of the last FACE-SHAPING made, which tells the glyphs of fonts apart.")

(defparameter *shaped-runs-kept* 4096
  "How many shaped runs one font keeps before it forgets them all.")

(defparameter *shaped-groups-kept* 2048
  "How many drawn groups of cells one font keeps before it forgets them all.")

(defvar *shaped-run-count* 0
  "How many runs were given to HarfBuzz, for measuring what the caches save.")

(defstruct (face-shaping (:constructor make-face-shaping (id shaper features plain-features)))
  "How one font that draws is shaped. FEATURES are those of text in a script that must
be shaped and PLAIN-FEATURES those of other text, where ligatures may be turned off.
INPUTS is a table of the glyphs a substitution may change, :UNKNOWN before it is asked
for. ACTIVE remembers which characters have such a glyph, RUNS what runs became and
GROUPS the tiles that were drawn."
  id shaper features plain-features (inputs :unknown)
  (active (make-hash-table)) (runs (make-hash-table :test 'equal))
  (groups (make-hash-table :test 'equal)))

(defstruct (tile (:constructor make-tile (coverage name)))
  "The piece of a shaped strip that one cell shows, or the two halves of a wide one.
NAME tells its dots from all others drawn with the same style."
  coverage name)

(defun same-shape-p (a b)
  (or (eq a b) (and a b (string= (tile-name a) (tile-name b)))))

(defun font-ligatures (font)
  "When FONT joins characters in ligatures: :NEVER, :ALWAYS, or :CURSOR, which is always
but for the ligature the cursor is on."
  (let ((recipe (font-recipe font)))
    (or (and recipe (font-recipe-ligatures recipe)) :cursor)))

(defun font-features (font)
  (let ((recipe (font-recipe font)))
    (and recipe (font-recipe-features recipe))))

(defparameter *ligature-features* '("-liga" "-clig" "-calt" "-dlig")
  "What turns off the features that fonts make ligatures with.")

(defun outline-of (drawer)
  "The font whose outlines DRAWER draws, or NIL when it draws dots."
  (let ((font (if (fitted-font-p drawer) (fitted-font-inner drawer) drawer)))
    (and (freetype-font-p font) (not (emoji-font-p font)) (font-scalable-p font)
         (font-path font) font)))

(defun drawer-shaping (main drawer)
  "The FACE-SHAPING of DRAWER, a font that draws for MAIN, or NIL when it has none:
bitmap fonts are not shaped."
  (let ((state (font-shaping drawer)))
    (when (null state)
      (let ((outline (outline-of drawer)) (features (font-features main)))
        (setf state
              (or (and outline
                       ; mallet:suppress no-ignore-errors -- text of a font that cannot be shaped is drawn unshaped
                       (ignore-errors
                        (make-face-shaping
                         (incf *shaping-count*)
                         (open-shaper (font-path outline) (font-index outline) (font-size outline))
                         features
                         (if (eq :never (font-ligatures main))
                             (append *ligature-features* features)
                             features))))
                  :none)
              (font-shaping drawer) state)))
    (and (face-shaping-p state) state)))

(defun close-font-shaping (font)
  (let ((state (shiftf (font-shaping font) :none)))
    (when (face-shaping-p state) (close-shaper (face-shaping-shaper state)))))

(defvar *shape-cells* t
  "Whether cells are shaped at all. Without it every cell is drawn by itself.")

(defun font-may-shape-p (font)
  "Whether any cell drawn with FONT could be shaped. A bitmap font alone never is."
  (and *shape-cells*
       (or (font-fallbacks font) (font-faces font) (drawer-shaping font font))
       t))

(defun substitution-input-p (shaping char)
  "Whether a substitution of the font could change the glyph of CHAR."
  (multiple-value-bind (active found-p) (gethash char (face-shaping-active shaping))
    (if found-p
        active
        (let ((inputs (face-shaping-inputs shaping)) (shaper (face-shaping-shaper shaping)))
          (when (eq inputs :unknown)
            (setf inputs (and (shaper-substitutes-p shaper)
                              (substituted-glyphs shaper (face-shaping-plain-features shaping)))
                  (face-shaping-inputs shaping) inputs))
          (when (> (hash-table-count (face-shaping-active shaping)) 65536)
            (clrhash (face-shaping-active shaping)))
          (setf (gethash char (face-shaping-active shaping))
                (and inputs (gethash (shaper-glyph shaper char) inputs) t))))))

;;; The cells that may be shaped, and with what.

(defparameter *plain-scripts*
  '(:latin :greek :cyrillic :armenian :georgian :common :inherited :han :hiragana :katakana
    :hangul :bopomofo :yi :cherokee :canadian-aboriginal :ethiopic :braille :coptic :unknown)
  "The scripts whose letters stand each for itself, unless a font has ligatures of them.")

(defun character-script (char)
  "The script of CHAR, or NIL when it goes with the script of its neighbours."
  (if (< (char-code char) #x370)
      (and (alpha-char-p char) :latin)
      (let ((script (sb-unicode:script char)))
        (unless (member script '(:common :inherited :unknown)) script))))

(defun complex-character-p (char)
  "Whether CHAR is of a script that cannot be shown without shaping."
  (and (>= (char-code char) #x590)
       (not (member (sb-unicode:script char) *plain-scripts*))))

(defun right-to-left-character-p (char)
  (and (>= (char-code char) #x590) (member (sb-unicode:bidi-class char) '(:r :al)) t))

(defstruct unit
  "A cell that may be shaped: where it lies, what would draw it unshaped, and how."
  column span cell drawer shaping strike slant characters script active complex direction)

(defun cell-drawer (font cell)
  "The font that draws the characters of CELL, whether its dots have still to be struck
twice and to be slanted, and the characters it shows the cell with when unshaped."
  (let ((char (cell-char cell)) (combining (cell-combining cell))
        (bold (and (cell-bold cell) t)) (italic (and (cell-italic cell) t)))
    (if (and (null combining) (not bold) (not italic) (font-draws-p font char))
        (values font nil nil nil)
        (let ((characters (if combining
                              (cluster-characters (cluster-font font char combining) char combining)
                              (list char))))
          (multiple-value-bind (drawer strike slant) (glyph-face font characters bold italic)
            (values drawer strike slant (and combining characters)))))))

(defun cell-unit (font cell column)
  "CELL at COLUMN as a UNIT, or NIL when it is drawn as it always was: a blank, a
downloaded glyph, sized text, an emoji in colour, or text of a font that is not shaped."
  (let ((char (cell-char cell)) (combining (cell-combining cell)))
    (unless (or (and (null combining) (char= char #\Space))
                (cell-glyph cell) (cell-block cell)
                (and (cell-rtl cell) (sb-unicode:mirrored-p char))
                (and (font-emoji font) (emoji-candidate-p char combining)
                     (cell-color-glyph font cell)))
      (multiple-value-bind (drawer strike slant characters) (cell-drawer font cell)
        (let ((shaping (drawer-shaping font drawer)))
          (when shaping
            (let ((complex (or (complex-character-p char) (some #'complex-character-p combining))))
              (make-unit :column column :span (max 1 (cell-width cell)) :cell cell
                         :drawer drawer :shaping shaping :strike strike :slant slant
                         :characters characters :script (character-script char)
                         :complex complex
                         :active (and (or combining complex (substitution-input-p shaping char)) t)
                         :direction (cond ((cell-rtl cell) :run)
                                          ((right-to-left-character-p char) :alone))))))))))

(defun same-attributes-p (a b)
  "Whether the cells A and B are drawn alike but for their characters."
  (and (eql (cell-fg a) (cell-fg b)) (eql (cell-bg a) (cell-bg b))
       (eq (not (cell-bold a)) (not (cell-bold b)))
       (eq (not (cell-italic a)) (not (cell-italic b)))
       (eq (not (cell-inverse a)) (not (cell-inverse b)))
       (eql (cell-underline-style a) (cell-underline-style b))
       (eql (cell-underline-color a) (cell-underline-color b))
       (eq (not (cell-faint a)) (not (cell-faint b)))
       (eq (not (cell-strike a)) (not (cell-strike b)))
       (eq (not (cell-overline a)) (not (cell-overline b)))
       (eq (not (cell-conceal a)) (not (cell-conceal b)))
       (eql (cell-blink a) (cell-blink b)) (eql (cell-line-size a) (cell-line-size b))))

(defun continues-run-p (script before unit)
  "Whether UNIT is shaped together with BEFORE, the cell to its left, in a run of SCRIPT."
  (and (= (unit-column unit) (+ (unit-column before) (unit-span before)))
       (eq (unit-drawer unit) (unit-drawer before))
       (eq (unit-strike unit) (unit-strike before)) (eq (unit-slant unit) (unit-slant before))
       (eq (unit-direction unit) (unit-direction before))
       (not (eq :alone (unit-direction unit)))
       (or (null script) (null (unit-script unit)) (eq script (unit-script unit)))
       (same-attributes-p (unit-cell unit) (unit-cell before))))

;;; A run: its glyphs, the cells they change, and the tiles of those cells.

(defun run-key (units rtl complex)
  "A string that tells a run from every other that its font would shape differently."
  (let* ((first (aref units 0))
         (length (loop for unit across units
                       sum (+ 2 (length (cell-combining (unit-cell unit))))))
         (key (make-string (1+ length))) (index 0))
    (flet ((add (char) (setf (char key index) char) (incf index)))
      (add (code-char (+ 1 (if rtl 1 0) (if complex 2 0)
                         (if (unit-strike first) 4 0) (if (unit-slant first) 8 0))))
      (loop for unit across units for cell = (unit-cell unit)
            do (add (cell-char cell))
               (mapc #'add (cell-combining cell))
               (add (code-char (unit-span unit)))))
    key))

(defun blit-glyph (face glyph out width height left top)
  "Add glyph number GLYPH of FACE to the coverage OUT, WIDTH by HEIGHT, with its origin
LEFT dots from the left and its baseline TOP rows down. What lies outside is cut off."
  (when (zerop (%ft-load-glyph face glyph (logior +ft-load-render+ +ft-load-target-light+)))
    (let* ((slot (face-slot face)) (buffer (slot-buffer slot)) (pitch (slot-pitch slot))
           (mode (slot-pixel-mode slot))
           (left (+ left (slot-left slot))) (top (- top (slot-top slot))))
      (when (member mode '(1 2))
        (dotimes (y (slot-rows slot))
          (let ((dy (+ top y)))
            (when (< -1 dy height)
              (dotimes (x (slot-width slot))
                (let ((dx (+ left x)))
                  (when (< -1 dx width)
                    (let ((ink (if (= mode 1)
                                   (if (logbitp (- 7 (mod x 8))
                                                (cffi:mem-ref buffer :unsigned-char
                                                              (+ (* y pitch) (floor x 8))))
                                       255 0)
                                   (cffi:mem-ref buffer :unsigned-char (+ (* y pitch) x))))
                          (index (+ dx (* dy width))))
                      (when (> ink (aref out index)) (setf (aref out index) ink)))))))))))))

(defun group-name (shaping width strike slant placements pieces)
  "A string naming the dots of a group of cells WIDTH dots across. It begins as no
cluster and no downloaded glyph does."
  (with-standard-io-syntax
    (format nil "~C~C~D ~D ~D~{ ~D~}:~{ ~D~}" (code-char 0) (code-char 0)
            (face-shaping-id shaping) (+ (if strike 1 0) (if slant 2 0)) width
            (mapcar #'car pieces)
            (loop for (glyph x y) in placements collect glyph collect x collect y))))

(defun draw-group (drawer shaping width strike slant placements pieces)
  "The tiles of a group of cells WIDTH dots across: PLACEMENTS lists each glyph with
where its origin lies from the left of the group and above the baseline, and PIECES
where each cell begins and how wide it is."
  (let ((name (group-name shaping width strike slant placements pieces))
        (groups (face-shaping-groups shaping)))
    (or (gethash name groups)
        (let* ((height (font-height drawer)) (ascent (font-ascent drawer))
               (face (freetype-font-face (outline-of drawer)))
               (strip (blank-coverage width height)))
          (loop for (glyph x y) in placements
                do (blit-glyph face glyph strip width height x (- ascent y)))
          (when strike (setf strip (struck-twice strip width)))
          (when slant (setf strip (slanted strip width)))
          (when (>= (hash-table-count groups) *shaped-groups-kept*) (clrhash groups))
          (setf (gethash name groups)
                (map 'vector
                     (lambda (piece)
                       (destructuring-bind (left . across) piece
                         (let ((coverage (blank-coverage across height)))
                           (dotimes (row height)
                             (replace coverage strip :start1 (* row across)
                                                     :start2 (+ left (* row width))
                                                     :end2 (+ left across (* row width))))
                           (make-tile coverage
                                      (with-standard-io-syntax
                                        (format nil "~A/~D+~D" name left across))))))
                     pieces))))))

(defun glyph-clusters (glyphs unit-of count)
  "The GLYPHS of a run of COUNT cells by cluster, in the order they were given: lists of
the first cell of the cluster, the cell after its last, and its glyphs. UNIT-OF gives
the cell of each character, and cells are counted in the order the text is read in."
  (let ((starts (sort (remove-duplicates
                       (cons 0 (mapcar (lambda (glyph) (aref unit-of (shaped-glyph-cluster glyph)))
                                       glyphs)))
                      #'<))
        (clusters '()))
    (dolist (glyph glyphs)
      (let ((start (aref unit-of (shaped-glyph-cluster glyph))))
        (if (and clusters (= start (first (first clusters))))
            (push glyph (cddr (first clusters)))
            (push (list start (or (second (member start starts)) count) glyph) clusters))))
    (loop for (start end . glyphs) in (nreverse clusters)
          collect (list* start end (nreverse glyphs)))))

(defun plain-cluster-p (shaping unit glyphs)
  "Whether GLYPHS are just what draws UNIT when nothing is shaped."
  (let ((glyph (first glyphs)) (characters (or (unit-characters unit)
                                               (list (cell-char (unit-cell unit))))))
    (and (null (rest glyphs)) (null (rest characters))
         (zerop (shaped-glyph-x-offset glyph)) (zerop (shaped-glyph-y-offset glyph))
         (= (shaped-glyph-index glyph)
            (shaper-glyph (face-shaping-shaper shaping) (first characters))))))

(defun shape-run (units rtl complex)
  "What the run of UNITS, from left to right, is drawn with: a list for each group of
adjacent cells that shaping changes, of the place of its first cell among UNITS, whether
the cursor breaks it up, and its tiles. In a run that is RTL the text is read from the
last cell to the first. A COMPLEX run is of a script that is always shaped."
  (incf *shaped-run-count*)
  (let* ((count (length units)) (first (aref units 0))
         (shaping (unit-shaping first)) (drawer (unit-drawer first))
         (cell-width (font-width drawer))
         (read (if rtl (reverse units) units))
         (text (make-array 0 :element-type 'character :adjustable t :fill-pointer t))
         (unit-of (make-array 0 :adjustable t :fill-pointer t))
         (left (unit-column first))
         (changed (make-array count :initial-element nil))
         (placed (make-array count :initial-element '())))
    (loop for unit across read for place from 0
          do (dolist (char (cons (cell-char (unit-cell unit)) (cell-combining (unit-cell unit))))
               (vector-push-extend char text)
               (vector-push-extend place unit-of)))
    (flet ((seen (place) (if rtl (- count 1 place) place))
           (dots (unit) (* cell-width (- (unit-column unit) left))))
      (loop for (start end . glyphs)
              in (glyph-clusters (shape-text (face-shaping-shaper shaping) (coerce text 'simple-string)
                                             :features (if complex
                                                           (face-shaping-features shaping)
                                                           (face-shaping-plain-features shaping))
                                             :direction (if rtl :rtl :ltr))
                                 unit-of count)
            for from = (if rtl (seen (1- end)) start)
            for to = (if rtl (seen start) (1- end))
            for shown = (or (remove 0 glyphs :key #'shaped-glyph-index) glyphs)
            unless (and (not complex) (= from to)
                        (plain-cluster-p shaping (aref units from) shown))
              do (let* ((across (- (+ (dots (aref units to))
                                      (* cell-width (unit-span (aref units to))))
                                   (dots (aref units from))))
                        (advance (reduce #'+ shown :key #'shaped-glyph-x-advance))
                        (pen (+ (dots (aref units from))
                                (cond ((fitted-font-p drawer) (/ (- across advance) 2))
                                      (rtl (max 0 (- across advance)))
                                      (t 0)))))
                   (loop for place from from to to
                         do (setf (aref changed place) t))
                   (dolist (glyph shown)
                     (push (list (shaped-glyph-index glyph)
                                 (round (+ pen (shaped-glyph-x-offset glyph)))
                                 (round (shaped-glyph-y-offset glyph)))
                           (aref placed from))
                     (incf pen (shaped-glyph-x-advance glyph)))))
      (loop with place = 0
            while (< place count)
            if (aref changed place)
              collect (let* ((end (or (position nil changed :start place) count))
                             (origin (dots (aref units place)))
                             (width (- (+ (dots (aref units (1- end)))
                                          (* cell-width (unit-span (aref units (1- end)))))
                                       origin))
                             (members (subseq units place end))
                             (placements
                               (loop for index from place below end
                                     append (loop for (glyph x y) in (reverse (aref placed index))
                                                  collect (list glyph (- x origin) y)))))
                        (prog1 (list place
                                     (and (not complex)
                                          (notany (lambda (unit) (cell-combining (unit-cell unit)))
                                                  members))
                                     (draw-group drawer shaping width
                                                 (unit-strike first)
                                                 (and (unit-slant first)
                                                      (notany (lambda (unit)
                                                                (upright-p (cell-char (unit-cell unit))))
                                                              members))
                                                 placements
                                                 (map 'list
                                                      (lambda (unit)
                                                        (cons (- (dots unit) origin)
                                                              (* cell-width (unit-span unit))))
                                                      members)))
                          (setf place end)))
            else do (incf place)))))

(defun shaped-run (units rtl complex)
  "What SHAPE-RUN gives, kept until the font has too many runs."
  (let ((runs (face-shaping-runs (unit-shaping (aref units 0))))
        (key (run-key units rtl complex)))
    (multiple-value-bind (groups found-p) (gethash key runs)
      (if found-p
          groups
          (progn
            (when (>= (hash-table-count runs) *shaped-runs-kept*) (clrhash runs))
            (setf (gethash key runs) (shape-run units rtl complex)))))))

;;; A row.

(defun row-shapes (font cells break)
  "The tile of each of CELLS, a whole row from its first column, or NIL where the cell
is drawn unshaped; NIL alone when none is shaped. BREAK is the column of the cursor
when it is on this row, where a ligature gives way to its characters, or NIL."
  (let ((shapes nil) (run '()) (script nil) (break-p (eq :cursor (font-ligatures font))))
    (flet ((finish ()
             (when (some #'unit-active run)
               (let* ((units (coerce (nreverse run) 'vector)) (first (aref units 0)))
                 (loop for (place breakable tiles)
                         in (shaped-run units (and (unit-direction first) t)
                                        (and (some #'unit-complex units) t))
                       for last = (aref units (+ place (length tiles) -1))
                       unless (and breakable break break-p
                                   (<= (unit-column (aref units place)) break)
                                   (< break (+ (unit-column last) (unit-span last))))
                         do (unless shapes
                              (setf shapes (make-array (length cells) :initial-element nil)))
                            (loop for tile across tiles for index from place
                                  do (setf (aref shapes (unit-column (aref units index))) tile)))))
             (setf run '() script nil)))
      (loop for column from 0 below (length cells)
            for cell = (aref cells column)
            for unit = (and cell (plusp (cell-width cell)) (cell-unit font cell column))
            do (cond ((null unit)
                      (unless (and cell (zerop (cell-width cell)) run) (finish)))
                     (t (when (and run (not (continues-run-p script (first run) unit)))
                          (finish))
                        (push unit run)
                        (setf script (or script (unit-script unit))))))
      (finish))
    shapes))

(defvar *reshape* nil "True while a row is shaped again though its cells are as they were.")

(defun cells-with-shapes (d row column cells)
  "The cells to draw in ROW for CELLS given from COLUMN on, and their first column. With
a font that is shaped these are all the cells of the row, each with the tile that
shows it, since a changed cell may change how its neighbours are drawn."
  (let ((font (display-font d)))
    (if (or (not (font-may-shape-p font)) (not (< -1 row (display-rows d))))
        (values column cells)
        (let ((columns (display-columns d)) (grid (display-grid d)))
          (if (and (not *reshape*)
                   (loop for cell across cells for index from column
                         always (or (null cell) (not (< -1 index columns))
                                    (same-content-p cell (aref grid row index)))))
              (values column (vector))
              (let* ((whole (let ((whole (make-array columns)))
                              (dotimes (index columns)
                                (setf (aref whole index) (aref grid row index)))
                              (loop for cell across cells for index from column
                                    when (and cell (< -1 index columns))
                                      do (setf (aref whole index) cell))
                              whole))
                     (shapes (row-shapes font whole
                                         (and (eql row (display-cursor-row d))
                                              (display-cursor-col d)))))
                (dotimes (index columns)
                  (let ((cell (aref whole index)) (shape (and shapes (aref shapes index))))
                    (when (and cell (not (same-shape-p shape (cell-shape cell))))
                      (let ((cell (copy-cell cell)))
                        (setf (cell-shape cell) shape (aref whole index) cell)))))
                (values 0 whole)))))))

(defun reshape-cursor-rows (d old-row old-column)
  "Shape again the row the cursor left and the one it is on now, when the cursor breaks
up ligatures and has moved from OLD-ROW and OLD-COLUMN."
  (let ((font (display-font d)) (row (display-cursor-row d)))
    (when (and (eq :cursor (font-ligatures font)) (font-may-shape-p font)
               (not (and (eql row old-row) (eql (display-cursor-col d) old-column))))
      (let ((*reshape* t))
        (dolist (row (remove-duplicates (list old-row row)))
          (when (and row (< -1 row (display-rows d)))
            (draw-cells d row 0 (make-array 0))))))))
