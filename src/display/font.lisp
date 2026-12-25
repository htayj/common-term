;;;; Lispterm font. Native Lisp display implementation.

(in-package #:lispterm.display)

(defun configured-font-size ()
  (let ((text (uiop/os:getenv "COMTERM_FONT_SIZE")))
    (and text (plusp (length text))
         (or (let ((size (parsed-integer text))) (and size (plusp size) size))
             (error "COMTERM_FONT_SIZE must be a positive number of pixels, not ~S" text)))))

;;; Opening a font. A recipe holds what was asked for, with families already found,
;;; so that the same font can be made in another size without looking again.

(defstruct font-recipe
  "SIZE is the height asked for and OPENED-SIZE the one that gave. REGULAR is a
FONT-SOURCE and FACES a plist of the LOOKUPs of the faces, of which those named in
EAGER-FACES are opened at once. FALLBACKS are LOOKUPs, SYSTEM one of the fonts of
the system or NIL, EMOJI that of the font of coloured glyphs or NIL, and ON-OPEN is called with each font opened later.
FEATURES are strings that turn features of the fonts on or off, and LIGATURES is :NEVER,
:CURSOR or :ALWAYS."
  size opened-size regular faces eager-faces fallbacks system emoji on-open features
  (ligatures :cursor))

(defun font-scalable-p (font)
  (and (typep font 'freetype-font) (face-scalable-p (freetype-font-face font))))

(defun read-font-source (source size &key (bytes-p t))
  (let ((path (uiop:parse-native-namestring (font-source-path source))))
    (if (equalp "otb" (pathname-type path))
        (read-otb path)
        (read-freetype-font path size :index (font-source-index source) :bytes-p bytes-p))))

(defun open-font-source (source size &key another-size-p (bytes-p t))
  "The font of SOURCE, SIZE pixels high or nearly. With ANOTHER-SIZE-P, a bitmap font
of one size gives way to a font of SIZE that lies beside it."
  (let* ((font (read-font-source source size :bytes-p bytes-p))
         (sibling (when (and another-size-p (not (font-scalable-p font)) (/= size (font-size font)))
                    (cdr (assoc size (sibling-fonts (font-source-path source) (font-size font)))))))
    (cond (sibling
           (close-font font)
           (read-font-source (make-font-source sibling) size :bytes-p bytes-p))
          (t font))))

(defun close-font (font)
  "Free what FONT and the fonts it draws from hold outside Lisp. It cannot draw after."
  (flet ((close-deferred (deferred)
           (let ((font (shiftf (deferred-font-font deferred) nil)))
             (when font (close-font font)))))
    (close-font-shaping font)
    (loop for (nil face) on (font-faces font) by #'cddr
          do (if (deferred-font-p face) (close-deferred face) (close-font face)))
    (dolist (fallback (font-fallbacks font))
      (if (deferred-font-p fallback)
          (close-deferred fallback)
          (mapc #'close-deferred (mapcar #'cdr (system-fallback-entries fallback)))))
    (when (font-emoji font) (close-deferred (font-emoji font)))
    (typecase font
      (emoji-font (close-emoji-font font))
      (freetype-font (close-freetype-font font))
      (fitted-font (close-font (fitted-font-inner font)))
      (enlarged-font (close-font (enlarged-font-source font))))))

(defun font-face (font source size another-size-p)
  "The font of SOURCE as a face of FONT: its glyphs are drawn in the cells of FONT and
stand on its baseline, whatever its own measures."
  (let ((face (open-font-source source size :another-size-p another-size-p)))
    (setf (font-width face) (font-width font) (font-height face) (font-height font)
          (font-ascent face) (font-ascent font))
    face))

(defun add-other-fonts (font another-size-p)
  "Give FONT the fallbacks and the emoji of its recipe, unopened, to draw in its cells."
  (let ((recipe (font-recipe font)))
    (flet ((fitted (source)
             (fit-font (open-font-source source (font-size font)
                                         :another-size-p another-size-p :bytes-p nil)
                       font)))
      (setf (font-fallbacks font)
            (append (loop for lookup in (font-recipe-fallbacks recipe)
                          collect (make-deferred-font lookup #'fitted))
                    (when (font-recipe-system recipe)
                      (list (make-system-fallback (font-recipe-system recipe) #'fitted))))
            (font-emoji font)
            (when (font-recipe-emoji recipe)
              (make-deferred-font (font-recipe-emoji recipe)
                                  (lambda (source) (open-emoji-font source font))))))))

(defun build-font (recipe &optional another-size)
  "The font of RECIPE, in the size it asks for or in ANOTHER-SIZE."
  (let* ((another-size-p (and another-size t))
         (size (or another-size (font-recipe-size recipe)))
         (font (open-font-source (font-recipe-regular recipe) size :another-size-p another-size-p)))
    (handler-bind ((error (lambda (condition) (declare (ignore condition)) (close-font font))))
      (unless another-size-p (setf (font-recipe-opened-size recipe) (font-size font)))
      (setf (font-recipe font) recipe)
      (loop for (name lookup) on (font-recipe-faces recipe) by #'cddr
            for finish = (lambda (source) (font-face font source size another-size-p))
            do (setf (getf (font-faces font) name)
                     (if (member name (font-recipe-eager-faces recipe))
                         (funcall finish (lookup-value lookup))
                         (make-deferred-font lookup finish))))
      (add-other-fonts font another-size-p))
    font))

(defun default-font-name (size)
  (or (loop for name in '("COMTERM_FONT" "LISPTERM_FONT")
            for value = (uiop:getenv name)
            when (plusp (length value)) return value)
      (first (directory
              (format nil "/nix/store/*-terminus-font-*/share/fonts/terminus/ter-u~dn.otb" size)))
      (error "Set COMTERM_FONT (or LISPTERM_FONT) to a font file or family")))

(defun load-font (name size &key bold italic bold-italic fallbacks system-fallback emoji-font on-open
                              features (ligatures :cursor))
  "The font NAME, a file or a family, or the configured one, SIZE pixels high, or as
high as COMTERM_FONT_SIZE says, or 16. A Terminus OpenType bitmap font is read
here; FreeType reads every other kind. BOLD, ITALIC and BOLD-ITALIC name the faces
to draw such text from; without one, that of the family is used, or the regular face
is struck twice or slanted. The list FALLBACKS names the fonts for characters this
one lacks, and with SYSTEM-FALLBACK those of the system come after them. EMOJI-FONT names
the one that draws emoji in colour, which with SYSTEM-FALLBACK the system has. None of
these is opened before a character needs it; ON-OPEN is called with each that is.
FEATURES are strings that turn OpenType features of the fonts on or off, as \"ss01\" or
\"-liga\". LIGATURES says when characters are joined in the ligatures a font has: :NEVER,
:ALWAYS, or :CURSOR, which is always but for the one the cursor is on."
  (check-type ligatures (member :never :cursor :always))
  (mapc #'feature-setting features)
  (let ((size (or size (configured-font-size) 16)))
    (multiple-value-bind (regular family) (locate-font (or name (default-font-name size)) size)
      (flet ((named (name)
               (make-lookup (format nil "the font ~A" name) (lambda () (locate-font name size))))
             (of-family (bold-p italic-p)
               (make-lookup (format nil "the~:[~; bold~]~:[~; italic~] face of ~A"
                                    bold-p italic-p family)
                            (lambda () (find-family-face family size regular bold-p italic-p)))))
        (let ((eager '()))
          (build-font
           (make-font-recipe
            :size size :regular regular
            :faces (loop for (face name bold-p italic-p)
                           in `((:bold ,bold t nil) (:italic ,italic nil t)
                                (:bold-italic ,bold-italic t t))
                         when name
                           do (push face eager)
                           and append (list face (found-lookup (locate-font name size)))
                         else when family append (list face (of-family bold-p italic-p)))
            :eager-faces eager
            :fallbacks (mapcar #'named (if (listp fallbacks) fallbacks (list fallbacks)))
            :system (when system-fallback
                      (make-lookup "the fonts of the system" (lambda () (system-fonts size))))
            :emoji (cond (emoji-font (named emoji-font))
                         (system-fallback
                          (make-lookup "the emoji font of the system"
                                       (lambda () (system-emoji-font size)))))
            :on-open on-open :features features :ligatures ligatures)))))))

;;; Other sizes.

(defparameter *smallest-font-size* 4)
(defparameter *largest-font-size* 256)

(defun resized-font (font size)
  "FONT made again SIZE pixels high. In its first size it is what it was at first."
  (let ((recipe (font-recipe font)))
    (build-font recipe (unless (eql size (font-recipe-opened-size recipe)) size))))

(defun font-sizes (font)
  "The sizes a bitmap font comes in, those in its file or those of the files beside it."
  (let ((strikes (when (typep font 'freetype-font)
                   (face-strike-sizes (freetype-font-face font)))))
    (if (rest strikes)
        (sort (remove-duplicates strikes) #'<)
        (mapcar #'car (sibling-fonts (font-path font) (font-size font))))))

(defun next-font-size (font direction)
  "The size after that of FONT, :UP or :DOWN, or its first with :RESET, or NIL when
that is the one it has or there is none."
  (let ((size (font-size font)))
    (ecase direction
      (:reset (let ((first (font-recipe-opened-size (font-recipe font))))
                (unless (= first size) first)))
      (:up (if (font-scalable-p font)
               (when (< size *largest-font-size*) (1+ size))
               (find-if (lambda (other) (> other size)) (font-sizes font))))
      (:down (if (font-scalable-p font)
                 (when (> size *smallest-font-size*) (1- size))
                 (find-if (lambda (other) (< other size)) (font-sizes font) :from-end t))))))

(defvar *loaded-font-sequence* 0
  "Process-local number of the last loaded-font evidence record attempted.")

(defvar *loaded-font-lock* (sb-thread:make-mutex :name "lispterm loaded font"))

(defun create-loaded-font-file (path element-type)
  "Open PATH as a new file. Refuse an existing file and never create parents."
  (if (eq element-type :character)
      (open path :direction :output :if-exists :error :if-does-not-exist :create
                 :external-format :utf-8)
      (open path :direction :output :if-exists :error :if-does-not-exist :create
                 :element-type element-type)))

(defun write-loaded-font-record (path value)
  ;; Closing without :abort keeps whatever was written for the harness to refuse.
  (let ((s (create-loaded-font-file path :character)))
    (unwind-protect
         (let ((*print-readably* nil) (*print-escape* t) (*print-pretty* nil)
               (*print-circle* nil) (*print-length* nil) (*print-level* nil)
               (*print-base* 10) (*print-radix* nil) (*print-case* :upcase)
               (*print-array* t) (*print-gensym* t)
               (*package* (find-package :cl)) (*readtable* (copy-readtable nil)))
           (write value :stream s))
      (close s))))

(defun record-loaded-font (font title)
  "When LISPTERM_FONT_EVIDENCE names a directory, copy the octets FONT holds to
a new load-N.octets there, then describe them in a new load-N.sexp. Return N,
or nil when unset or on any error."
  (let ((directory (uiop:getenv "LISPTERM_FONT_EVIDENCE")))
    (when (and directory (plusp (length directory)))
      (handler-case
          (let* ((n (sb-thread:with-mutex (*loaded-font-lock*)
                      (incf *loaded-font-sequence*)))
                 (base (uiop:ensure-directory-pathname
                        (uiop:parse-native-namestring directory)))
                 (name (format nil "load-~d" n))
                 (path (font-path font))
                 (bytes (or (font-bytes font) (read-octets path))))
            (let ((s (create-loaded-font-file
                      (make-pathname :name name :type "octets" :defaults base)
                      '(unsigned-byte 8))))
              (unwind-protect (write-sequence bytes s) (close s)))
            (write-loaded-font-record
             (make-pathname :name name :type "sexp" :defaults base)
             (list :kind :lispterm-loaded-font :version 1 :sequence n :title title
                   :configured (uiop:getenv "LISPTERM_FONT") :path path
                   :truename (and path (handler-case (namestring (truename path)) (file-error () nil)))
                   :length (length bytes) :width (font-width font)
                   :height (font-height font) :ascent (font-ascent font)))
            n)
        (error () nil)))))

(defun glyph-bitmap (font char &optional (span 1))
  "The dots of CHAR in SPAN cells of FONT side by side, by rows: bits, or octets of
coverage from a font that is drawn antialiased. A fallback draws what FONT lacks."
  (let ((key (if (= span 1) char (- -1 (char-code char)))))
    (or (gethash key (font-cache font))
        (setf (gethash key (font-cache font))
              (let ((drawn-by (drawing-font font (list char))))
                (cond ((not (eq drawn-by font)) (glyph-bitmap drawn-by char span))
                      (t (etypecase font
                           (bitmap-font (otb-glyph font char span))
                           (freetype-font (freetype-glyph font char span))
                           (fitted-font (fitted-glyph font char span))
                           (enlarged-font (enlarged-glyph font char span))))))))))

(defun coverage (glyph index)
  "How much of pixel INDEX of GLYPH is ink, from 0 to 255."
  (let ((value (aref glyph index)))
    (if (typep glyph 'bit-vector) (* 255 value) value)))

(defun font-draws-p (font char)
  (etypecase font
    (bitmap-font (plusp (font-glyph-index font (char-code char))))
    (freetype-font (freetype-draws-p font char))
    (fitted-font (font-draws-p (fitted-font-inner font) char))
    (enlarged-font (font-draws-p (enlarged-font-source font) char))))

(defun mark-p (char)
  "Whether CHAR is drawn over the character before it."
  (member (sb-unicode:general-category char) '(:mn :me)))

(defun cluster-text (draws-p char combining)
  "The characters of a cluster, the first composed with its marks where DRAWS-P is
true of the result."
  (let* ((text (coerce (cons char combining) 'string))
         (composed (sb-unicode:normalize-string text :nfc)))
    (if (funcall draws-p (char composed 0)) composed text)))

(defun cluster-characters (font char combining)
  "The characters of a cluster that FONT can show in one cell: the first, composed
with its marks where the font has the result, and then the marks to strike over it.
Joined letters and pictographs need shapes a character bitmap font does not have."
  (let ((shown (cluster-text (lambda (char) (font-draws-p font char)) char combining)))
    (cons (char shown 0)
          (loop for mark across (subseq shown 1)
                when (and (mark-p mark) (font-draws-p font mark)) collect mark))))

(defun chosen-font (font key suits-p)
  "FONT if it suits, or else the first of its fallbacks that does, or NIL, as SUITS-P
says of a predicate of the characters a font draws. The answer is kept under KEY."
  (multiple-value-bind (choice found-p) (gethash key (font-choices font))
    (if found-p
        choice
        (progn
          (when (> (hash-table-count (font-choices font)) 65536) (clrhash (font-choices font)))
          (setf (gethash key (font-choices font))
                (if (funcall suits-p (lambda (char) (font-draws-p font char)))
                    font
                    (find-fallback font suits-p (font-recipe-on-open (font-recipe font)))))))))

(defun drawing-font (font characters)
  "The font to draw CHARACTERS together from: FONT, a fallback that has them all, or
FONT again when none does."
  (or (and (font-fallbacks font)
           (chosen-font font characters
                        (lambda (draws-p)
                          (every (lambda (char) (or (inkless-p char) (funcall draws-p char)))
                                 characters))))
      font))

(defun cluster-font (font char combining)
  "The font to draw a cluster from: the first with its character and all its marks, or
the first with its character."
  (flet ((suits (marks-p)
           (lambda (draws-p)
             (let ((shown (cluster-text draws-p char combining)))
               (and (or (inkless-p (char shown 0)) (funcall draws-p (char shown 0)))
                    (or (not marks-p)
                        (loop for mark across (subseq shown 1)
                              always (or (not (mark-p mark)) (inkless-p mark)
                                         (funcall draws-p mark)))))))))
    (if (font-fallbacks font)
        (or (chosen-font font (list* :whole char (copy-list combining)) (suits t))
            (chosen-font font (list* :first char (copy-list combining)) (suits nil))
            font)
        font)))

(defun overstrike (font characters &optional (span 1))
  (let ((glyphs (mapcar (lambda (char) (glyph-bitmap font char span)) characters)))
    (if (typep (first glyphs) 'bit-vector)
        (reduce #'bit-ior glyphs)
        (apply #'map '(vector (unsigned-byte 8)) #'max glyphs))))

(defun scale-glyph (font glyph)
  "Fit the dot matrix GLYPH to a cell of FONT.  Shrinking keeps every dot, so that a
thin line cannot fall between two samples."
  (destructuring-bind (rows columns) (array-dimensions glyph)
    (let* ((width (font-width font)) (height (font-height font))
           (out (make-array (* width height) :element-type 'bit :initial-element 0)))
      (flet ((span (position from to)
               (let ((start (floor (* position from) to)))
                 (values start (max (1+ start) (floor (* (1+ position) from) to))))))
        (dotimes (y height out)
          (multiple-value-bind (top bottom) (span y rows height)
            (dotimes (x width)
              (multiple-value-bind (left right) (span x columns width)
                (when (loop for row from top below bottom
                            thereis (loop for column from left below right
                                          thereis (= 1 (aref glyph row column))))
                  (setf (aref out (+ x (* y width))) 1))))))))))

(defun soft-glyph-key (glyph)
  "A string naming the dots of GLYPH.  No text cluster starts with its first character."
  (destructuring-bind (rows columns) (array-dimensions glyph)
    (let ((key (make-string (+ 2 rows) :initial-element (code-char 0))))
      (setf (char key 1) (code-char columns))
      (dotimes (row rows key)
        (setf (char key (+ 2 row))
              (code-char (+ #x10000 (loop with bits = 0
                                          for column below columns
                                          do (setf bits (+ (* 2 bits) (aref glyph row column)))
                                          finally (return bits)))))))))

(defun named-face (font name)
  "The face NAME of FONT, or NIL. One that its family has is opened now."
  (let ((face (getf (font-faces font) name)))
    (cond ((enlarged-font-p font) (enlarged-face font name))
          ((deferred-font-p face)
           (open-deferred-font face (font-recipe-on-open (font-recipe font))))
          (t face))))

(defun font-emoji-font (font)
  "The font of the coloured glyphs of FONT, opened now if need be, or NIL."
  (let ((emoji (font-emoji font)))
    (when emoji (open-deferred-font emoji (font-recipe-on-open (font-recipe font))))))

(defun glyph-face (font characters bold italic)
  "The face of FONT that draws CHARACTERS when BOLD or ITALIC, and whether their
dots have still to be struck twice and to be slanted to look so."
  (flet ((face (name)
           (let ((face (named-face font name)))
             (and face (every (lambda (char) (font-draws-p face char)) characters) face))))
    (let ((both (and bold italic (face :bold-italic)))
          (heavy (and bold (face :bold)))
          (leaning (and italic (face :italic))))
      (cond (both (values both nil nil))
            (heavy (values heavy nil italic))
            (leaning (values leaning bold nil))
            (t (values (drawing-font font characters) bold italic))))))

(defun struck-twice (glyph width)
  "GLYPH, in rows of WIDTH dots, with each dot repeated one place to its right."
  (let ((out (copy-seq glyph)))
    (dotimes (index (length glyph) out)
      (unless (zerop (mod index width))
        (setf (aref out index) (max (aref glyph index) (aref glyph (1- index))))))))

(defun slant-shift (row height)
  "How many dots to the right ROW of a slanted glyph of HEIGHT rows moves."
  (let ((reach (max 2 (round height 5))))
    (- (floor (* (- height 1 row) reach) height) (floor reach 2))))

(defun slanted (glyph width)
  "GLYPH, in rows of WIDTH dots, leaning to the right as an italic does."
  (let ((height (floor (length glyph) width))
        (out (make-array (length glyph) :element-type (array-element-type glyph)
                                        :initial-element 0)))
    (dotimes (row height out)
      (let ((shift (slant-shift row height)))
        (dotimes (column width)
          (let ((from (- column shift)))
            (when (< -1 from width)
              (setf (aref out (+ column (* row width)))
                    (aref glyph (+ from (* row width)))))))))))

(defun upright-p (char)
  "Whether CHAR is a piece of a line or a block, which joins its neighbours only
when it is not slanted."
  (<= #x2500 (char-code char) #x259f))

(defun widened (glyph cell-width span)
  "GLYPH, one cell of dots, at the left of SPAN cells."
  (if (= span 1)
      glyph
      (let* ((height (floor (length glyph) cell-width)) (width (* span cell-width))
             (out (make-array (* width height) :element-type (array-element-type glyph)
                                               :initial-element 0)))
        (dotimes (row height out)
          (replace out glyph :start1 (* row width)
                             :start2 (* row cell-width) :end2 (* (1+ row) cell-width))))))

(defun styled-bitmap (font glyph characters span bold italic)
  (let ((width (* span (font-width font))))
    (multiple-value-bind (face strike slant)
        (if glyph (values font bold nil) (glyph-face font characters bold italic))
      (let ((dots (if glyph
                      (widened (scale-glyph font glyph) (font-width font) span)
                      (overstrike face characters span))))
        (when strike (setf dots (struck-twice dots width)))
        (when (and slant (notany #'upright-p characters)) (setf dots (slanted dots width)))
        dots))))

(defun cell-bitmap (font cell)
  "The dots of CELL in FONT, as many font cells of them as CELL is wide, in its
weight and slant, and a string that names them among cells of that width and style."
  (when (cell-block cell)
    (return-from cell-bitmap (block-cell-bitmap font cell)))
  (let* ((glyph (cell-glyph cell)) (char (cell-char cell)) (combining (cell-combining cell))
         (span (max 1 (cell-width cell)))
         (bold (and (cell-bold cell) t)) (italic (and (cell-italic cell) t))
         (characters (cond (glyph nil)
                           (combining (cluster-characters (cluster-font font char combining)
                                                          char combining))
                           (t (list char))))
         (name (if glyph (soft-glyph-key glyph) (coerce characters 'string))))
    (when (cell-shape cell)
      (return-from cell-bitmap
        (values (tile-coverage (cell-shape cell)) (tile-name (cell-shape cell)))))
    (values
     (if (or glyph bold italic (> span 1) (rest characters))
         (let ((key (list name span bold italic)) (styled (font-styled font)))
           (or (gethash key styled)
               (progn
                 (when (> (hash-table-count styled) 4096) (clrhash styled))
                 (setf (gethash key styled)
                       (styled-bitmap font glyph characters span bold italic)))))
         (glyph-bitmap font (first characters)))
     name)))
