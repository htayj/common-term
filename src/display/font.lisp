;;;; Lispterm font. Native Lisp display implementation.

(in-package #:lispterm.display)

(defun configured-font-size ()
  (let ((text (uiop/os:getenv "COMTERM_FONT_SIZE")))
    (and text (plusp (length text))
         (or (ignore-errors (let ((size (parse-integer text))) (and (plusp size) size)))
             (error "COMTERM_FONT_SIZE must be a positive number of pixels, not ~S" text)))))

(defun read-font-file (path size)
  (if (equalp "otb" (pathname-type (pathname path)))
      (read-otb path)
      (read-freetype-font path size)))

(defun font-face (font path size)
  "The font in the file PATH as a face of FONT: its glyphs are drawn in the cells
of FONT and stand on its baseline, whatever its own measures."
  (let ((face (read-font-file path size)))
    (setf (font-width face) (font-width font) (font-height face) (font-height font)
          (font-ascent face) (font-ascent font))
    face))

(defun load-font (path size &key bold italic bold-italic)
  "The font in the file PATH, or the configured one, SIZE pixels high, or as high
as COMTERM_FONT_SIZE says, or 16. A Terminus OpenType bitmap font is read here;
FreeType reads every other kind. BOLD, ITALIC and BOLD-ITALIC name the files of
the faces to draw such text from; without one, the regular face is struck twice
or slanted."
  (let ((font (load-regular-font path size)))
    (loop for (name file) on (list :bold bold :italic italic :bold-italic bold-italic)
            by #'cddr
          when file
            do (setf (getf (font-faces font) name)
                     (font-face font file (or size (configured-font-size) 16))))
    font))

(defun load-regular-font (path size)
  (let ((size (or size (configured-font-size) 16))
        (path (or path
                  (let ((public (uiop/os:getenv "COMTERM_FONT")))
                    (and public (plusp (length public)) public))
                  (uiop/os:getenv "LISPTERM_FONT")
                  (first
                   (directory
                    (format nil "/nix/store/*-terminus-font-*/share/fonts/terminus/ter-u~dn.otb"
                            size)))
                  (error "Set COMTERM_FONT (or LISPTERM_FONT) to a font file"))))
    (read-font-file path size)))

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
                 (bytes (font-bytes font))
                 (path (font-path font)))
            (let ((s (create-loaded-font-file
                      (make-pathname :name name :type "octets" :defaults base)
                      '(unsigned-byte 8))))
              (unwind-protect (write-sequence bytes s) (close s)))
            (write-loaded-font-record
             (make-pathname :name name :type "sexp" :defaults base)
             (list :kind :lispterm-loaded-font :version 1 :sequence n :title title
                   :configured (uiop:getenv "LISPTERM_FONT") :path path
                   :truename (and path (ignore-errors (namestring (truename path))))
                   :length (length bytes) :width (font-width font)
                   :height (font-height font) :ascent (font-ascent font)))
            n)
        (error () nil)))))

(defun glyph-bitmap (font char &optional (span 1))
  "The dots of CHAR in SPAN cells of FONT side by side, by rows: bits, or octets of
coverage from a font that is drawn antialiased."
  (let ((key (if (= span 1) char (- -1 (char-code char)))))
    (or (gethash key (font-cache font))
        (setf (gethash key (font-cache font))
              (etypecase font
                (bitmap-font (otb-glyph font char span))
                (freetype-font (freetype-glyph font char span))
                (scaled-font (scaled-glyph font char span)))))))

(defun coverage (glyph index)
  "How much of pixel INDEX of GLYPH is ink, from 0 to 255."
  (let ((value (aref glyph index)))
    (if (typep glyph 'bit-vector) (* 255 value) value)))

(defun font-draws-p (font char)
  (etypecase font
    (bitmap-font (plusp (font-glyph-index font (char-code char))))
    (freetype-font (freetype-draws-p font char))
    (scaled-font (font-draws-p (scaled-font-source font) char))))

(defun mark-p (char)
  "Whether CHAR is drawn over the character before it."
  (member (sb-unicode:general-category char) '(:mn :me)))

(defun cluster-characters (font char combining)
  "The characters of a cluster that FONT can show in one cell: the first, composed
with its marks where the font has the result, and then the marks to strike over it.
Joined letters and pictographs need shapes a character bitmap font does not have."
  (let* ((text (coerce (cons char combining) 'string))
         (composed (sb-unicode:normalize-string text :nfc))
         (shown (if (font-draws-p font (char composed 0)) composed text)))
    (cons (char shown 0)
          (loop for mark across (subseq shown 1)
                when (and (mark-p mark) (font-draws-p font mark)) collect mark))))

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

(defun glyph-face (font characters bold italic)
  "The face of FONT that draws CHARACTERS when BOLD or ITALIC, and whether their
dots have still to be struck twice and to be slanted to look so."
  (flet ((face (name)
           (let ((face (getf (font-faces font) name)))
             (and face (every (lambda (char) (font-draws-p face char)) characters) face))))
    (let ((both (and bold italic (face :bold-italic)))
          (heavy (and bold (face :bold)))
          (leaning (and italic (face :italic))))
      (cond (both (values both nil nil))
            (heavy (values heavy nil italic))
            (leaning (values leaning bold nil))
            (t (values font bold italic))))))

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
  (let* ((height (floor (length glyph) width))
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
  (let* ((glyph (cell-glyph cell)) (char (cell-char cell)) (combining (cell-combining cell))
         (span (max 1 (cell-width cell)))
         (bold (and (cell-bold cell) t)) (italic (and (cell-italic cell) t))
         (characters (cond (glyph nil)
                           (combining (cluster-characters font char combining))
                           (t (list char))))
         (name (if glyph (soft-glyph-key glyph) (coerce characters 'string))))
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
