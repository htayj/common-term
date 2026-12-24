;;;; Lispterm font. Native Lisp display implementation.

(in-package #:lispterm.display)

(defun configured-font-size ()
  (let ((text (uiop/os:getenv "COMTERM_FONT_SIZE")))
    (and text (plusp (length text))
         (or (ignore-errors (let ((size (parse-integer text))) (and (plusp size) size)))
             (error "COMTERM_FONT_SIZE must be a positive number of pixels, not ~S" text)))))

(defun load-font (path size)
  "The font in the file PATH, or the configured one, SIZE pixels high, or as high
as COMTERM_FONT_SIZE says, or 16. A Terminus OpenType bitmap font is read here;
FreeType reads every other kind."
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
    (if (equalp "otb" (pathname-type (pathname path)))
        (read-otb path)
        (read-freetype-font path size))))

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

(defun glyph-bitmap (font char)
  "The dots of CHAR in one cell of FONT, by rows: bits, or octets of coverage from
a font that is drawn antialiased."
  (or (gethash char (font-cache font))
      (setf (gethash char (font-cache font))
            (etypecase font
              (bitmap-font (otb-glyph font char))
              (freetype-font (freetype-glyph font char))))))

(defun coverage (glyph index)
  "How much of pixel INDEX of GLYPH is ink, from 0 to 255."
  (let ((value (aref glyph index)))
    (if (typep glyph 'bit-vector) (* 255 value) value)))

(defun font-draws-p (font char)
  (etypecase font
    (bitmap-font (plusp (font-glyph-index font (char-code char))))
    (freetype-font (freetype-draws-p font char))))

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

(defun overstrike (font characters)
  (let ((glyphs (mapcar (lambda (char) (glyph-bitmap font char)) characters)))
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

(defun cell-bitmap (font cell)
  "The dots of CELL in FONT, one font cell of them, and a string that names them."
  (let ((glyph (cell-glyph cell)) (char (cell-char cell)) (combining (cell-combining cell)))
    (cond (glyph (values (scale-glyph font glyph) (soft-glyph-key glyph)))
          (combining
           (let ((characters (cluster-characters font char combining)))
             (values (overstrike font characters) (coerce characters 'string))))
          (t (values (glyph-bitmap font char) (string char))))))
