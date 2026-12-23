(defpackage #:nerimux/terminal/soft-charset
  (:use #:cl)
  (:documentation
   "DOMAIN layer: DECDLD soft character sets.  A SOFT-CHARSET keeps the characters
    downloaded for one designator.  Each is the dot matrix of a whole character
    cell, a two-dimensional bit array indexed by row and column, which a renderer
    scales to its own cell.")
  (:export
   #:soft-charset #:soft-charset-p #:soft-charset-designator #:soft-charset-size
   #:soft-glyph #:parse-soft-font #:soft-font-key #:load-soft-font #:soft-charset-glyph))
(in-package #:nerimux/terminal/soft-charset)

(deftype soft-glyph () '(simple-array bit (* *)))

(defstruct soft-charset
  "SIZE is 94 or 96.  GLYPHS maps a code from 32 to 127 to its dot matrix."
  (designator "" :type string)
  (size 94 :type (member 94 96))
  (glyphs (make-hash-table) :type hash-table))

(defstruct soft-font
  "One parsed DECDLD string.  PATTERNS lists (CODE . COLUMNS), each column an
   integer whose bit N is the dot in row N."
  (designator "" :type string)
  (size 94 :type (member 94 96))
  (replace-all-p t :type boolean)
  (width 0 :type (integer 0))
  (height 0 :type (integer 0))
  (full-cell-p nil :type boolean)
  (patterns nil :type list))

(defconstant +maximum-dots+ 16
  "The most rows, and columns, DECDLD gives a character.")

(defun %split (string separator)
  (loop for start = 0 then (1+ end)
        for end = (position separator string :start start)
        collect (subseq string start end)
        while end))

(defun %parse-parameters (string)
  "The numeric parameters of STRING, NIL for an omitted one, or :INVALID."
  (if (every (lambda (ch) (find ch "0123456789;")) string)
      (mapcar (lambda (field) (parse-integer field :junk-allowed t)) (%split string #\;))
      :invalid))

(defun %parse-columns (pattern)
  "Read the sixel rows of PATTERN, separated by slashes, as a list of columns."
  (let ((columns (make-array +maximum-dots+ :initial-element 0)) (used 0))
    (loop for band in (%split pattern #\/)
          for shift from 0 below +maximum-dots+ by 6
          do (loop with x = 0
                   for ch across band
                   while (< x +maximum-dots+)
                   when (char<= #\? ch #\~)
                     do (setf (aref columns x)
                              (logior (aref columns x)
                                      (ash (- (char-code ch) (char-code #\?)) shift)))
                        (setf used (max used (incf x)))))
    (coerce (subseq columns 0 used) 'list)))

(defun %matrix-dimensions (matrix-width matrix-height)
  "The columns and rows the parameters Pcmw and Pcmh select.  A dimension of NIL
   is the VT220's, to be widened to fit; a first value of :INVALID refuses the
   string."
  (let ((width (or matrix-width 0)) (height (or matrix-height 0)))
    (cond ((or (= width 1) (> width 15) (> height +maximum-dots+)) :invalid)
          ((<= 2 width 4) (values (+ width 3) (if (zerop height) 10 height)))
          (t (values (if (zerop width) nil width) (if (zerop height) nil height))))))

(defun %parse-patterns (string first-code size)
  (loop for pattern in (%split string #\;)
        for code from first-code to (if (= size 94) 126 127)
        for columns = (%parse-columns pattern)
        when columns collect (cons code columns)))

(defun parse-soft-font (string)
  "Read STRING, the DECDLD device control string between its introducer and its
   terminator, as a SOFT-FONT.  Returns NIL when it is not a well-formed one."
  (let* ((brace (position #\{ string))
         (parameters (if brace (%parse-parameters (subseq string 0 brace)) :invalid))
         (final (and brace
                     (position-if-not (lambda (ch) (char<= #\Space ch #\/)) string
                                      :start (1+ brace)))))
    (when (and (listp parameters) final
               (<= (- final brace) 3)
               (char<= #\0 (char string final) #\~))
      (destructuring-bind (&optional number first erase matrix-width columns usage
                             matrix-height set-size &rest ignored)
          parameters
        (declare (ignore number columns ignored))
        (let ((size (if (eql set-size 1) 96 94)) (first (or first 0)))
          (multiple-value-bind (width height)
              (%matrix-dimensions matrix-width matrix-height)
            (when (and (not (eq width :invalid)) (<= first 95))
              (let ((patterns (%parse-patterns (subseq string (1+ final))
                                               (+ 32 (if (= size 94) (max first 1) first))
                                               size)))
                (make-soft-font
                 :designator (subseq string (1+ brace) (1+ final))
                 :size size
                 :replace-all-p (not (eql erase 1))
                 :width (or width (reduce #'max patterns :key (lambda (entry) (length (cdr entry)))
                                                         :initial-value 7))
                 :height (or height
                             (loop for (nil . columns) in patterns
                                   maximize (reduce #'max columns :key #'integer-length) into used
                                   finally (return (max 10 (min +maximum-dots+ (or used 0))))))
                 :full-cell-p (eql usage 2)
                 :patterns patterns)))))))))

(defun soft-font-key (designator size)
  "What identifies a character set to SCS: a 94- and a 96-character set may share
   a DESIGNATOR."
  (cons size designator))

(defun %cell-matrix (font columns)
  "COLUMNS as the dots of a whole cell.  A text font leaves the last column of
   the cell to separate its characters."
  (let ((matrix (make-array (list (soft-font-height font)
                                  (+ (soft-font-width font) (if (soft-font-full-cell-p font) 0 1)))
                            :element-type 'bit :initial-element 0)))
    (loop for bits in columns
          for x below (soft-font-width font)
          do (dotimes (y (soft-font-height font))
               (setf (aref matrix y x) (ldb (byte 1 y) bits))))
    matrix))

(defun load-soft-font (font table)
  "Add FONT to TABLE, which maps SOFT-FONT-KEYs to character sets.  A set keeps its
   identity when it is loaded again, so a designation of it stays good."
  (let* ((key (soft-font-key (soft-font-designator font) (soft-font-size font)))
         (charset (or (gethash key table)
                      (setf (gethash key table)
                            (make-soft-charset :designator (soft-font-designator font)
                                               :size (soft-font-size font))))))
    (when (soft-font-replace-all-p font)
      (clrhash (soft-charset-glyphs charset)))
    (loop for (code . columns) in (soft-font-patterns font)
          do (setf (gethash code (soft-charset-glyphs charset)) (%cell-matrix font columns)))
    charset))

(defun soft-charset-glyph (charset character)
  "The dot matrix CHARSET gives CHARACTER, or NIL."
  (values (gethash (char-code character) (soft-charset-glyphs charset))))
