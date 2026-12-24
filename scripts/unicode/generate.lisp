;;;; Called by scripts/generate-unicode-data: VERSION UCD-DIRECTORY OUTPUT-FILE.
(load (merge-pathnames "../../src/engine/unicode-layout.lisp" *load-truename*))
(in-package #:lispterm.engine.unicode)

(defvar *words*
  (make-array +code-point-count+ :element-type '(unsigned-byte 16) :initial-element 0))

(defun split-fields (line)
  (let ((data (subseq line 0 (position #\# line))))
    (loop for start = 0 then (1+ end)
          for end = (position #\; data :start start)
          collect (string-trim '(#\Space #\Tab #\Return) (subseq data start end))
          while end)))

(defun parse-code-points (text)
  "FIRST..LAST, one code point, or the first code point of a sequence."
  (let* ((dots (search ".." text))
         (first (parse-integer text :radix 16 :end (or dots (position #\Space text)))))
    (values first (if dots (parse-integer text :radix 16 :start (+ dots 2)) first))))

(defun map-property (function directory file &rest values)
  "Call FUNCTION on each code point whose fields after the first start with VALUES."
  (with-open-file (in (concatenate 'string directory "/" file) :external-format :utf-8)
    (loop for line = (read-line in nil)
          while line
          do (destructuring-bind (code-points . fields) (split-fields line)
               (when (and (plusp (length code-points))
                          (>= (length fields) (length values))
                          (every #'string= values fields))
                 (multiple-value-bind (first last) (parse-code-points code-points)
                   (loop for code from first to last
                         do (funcall function code))))))))

(defun set-width (width)
  (lambda (code) (setf (ldb +width-field+ (aref *words* code)) width)))

(defun set-flag (flag)
  (lambda (code) (setf (aref *words* code) (logior flag (aref *words* code)))))

(defun set-range (function first last)
  (loop for code from first to last do (funcall function code)))

(defun load-widths (directory)
  "Later rules override earlier ones, so zero width beats East Asian Wide."
  (fill *words* 1)
  (let ((zero (set-width 0)) (wide (set-width 2))
        (prepended (make-hash-table)))
    (map-property wide directory "EastAsianWidth.txt" "W")
    (map-property wide directory "EastAsianWidth.txt" "F")
    (map-property wide directory "emoji/emoji-data.txt" "Emoji_Modifier")
    (map-property wide directory "auxiliary/GraphemeBreakProperty.txt" "Regional_Indicator")
    (map-property (lambda (code) (setf (gethash code prepended) t))
                  directory "PropList.txt" "Prepended_Concatenation_Mark")
    (map-property (lambda (code)
                    (unless (gethash code prepended) (funcall zero code)))
                  directory "extracted/DerivedGeneralCategory.txt" "Cf")
    (dolist (category '("Cc" "Cs" "Mn" "Me" "Mc" "Zl" "Zp"))
      (map-property zero directory "extracted/DerivedGeneralCategory.txt" category))
    (map-property zero directory "DerivedCoreProperties.txt" "Default_Ignorable_Code_Point")
    (set-range zero #x1160 #x11FF)
    (set-range zero #xD7B0 #xD7FF)
    (funcall (set-width 1) #xAD)
    (funcall wide #x115F)))

(defun load-segmentation (directory)
  (loop for name in +break-classes+
        for index from 0
        do (let ((class index))
             (map-property (lambda (code)
                             (setf (ldb +break-field+ (aref *words* code)) class))
                           directory "auxiliary/GraphemeBreakProperty.txt" name)))
  (loop for name in +conjunct-classes+
        for index from 0
        do (let ((class index))
             (map-property (lambda (code)
                             (setf (ldb +conjunct-field+ (aref *words* code)) class))
                           directory "DerivedCoreProperties.txt" "InCB" name))))

(defun load-flags (directory)
  (loop for (flag file . values) in
        `((,+pictographic+ "emoji/emoji-data.txt" "Extended_Pictographic")
          (,+emoji-modifier+ "emoji/emoji-data.txt" "Emoji_Modifier")
          (,+emoji-modifier-base+ "emoji/emoji-data.txt" "Emoji_Modifier_Base")
          (,+emoji-presentation+ "emoji/emoji-data.txt" "Emoji_Presentation")
          (,+variation-base+ "emoji/emoji-variation-sequences.txt")
          (,+spacing-mark+ "extracted/DerivedGeneralCategory.txt" "Mc")
          (,+virama+ "IndicSyllabicCategory.txt" "Virama")
          (,+virama+ "IndicSyllabicCategory.txt" "Invisible_Stacker")
          (,+consonant+ "IndicSyllabicCategory.txt" "Consonant"))
        do (apply #'map-property (set-flag flag) directory file values)))

(defun runs ()
  "A list of (FIRST-CODE-POINT . WORD), one for each change of word."
  (loop with previous = nil
        for code below +code-point-count+
        for word = (aref *words* code)
        unless (eql word previous)
          collect (cons code word)
        do (setf previous word)))

(defun write-data (version output)
  (with-open-file (out output :direction :output :if-exists :supersede
                              :external-format :utf-8)
    (format out ";;;; Generated by scripts/generate-unicode-data. Do not edit.~@
                 ;;;; Derived from the Unicode Character Database, Unicode License V3:~@
                 ;;;; LICENSE.unicode in this directory.~2%~
                 (in-package #:lispterm.engine.unicode)~2%~
                 (defparameter *unicode-version* ~S)~2%~
                 (defparameter *property-runs*~%  #(" version)
    (loop for (first . word) in (runs)
          for column from 0
          do (cond ((zerop column))
                   ((zerop (mod column 6)) (format out "~%    "))
                   (t (write-char #\Space out)))
             (format out "#x~X #x~X" first word))
    (format out ")~%  \"First code point and property word of each run, alternating.\")~%")))

(destructuring-bind (version directory output) (rest sb-ext:*posix-argv*)
  (load-widths directory)
  (load-segmentation directory)
  (load-flags directory)
  (write-data version output))
