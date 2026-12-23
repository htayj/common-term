(in-package #:lispterm.engine.unicode)

(deftype property-word () '(unsigned-byte 16))

(defun expand-property-runs (runs)
  (let ((words (make-array +code-point-count+ :element-type 'property-word)))
    (loop for index from 0 below (length runs) by 2
          for next = (+ index 2)
          do (fill words (aref runs (1+ index))
                   :start (aref runs index)
                   :end (if (< next (length runs)) (aref runs next) +code-point-count+)))
    words))

(declaim (type (simple-array (unsigned-byte 16) (*)) *property-words*))
(defvar *property-words* (expand-property-runs *property-runs*))

(declaim (inline property-word word-width word-break-class word-conjunct-class word-flag-p))

(defun property-word (character)
  (aref *property-words* (char-code character)))

(defun word-width (word)
  "Columns the character takes on its own: 0, 1 or 2."
  (ldb +width-field+ (the property-word word)))

(defun word-break-class (word)
  "Position of the Grapheme_Cluster_Break value in +BREAK-CLASSES+."
  (ldb +break-field+ (the property-word word)))

(defun word-conjunct-class (word)
  "Position of the Indic_Conjunct_Break value in +CONJUNCT-CLASSES+."
  (ldb +conjunct-field+ (the property-word word)))

(defun word-flag-p (word flag)
  (logtest flag (the property-word word)))

(defmacro class-case (class names &body clauses)
  "CASE on CLASS, a position in the constant list NAMES, with the names as keys."
  (let ((names (symbol-value names)))
    `(case ,class
       ,@(loop for (keys . body) in clauses
               collect (if (eq keys t)
                           `(t ,@body)
                           `(,(mapcar (lambda (key)
                                        (or (position key names :test #'string=)
                                            (error "~S is not one of ~S" key names)))
                                      keys)
                             ,@body))))))
