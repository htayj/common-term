;;;; The bidirectional algorithm against the Unicode conformance data in tests/data:
;;;; BidiTest.txt, which gives classes, and BidiCharacterTest.txt, which gives characters.
(defpackage #:lispterm.bidi.conformance
  (:use #:cl) (:export #:run-tests)
  (:local-nicknames (#:bidi #:lispterm.engine.bidi)))
(in-package #:lispterm.bidi.conformance)

(defvar *cases* 0)
(defvar *failures* 0)

(defparameter *data*
  (merge-pathnames "data/" (or *load-truename* *default-pathname-defaults*)))

(defun blank-p (char) (member char '(#\Space #\Tab #\Return)))

(defun tokens (text)
  (loop with end = (length text)
        for start = (position-if-not #'blank-p text)
          then (position-if-not #'blank-p text :start stop)
        for stop = (and start (or (position-if #'blank-p text :start start) end))
        while start
        collect (subseq text start stop)))

(defun fields (text)
  (loop for start = 0 then (1+ end)
        for end = (position #\; text :start start)
        collect (string-trim '(#\Space #\Tab) (subseq text start end))
        while end))

(defun parse-levels (text)
  "Levels as numbers, with NIL for a character the algorithm removes."
  (mapcar (lambda (token) (unless (string= token "x") (parse-integer token)))
          (tokens text)))

(defun parse-numbers (text) (mapcar #'parse-integer (tokens text)))

(defun fail (file line-number text detail)
  (incf *failures*)
  (when (<= *failures* 20)
    (format t "~&Bidi conformance failure, ~A line ~D: ~A~%  ~A~%" file line-number text detail)))

(defun check-case (file line-number text classes base characters levels order)
  "Compare the levels and the visual order of one paragraph with those expected."
  (incf *cases*)
  (multiple-value-bind (actual-levels actual-order)
      (bidi:reorder-indices classes base characters)
    (let ((kept-levels (loop for expected in levels
                             for actual across actual-levels
                             collect (and expected actual)))
          (kept-order (loop for index across actual-order
                            when (nth index levels) collect index)))
      (unless (and (equal levels kept-levels) (equal order kept-order))
        (fail file line-number text
              (format nil "level ~D: levels ~S order ~S" base kept-levels kept-order))))))

(defun class-vector (names)
  (map 'simple-vector
       (lambda (name)
         (or (position name bidi:+bidi-classes+ :test #'string=)
             (error "Unknown class ~S" name)))
       names))

(defun run-class-tests ()
  (with-open-file (in (merge-pathnames "BidiTest.txt" *data*) :external-format :utf-8)
    (loop with levels and order
          for line-number from 1
          for line = (read-line in nil)
          while line
          do (cond ((or (zerop (length line)) (char= #\# (char line 0))))
                   ((eql 0 (search "@Levels:" line)) (setf levels (parse-levels (subseq line 8))))
                   ((eql 0 (search "@Reorder:" line))
                    (setf order (parse-numbers (subseq line 9))))
                   ((char= #\@ (char line 0)))
                   (t (destructuring-bind (names bits) (fields line)
                        (let ((classes (class-vector (tokens names)))
                              (bits (parse-integer bits)))
                          (when (logtest 1 bits)
                            (check-case "BidiTest.txt" line-number line classes
                                        (or (bidi:first-strong-level classes) 0)
                                        nil levels order))
                          (when (logtest 2 bits)
                            (check-case "BidiTest.txt" line-number line classes 0 nil
                                        levels order))
                          (when (logtest 4 bits)
                            (check-case "BidiTest.txt" line-number line classes 1 nil
                                        levels order)))))))))

(defun run-character-tests ()
  (with-open-file (in (merge-pathnames "BidiCharacterTest.txt" *data*) :external-format :utf-8)
    (loop for line-number from 1
          for line = (read-line in nil)
          while line
          do (unless (or (zerop (length line)) (char= #\# (char line 0)))
               (destructuring-bind (codes direction level levels order) (fields line)
                 (let* ((characters (map 'simple-vector
                                         (lambda (code) (code-char (parse-integer code :radix 16)))
                                         (tokens codes)))
                        (classes (map 'simple-vector #'bidi:bidi-class characters))
                        (direction (parse-integer direction))
                        (base (if (= direction 2)
                                  (or (bidi:first-strong-level classes) 0)
                                  direction)))
                   (unless (= base (parse-integer level))
                     (fail "BidiCharacterTest.txt" line-number line
                           (format nil "paragraph level ~D" base)))
                   (check-case "BidiCharacterTest.txt" line-number line classes base characters
                               (parse-levels levels) (parse-numbers order))))))))

(defun run-tests ()
  (run-class-tests)
  (let ((class-cases *cases*))
    (run-character-tests)
    (format t "~&Bidi conformance: ~D class cases, ~D character cases, ~D failures~%"
            class-cases (- *cases* class-cases) *failures*))
  (unless (zerop *failures*) (sb-ext:exit :code 1)))
