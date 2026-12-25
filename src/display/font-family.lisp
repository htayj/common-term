;;;; Fonts named by file or by family. Families are looked up by fontconfig, through
;;;; its program fc-match, so that none of it runs in this process.

(in-package #:lispterm.display)

(defstruct (font-source (:constructor make-font-source (path &optional (index 0))))
  "Font INDEX of the file PATH."
  (path nil :read-only t)
  (index 0 :read-only t))

(defun same-source-p (a b)
  (and (equal (font-source-path a) (font-source-path b))
       (eql (font-source-index a) (font-source-index b))))

(defun parsed-integer (text)
  "The integer TEXT is, or NIL."
  (and text (handler-case (parse-integer text) (parse-error () nil))))

(define-condition font-not-found (error)
  ((name :initarg :name :reader font-not-found-name))
  (:report (lambda (condition stream)
             (format stream "No font file or family is named ~S"
                     (font-not-found-name condition)))))

(defun fontconfig-program ()
  (or (loop for name in '("COMTERM_FC_MATCH" "LISPTERM_FC_MATCH")
            for path = (uiop:getenv name)
            when (and path (plusp (length path)) (probe-file path)) return path)
      "fc-match"))

(defun fc-match (pattern fields &key all-p)
  "The FIELDS of the font that fits PATTERN best, or with ALL-P of every font that
adds characters to those before it, the best first. Each font is a list of texts."
  (let* ((tab (code-char 9))
         (format (format nil (format nil "~~{%{~~A}~~^~C~~}\\n" tab) fields))
         (output (make-string-output-stream))
         (process (sb-ext:run-program (fontconfig-program)
                                      `(,@(when all-p '("-s")) "-f" ,format ,pattern)
                                      :search t :input nil :output output :error nil
                                      :external-format :utf-8)))
    (unless (eql 0 (sb-ext:process-exit-code process))
      (error "fontconfig could not look up ~S" pattern))
    (loop for line in (uiop:split-string (get-output-stream-string output)
                                         :separator '(#\Newline))
          for values = (uiop:split-string line :separator (list tab))
          when (= (length values) (length fields)) collect values)))

(defun escaped-family (name)
  "NAME as a pattern of fontconfig, in which some characters mean something."
  (with-output-to-string (out)
    (loop for char across name
          when (find char "\\-:,") do (write-char #\\ out)
          do (write-char char out))))

(defun family-key (name)
  "What fontconfig compares of the name of a family."
  (string-downcase (remove #\Space name)))

(defparameter *generic-families*
  '("monospace" "mono" "sans" "sans-serif" "serif" "system-ui" "ui-monospace" "emoji" "math")
  "Names that stand for whatever family fontconfig is configured to give for them.")

(defun match-family (name size bold-p italic-p)
  "The source of the font that suits NAME best, the names of its family, its weight
and its slant, each NIL when fontconfig gives no one number for it."
  (destructuring-bind (&optional file index families weight slant)
      (first (fc-match (format nil "~A:pixelsize=~D:weight=~D:slant=~D:variable=false"
                               (escaped-family name) size (if bold-p 200 80) (if italic-p 100 0))
                       '("file" "index" "family" "weight" "slant")))
    (when (plusp (length file))
      (values (make-font-source file (or (parsed-integer index) 0))
              (uiop:split-string families :separator ",")
              (parsed-integer weight) (parsed-integer slant)))))

(defun find-family (name size)
  "The source of the regular font of the family NAME and the family's own name, which
is another when NAME is an alias. Without such a family, NIL."
  (when (and (plusp (length (family-key name))) (every #'graphic-char-p name))
    (multiple-value-bind (source families) (match-family name size nil nil)
      (when (and source
                 (or (member (family-key name) families :key #'family-key :test #'string=)
                     (member name *generic-families* :test #'string-equal)
                     ;; fontconfig answers with its default for a name it does not
                     ;; know, and with anything else only for an alias.
                     (not (same-source-p source (match-family "no such family" size nil nil)))))
        (values source (first families))))))

(defun find-family-face (family size regular bold-p italic-p)
  "The source of the BOLD-P and ITALIC-P face of FAMILY, whose regular font is REGULAR,
or NIL when it has none."
  (multiple-value-bind (source families weight slant) (match-family family size bold-p italic-p)
    (when (and source (not (same-source-p source regular))
               (member (family-key family) families :key #'family-key :test #'string=)
               (or (null weight) (eq bold-p (>= weight 180)))
               (or (null slant) (eq italic-p (plusp slant))))
      source)))

(defun locate-font (name size)
  "The source of the font NAME, a file or a family, and the name of the family if it
is one. A name with a slash or of an existing file is a file."
  (if (or (pathnamep name) (find #\/ name)
          ; mallet:suppress no-ignore-errors -- the name of a family need not be one a file can have
          (ignore-errors (uiop:file-exists-p (uiop:parse-native-namestring name))))
      (make-font-source (if (pathnamep name) (uiop:native-namestring name) name))
      (multiple-value-bind (source family) (find-family name size)
        (unless source (error 'font-not-found :name name))
        (values source family))))

(defun parse-ranges (text)
  "The characters fontconfig writes as hexadecimal ranges, as \"20-7e a0\"."
  (loop for part in (uiop:split-string text)
        for dash = (position #\- part)
        when (plusp (length part))
          collect (let ((first (parse-integer part :end dash :radix 16)))
                    (cons first (if dash (parse-integer part :start (1+ dash) :radix 16) first)))))

(defun system-fonts (size)
  "The fonts of the system that can be drawn, in the order fontconfig prefers them for
a terminal: (SOURCE . RANGES) of characters each."
  (loop for (file index color ranges)
          in (fc-match (format nil "monospace:pixelsize=~D" size)
                       '("file" "index" "color" "charset") :all-p t)
        unless (string-equal color "True")
          collect (cons (make-font-source file (or (parsed-integer index) 0))
                        (parse-ranges ranges))))

(defun system-emoji-font (size)
  "The source of the font fontconfig prefers for emoji, or NIL when it has no colours."
  (destructuring-bind (&optional file index color)
      (first (fc-match (format nil "emoji:pixelsize=~D" size) '("file" "index" "color")))
    (when (string-equal color "True")
      (make-font-source file (or (parsed-integer index) 0)))))

;;; A font of one size often lies beside others that differ in the size they name.

(defun size-in-name (name size)
  "The parts of the file name NAME before and after the number SIZE, or NIL."
  (loop with digits = (princ-to-string size)
        for start = (search digits name) then (search digits name :start2 (1+ start))
        while start
        do (let ((end (+ start (length digits))))
             (unless (or (and (plusp start) (digit-char-p (char name (1- start))))
                         (and (< end (length name)) (digit-char-p (char name end))))
               (return (values (subseq name 0 start) (subseq name end)))))))

(defun sibling-fonts (path size)
  "The files beside PATH that have its name but for its SIZE, and PATH, as
(SIZE . PATH) by increasing size."
  (let* ((file (uiop:parse-native-namestring path))
         (name (native-file-name file)))
    (multiple-value-bind (before after) (size-in-name name size)
      (if (null before)
          (list (cons size path))
          (sort (loop for other in (uiop:directory-files (uiop:pathname-directory-pathname file))
                      for other-name = (native-file-name other)
                      for end = (- (length other-name) (length after))
                      for number = (and (< (length before) end)
                                        (uiop:string-prefix-p before other-name)
                                        (uiop:string-suffix-p other-name after)
                                        (every #'digit-char-p
                                               (subseq other-name (length before) end))
                                        (parse-integer other-name :start (length before) :end end))
                      when (eql number size) collect (cons size path)
                      when (and number (plusp number) (/= number size))
                        collect (cons number (uiop:native-namestring other)))
                #'< :key #'car)))))

(defun native-file-name (file)
  (let ((name (uiop:native-namestring file)))
    (subseq name (1+ (or (position #\/ name :from-end t) -1)))))
