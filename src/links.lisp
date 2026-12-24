;;;; Links: which may be opened, and where the plain text has them.
(in-package #:lispterm)

(defun uri-scheme (uri)
  "The scheme URI starts with, or NIL."
  (let ((end (position #\: uri)))
    (and end (plusp end)
         (char<= #\a (char-downcase (char uri 0)) #\z)
         (every (lambda (char) (or (char<= #\a (char-downcase char) #\z) (char<= #\0 char #\9)
                                   (find char "+-.")))
                (subseq uri 0 end))
         (subseq uri 0 end))))

(defun openable-uri (uri)
  "URI as the program that opens links gets it, or NIL when it must not be opened. Its
scheme has to be allowed, and a file has to be on this machine."
  (let ((scheme (uri-scheme uri)))
    (when (and scheme
               (member scheme (window-option :link-schemes) :test #'string-equal)
               (notany (lambda (char)
                         (or (char<= char #\Space) (<= 127 (char-code char) 159)))
                       uri))
      (if (string-equal scheme "file") (local-file-uri uri) uri))))

(defun local-file-uri (uri)
  "The file URI without its host, or NIL when that is another machine."
  (let ((rest (subseq uri (length "file:"))))
    (cond ((not (and (>= (length rest) 2) (string= "//" rest :end2 2)))
           (and (plusp (length rest)) (char= #\/ (char rest 0)) (format nil "file://~A" rest)))
          (t (let ((path (position #\/ rest :start 2)))
               (and path (local-host-p (subseq rest 2 path))
                    (format nil "file://~A" (subseq rest path))))))))

;;; Plain text

(defun uri-character-p (char)
  (if (< (char-code char) 128)
      (or (alphanumericp char) (find char "-._~:/?#[]@!$&'()*+,;=%"))
      (alphanumericp char)))

(defun without-trailing-punctuation (text start end)
  "END moved back over what more likely belongs to the sentence around the URI: marks
that end one, and brackets that were opened before START."
  (flet ((excess (close open)
           (- (count close text :start start :end end) (count open text :start start :end end))))
    (let ((parentheses (excess #\) #\()) (brackets (excess #\] #\[)))
      (loop while (and (> end start)
                       (case (char text (1- end))
                         (#\) (when (plusp parentheses) (decf parentheses) t))
                         (#\] (when (plusp brackets) (decf brackets) t))
                         (t (find (char text (1- end)) ".,:;!?'"))))
            do (decf end))
      end)))

(defun uri-at (text start)
  "The end of the URI that begins at START in TEXT, or NIL. It must be of an allowed
scheme and have something after it."
  (loop for scheme in (window-option :link-schemes)
        for introducer = (if (string-equal scheme "mailto") "mailto:" (format nil "~A://" scheme))
        for body = (+ start (length introducer))
        when (and (< body (length text)) (string-equal introducer text :start2 start :end2 body))
          return (let ((end (without-trailing-punctuation
                             text body
                             (or (position-if-not #'uri-character-p text :start body)
                                 (length text)))))
                   (and (> end body)
                        (or (string-not-equal scheme "mailto") (find #\@ text :start body :end end))
                        end))))

(defun find-uris (text)
  "The start and end of each URI in TEXT, as conses. One does not begin inside a word."
  (loop with start = 0
        while (< start (length text))
        for end = (and (or (zerop start) (not (alphanumericp (char text (1- start)))))
                       (alpha-char-p (char text start))
                       (uri-at text start))
        when end collect (cons start end)
        do (setf start (or end (1+ start)))))
