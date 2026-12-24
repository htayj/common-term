;;;; Text and files dropped on the window, as the text to paste for them.

(in-package #:lispterm.display)

(defparameter *dropped-types*
  '("text/uri-list" "text/plain;charset=utf-8" "UTF8_STRING" "text/plain" "STRING" "TEXT")
  "The types a drop is read as, the best first.")

(defun dropped-type (types)
  "The one of TYPES to read a drop as, or NIL."
  (find-if (lambda (type) (member type types :test #'string=)) *dropped-types*))

(defun percent-decoded (text)
  "The octets TEXT stands for. A percent sign without two digits is itself."
  (let ((octets (babel:string-to-octets text :encoding :utf-8)))
    (flet ((digit (index)
             (and (< index (length octets)) (digit-char-p (code-char (aref octets index)) 16))))
      (coerce (loop with index = 0
                    while (< index (length octets))
                    collect (let ((high (digit (+ index 1))) (low (digit (+ index 2))))
                              (cond ((and high low (= (aref octets index) (char-code #\%)))
                                     (incf index 3)
                                     (+ (* 16 high) low))
                                    (t (prog1 (aref octets index) (incf index))))))
              '(vector (unsigned-byte 8))))))

(defun file-uri-path (uri)
  "The octets of the path URI names on this machine, or NIL when it names none."
  (when (and (> (length uri) 5) (string-equal "file:" uri :end2 5))
    (let* ((rest (subseq uri 5))
           (authority-p (and (> (length rest) 1) (string= "//" rest :end2 2)))
           (start (if authority-p (position #\/ rest :start 2) 0))
           (host (if authority-p (subseq rest 2 start) "")))
      (when (and start (char= #\/ (char rest start))
                 (member host (list "" "localhost" (machine-instance)) :test #'equalp))
        (let ((path (percent-decoded (subseq rest start))))
          (unless (find 0 path) path))))))

(defun plain-word-character-p (char)
  (and (< (char-code char) 128)
       (or (alphanumericp char) (find char "_@%+=:,./-"))))

(defun shell-word (octets)
  "OCTETS quoted as one word of a POSIX shell. Control characters and octets that are
not UTF-8 are written as escapes between $' and ', so none reaches the terminal."
  (let ((text (handler-case (babel:octets-to-string octets :encoding :utf-8)
                (babel:character-decoding-error () nil))))
    (cond ((or (null text)
               (some (lambda (char) (or (< (char-code char) 32) (<= 127 (char-code char) 159))) text))
           (with-output-to-string (out)
             (write-string "$'" out)
             (loop for octet across octets
                   do (cond ((or (not (<= 32 octet 126)) (find (code-char octet) "'\\"))
                             (format out "\\~3,'0O" octet))
                            (t (write-char (code-char octet) out))))
             (write-char #\' out)))
          ((and (plusp (length text)) (every #'plain-word-character-p text)) text)
          (t (with-output-to-string (out)
               (write-char #\' out)
               (loop for char across text
                     do (if (char= char #\') (write-string "'\\''" out) (write-char char out)))
               (write-char #\' out))))))

(defun uri-list-lines (text)
  "The URIs of the text/uri-list TEXT, without its comments."
  (loop for start = 0 then (1+ end)
        for end = (position-if (lambda (char) (find char '(#\Return #\Newline))) text :start start)
        for line = (string-trim '(#\Space #\Tab #\Nul) (subseq text start end))
        unless (or (string= line "") (char= #\# (char line 0))) collect line
        while end))

(defun uri-list-words (text)
  "The files of the text/uri-list TEXT as shell words with spaces between. A URI that
names no local file is a word itself."
  (format nil "~{~A~^ ~}"
          (mapcar (lambda (uri)
                    (shell-word (or (file-uri-path uri)
                                    (babel:string-to-octets uri :encoding :utf-8))))
                  (uri-list-lines text))))

(defun dropped-text (type text)
  "What to paste for TEXT dropped as TYPE, or NIL for nothing."
  (let ((paste (if (string= type "text/uri-list") (uri-list-words text) text)))
    (and (plusp (length paste)) paste)))
