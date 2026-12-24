;;;; COMPOUND_TEXT, the ISO 2022 encoding in which X11 input methods send text.
(in-package #:lispterm.display.x11)

(cffi:defcfun ("iconv_open" %iconv-open) :pointer (to :string) (from :string))
(cffi:defcfun ("iconv" %iconv) :unsigned-long
  (descriptor :pointer) (in :pointer) (in-left :pointer) (out :pointer) (out-left :pointer))
(cffi:defcfun ("iconv_close" %iconv-close) :int (descriptor :pointer))

(defun replacement (count) (make-string count :initial-element (code-char #xfffd)))

(defun convert-octets (octets charset)
  "The text of OCTETS in CHARSET, as the C library names it, or one replacement character
where it cannot be read."
  (let ((descriptor (%iconv-open "UTF-8" charset)) (size (length octets)) (room (* 4 (length octets))))
    (cond ((zerop size) "")
          ((= (cffi:pointer-address descriptor) (ldb (byte 64 0) -1)) (replacement 1))
          (t (unwind-protect
                  (cffi:with-foreign-objects ((in :uint8 size) (out :uint8 room)
                                              (in-pointer :pointer) (out-pointer :pointer)
                                              (in-left :unsigned-long) (out-left :unsigned-long))
                    (dotimes (index size) (setf (cffi:mem-aref in :uint8 index) (aref octets index)))
                    (setf (cffi:mem-ref in-pointer :pointer) in (cffi:mem-ref out-pointer :pointer) out
                          (cffi:mem-ref in-left :unsigned-long) size
                          (cffi:mem-ref out-left :unsigned-long) room)
                    (if (= (%iconv descriptor in-pointer in-left out-pointer out-left)
                           (ldb (byte 64 0) -1))
                        (replacement 1)
                        (cffi:foreign-string-to-lisp
                         out :count (- room (cffi:mem-ref out-left :unsigned-long)) :encoding :utf-8)))
               (%iconv-close descriptor))))))

(defparameter *right-half-charsets*
  '((#\A . "ISO-8859-1") (#\B . "ISO-8859-2") (#\C . "ISO-8859-3") (#\D . "ISO-8859-4")
    (#\F . "ISO-8859-7") (#\G . "ISO-8859-6") (#\H . "ISO-8859-8") (#\L . "ISO-8859-5")
    (#\M . "ISO-8859-9") (#\T . "ISO-8859-11") (#\V . "ISO-8859-10") (#\Y . "ISO-8859-13")
    (#\_ . "ISO-8859-14") (#\b . "ISO-8859-15") (#\f . "ISO-8859-16"))
  "The sets of 96 characters by the final byte that designates them.")

(defparameter *double-byte-charsets*
  '((#\A "EUC-CN") (#\B "EUC-JP") (#\C "EUC-KR") (#\D "EUC-JP" #x8f)
    (#\G "EUC-TW") (#\H "EUC-TW" #x8e #xa2) (#\I "EUC-TW" #x8e #xa3) (#\J "EUC-TW" #x8e #xa4)
    (#\K "EUC-TW" #x8e #xa5) (#\L "EUC-TW" #x8e #xa6) (#\M "EUC-TW" #x8e #xa7))
  "The sets of 94 by 94 characters by the final byte that designates them: an encoding that
holds the set in its right half, and the octets it has before each character.")

(defun charset-text (octets charset)
  "The text of OCTETS, a run in one half, in CHARSET: (SIZE . FINAL)."
  (destructuring-bind (size . final) charset
    (let ((double (rest (assoc final *double-byte-charsets*)))
          (right (cdr (assoc final *right-half-charsets*))))
      (flet ((high (octet) (logior #x80 octet)))
        (cond ((and (eql size 9494) double (evenp (length octets)))
               (convert-octets (coerce (loop for index from 0 below (length octets) by 2
                                             append (rest double)
                                             collect (high (aref octets index))
                                             collect (high (aref octets (1+ index))))
                                       'vector)
                               (first double)))
              ((and (eql size 96) right) (convert-octets (map 'vector #'high octets) right))
              ((and (eql size 94) (char= final #\I)) ; the katakana of JIS X 0201
               (map 'string (lambda (octet) (code-char (+ #xff40 (logand octet #x7f)))) octets))
              ((and (eql size 94) (find final "BJ"))
               (map 'string (lambda (octet) (code-char (logand octet #x7f))) octets))
              (t (replacement 1)))))))

(defun extended-segment-text (octets)
  "The text of an extended segment, which begins with the name of its encoding."
  (let ((end (position 2 octets)))
    (if (null end)
        (replacement 1)
        (let ((name (map 'string #'code-char (subseq octets 0 end))))
          (convert-octets (subseq octets (1+ end))
                          (string-upcase (if (and (> (length name) 2)
                                                  (string= "-0" (subseq name (- (length name) 2))))
                                             (subseq name 0 (- (length name) 2))
                                             name)))))))

(defun designation (octets start)
  "The half, size and final byte that the escape sequence at START of OCTETS designates,
and the offset after it, or NIL for another sequence."
  (flet ((octet (index) (if (< index (length octets)) (code-char (aref octets index)) #\Nul)))
    (let* ((double-p (char= #\$ (octet (1+ start)))) (index (if double-p (+ start 2) (1+ start)))
           (kind (octet index)) (final (octet (1+ index))))
      (if (char< #\/ final)
          (case kind
            (#\( (values :left (if double-p 9494 94) final (+ index 2)))
            (#\) (values :right (if double-p 9494 94) final (+ index 2)))
            (#\- (values :right 96 final (+ index 2)))
            (t (when (and double-p (find kind "AB")) ; an older form of the first two
                 (values :left 9494 kind (1+ index)))))
          (when (and double-p (find kind "AB")) (values :left 9494 kind (1+ index)))))))

(defun compound-text (octets)
  "The characters of COMPOUND_TEXT. What it holds of unknown sets becomes replacement
characters; no input is an error."
  (let ((left '(94 . #\B)) (right '(96 . #\A)) (start 0) (size (length octets)))
    (with-output-to-string (out)
      (loop while (< start size)
            for octet = (aref octets start)
            do (cond
                 ((= octet #x1b)
                  (let ((next (if (< (1+ start) size) (code-char (aref octets (1+ start))) #\Nul))
                        (final (if (< (+ start 2) size) (code-char (aref octets (+ start 2))) #\Nul)))
                    (cond
                      ((and (char= next #\%) (char= final #\G)) ; UTF-8 up to ESC % @
                       (let ((end (or (search #(#x1b #x25 #x40) octets :start2 (+ start 3)) size)))
                         (write-string (babel:octets-to-string
                                        (coerce (subseq octets (+ start 3) end)
                                                '(vector (unsigned-byte 8)))
                                        :encoding :utf-8 :errorp nil)
                                       out)
                         (setf start (min size (+ end 3)))))
                      ((and (char= next #\%) (char= final #\/) (<= (+ start 6) size))
                       (let ((end (min size (+ start 6 (* 128 (logand #x7f (aref octets (+ start 4))))
                                               (logand #x7f (aref octets (+ start 5)))))))
                         (write-string (extended-segment-text (subseq octets (+ start 6) end)) out)
                         (setf start end)))
                      (t (multiple-value-bind (half size final end) (designation octets start)
                           (case half
                             (:left (setf left (cons size final)))
                             (:right (setf right (cons size final))))
                           (setf start (or end (1+ start))))))))
                 ((= octet #x9b) ; the direction of the text, up to a final byte
                  (let ((end (position-if (lambda (octet) (<= #x40 octet #x7e)) octets
                                          :start (1+ start))))
                    (setf start (if end (1+ end) size))))
                 ((or (< octet #x21) (= octet #x7f))
                  (write-char (code-char octet) out)
                  (incf start))
                 ((<= #x80 octet #x9f) (incf start))
                 (t (let* ((right-p (logbitp 7 octet))
                           (end (or (position-if-not
                                     (if right-p
                                         (lambda (octet) (<= #xa0 octet))
                                         (lambda (octet) (<= #x21 octet #x7e)))
                                     octets :start start)
                                    size)))
                      (write-string (charset-text (subseq octets start end) (if right-p right left))
                                    out)
                      (setf start end))))))))
