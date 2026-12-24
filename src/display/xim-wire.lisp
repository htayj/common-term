;;;; The messages of the X Input Method protocol, version 1.0: their octets. This client
;;;; asks for little-endian messages, so all are.
(in-package #:lispterm.display.x11)

(define-condition xim-error (error)
  ((detail :initarg :detail :reader xim-error-detail))
  (:report (lambda (condition stream) (format stream "XIM: ~A" (xim-error-detail condition)))))

(defparameter *xim-opcodes*
  '(:connect 1 :connect-reply 2 :disconnect 3 :disconnect-reply 4 :auth-required 10
    :error 20 :open 30 :open-reply 31 :close 32 :close-reply 33
    :register-trigger-keys 34 :trigger-notify 35 :trigger-notify-reply 36 :set-event-mask 37
    :encoding-negotiation 38 :encoding-negotiation-reply 39
    :get-im-values 44 :get-im-values-reply 45 :create-ic 50 :create-ic-reply 51
    :set-ic-values 54 :set-ic-values-reply 55 :set-ic-focus 58 :unset-ic-focus 59
    :forward-event 60 :sync 61 :sync-reply 62 :commit 63 :reset-ic 64 :reset-ic-reply 65
    :preedit-start 73 :preedit-start-reply 74 :preedit-draw 75
    :preedit-caret 76 :preedit-caret-reply 77 :preedit-done 78))

(defun xim-opcode (name) (or (getf *xim-opcodes* name) (error "No XIM message ~S" name)))
(defun xim-message-name (opcode)
  (loop for (name number) on *xim-opcodes* by #'cddr when (= number opcode) return name))

;;; Fields are (SIZE VALUE) with a size of 8, 16 or 32 bits, a vector of octets, or :ALIGN,
;;; which fills up to a multiple of four octets.

(defun xim-octets (&rest fields)
  (let ((out (make-array 32 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dolist (field fields (coerce out '(simple-array (unsigned-byte 8) (*))))
      (cond ((eq field :align)
             (loop until (zerop (mod (length out) 4)) do (vector-push-extend 0 out)))
            ((vectorp field) (loop for octet across field do (vector-push-extend octet out)))
            (t (destructuring-bind (size value) field
                 (loop for shift from 0 below size by 8
                       do (vector-push-extend (ldb (byte 8 shift) value) out))))))))

(defun xim-message (name &rest fields)
  "A whole message: the opcode, the length of the body in words, and the body."
  (let ((body (apply #'xim-octets (append fields '(:align)))))
    (xim-octets (list 8 (xim-opcode name)) '(8 0) (list 16 (/ (length body) 4)) body)))

(defun ascii-octets (string) (map '(vector (unsigned-byte 8)) #'char-code string))

(defun xim-attribute (id value)
  "The attribute number ID with the octets VALUE."
  (xim-octets (list 16 id) (list 16 (length value)) value :align))

(defun xim-connect-message ()
  (xim-message :connect (list 8 (char-code #\l)) '(8 0) '(16 1) '(16 0) '(16 0)))
(defun xim-open-message (locale)
  (xim-message :open (list 8 (length locale)) (ascii-octets locale)))
(defun xim-encodings-message (im names)
  (let ((list (apply #'xim-octets (loop for name in names
                                        collect (list 8 (length name)) collect (ascii-octets name)))))
    (xim-message :encoding-negotiation (list 16 im) (list 16 (length list)) list :align
                 '(16 0) '(16 0))))
(defun xim-get-values-message (im attribute)
  (xim-message :get-im-values (list 16 im) '(16 2) (list 16 attribute)))
(defun xim-create-message (im attributes)
  (xim-message :create-ic (list 16 im) (list 16 (length attributes)) attributes))
(defun xim-set-values-message (im ic attributes)
  (xim-message :set-ic-values (list 16 im) (list 16 ic) (list 16 (length attributes)) '(16 0)
               attributes))
(defun xim-context-message (name im ic &rest words)
  "A message of the kind NAME that has the input context IC and 32-bit WORDS."
  (apply #'xim-message name (list 16 im) (list 16 ic) (loop for word in words collect (list 32 word))))
(defun xim-forward-message (im ic event &key synchronous-p)
  (xim-message :forward-event (list 16 im) (list 16 ic) (list 16 (if synchronous-p 1 0)) '(16 0)
               event))

;;; Reading

(defstruct (xim-reader (:constructor make-xim-reader (octets &optional (start 0)))) octets (start 0))

(defun read-field (reader size)
  (let* ((octets (xim-reader-octets reader)) (start (xim-reader-start reader))
         (end (+ start (/ size 8))))
    (when (> end (length octets)) (error 'xim-error :detail "Truncated message"))
    (setf (xim-reader-start reader) end)
    (loop for index from start below end for shift from 0 by 8
          sum (ash (aref octets index) shift))))
(defun read-signed (reader)
  (let ((value (read-field reader 32))) (if (logbitp 31 value) (- value (ash 1 32)) value)))
(defun read-octets (reader count)
  (let* ((start (xim-reader-start reader)) (end (+ start count)))
    (when (> end (length (xim-reader-octets reader))) (error 'xim-error :detail "Truncated message"))
    (setf (xim-reader-start reader) end)
    (subseq (xim-reader-octets reader) start end)))
(defun skip-padding (reader)
  (setf (xim-reader-start reader) (* 4 (ceiling (xim-reader-start reader) 4))))

(defun read-attribute-names (reader size)
  "The names and numbers of the attributes described in the next SIZE octets."
  (loop with end = (+ size (xim-reader-start reader))
        while (< (xim-reader-start reader) end)
        collect (let ((id (read-field reader 16)))
                  (read-field reader 16)
                  (prog1 (cons (map 'string #'code-char (read-octets reader (read-field reader 16))) id)
                    (skip-padding reader)))))

(defun read-attribute-values (reader size)
  "The numbers and octets of the attributes in the next SIZE octets."
  (loop with end = (+ size (xim-reader-start reader))
        while (< (xim-reader-start reader) end)
        collect (let ((id (read-field reader 16)))
                  (prog1 (cons id (read-octets reader (read-field reader 16)))
                    (skip-padding reader)))))

(defun split-messages (octets)
  "The messages in OCTETS, each as (OPCODE . BODY). Zeros may follow the last."
  (loop with start = 0
        while (and (<= (+ start 4) (length octets)) (plusp (aref octets start)))
        collect (let ((end (+ start 4 (* 4 (logior (aref octets (+ start 2))
                                                   (ash (aref octets (+ start 3)) 8))))))
                  (when (> end (length octets)) (error 'xim-error :detail "Truncated message"))
                  (prog1 (cons (aref octets start) (subseq octets (+ start 4) end))
                    (setf start end)))))
