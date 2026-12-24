(in-package #:nerimux/terminal/actions)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;;; The syntax of a kitty graphics command and of its answer.  A command's
;;; control keys are an association list from key character to value.

(define-condition graphics-failure (error)
  ((code :initarg :code :reader graphics-failure-code)
   (text :initarg :text :reader graphics-failure-text))
  (:report (lambda (condition stream)
             (format stream "~A:~A" (graphics-failure-code condition)
                     (graphics-failure-text condition)))))

(defun graphics-fail (code control &rest arguments)
  "Refuse the graphics command being carried out with the error name CODE."
  (error 'graphics-failure :code code :text (apply #'format nil control arguments)))

(defun %parse-graphics-integer (text)
  "The 32-bit integer TEXT spells in decimal digits, or NIL."
  (when (and (<= 1 (length text) 10) (every #'digit-char-p text))
    (let ((value (parse-integer text)))
      (when (typep value '(unsigned-byte 32)) value))))

(defun %parse-graphics-value (key text)
  "The value of KEY that TEXT spells, or NIL when it is not one KEY can have."
  (case key
    ((#\a #\t #\o #\d #\e)
     (when (= 1 (length text)) (char text 0)))
    ((#\z #\H #\V)
     (let* ((negative-p (and (plusp (length text)) (char= (char text 0) #\-)))
            (magnitude (%parse-graphics-integer (if negative-p (subseq text 1) text)))
            (value (and magnitude (if negative-p (- magnitude) magnitude))))
       (when (typep value '(signed-byte 32)) value)))
    (t (%parse-graphics-integer text))))

(defun parse-graphics-keys (text)
  "Parse the control data TEXT, key=value pairs between commas.  The second value
   is false when it is malformed.  Keys unknown to the protocol are left out."
  (let ((keys '()))
    (dolist (field (lispterm.engine.compat:split-string text :separator #\,)
                   (values keys t))
      (unless (string= field "")
        (unless (and (>= (length field) 2) (char= (char field 1) #\=))
          (return (values nil nil)))
        (let ((key (char field 0)))
          (when (find key "aqeftsvSOiIpomNxywhXYcrCUzPQHVd")
            (let ((value (%parse-graphics-value key (subseq field 2))))
              (unless value
                (return (values nil nil)))
              (push (cons key value) keys))))))))

(defun graphics-key (keys key &optional (default 0))
  (let ((entry (assoc key keys)))
    (if entry (cdr entry) default)))

(defparameter *base64-digits*
  (let ((digits (make-array 256 :element-type '(signed-byte 8) :initial-element -1)))
    (loop for char across "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
          for value from 0
          do (setf (aref digits (char-code char)) value))
    digits)
  "The six bits each Base64 byte stands for, or -1.")

(defun decode-graphics-payload (payload)
  "Decode the Base64 bytes PAYLOAD, whose padding may be missing, or fail."
  (let* ((payload (coerce payload 'octets))
         (digits *base64-digits*)
         (length (length payload))
         (end (- length (loop for index downfrom (1- length) to (max 0 (- length 2))
                              while (= (aref payload index) (char-code #\=))
                              count t)))
         (data (make-array (floor (* end 3) 4) :element-type '(unsigned-byte 8)))
         (position 0)
         (bits 0)
         (bit-count 0))
    (declare (type (simple-array (signed-byte 8) (256)) digits)
             (type octets payload) (type fixnum position end) (type (unsigned-byte 16) bits)
             (type (integer 0 14) bit-count))
    (when (= 1 (mod end 4))
      (graphics-fail "EINVAL" "the payload is not valid base64"))
    (loop for index of-type fixnum below end
          for digit = (aref digits (aref payload index))
          do (when (minusp digit)
               (graphics-fail "EINVAL" "the payload is not valid base64"))
             (setf bits (logior (ash (ldb (byte 8 0) bits) 6) digit))
             (incf bit-count 6)
             (when (>= bit-count 8)
               (decf bit-count 8)
               (setf (aref data position) (ldb (byte 8 bit-count) bits))
               (incf position)))
    data))

(defun %enqueue-graphics-reply (screen keys id message failure-p)
  "Answer the command KEYS with MESSAGE, naming the image ID, unless the command
   is anonymous or its q key asks for silence."
  (let ((number (graphics-key keys #\I))
        (placement (graphics-key keys #\p))
        (quiet (graphics-key keys #\q)))
    (unless (or (and (zerop id) (zerop number))
                (>= quiet (if failure-p 2 1)))
      (screen-enqueue-reply
       screen
       (format nil "~C_G~{~A~^,~};~A~C\\" #\Escape
               (append (when (plusp id) (list (format nil "i=~D" id)))
                       (when (plusp number) (list (format nil "I=~D" number)))
                       (when (plusp placement) (list (format nil "p=~D" placement))))
               message #\Escape)))))

(defun call-with-graphics-reply (screen keys function)
  "Call FUNCTION to carry out the command KEYS and answer it: OK when FUNCTION
   returns the id of the image concerned, nothing when it returns NIL, and the
   error when it fails."
  (handler-case (funcall function)
    (graphics-failure (failure)
      (%enqueue-graphics-reply screen keys (graphics-key keys #\i)
                               (princ-to-string failure) t))
    (:no-error (id)
      (when id
        (%enqueue-graphics-reply screen keys id "OK" nil)))))
