(in-package #:nerimux/terminal/csi)

;;; The control sequences that screen programs send most, read from the octets and
;;; carried out without the parser's continuations.  DIRECT-CSI takes a sequence
;;; only when all of it is there and it has nothing but decimal parameters and one
;;; of the final bytes below; it then does what EXECUTE-CSI does for the same
;;; parameters.  Anything else is left to the parser, untouched.
;;;
;;; A run of text may have left its last character unrecorded (SETTLE-RUN).  SGR
;;; neither reads nor ends the cluster being written, so it leaves that as it is; a
;;; cursor movement ends the cluster first of all, so the character need not be
;;; recorded; before anything else it is.

(defconstant +direct-parameter-limit+ 32
  "How many parameters DIRECT-CSI reads before it leaves a sequence to the parser.")

(defconstant +direct-parameter-maximum+ 99999999
  "The largest parameter DIRECT-CSI reads before it leaves a sequence to the parser.")

(deftype direct-parameters ()
  `(simple-array fixnum (,+direct-parameter-limit+)))

(declaim (inline %direct-final-p))

(defun %direct-final-p (byte)
  (declare (type (unsigned-byte 8) byte))
  (case byte
    ((#x48 #x66 #x41 #x42 #x43 #x44 #x45 #x46 #x47 #x60 #x61 #x65 #x64 #x4A #x4B #x6D #x72
      #x58 #x40 #x50 #x4C #x4D #x53)
     t)))

(defun %execute-direct-csi (screen final parameters count)
  "Carry out the sequence with the final byte FINAL and the first COUNT of PARAMETERS."
  (declare (type screen screen) (type (unsigned-byte 8) final)
           (type direct-parameters parameters) (type (integer 0 #.+direct-parameter-limit+) count))
  (let* ((p1 (if (plusp count) (aref parameters 0) 0))
         (p2 (if (> count 1) (aref parameters 1) 0))
         (p1* (max 1 p1))
         (p2* (max 1 p2)))
    (declare (type fixnum p1 p2 p1* p2*))
    (case final
      (#x6D (apply-sgr-direct screen parameters count))
      ((#x48 #x66) (set-cursor screen (%cup-column screen p2*) (%cup-row screen p1*)))
      (#x41 (cursor-up screen p1*))
      ((#x42 #x65) (cursor-down screen p1*))
      ((#x43 #x61) (cursor-forward screen p1*))
      (#x44 (cursor-back screen p1*))
      (#x45 (cursor-down screen p1*) (cursor-cr screen))
      (#x46 (cursor-up screen p1*) (cursor-cr screen))
      ((#x47 #x60) (set-cursor screen (%cup-column screen p1*) (screen-cursor-y screen)))
      (#x64 (set-cursor screen (screen-cursor-x screen) (%cup-row screen p1*)))
      (#x4A (erase-display screen p1 +mark-guarded+))
      (#x4B (erase-line screen p1 +mark-guarded+))
      (#x72 (multiple-value-call #'decstbm screen (%csi-decstbm-params screen p1 p2)))
      (#x58 (erase-region screen
                          (screen-cursor-x screen) (screen-cursor-y screen)
                          (min (+ (screen-cursor-x screen) p1* -1) (1- (screen-width screen)))
                          (screen-cursor-y screen)
                          +mark-guarded+))
      (#x40 (insert-chars screen p1*))
      (#x50 (delete-chars screen p1*))
      (#x4C (insert-lines screen p1*))
      (#x4D (delete-lines screen p1*))
      (#x53 (dotimes (_ p1*) (scroll-up-one screen))))
    nil))

(defun direct-csi (screen bytes start end)
  "Carry out the control sequence that begins with the ESC at START of BYTES, if all
   of it lies before END and it is one DIRECT-CSI takes.  Return the index after it,
   or NIL when nothing was done."
  (declare (type screen screen)
           (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type (and fixnum unsigned-byte) start end)
           (optimize (speed 3) (safety 0)))
  (let ((index (+ start 2))
        (parameters (make-array +direct-parameter-limit+ :element-type 'fixnum))
        (count 0)
        (value 0)
        (digits-p nil))
    (declare (type (and fixnum unsigned-byte) index value)
             (type (integer 0 #.+direct-parameter-limit+) count)
             (dynamic-extent parameters))
    (unless (and (< (1+ start) end) (= (aref bytes (1+ start)) #x5B))
      (return-from direct-csi nil))
    (loop
      (when (>= index end)
        (return nil))
      (let ((byte (aref bytes index)))
        (incf index)
        (cond ((<= #x30 byte #x39)
               (setf value (+ (* value 10) (- byte #x30))
                     digits-p t)
               (when (> value +direct-parameter-maximum+)
                 (return nil)))
              ((= byte #x3B)
               (when (>= count (1- +direct-parameter-limit+))
                 (return nil))
               (setf (aref parameters count) value
                     count (1+ count)
                     value 0
                     digits-p nil))
              ((%direct-final-p byte)
               (when (or digits-p (plusp count))
                 (setf (aref parameters count) value
                       count (1+ count)))
               (case byte
                 (#x6D)
                 ((#x48 #x66 #x41 #x42 #x43 #x44 #x45 #x46 #x47 #x60 #x61 #x65 #x64)
                  (forget-run screen))
                 (t (settle-run screen)))
               (%execute-direct-csi screen byte parameters count)
               (return index))
              (t (return nil)))))))
