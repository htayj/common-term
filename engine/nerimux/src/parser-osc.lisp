(in-package #:nerimux/terminal/parser)

(defun make-osc-st-k (buffer &optional raw-buffer)
  "Return a continuation waiting for the backslash of ESC \\ (String Terminator).
   BUFFER is the accumulated OSC payload so far.
   On backslash: dispatch the payload and return ground-state.
   On any other byte: discard the payload; the ESC began a new escape sequence."
  (lambda (screen-arg byte)
    (declare (type screen screen-arg)
             (type (unsigned-byte 8) byte))
    (cond ((= byte #x5C)
           (when raw-buffer
             (vector-push-extend byte raw-buffer))
           (%dispatch-osc screen-arg buffer raw-buffer)
           #'ground-state)
          (t (escape-state screen-arg byte)))))

(defconstant +inline-file-max-payload+ (* 96 1024 1024)
  "Maximum octets of an OSC 1337 File string.  A longer one is discarded.")

(defparameter *inline-file-introducer* (map 'vector #'char-code "1337;File="))

(defun make-inline-file-k ()
  "Return a state that collects what follows OSC 1337 ; File = up to BEL or ST and
   shows it.  It keeps no second copy, as MAKE-OSC-K does for notifications."
  (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8)
                                 :fill-pointer 0 :adjustable t)))
    (labels ((finish (screen)
               (when (< (fill-pointer buffer) +inline-file-max-payload+)
                 (show-inline-file screen buffer))
               #'ground-state)
             (data-state (screen byte)
               (declare (type screen screen) (type (unsigned-byte 8) byte))
               (cond ((= byte #x07) (finish screen))
                     ((= byte #x1B) #'terminator-state)
                     ((control-string-cancel-p byte) #'ground-state)
                     (t (when (< (fill-pointer buffer) +inline-file-max-payload+)
                          (vector-push-extend byte buffer))
                        #'data-state)))
             (terminator-state (screen byte)
               (declare (type screen screen) (type (unsigned-byte 8) byte))
               (if (= byte #x5C)
                   (finish screen)
                   (escape-state screen byte))))
      #'data-state)))

(defun %inline-file-introduced-p (buffer)
  (and (= (fill-pointer buffer) (length *inline-file-introducer*))
       (not (mismatch buffer *inline-file-introducer*))))

(defun make-osc-k (buffer &optional raw-buffer)
  "Return a continuation that accumulates OSC payload bytes into BUFFER.
   Dispatches to %DISPATCH-OSC on BEL (#x07) or the start of ESC \\ termination.
   CAN or SUB discards the payload."
  (lambda (screen-arg byte)
    (declare (type screen screen-arg) (type (unsigned-byte 8) byte))
    (cond
      ((= byte #x07)
       (when raw-buffer
         (vector-push-extend byte raw-buffer))
       (%dispatch-osc screen-arg buffer raw-buffer)
       #'ground-state)
      ((= byte #x1B)
       (when raw-buffer
         (vector-push-extend byte raw-buffer))
       (make-osc-st-k buffer raw-buffer))
      ((control-string-cancel-p byte) #'ground-state)
      (t
       (vector-push-extend byte buffer)
       (when raw-buffer
         (vector-push-extend byte raw-buffer))
       (if (%inline-file-introduced-p buffer)
           (make-inline-file-k)
           (make-osc-k buffer raw-buffer))))))
