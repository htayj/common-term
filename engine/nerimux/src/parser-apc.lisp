(in-package #:nerimux/terminal/parser)

(defun make-control-string-k (&optional finish)
  "Return a state that consumes a control string (APC, PM or SOS) up to ST and
   then calls FINISH, if given, with the screen and the string's bytes.  As in a
   DCS string, ESC ESC is one literal ESC, an ESC before any other byte is kept,
   and bytes beyond the payload cap are dropped."
  (let ((buffer (make-array 64 :element-type '(unsigned-byte 8)
                               :fill-pointer 0 :adjustable t)))
    (labels ((collect (byte)
               (when finish
                 (%dcs-accumulate buffer byte)))
             (string-state (screen byte)
               (declare (type screen screen) (type (unsigned-byte 8) byte)
                        (ignore screen))
               (cond ((= byte #x1B) #'terminator-state)
                     (t (collect byte) #'string-state)))
             (terminator-state (screen byte)
               (declare (type screen screen) (type (unsigned-byte 8) byte))
               (cond ((= byte #x5C)
                      (when finish
                        (funcall finish screen buffer))
                      #'ground-state)
                     (t (collect #x1B)
                        (if (= byte #x1B)
                            #'string-state
                            (string-state screen byte))))))
      #'string-state)))

(defun finish-apc (screen buffer)
  "Carry out the APC string in BUFFER.  Only kitty graphics commands, which start
   with G, have a meaning."
  (when (%buffer-prefix-p buffer (char-code #\G))
    (execute-graphics-command screen (subseq buffer 1))))
