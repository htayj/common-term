(in-package #:lispterm.display.wayland)

;;; Input methods, through zwp_text_input_v3. What the compositor sends takes effect
;;; at its DONE event, and what is sent here at a commit request. DONE carries how many
;;; commits the compositor had seen by then.

(defconstant +terminal-purpose+ 13)

;; SERIAL counts the commits. PREEDIT is the text shown now as preedit-event initargs, or
;; NIL, and the PENDING slots are what the next DONE applies. RECTANGLE is where the
;; cursor is, in logical pixels, and SENT-RECTANGLE where the compositor knows it to be.
(defstruct text-input
  manager id entered-p (serial 0) (stale-p nil)
  preedit pending-preedit (pending-text "")
  rectangle sent-rectangle)

(defun bind-text-input-manager (state name interface version)
  (declare (ignore version))
  (when (and (wayland-state-input-method-p state) (null (wayland-state-text-input state))
             (string= interface "zwp_text_input_manager_v3"))
    (setf (wayland-state-text-input state)
          (make-text-input :manager (registry-bind state name interface 1 (constantly nil))))))
(pushnew 'bind-text-input-manager *protocol-global-hooks*)

(defun open-text-input (state)
  (let ((input (wayland-state-text-input state)) (wire (wayland-state-wire state)))
    (when (and input (wayland-state-seat state))
      (setf (text-input-id input)
            (wire-id wire :text-input
                     (lambda (id opcode payload)
                       (declare (ignore id))
                       (text-input-event state input opcode payload))))
      (wire-send wire (text-input-manager input) 1 (text-input-id input)
                 (wayland-state-seat state)))))

(defun send-text-input (state input opcode &rest arguments)
  (apply #'wire-send (wayland-state-wire state) (text-input-id input) opcode arguments))

(defun commit-text-input (state input)
  (setf (text-input-serial input) (ldb (byte 32 0) (1+ (text-input-serial input))))
  (send-text-input state input 7))

(defun send-text-rectangle (state input)
  (apply #'send-text-input state input 6 (text-input-rectangle input))
  (setf (text-input-sent-rectangle input) (text-input-rectangle input)))

(defun enable-text-input (state input)
  "Enabling forgets all the compositor was told before."
  (send-text-input state input 1)
  (send-text-input state input 5 0 +terminal-purpose+)
  (when (text-input-rectangle input) (send-text-rectangle state input))
  (commit-text-input state input))

(defun disable-text-input (state input)
  (send-text-input state input 2)
  (commit-text-input state input))

(defun forget-pending-text (input)
  (setf (text-input-pending-preedit input) nil (text-input-pending-text input) ""))

(defun show-preedit (state input preedit)
  "Say what is being composed now, unless that is nothing and was nothing."
  (when (or preedit (text-input-preedit input))
    (setf (text-input-preedit input) preedit)
    (apply #'protocol-emit state :preedit preedit)))

(defun update-text-rectangle (state input)
  "Tell the compositor where the cursor is, but not between a DONE that had not seen
the last commit and one that has."
  (when (and (text-input-entered-p input) (not (text-input-stale-p input))
             (text-input-rectangle input)
             (not (equal (text-input-rectangle input) (text-input-sent-rectangle input))))
    (send-text-rectangle state input)
    (commit-text-input state input)))

(defun payload-text (payload offset)
  "The string at OFFSET of PAYLOAD, empty for none, and the offset after it. What is not
UTF-8 in it becomes replacement characters."
  (let ((length (bytes-u32 payload offset)))
    (when (> (+ offset 4 (* 4 (ceiling length 4))) (length payload))
      (wire-error "invalid protocol string" nil))
    (values (if (zerop length)
                ""
                (babel:octets-to-string payload :encoding :utf-8 :errorp nil
                                        :start (+ offset 4) :end (+ offset 3 length)))
            (+ offset 4 (* 4 (ceiling length 4))))))

(defun utf-8-index (text offset)
  "How many characters of TEXT lie wholly in the first OFFSET octets of its UTF-8 form."
  (loop with octets = 0
        for char across text for index from 0
        do (incf octets (let ((code (char-code char)))
                          (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))
        when (> octets offset) return index
        finally (return (length text))))

(defun preedit-description (text begin end)
  "TEXT with its cursor from octet BEGIN to END as preedit-event initargs, or NIL for no
text. A negative cursor is hidden, and one of some length is a part being converted."
  (unless (string= text "")
    (let ((from (utf-8-index text (max 0 begin))) (to (utf-8-index text (max 0 end))))
      (list* :text text
             (cond ((or (minusp begin) (minusp end)) nil)
                   ((= from to) (list :caret from))
                   (t (list :start (min from to) :end (max from to))))))))

(defun finish-text-input (state input serial)
  "Apply what came since the last DONE."
  (let ((text (text-input-pending-text input)) (preedit (text-input-pending-preedit input)))
    (forget-pending-text input)
    (when (text-input-entered-p input)
      (unless (string= text "") (protocol-emit state :text :text text))
      (show-preedit state input preedit))
    (setf (text-input-stale-p input) (/= serial (text-input-serial input)))
    (update-text-rectangle state input)))

(defun text-input-event (state input opcode payload)
  (case opcode
    (0 (forget-pending-text input)
       (setf (text-input-entered-p input) t (text-input-stale-p input) nil)
       (enable-text-input state input))
    (1 (forget-pending-text input)
       (show-preedit state input nil)
       (when (shiftf (text-input-entered-p input) nil) (disable-text-input state input)))
    (2 (multiple-value-bind (text offset) (payload-text payload 0)
         (setf (text-input-pending-preedit input)
               (preedit-description text (signed32 (bytes-u32 payload offset))
                                    (signed32 (bytes-u32 payload (+ offset 4)))))))
    (3 (setf (text-input-pending-text input) (payload-text payload 0)))
    ;; Opcode 4 deletes text around the cursor. It counts octets of the surrounding text,
    ;; which a terminal does not know and never sends, so there is nothing to delete.
    (5 (finish-text-input state input (bytes-u32 payload 0)))))

(defun place-text-input (state x y width height)
  "The cursor is in this rectangle of framebuffer pixels. The surface begins at the grid,
below a title bar drawn here, so only the density changes it."
  (let ((input (wayland-state-text-input state)) (density (wayland-state-density state)))
    (when (and input (text-input-id input))
      (let ((left (floor x density)) (top (floor y density)))
        (setf (text-input-rectangle input)
              (list left top (- (ceiling (+ x width) density) left)
                    (- (ceiling (+ y height) density) top))))
      (update-text-rectangle state input))))

(defun reset-text-input (state)
  "Drop the text being composed, here and in the input method."
  (let ((input (wayland-state-text-input state)))
    (when (and input (text-input-entered-p input))
      (forget-pending-text input)
      (show-preedit state input nil)
      (disable-text-input state input)
      (enable-text-input state input))))

(defun close-text-input (state)
  "Say that no more text is wanted, if the compositor still listens. Sway 1.12 crashes
when a client leaves while the window of an input method is open for it. The answer is
waited for, as a compositor need not read what a client sent just before it left."
  (let ((input (wayland-state-text-input state)))
    (when (and input (shiftf (text-input-entered-p input) nil))
      (handler-case (progn (disable-text-input state input)
                           (send-text-input state input 0)
                           (protocol-roundtrip state 1/2))
        (error () nil)))))

(defun text-input-status (state)
  (let ((input (wayland-state-text-input state)))
    (when (and input (text-input-id input))
      (list :entered-p (text-input-entered-p input) :serial (text-input-serial input)
            :rectangle (text-input-sent-rectangle input)))))
