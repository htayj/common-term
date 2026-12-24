(in-package #:lispterm.display.wayland)
(cffi:defcfun ("xkb_keymap_new_from_buffer" %xkb-keymap-new) :pointer
  (context :pointer) (buffer :pointer) (length :unsigned-long) (format :int) (flags :int))
(cffi:defcfun ("xkb_keymap_unref" %xkb-keymap-unref) :void (keymap :pointer))
(cffi:defcfun ("xkb_state_new" %xkb-state-new) :pointer (keymap :pointer))
(cffi:defcfun ("xkb_state_unref" %xkb-state-unref) :void (state :pointer))
(cffi:defcfun ("xkb_state_update_mask" %xkb-update-mask) :int
  (state :pointer) (depressed :uint32) (latched :uint32) (locked :uint32)
  (depressed-layout :uint32) (latched-layout :uint32) (locked-layout :uint32))
(cffi:defcfun ("xkb_state_key_get_one_sym" %xkb-key-sym) :uint32 (state :pointer) (key :uint32))
(cffi:defcfun ("xkb_keysym_to_utf32" %xkb-sym-utf32) :uint32 (symbol :uint32))
(cffi:defcfun ("xkb_state_update_key" %xkb-update-key) :int
  (state :pointer) (key :uint32) (direction :int))
(cffi:defcfun ("xkb_state_serialize_mods" %xkb-serialize-mods) :uint32
  (state :pointer) (components :int))
(cffi:defcfun ("xkb_state_serialize_layout" %xkb-serialize-layout) :uint32
  (state :pointer) (components :int))
(cffi:defcfun ("xkb_keymap_min_keycode" %xkb-min-keycode) :uint32 (keymap :pointer))
(cffi:defcfun ("xkb_keymap_max_keycode" %xkb-max-keycode) :uint32 (keymap :pointer))
(cffi:defcfun ("xkb_keymap_key_repeats" %xkb-key-repeats) :int (keymap :pointer) (key :uint32))
;; STATE follows the compositor. SCRATCH answers what a key would give in another one.
(defstruct xkb context keymap state scratch modifier-names)
(defun xkb-close (xkb)
  (when xkb
    (when (xkb-scratch xkb) (%xkb-state-unref (xkb-scratch xkb)) (setf (xkb-scratch xkb) nil))
    (when (xkb-state xkb) (%xkb-state-unref (xkb-state xkb)) (setf (xkb-state xkb) nil))
    (when (xkb-keymap xkb) (%xkb-keymap-unref (xkb-keymap xkb)) (setf (xkb-keymap xkb) nil))
    (when (xkb-context xkb) (%xkb-context-unref (xkb-context xkb)) (setf (xkb-context xkb) nil))))
(defconstant +maximum-keymap-bytes+ (* 16 1024 1024))
(cffi:defcfun ("pread" %keymap-pread) :long
  (fd :int) (buffer :pointer) (count :unsigned-long) (offset :long))

(defun read-keymap (fd buffer size)
  "Copy bytes instead of mapping storage subject to concurrent truncation."
  (loop with offset = 0
        while (< offset size)
        for count = (%keymap-pread fd (cffi:inc-pointer buffer offset)
                                  (- size offset) offset)
        do (cond ((plusp count) (incf offset count))
                 ((zerop count) (wire-error "truncated keymap" nil))
                 ((/= (errno) 4) (wire-error "keymap pread"))))
  (unless (zerop (cffi:mem-aref buffer :uint8 (1- size)))
    (wire-error "keymap missing terminating NUL" nil))
  (let ((text (make-array (1- size) :element-type '(unsigned-byte 8))))
    (dotimes (i (length text))
      (let ((byte (cffi:mem-aref buffer :uint8 i)))
        (when (zerop byte) (wire-error "keymap contains embedded NUL" nil))
        (setf (aref text i) byte)))
    (handler-case (babel:octets-to-string text :encoding :utf-8 :errorp t)
      (error () (wire-error "keymap is not UTF-8 text" nil)))))

(defun xkb-from-fd (fd size)
  "Consume FD on every path; parse only private, validated memory."
  (unwind-protect
      (progn
        (unless (and (integerp size) (<= 2 size +maximum-keymap-bytes+))
          (wire-error "unsafe keymap size" nil))
        (cffi:with-foreign-pointer (buffer size)
          (read-keymap fd buffer size)
          (ensure-xkb-library)
          (let ((xkb (make-xkb)) (complete nil))
            (unwind-protect
                (progn
                  (setf (xkb-context xkb) (%xkb-context-new 0))
                  (when (cffi:null-pointer-p (xkb-context xkb))
                    (setf (xkb-context xkb) nil) (wire-error "xkb context" nil))
                  (setf (xkb-keymap xkb)
                        (%xkb-keymap-new (xkb-context xkb) buffer (1- size) 1 0))
                  (when (cffi:null-pointer-p (xkb-keymap xkb))
                    (setf (xkb-keymap xkb) nil) (wire-error "xkb keymap" nil))
                  (xkb-start-state xkb)
                  (setf complete t)
                  xkb)
              (unless complete (xkb-close xkb))))))
    (%close fd)))
;; libxkbcommon numbers the eight X modifiers first, in the X order.
(defconstant +xkb-effective-modifiers+ 8)
(defconstant +xkb-effective-layout+ 128)
(defun xkb-real-modifiers (state)
  (ldb (byte 8 0) (%xkb-serialize-mods state +xkb-effective-modifiers+)))
(defun xkb-keysym (xkb code group mask)
  (let ((scratch (xkb-scratch xkb)))
    (%xkb-update-mask scratch mask 0 0 0 0 group)
    (%xkb-key-sym scratch code)))
(defun xkb-new-state (xkb)
  (let ((state (%xkb-state-new (xkb-keymap xkb))))
    (when (cffi:null-pointer-p state) (wire-error "xkb state" nil))
    state))
(defun xkb-key-modifiers (xkb code)
  "The modifiers key CODE sets when it goes down alone."
  (let ((state (xkb-new-state xkb)))
    (unwind-protect (progn (%xkb-update-key state code 1) (xkb-real-modifiers state))
      (%xkb-state-unref state))))
(defun xkb-read-modifier-names (xkb)
  "The API does not give the modifier map, so press every modifier key to see it."
  (lispterm.display::modifier-names
   (loop for code from (%xkb-min-keycode (xkb-keymap xkb)) to (%xkb-max-keycode (xkb-keymap xkb))
         for key = (lispterm.display::keysym-key (xkb-keysym xkb code 0 0))
         when (lispterm.display::key-modifier key)
           collect (cons key (xkb-key-modifiers xkb code)))))
(defun xkb-start-state (xkb)
  (setf (xkb-state xkb) (xkb-new-state xkb)
        (xkb-scratch xkb) (xkb-new-state xkb)
        (xkb-modifier-names xkb) (xkb-read-modifier-names xkb)))
(defun xkb-modifiers (xkb)
  (lispterm.display::mask-modifiers (xkb-real-modifiers (xkb-state xkb)) (xkb-modifier-names xkb)))
(defun xkb-normalized-key (xkb keycode)
  "Describe the key, as key-event initargs, or return NIL for one without a name."
  (let* ((state (xkb-state xkb)) (code (+ keycode 8)) (names (xkb-modifier-names xkb))
         (mask (xkb-real-modifiers state))
         (group (%xkb-serialize-layout state +xkb-effective-layout+)))
    (lispterm.display::key-description
     code (logtest mask (lispterm.display::chord-mask names))
     (lambda (level)
       (ecase level
         (:plain (xkb-keysym xkb code group 0))
         (:locked (xkb-keysym xkb code group
                    (logand mask (lispterm.display::modifiers-mask '(:num-lock) names))))
         (:shifted (xkb-keysym xkb code group 1))
         (:typed (xkb-keysym xkb code group
                   (logandc2 mask (lispterm.display::chord-mask names))))
         (:base (xkb-keysym xkb code 0 0)))))))
(defun xkb-composed-key (xkb compose keycode repeat-p)
  "As XKB-NORMALIZED-KEY, after the dead keys and Compose sequences typed before."
  (let ((mask (xkb-real-modifiers (xkb-state xkb)))
        (chords (lispterm.display::chord-mask (xkb-modifier-names xkb))))
    (lispterm.display::compose-press
     compose keycode
     (xkb-keysym xkb (+ keycode 8)
                 (%xkb-serialize-layout (xkb-state xkb) +xkb-effective-layout+)
                 (logandc2 mask chords))
     (xkb-normalized-key xkb keycode)
     :chord-p (logtest mask chords) :repeat-p repeat-p)))
(defun key-pressed (state keycode)
  "Send a press, or a repeat for a key that is already down."
  (let* ((xkb (wayland-state-xkb state))
         (description (and xkb (xkb-composed-key
                                xkb (wayland-state-compose state) keycode
                                (find keycode (wayland-state-held-keys state)
                                      :key #'lispterm.display::held-key-code)))))
    (when description
      (lispterm.trace:trace-event :key-emit)
      (multiple-value-bind (action modifiers held)
          (lispterm.display::press-key (wayland-state-held-keys state) keycode
                                       (getf description :key) (xkb-modifiers xkb))
        (setf (wayland-state-held-keys state) held)
        (apply #'protocol-emit state :key :action action :modifiers modifiers description)))))
(defun key-released (state keycode)
  (let ((xkb (wayland-state-xkb state)))
    (lispterm.display::compose-release (wayland-state-compose state) keycode)
    (when xkb
      (multiple-value-bind (entry modifiers held)
          (lispterm.display::release-key (wayland-state-held-keys state) keycode (xkb-modifiers xkb))
        (setf (wayland-state-held-keys state) held)
        (when entry
          (apply #'protocol-emit state :key :action :release :modifiers modifiers
                 :key (lispterm.display::held-key-key entry) :text nil
                 (xkb-normalized-key xkb keycode)))))))
(defun keyboard-event (state opcode payload)
  (when (member opcode '(1 3))
    (setf (wayland-state-input-serial state) (bytes-u32 payload 0)))
  (when (member opcode '(1 2))
    (setf (wayland-state-focused-p state) (= opcode 1))
    (lispterm.display::reset-compose (wayland-state-compose state)))
  (case opcode
    ;; Keep ancillary ownership in the wire queue until the payload is valid.
    (0 (unless (= (length payload) 8) (wire-error "invalid keymap payload" nil))
       (let ((format (bytes-u32 payload 0)) (size (bytes-u32 payload 4))
             (fd (wire-fd-pop (wayland-state-wire state))))
         (if (= format 1)
             (let ((new (xkb-from-fd fd size)))
               (xkb-close (wayland-state-xkb state))
               (setf (wayland-state-xkb state) new))
             (%close fd))))
    (1 (protocol-emit state :focus :focused-p t))
    (2 (setf (wayland-state-repeat-key state) nil
             (wayland-state-held-keys state) nil)
       (protocol-emit state :focus :focused-p nil))
    (3 (let ((key (bytes-u32 payload 8)) (pressed (bytes-u32 payload 12)))
         ;; Metadata only: the compositor's event time and the state, never the key.
         (lispterm.trace:trace-event :key-dispatch :event-time (bytes-u32 payload 4)
           :pressed (= pressed 1))
         (if (= pressed 1)
             (progn
               (key-pressed state key)
               (when (and (wayland-state-xkb state) (> (wayland-state-repeat-rate state) 0)
                          (= 1 (%xkb-key-repeats (xkb-keymap (wayland-state-xkb state)) (+ key 8))))
                 (setf (wayland-state-repeat-key state) key
                       (wayland-state-repeat-at state)
                       (+ (get-internal-real-time)
                          (round (* (/ (wayland-state-repeat-delay state) 1000)
                                    internal-time-units-per-second))))))
             (progn
               (when (eql key (wayland-state-repeat-key state))
                 (setf (wayland-state-repeat-key state) nil))
               (key-released state key)))))
    (4 (when (wayland-state-xkb state)
         (%xkb-update-mask (xkb-state (wayland-state-xkb state))
                           (bytes-u32 payload 4) (bytes-u32 payload 8) (bytes-u32 payload 12)
                           0 0 (bytes-u32 payload 16))))
    (5 (setf (wayland-state-repeat-rate state) (max 0 (signed32 (bytes-u32 payload 0)))
             (wayland-state-repeat-delay state) (max 0 (signed32 (bytes-u32 payload 4)))))))
(defun keyboard-repeat (state)
  ;; At most one repeat per poll, avoiding unbounded catch-up after a stalled host.
  (when (and (wayland-state-repeat-key state) (> (wayland-state-repeat-rate state) 0)
             (>= (get-internal-real-time) (wayland-state-repeat-at state)))
    (key-pressed state (wayland-state-repeat-key state))
    (setf (wayland-state-repeat-at state)
          (+ (get-internal-real-time)
             (round (/ internal-time-units-per-second (wayland-state-repeat-rate state)))))))
