(in-package #:lispterm.display.wayland)

;;; Pointer input. Buttons are reported with their X11 numbers and positions in
;;; buffer pixels, so both backends hand the session the same events.

(defconstant +cursor-shape-text+ 9)
(defparameter *axis-units-per-click* 10
  "Continuous axis distance that counts as one wheel click when the compositor
sends no discrete steps. Wheels send 10 or 15 per click.")

(defun x11-button (code)
  "The X11 number of evdev button CODE, as xf86-input-libinput assigns it."
  (case code
    (#x110 1) (#x111 3) (#x112 2)
    (otherwise (when (<= #x113 code #x117) (+ 8 (- code #x113))))))

(defun fixed-pixels (state fixed)
  "Signed 24.8 surface coordinate FIXED in buffer pixels."
  (floor (* (signed32 fixed) (wayland-state-scale state)) 256))

(defun pointer-moved (state x y)
  (setf (wayland-state-pointer-x state) (fixed-pixels state x)
        (wayland-state-pointer-y state) (fixed-pixels state y)))

(defun emit-mouse (state action button)
  (protocol-emit state :mouse :action action :button button
                 :x (wayland-state-pointer-x state) :y (wayland-state-pointer-y state)
                 :modifiers (when (wayland-state-xkb state)
                              (xkb-modifiers (wayland-state-xkb state)))))

(defun show-cursor (state pointer serial &optional (shape +cursor-shape-text+))
  "Without a request on enter the cursor image is undefined."
  (let ((manager (wayland-state-cursor-shape-manager state))
        (wire (wayland-state-wire state)))
    (when manager
      (unless (wayland-state-cursor-shape-device state)
        (let ((device (wire-id wire :cursor-shape-device (constantly nil))))
          (wire-send wire manager 1 device pointer)
          (setf (wayland-state-cursor-shape-device state) device)))
      (wire-send wire (wayland-state-cursor-shape-device state) 1 serial shape))))

(defun reset-pointer-axes (state)
  (fill (wayland-state-axis-steps state) 0)
  (fill (wayland-state-axis-distance state) 0))

(defun emit-wheel (state axis clicks)
  (let ((button (if (zerop axis)
                    (if (minusp clicks) 4 5)
                    (if (minusp clicks) 6 7))))
    (loop repeat (min 32 (abs clicks)) do (emit-mouse state :press button))))

(defun finish-pointer-axes (state)
  "Turn the axis movement of one frame into wheel clicks."
  (let ((steps (wayland-state-axis-steps state))
        (distance (wayland-state-axis-distance state)))
    (dotimes (axis 2)
      (if (zerop (aref steps axis))
          (multiple-value-bind (clicks rest)
              (truncate (aref distance axis) (* 256 *axis-units-per-click*))
            (setf (aref distance axis) rest)
            (emit-wheel state axis clicks))
          (progn
            (emit-wheel state axis (aref steps axis))
            (setf (aref distance axis) 0 (aref steps axis) 0))))))

(defun pointer-event (state pointer opcode payload)
  (when (= opcode 0)
    (setf (wayland-state-pointer-piece state)
          (find (bytes-u32 payload 4) (wayland-state-frame-pieces state)
                :key #'frame-piece-surface)))
  (if (wayland-state-pointer-piece state)
      (frame-pointer-event state pointer opcode payload)
      (terminal-pointer-event state pointer opcode payload)))

(defun terminal-pointer-event (state pointer opcode payload)
  (case opcode
    (0 (pointer-moved state (bytes-u32 payload 8) (bytes-u32 payload 12))
       (reset-pointer-axes state)
       (show-cursor state pointer (bytes-u32 payload 0))
       (emit-mouse state :motion nil))
    (1 (reset-pointer-axes state))
    (2 (pointer-moved state (bytes-u32 payload 4) (bytes-u32 payload 8))
       (emit-mouse state :motion nil))
    (3 (setf (wayland-state-input-serial state) (bytes-u32 payload 0))
       (let ((button (x11-button (bytes-u32 payload 8))))
         (when button
           (emit-mouse state (if (= 1 (bytes-u32 payload 12)) :press :release) button))))
    (4 (let ((axis (bytes-u32 payload 4)))
         (when (<= axis 1)
           (incf (aref (wayland-state-axis-distance state) axis)
                 (signed32 (bytes-u32 payload 8)))))
       ;; Frames group axis events only from wl_seat version 5.
       (when (< (wayland-state-seat-version state) 5) (finish-pointer-axes state)))
    (5 (finish-pointer-axes state))
    (7 (let ((axis (bytes-u32 payload 4)))
         (when (<= axis 1) (setf (aref (wayland-state-axis-distance state) axis) 0))))
    (8 (let ((axis (bytes-u32 payload 0)))
         (when (<= axis 1)
           (incf (aref (wayland-state-axis-steps state) axis)
                 (signed32 (bytes-u32 payload 4))))))))
