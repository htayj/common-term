(in-package #:lispterm.display.wayland)

;;; Output scale. With wp_fractional_scale_v1 and wp_viewporter the compositor names
;;; the scale of the surface in 120ths, and a viewport maps a buffer of true pixels to
;;; the logical size. Without them the scale is the whole one of the outputs.

(defun bind-scale-managers (state name interface version)
  (declare (ignore version))
  (cond ((and (string= interface "wp_fractional_scale_manager_v1")
              (not (wayland-state-fractional-manager state)))
         (setf (wayland-state-fractional-manager state)
               (registry-bind state name interface 1 (constantly nil))))
        ((and (string= interface "wp_viewporter") (not (wayland-state-viewporter state)))
         (setf (wayland-state-viewporter state)
               (registry-bind state name interface 1 (constantly nil))))))
(pushnew 'bind-scale-managers *protocol-global-hooks*)

(defun make-viewport (state surface)
  (let ((viewport (wire-id (wayland-state-wire state) :viewport (constantly nil))))
    (wire-send (wayland-state-wire state) (wayland-state-viewporter state) 1 viewport surface)
    viewport))

(defun preferred-scale-event (state opcode payload)
  (when (= opcode 0)
    (let ((scale (/ (bytes-u32 payload 0) 120)))
      (when (plusp scale) (protocol-set-scale state scale)))))

(defun open-surface-scale (state)
  (when (and (wayland-state-fractional-manager state) (wayland-state-viewporter state))
    (let* ((wire (wayland-state-wire state)) (surface (wayland-state-surface state))
           (scale (wire-id wire :fractional-scale
                           (lambda (id opcode payload)
                             (declare (ignore id))
                             (preferred-scale-event state opcode payload)))))
      (wire-send wire (wayland-state-fractional-manager state) 1 scale surface)
      (setf (wayland-state-fractional-scale state) scale
            (wayland-state-viewport state) (make-viewport state surface)))))

(defun pixel-repeat (state)
  "How many buffer pixels, across and down, show one framebuffer pixel."
  (/ (wayland-state-scale state) (wayland-state-density state)))

(defun framebuffer-length (state length)
  "The framebuffer pixels in LENGTH logical pixels of the surface."
  (lispterm.display::scale-length length (wayland-state-density state)))

(defun buffer-length (state length)
  "The buffer pixels in LENGTH logical pixels of the surface."
  (* (pixel-repeat state) (framebuffer-length state length)))

(defun size-buffer (state surface viewport width height)
  "Have the next buffer of SURFACE cover WIDTH by HEIGHT logical pixels."
  (let ((wire (wayland-state-wire state)))
    (wire-send wire surface 8 (if viewport 1 (wayland-state-scale state)))
    (when viewport (wire-send wire viewport 2 width height))))

(defun declare-opaque-region (state)
  "Tell the compositor that nothing behind the terminal shows, or that something may."
  (let ((size (when (funcall (wayland-state-opaque-test state))
                (list (wayland-state-width state) (wayland-state-height state))))
        (wire (wayland-state-wire state)))
    (unless (equal size (wayland-state-opaque-size state))
      (setf (wayland-state-opaque-size state) size)
      (if size
          (let ((region (wire-id wire :region (constantly nil))))
            (wire-send wire (wayland-state-compositor state) 1 region)
            (wire-send wire region 1 0 0 (first size) (second size))
            (wire-send wire (wayland-state-surface state) 4 region)
            (wire-send wire region 0))
          (wire-send wire (wayland-state-surface state) 4 0)))))

(defun size-surface (state)
  "Have the next buffer cover the whole surface."
  (declare-opaque-region state)
  (size-buffer state (wayland-state-surface state) (wayland-state-viewport state)
               (wayland-state-width state) (wayland-state-height state))
  (send-window-geometry state))
