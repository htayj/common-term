(in-package #:lispterm.display.wayland)

;;; Window decorations. The compositor is asked for them, and where it draws none this
;;; is a title bar with a close button. It lies outside the surface of the terminal,
;;; on subsurfaces that change together with it, inside a clear margin for resizing.

(defparameter *resize-margin* 8 "Logical pixels around the window that resize it.")
(defparameter *resize-corner* 24 "How far along an edge its corner reaches.")
(defparameter *frame-colors* '((t #xff303030 #xffe0e0e0) (nil #xff202020 #xff909090))
  "Background and text of the title bar, with and without the keyboard focus.")

(defconstant +edge-top+ 1)
(defconstant +edge-bottom+ 2)
(defconstant +edge-left+ 4)
(defconstant +edge-right+ 8)

;; NAME is :TOP, which holds the title bar, :LEFT, :RIGHT or :BOTTOM. X and Y are
;; logical and relative to the surface of the terminal.
(defstruct frame-piece name surface subsurface viewport (x 0) (y 0) (mapped-p nil))

(defun bind-decoration-managers (state name interface version)
  (declare (ignore version))
  (cond ((and (string= interface "zxdg_decoration_manager_v1")
              (not (wayland-state-decoration-manager state)))
         (setf (wayland-state-decoration-manager state)
               (registry-bind state name interface 1 (constantly nil))))
        ((and (string= interface "wl_subcompositor") (not (wayland-state-subcompositor state)))
         (setf (wayland-state-subcompositor state)
               (registry-bind state name interface 1 (constantly nil))))))
(pushnew 'bind-decoration-managers *protocol-global-hooks*)

(defun open-decoration (state)
  "Ask the compositor to draw the decorations, or not to."
  (when (wayland-state-decoration-manager state)
    (let* ((wire (wayland-state-wire state))
           (decoration (wire-id wire :decoration
                                (lambda (id opcode payload)
                                  (declare (ignore id))
                                  (when (= opcode 0)
                                    (setf (wayland-state-pending-decoration-mode state)
                                          (bytes-u32 payload 0)))))))
      (wire-send wire (wayland-state-decoration-manager state) 1 decoration
                 (wayland-state-toplevel state))
      (wire-send wire decoration 1 (if (eq :auto (wayland-state-decorations state)) 2 1)))))

(defun title-inset (state)
  "The logical height of the title bar drawn here, or 0 when there is none."
  (if (and (wayland-state-subcompositor state)
           (not (eq :none (wayland-state-decorations state)))
           (not (eql 2 (wayland-state-decoration-mode state))) ; the compositor draws it
           (not (member 2 (wayland-state-states state))))      ; fullscreen
      (wayland-state-title-height state)
      0))

(defun frame-margin (state)
  (if (or (zerop (title-inset state)) (member 1 (wayland-state-states state))) ; maximised
      0 *resize-margin*))

(defun send-window-geometry (state)
  "The window is the terminal and its title bar, without the margin."
  (let* ((inset (title-inset state)) (width (wayland-state-width state))
         (height (+ inset (wayland-state-height state))) (sizes (wayland-state-own-sizes state)))
    (unless (or (wayland-state-size-assigned-p state) (equal (list width height) (first sizes)))
      (setf (wayland-state-own-sizes state)
            (cons (list width height) (subseq sizes 0 (min 7 (length sizes))))))
    (wire-send (wayland-state-wire state) (wayland-state-xdg-surface state) 3
               0 (- inset) width height)))

(defun frame-rectangles (width height inset margin)
  "The name, position and size of every piece of the frame around WIDTH by HEIGHT."
  (let ((outer (+ width (* 2 margin))))
    (unless (zerop inset)
      (list* (list :top (- margin) (- (+ inset margin)) outer (+ inset margin))
             (unless (zerop margin)
               (list (list :left (- margin) 0 margin height)
                     (list :right width 0 margin height)
                     (list :bottom (- margin) height outer margin)))))))

(defun frame-region (x y width height inset)
  "What the logical point X, Y outside the terminal is: :TITLE, :CLOSE, or the edges it
resizes as xdg_toplevel numbers them."
  (let ((left (< x 0)) (right (>= x width)) (top (< y (- inset))) (bottom (>= y height)))
    (if (or left right top bottom)
        (let ((near-left (or left (and (not right) (< x *resize-corner*))))
              (near-right (or right (and (not left) (>= x (- width *resize-corner*)))))
              (near-top (or top (and (not bottom) (< y (- *resize-corner* inset)))))
              (near-bottom (or bottom (and (not top) (>= y (- height *resize-corner*))))))
          (logior (cond ((or left (and (or top bottom) near-left)) +edge-left+)
                        ((or right (and (or top bottom) near-right)) +edge-right+)
                        (t 0))
                  (cond ((or top (and (or left right) near-top)) +edge-top+)
                        ((or bottom (and (or left right) near-bottom)) +edge-bottom+)
                        (t 0))))
        (if (>= x (- width inset)) :close :title))))

(defun title-pixels (font text width height &key (margin 0) (repeat 1) focused-p)
  "WIDTH by HEIGHT ARGB pixels of a title bar below and between clear MARGINs, with
TEXT in FONT, each of whose pixels is REPEAT wide and high, and a close button."
  (destructuring-bind (background ink) (rest (assoc (and focused-p t) *frame-colors*))
    (let* ((pixels (make-array (* width height) :element-type '(unsigned-byte 32)
                                                :initial-element 0))
           (bar (- height margin)) (right (- width margin))
           (cell-width (* repeat (lispterm.display:font-width font)))
           (cell-height (* repeat (lispterm.display:font-height font)))
           (left (+ margin (floor cell-width 2)))
           (top (+ margin (floor (- bar cell-height) 2))))
      (labels ((dot (x y coverage)
                 (when (and (< (1- margin) x right) (< (1- margin) y height))
                   (setf (aref pixels (+ x (* y width)))
                         (logior #xff000000
                                 (lispterm.display::blend-ink (ldb (byte 24 0) ink)
                                                              (ldb (byte 24 0) background)
                                                              coverage)))))
               (draw (char x)
                 (let* ((span (max 1 (lispterm.display:char-cell-width char)))
                        (glyph (lispterm.display::glyph-bitmap font char span))
                        (row (* span (lispterm.display:font-width font))))
                   (dotimes (dy cell-height)
                     (dotimes (dx (* span cell-width))
                       (dot (+ x dx) (+ top dy)
                            (lispterm.display::coverage
                             glyph (+ (floor dx repeat) (* row (floor dy repeat)))))))
                   (* span cell-width)))
               (cross (size thickness)
                 (let ((x (- right (floor (+ bar size) 2))) (y (+ margin (floor (- bar size) 2))))
                   (dotimes (step size)
                     (dotimes (wide thickness)
                       (dot (+ x step wide) (+ y step) 255)
                       (dot (+ x step wide) (- (+ y size) step 1) 255))))))
        (when (< margin right)
          (loop for y from margin below height
                do (fill pixels background :start (+ (* y width) margin) :end (+ (* y width) right))))
        (loop with x = left
              for char across text
              for wide = (* cell-width (max 1 (lispterm.display:char-cell-width char)))
              while (<= (+ x wide) (- right bar))
              do (unless (or (char< char #\Space) (char= char #\Rubout)) (incf x (draw char x))))
        (cross (max 4 (floor bar 3)) (max 1 (floor bar 14))))
      pixels)))

(defun make-piece (state name)
  (let* ((wire (wayland-state-wire state))
         (surface (wire-id wire :surface (constantly nil)))
         (subsurface (wire-id wire :subsurface (constantly nil))))
    (wire-send wire (wayland-state-compositor state) 0 surface)
    (wire-send wire (wayland-state-subcompositor state) 1 subsurface surface
               (wayland-state-surface state))
    (let ((piece (make-frame-piece :name name :surface surface :subsurface subsurface
                                   :viewport (when (wayland-state-viewport state)
                                               (make-viewport state surface)))))
      (push piece (wayland-state-frame-pieces state))
      piece)))

(defun find-piece (state name)
  (find name (wayland-state-frame-pieces state) :key #'frame-piece-name))

(defun release-frame-buffer (state buffer)
  (setf (wayland-state-frame-buffers state) (remove buffer (wayland-state-frame-buffers state)))
  (destroy-shm-buffer state buffer))

(defun draw-piece (state rectangle)
  (destructuring-bind (name x y width height) rectangle
    (let* ((wire (wayland-state-wire state))
           (piece (or (find-piece state name) (make-piece state name)))
           (surface (frame-piece-surface piece))
           (across (buffer-length state width)) (down (buffer-length state height))
           (buffer (allocate-shm-buffer state across down
                                        (lambda (buffer) (release-frame-buffer state buffer)))))
      (push buffer (wayland-state-frame-buffers state))
      (when (eq name :top)
        (let ((pixels (title-pixels (funcall (wayland-state-title-font state))
                                    (wayland-state-title state) across down
                                    :margin (buffer-length state (frame-margin state))
                                    :repeat (pixel-repeat state)
                                    :focused-p (wayland-state-focused-p state))))
          (dotimes (index (length pixels))
            (setf (cffi:mem-aref (shm-buffer-pointer buffer) :uint32 index) (aref pixels index)))))
      (setf (frame-piece-x piece) x (frame-piece-y piece) y (frame-piece-mapped-p piece) t
            (shm-buffer-busy-p buffer) t)
      (wire-send wire (frame-piece-subsurface piece) 1 x y)
      (size-buffer state surface (frame-piece-viewport piece) width height)
      (wire-send wire surface 1 (shm-buffer-id buffer) 0 0)
      (wire-send wire surface 2 0 0 width height)
      (wire-send wire surface 6))))

(defun hide-piece (state piece)
  (when (frame-piece-mapped-p piece)
    (setf (frame-piece-mapped-p piece) nil)
    (wire-send (wayland-state-wire state) (frame-piece-surface piece) 1 0 0 0)
    (wire-send (wayland-state-wire state) (frame-piece-surface piece) 6)))

(defun frame-description (state)
  "Everything the look of the frame depends on."
  (let ((inset (title-inset state)))
    (unless (zerop inset)
      (list (wayland-state-width state) (wayland-state-height state) inset (frame-margin state)
            (wayland-state-scale state) (wayland-state-density state)
            (wayland-state-title state) (wayland-state-focused-p state)
            (funcall (wayland-state-title-font state))))))

(defun update-frame (state)
  "Bring the frame up to date with the next commit of the terminal's surface, and return
whether that changes anything."
  (let ((description (frame-description state)))
    (unless (equal description (wayland-state-frame-drawn state))
      (let ((rectangles (when description (apply #'frame-rectangles (subseq description 0 4)))))
        (dolist (piece (wayland-state-frame-pieces state))
          (unless (assoc (frame-piece-name piece) rectangles) (hide-piece state piece)))
        (dolist (rectangle rectangles) (draw-piece state rectangle)))
      (setf (wayland-state-frame-drawn state) description)
      t)))

(defun refresh-frame (state)
  "Show a new title or focus without waiting for the terminal to draw."
  (when (and (eql (wayland-state-width state) (wayland-state-committed-width state))
             (eql (wayland-state-height state) (wayland-state-committed-height state))
             (eql (title-inset state) (or (third (wayland-state-frame-drawn state)) 0))
             (eql (wayland-state-scale state) (wayland-state-committed-scale state))
             (update-frame state))
    (wire-send (wayland-state-wire state) (wayland-state-surface state) 6)))

;;; The pointer on the frame

(defun region-cursor (region)
  "The wp_cursor_shape_device_v1 shape for REGION."
  (case region
    (:close 4) (:title 1)
    (t (or (cdr (assoc region '((1 . 19) (2 . 22) (4 . 25) (8 . 18)
                                (5 . 21) (9 . 20) (6 . 24) (10 . 23))))
           1))))

(defun frame-pointer-moved (state pointer x y &optional serial)
  "The pointer is at X, Y, signed 24.8 surface coordinates of the piece it is on."
  (let* ((piece (wayland-state-pointer-piece state))
         (region (frame-region (+ (frame-piece-x piece) (floor (signed32 x) 256))
                               (+ (frame-piece-y piece) (floor (signed32 y) 256))
                               (wayland-state-width state) (wayland-state-height state)
                               (title-inset state))))
    (when serial (setf (wayland-state-pointer-serial state) serial))
    (when (or serial (not (eql region (wayland-state-pointer-region state))))
      (setf (wayland-state-pointer-region state) region)
      (show-cursor state pointer (wayland-state-pointer-serial state) (region-cursor region)))))

(defun frame-button (state serial code pressed-p)
  (let ((region (wayland-state-pointer-region state)) (wire (wayland-state-wire state))
        (toplevel (wayland-state-toplevel state)) (seat (wayland-state-seat state)))
    (when (= code #x110)
      (cond (pressed-p
             (setf (wayland-state-pointer-pressed state) region)
             (cond ((eq region :title) (wire-send wire toplevel 5 seat serial))
                   ((and (integerp region) (plusp region))
                    (wire-send wire toplevel 6 seat serial region))))
            ((and (eq region :close) (eq :close (shiftf (wayland-state-pointer-pressed state) nil)))
             (protocol-emit state :close))))))

(defun frame-pointer-event (state pointer opcode payload)
  (case opcode
    (0 (frame-pointer-moved state pointer (bytes-u32 payload 8) (bytes-u32 payload 12)
                            (bytes-u32 payload 0)))
    (1 (setf (wayland-state-pointer-piece state) nil (wayland-state-pointer-region state) nil
             (wayland-state-pointer-pressed state) nil))
    (2 (frame-pointer-moved state pointer (bytes-u32 payload 4) (bytes-u32 payload 8)))
    (3 (setf (wayland-state-input-serial state) (bytes-u32 payload 0))
       (frame-button state (bytes-u32 payload 0) (bytes-u32 payload 8)
                     (= 1 (bytes-u32 payload 12))))))
