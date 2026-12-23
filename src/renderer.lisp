;;;; The renderer is an ordinary function, called afresh each frame.
(in-package #:lispterm)

(defun screen-cell-image (cell)
  (multiple-value-bind (pixels width height x y below-text) (lispterm.engine:cell-image cell)
    (when pixels
      (ltd:make-cell-image :pixels pixels :width width :height height :x x :y y
                           :below-text below-text))))

(defun screen-grid (screen)
  (let ((grid (make-array (list (lispterm.engine:rows screen)
                               (lispterm.engine:columns screen)))))
    (dotimes (row (array-dimension grid 0))
      (dotimes (column (array-dimension grid 1))
        (let ((cell (lispterm.engine:cell-at screen row column)))
          (setf (aref grid row column)
                (ltd:make-cell :char (lispterm.engine:cell-character cell)
                  :combining (lispterm.engine:cell-combining cell)
                  :glyph (lispterm.engine:cell-glyph cell)
                  :image (screen-cell-image cell)
                  :width (lispterm.engine:cell-width cell)
                  :fg (lispterm.engine:cell-foreground cell screen)
                  :bg (lispterm.engine:cell-background cell screen)
                  :bold (lispterm.engine:cell-bold-p cell)
                  :inverse (lispterm.engine:cell-inverse-p cell)
                  :underline (lispterm.engine:cell-underline-p cell)
                  :blink (lispterm.engine:cell-blink-p cell)
                  :line-size (lispterm.engine:line-size screen row))))))
    grid))

(defun screen-visible-blink-p (screen)
  "Only addressable glyphs or underlines require a blink timer."
  (loop for row below (lispterm.engine:rows screen)
        thereis (loop for col below (lispterm.engine:logical-columns screen row)
                      for cell = (lispterm.engine:cell-at screen row col)
                      thereis (and (lispterm.engine:cell-blink-p cell)
                                   (plusp (lispterm.engine:cell-width cell))
                                   (or (lispterm.engine:cell-underline-p cell)
                                       (not (eql #\Space (lispterm.engine:cell-character cell))))))))

(defstruct frame grid cursor reverse-screen blink)

(defun screen-cursor-state (screen)
  (list (lispterm.engine:cursor-row screen)
        (lispterm.engine:cursor-column screen)
        (nerimux/terminal:screen-cursor-visible screen)
        (lispterm.engine:cursor-shape screen)))

(defun capture-frame (screen)
  (make-frame :grid (screen-grid screen) :cursor (screen-cursor-state screen)
              :reverse-screen (lispterm.engine:reverse-screen-p screen)
              :blink (screen-visible-blink-p screen)))

(defparameter *synchronized-output-timeout* 1
  "Seconds a synchronized update may withhold frames before it is ended.")

(defun session-begin-hold (session screen)
  "Keep the frame a synchronized update is about to replace, if it is not drawn
yet. Call under SESSION-LOCK."
  (setf (session-hold-started session) nil)
  (setf (session-held-frame session)
        (when (or (lispterm.engine:dirty-p screen)
                  (not (equal (screen-cursor-state screen) (session-last-cursor session))))
          (capture-frame screen))))

(defun session-holding-p (session now)
  "Whether a synchronized update still withholds the live screen at NOW. End one
that has lasted too long, so that it cannot freeze the window."
  (let ((screen (session-screen session)))
    (cond ((not (lispterm.engine:synchronized-output-p screen)) nil)
          ((null (session-hold-started session)) (setf (session-hold-started session) now) t)
          ((< (- now (session-hold-started session)) *synchronized-output-timeout*) t)
          (t (lispterm.engine:end-synchronized-output screen) nil))))

(defun window-name (text)
  "TEXT cut so that its UTF-8 form fits the 4096 octets of a Wayland message."
  (subseq text 0 (min 1000 (length text))))

(defun render-session (session display &key
                       (now (/ (get-internal-real-time) internal-time-units-per-second)))
  "Coalesce damage into one frame per scheduler tick; NOW permits deterministic replay."
  (sb-thread:with-mutex ((session-lock session))
    (let* ((screen (session-screen session))
           ;; A matching geometry reply may arrive after engine damage was
           ;; drawn, without a resize event. Submit its frame before closing.
           (request (ltd:display-geometry-request display))
           (geometry-ready (and request (ltd:geometry-current-p display request)
                                (eq :surface-ready (ltd::geometry-request-phase request))))
           ;; A new or resized window has nothing to keep showing, so draw it
           ;; from the live screen even during a synchronized update.
           (holding (and (session-holding-p session now)
                         (not (session-force-frame session)) (not geometry-ready)))
           (held (and holding (session-held-frame session)))
           (cursor (cond (held (frame-cursor held))
                         (holding (session-last-cursor session))
                         (t (screen-cursor-state screen))))
           (dirty (if holding
                      held
                      (or (session-force-frame session) (lispterm.engine:dirty-p screen)
                          geometry-ready)))
           (cursor-changed (not (equal cursor (session-last-cursor session))))
           (title (nerimux/terminal:screen-title screen))
           (icon-label (lispterm.engine:icon-label screen))
           (phase (session-blink-phase session))
           (visible (session-blink-visible session))
           (next-blink (session-next-blink session))
           (reset nil) (toggled nil))
      (when dirty
        (setf visible (if held (frame-blink held) (screen-visible-blink-p screen)))
        (unless (eql visible (session-blink-visible session))
          (setf phase t next-blink (and visible (+ now 1/2)) reset t)))
      (when (and visible next-blink (>= now next-blink) (or held (not holding)))
        (setf phase (not phase) next-blink (+ now 1/2) dirty t toggled t))
      (when (and title (not (equal title (session-last-title session))))
        (ltd:set-title display (window-name title))
        (setf (session-last-title session) (copy-seq title)))
      (unless (equal icon-label (session-last-icon-label session))
        (ltd:set-icon-name display (window-name icon-label))
        (setf (session-last-icon-label session) (copy-seq icon-label)))
      (when (or dirty cursor-changed)
        (lispterm.trace:trace-event :render-start :dirty (and dirty t))
        (if dirty
            (let ((grid (if held (frame-grid held) (screen-grid screen))))
              ;; The hook sees the very grid that is drawn, under this lock hold.
              (lispterm.trace:trace-event :draw-start :kind :frame :grid grid)
              (ltd:draw-frame display grid
                :cursor-row (first cursor) :cursor-col (second cursor)
                :cursor-visible (third cursor) :cursor-shape (fourth cursor)
                :reverse-screen (if held (frame-reverse-screen held)
                                    (lispterm.engine:reverse-screen-p screen))
                :blink-phase phase))
            (progn
              (lispterm.trace:trace-event :draw-start :kind :cursor)
              (ltd:set-cursor display (first cursor) (second cursor) :visible (third cursor)
                              :shape (fourth cursor))))
        (lispterm.trace:trace-event :draw-end)
        (ltd:present display)
        (lispterm.trace:trace-event :present-return)
        (incf (session-frames session))
        ;; Publish the phase with its completed frame, never ahead of a failed draw.
        (setf (session-last-cursor session) cursor (session-force-frame session) nil
              (session-held-frame session) nil
              (session-blink-phase session) phase (session-blink-visible session) visible
              (session-next-blink session) next-blink)
        (when reset
          (incf (session-blink-epoch session))
          (setf (session-blink-epoch-at session) now (session-blink-event-at session) now))
        (when toggled
          (incf (session-blink-toggles session))
          (setf (session-blink-previous-at session) (session-blink-event-at session)
                (session-blink-toggled-at session) now (session-blink-event-at session) now
                (session-blink-toggle-frame session) (session-frames session)))
        ;; The live screen has moved past a held frame, so it stays damaged.
        (unless held (lispterm.engine:clear-damage screen))))))
