;;;; The renderer is an ordinary function, called afresh each frame.
(in-package #:lispterm)

(defun screen-grid (screen)
  (let ((grid (make-array (list (lispterm.engine:rows screen)
                               (lispterm.engine:columns screen)))))
    (dotimes (row (array-dimension grid 0))
      (dotimes (column (array-dimension grid 1))
        (let ((cell (lispterm.engine:cell-at screen row column)))
          (setf (aref grid row column)
                (ltd:make-cell :char (lispterm.engine:cell-character cell)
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

(defun render-session (session display &key
                       (now (/ (get-internal-real-time) internal-time-units-per-second)))
  "Coalesce damage into one frame per scheduler tick; NOW permits deterministic replay."
  (sb-thread:with-mutex ((session-lock session))
    (let* ((screen (session-screen session))
           (cursor (list (lispterm.engine:cursor-row screen)
                         (lispterm.engine:cursor-column screen)
                         (nerimux/terminal:screen-cursor-visible screen)))
           ;; A matching geometry reply may arrive after engine damage was
           ;; drawn, without a resize event. Submit its frame before closing.
           (request (ltd:display-geometry-request display))
           (geometry-ready (and request (ltd:geometry-current-p display request)
                                (eq :surface-ready (ltd::geometry-request-phase request))))
           (dirty (or (session-force-frame session) (lispterm.engine:dirty-p screen)
                      geometry-ready))
           (cursor-changed (not (equal cursor (session-last-cursor session))))
           (title (nerimux/terminal:screen-title screen))
           (phase (session-blink-phase session))
           (visible (session-blink-visible session))
           (next-blink (session-next-blink session))
           (reset nil) (toggled nil))
      (when dirty
        (setf visible (screen-visible-blink-p screen))
        (unless (eql visible (session-blink-visible session))
          (setf phase t next-blink (and visible (+ now 1/2)) reset t)))
      (when (and visible next-blink (>= now next-blink))
        (setf phase (not phase) next-blink (+ now 1/2) dirty t toggled t))
      (when (and title (not (equal title (session-last-title session))))
        (ltd:set-title display (subseq title 0 (min 1024 (length title))))
        (setf (session-last-title session) (copy-seq title)))
      (when (or dirty cursor-changed)
        (lispterm.trace:trace-event :render-start :dirty (and dirty t))
        (if dirty
            (let ((grid (screen-grid screen)))
              ;; The hook sees the very grid that is drawn, under this lock hold.
              (lispterm.trace:trace-event :draw-start :kind :frame :grid grid)
              (ltd:draw-frame display grid
                :cursor-row (first cursor) :cursor-col (second cursor)
                :cursor-visible (third cursor)
                :reverse-screen (lispterm.engine:reverse-screen-p screen)
                :blink-phase phase))
            (progn
              (lispterm.trace:trace-event :draw-start :kind :cursor)
              (ltd:set-cursor display (first cursor) (second cursor) :visible (third cursor))))
        (lispterm.trace:trace-event :draw-end)
        (ltd:present display)
        (lispterm.trace:trace-event :present-return)
        (incf (session-frames session))
        ;; Publish the phase with its completed frame, never ahead of a failed draw.
        (setf (session-last-cursor session) cursor (session-force-frame session) nil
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
        (lispterm.engine:clear-damage screen)))))
