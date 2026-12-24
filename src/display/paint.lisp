;;;; Plain rectangles over what the cells drew, in either renderer.
(in-package #:lispterm.display)

(defun paint-rectangle (d x y width height color)
  "Fill a rectangle, clipped to the window, until a cell under it is drawn again."
  (let ((width (- (min (display-width d) (+ x width)) x))
        (height (- (min (display-height d) (+ y height)) y)))
    (when (and (plusp width) (plusp height))
      (if (eq (display-renderer-kind d) :gpu)
          (progn
            (gpu-call "RENDERER-WRITE-REMAINDER" (display-renderer-state d) x y width height color)
            (setf (display-renderer-pending-p d) t (display-readback-pending-p d) t))
          (loop with pixels = (display-framebuffer d)
                for row from y below (+ y height)
                for start = (+ x (* row (display-width d)))
                do (fill pixels (logior #xff000000 color) :start start :end (+ start width))))
      (push (list x y width height) (display-damage d)))))

(defun paint-line-cursor (d row col cell)
  "Give an underline or bar cursor its own colour, where it has one."
  (let ((shape (line-cursor d row col)) (color (display-cursor-color d)))
    (when (and shape color)
      (let* ((cw (font-width (display-font d))) (ch (font-height (display-font d)))
             (scale (cell-x-scale cell))
             (x (* col cw scale)) (y (* row ch))
             (right (* cw scale (max 1 (floor (display-columns d) scale))))
             (width (if (eq shape :bar) (bar-cursor-width cw) (* (max 1 (cell-width cell)) cw))))
        (multiple-value-bind (top height) (line-cursor-rows shape ch (cell-line-size cell))
          (paint-rectangle d x (+ y top) (min (* width scale) (- right x)) height color))))))

(defun line-cursor-rows (shape cell-height line-size)
  "The first row of a cell that a line cursor of SHAPE covers, and how many it does."
  (let ((rule (underline-cursor-height cell-height)))
    (cond ((eq shape :bar) (values 0 cell-height))
          ((eq line-size :double-height-top) (values 0 0))
          ((eq line-size :double-height-bottom)
           (let ((height (min cell-height (* 2 rule)))) (values (- cell-height height) height)))
          (t (values (- cell-height rule) rule)))))

(defun paint-margins (d color)
  "Paint what the window has right of and below the grid."
  (assert-owner d)
  (let ((margins (list color (display-width d) (display-height d))))
    (unless (equal margins (display-margins d))
      (let ((grid-width (* (display-columns d) (font-width (display-font d))))
            (grid-height (* (display-rows d) (font-height (display-font d)))))
        (paint-rectangle d grid-width 0 (- (display-width d) grid-width) (display-height d) color)
        (paint-rectangle d 0 grid-height grid-width (- (display-height d) grid-height) color))
      (setf (display-margins d) margins))))
