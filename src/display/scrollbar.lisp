;;;; The scrollbar: a plain rectangle over the last pixels of the grid, in either renderer.
(in-package #:lispterm.display)

(defparameter *scrollbar-color* #x808080)

(defun scrollbar-width (cell-width) (max 3 (floor cell-width 3)))

(defun scrollbar-thumb (above shown total height)
  "The top and the height of the thumb on a bar HEIGHT pixels high, for SHOWN of TOTAL
lines with ABOVE lines over them. It is never too small to take hold of."
  (let ((size (max (min height 16) (floor (* height shown) total))))
    (values (if (= total shown) 0 (floor (* (- height size) above) (- total shown)))
            size)))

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

(defun scrollbar-rectangle (d scrollbar)
  (destructuring-bind (above shown total) scrollbar
    (let* ((cell-width (font-width (display-font d)))
           (width (min cell-width (scrollbar-width cell-width))))
      (multiple-value-bind (top height)
          (scrollbar-thumb above shown total
                           (min (display-height d) (* (display-rows d) (font-height (display-font d)))))
        (list (max 0 (- (min (display-width d) (* (display-columns d) cell-width)) width))
              top width height)))))

(defun move-scrollbar (d scrollbar)
  "Have SCROLLBAR drawn from now on. The rows it leaves are drawn afresh."
  (let ((old (display-scrollbar d)) (new (and scrollbar (scrollbar-rectangle d scrollbar))))
    (unless (equal old new)
      (when old
        (destructuring-bind (x top width height) old
          (declare (ignore x width))
          (loop with cell-height = (font-height (display-font d))
                for row from (floor top cell-height)
                  below (min (display-rows d) (ceiling (+ top height) cell-height))
                do (setf (aref (display-grid d) row 0) nil))))
      (setf (display-scrollbar d) new))))

(defun paint-scrollbar (d)
  (when (display-scrollbar d)
    (apply #'paint-rectangle d (append (display-scrollbar d) (list *scrollbar-color*)))))
