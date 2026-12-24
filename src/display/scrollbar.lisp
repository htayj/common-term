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

(defun scrollbar-rectangle (d scrollbar)
  (destructuring-bind (above shown total) scrollbar
    (let* ((cell-width (font-width (display-font d)))
           (left (display-origin-x d)) (origin (display-origin-y d))
           (width (min cell-width (scrollbar-width cell-width))))
      (multiple-value-bind (top height)
          (scrollbar-thumb above shown total
                           (min (display-height d) (* (display-rows d) (font-height (display-font d)))))
        (list (max 0 (- (min (display-width d) (+ left (* (display-columns d) cell-width))) width))
              (+ origin top) width height)))))

(defun move-scrollbar (d scrollbar)
  "Have SCROLLBAR drawn from now on. The rows it leaves are drawn afresh."
  (let ((old (display-scrollbar d)) (new (and scrollbar (scrollbar-rectangle d scrollbar))))
    (unless (equal old new)
      (when old
        (destructuring-bind (x top width height) old
          (declare (ignore x width))
          (loop with cell-height = (font-height (display-font d))
                initially (decf top (display-origin-y d))
                for row from (floor top cell-height)
                  below (min (display-rows d) (ceiling (+ top height) cell-height))
                do (setf (aref (display-grid d) row 0) nil))))
      (setf (display-scrollbar d) new))))

(defun paint-scrollbar (d)
  (when (display-scrollbar d)
    (apply #'paint-rectangle d (append (display-scrollbar d) (list *scrollbar-color*)))))
