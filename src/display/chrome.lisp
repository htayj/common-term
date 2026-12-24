;;;; What surrounds the cells and lies under them: the padding of the window, and how
;;;; much of what is behind the window its background lets through.

(in-package #:lispterm.display)

(defun axis-layout (length cell padding center-p)
  "How LENGTH pixels are divided among cells of CELL pixels between two strips of PADDING:
the number of cells, where the first begins and how wide the strips are. They give way
where not even one cell would fit. What is left over goes after the last cell, or with
CENTER-P half of it before the first."
  (let* ((padding (min padding (max 0 (floor (- length cell) 2))))
         (room (- length (* 2 padding)))
         (cells (max 1 (floor room cell)))
         (rest (max 0 (- room (* cells cell)))))
    (values cells (if center-p (+ padding (floor rest 2)) padding) padding)))

(defun parse-padding (padding)
  "The horizontal and the vertical padding PADDING stands for: a number for both, or a
list of the two."
  (flet ((pixels-p (value) (typep value '(integer 0 1000))))
    (cond ((null padding) (values 0 0))
          ((pixels-p padding) (values padding padding))
          ((and (consp padding) (consp (cdr padding)) (null (cddr padding))
                (every #'pixels-p padding))
           (values (first padding) (second padding)))
          (t (error 'display-error
                    :detail "Padding must be a number of pixels from 0 to 1000, or a list of two")))))

(defun opacity-alpha (opacity)
  "OPACITY, from 0 to 1, or NIL for 1, in 255ths."
  (cond ((null opacity) 255)
        ((typep opacity '(real 0 1)) (floor (+ (* 255 (rational opacity)) 1/2)))
        (t (error 'display-error :detail "Background opacity must be a number from 0.0 to 1.0"))))

;;; A colour that is drawn has in its highest octet how transparent it is, 0 for opaque,
;;; so that a plain #xRRGGBB is an opaque one, and its other octets are premultiplied.
;;; Blending treats all four alike. A pixel of the framebuffer has the alpha there instead.

(defconstant +clear+ #xff000000 "The colour of nothing at all.")

(declaim (inline color-pixel))
(defun color-pixel (color) (logxor #xff000000 color))
