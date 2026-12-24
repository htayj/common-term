;;;; Fonts for outputs whose scale is not one: bitmap fonts fitted to larger cells.

(in-package #:lispterm.display)

(defstruct (scaled-font (:include font))
  "SOURCE, a font of fixed dots, with each glyph fitted to the cells of this one."
  source)

(defun scale-length (length scale)
  "LENGTH, not negative, times SCALE in whole pixels, halves rounded up as the
Wayland fractional scale protocol has it."
  (floor (+ (* length scale) 1/2)))

(defun axis-shares (dots pixels)
  "For each of PIXELS spread over DOTS, a list of the dots it covers, each with its
share. The shares of one pixel add up to DOTS."
  (coerce (loop for pixel below pixels
                collect (loop with start = (* pixel dots) with end = (+ start dots)
                              for dot from (floor start pixels) below (ceiling end pixels)
                              collect (cons dot (- (min end (* (1+ dot) pixels))
                                                   (max start (* dot pixels))))))
          'vector))

(defun fitted-glyph (glyph width height new-width new-height)
  "GLYPH, of WIDTH by HEIGHT dots, as octets of coverage in NEW-WIDTH by NEW-HEIGHT
pixels: each pixel has the mean ink of the dots under it."
  (let ((columns (axis-shares width new-width)) (rows (axis-shares height new-height))
        (whole (* width height))
        (out (make-array (* new-width new-height) :element-type '(unsigned-byte 8))))
    (dotimes (y new-height out)
      (dotimes (x new-width)
        (setf (aref out (+ x (* y new-width)))
              (floor (+ (* 2 (loop for (row . tall) in (aref rows y)
                                   sum (* tall (loop for (column . wide) in (aref columns x)
                                                     sum (* wide (coverage glyph (+ column (* row width))))))))
                        whole)
                     (* 2 whole)))))))

(defun scaled-glyph (font char span)
  (let ((source (scaled-font-source font)))
    (fitted-glyph (glyph-bitmap source char span)
                  (* span (font-width source)) (font-height source)
                  (* span (font-width font)) (font-height font))))

(defun fit-font (font scale)
  "FONT and its faces with cells SCALE times as large."
  (make-scaled-font
   :source font :bytes (font-bytes font) :path (font-path font)
   :width (max 1 (scale-length (font-width font) scale))
   :height (max 1 (scale-length (font-height font) scale))
   :ascent (scale-length (font-ascent font) scale)
   :faces (loop for (name face) on (font-faces font) by #'cddr
                collect name collect (fit-font face scale))))

(defun font-any-size-p (font)
  "Whether FONT has outlines, which can be drawn at any size."
  (and (freetype-font-p font)
       (logtest +ft-face-scalable+ (face-flags (freetype-font-face font)))))
