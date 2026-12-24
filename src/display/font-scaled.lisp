;;;; Fonts for outputs whose scale is not one.

(in-package #:lispterm.display)

(defstruct (enlarged-font (:include font))
  "SOURCE, a bitmap font that comes in no other fitting size, with all it draws
stretched to the cells of this one. SHOWN-FACES is a plist of its faces, likewise."
  source (shown-faces nil))

(defun scale-length (length scale)
  "LENGTH, not negative, times SCALE in whole pixels, halves rounded up as the
Wayland fractional scale protocol has it."
  (floor (+ (* length scale) 1/2)))

(defun enlarge-font (source scale)
  "SOURCE, which then belongs to the result, with cells SCALE times as large."
  (let* ((recipe (font-recipe source))
         (font (make-enlarged-font
                :source source :recipe recipe :bytes (font-bytes source)
                :path (font-path source) :index (font-index source)
                :size (max 1 (scale-length (font-size source) scale))
                :width (max 1 (scale-length (font-width source) scale))
                :height (max 1 (scale-length (font-height source) scale))
                :ascent (scale-length (font-ascent source) scale))))
    (when (and recipe (font-recipe-emoji recipe))
      (setf (font-emoji font)
            (make-deferred-font (font-recipe-emoji recipe)
                                (lambda (source) (open-emoji-font source font)))))
    font))

(defun enlarged-face (font name)
  (or (getf (enlarged-font-shown-faces font) name)
      (let ((face (named-face (enlarged-font-source font) name)))
        (when face
          (setf (getf (enlarged-font-shown-faces font) name)
                (make-enlarged-font :source face :size (font-size font)
                                    :width (font-width font) :height (font-height font)
                                    :ascent (font-ascent font)))))))

(defun enlarged-glyph (font char span)
  "Each pixel has the mean ink of the dots under it."
  (let* ((source (enlarged-font-source font))
         (columns (* span (font-width source))) (rows (font-height source))
         (width (* span (font-width font))) (height (font-height font)))
    (resampled (glyph-bitmap source char span) columns rows width height
               0 0 (/ width columns) (/ height rows))))

(defun font-for-scale (font scale)
  "The font to draw on an output of SCALE where FONT would be drawn on one of scale 1,
and how many framebuffer pixels it takes for each logical pixel. Outlines are drawn at
the true size. A bitmap font keeps its dots at a whole SCALE, by which they are enlarged
when the framebuffer is copied. At any other its own dots of the true size are used if
it has them, and its cells are stretched if not."
  (let ((size (max 1 (scale-length (font-size font) scale))))
    (cond ((= scale 1) (values font 1))
          ((font-scalable-p font) (values (resized-font font size) scale))
          ((integerp scale) (values font 1))
          ((member size (font-sizes font)) (values (resized-font font size) scale))
          (t (values (enlarge-font (resized-font font (font-size font)) scale) scale)))))
