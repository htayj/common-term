;;;; Coloured glyphs. A cluster shown as an emoji is drawn on the CPU as a small picture
;;;; and takes the way of the pictures of cells, so no renderer knows of it.

(in-package #:lispterm.display)

;;; Which clusters are emoji, by the properties the engine joins and measures them with.

(defconstant +text-selector+ #xfe0e)
(defconstant +emoji-selector+ #xfe0f)
(defconstant +zero-width-joiner+ #x200d)
(defconstant +key-mark+ #x20e3 "It encloses the character before it in a key.")

(defun character-flag-p (char flags)
  (lispterm.engine.unicode:word-flag-p (lispterm.engine.unicode:property-word char) flags))

(defun emoji-candidate-p (char combining)
  "Whether the cluster may be an emoji. Digits, # and * begin only those of keys."
  (character-flag-p char (logior lispterm.engine.unicode:+pictographic+
                                 lispterm.engine.unicode:+emoji-presentation+
                                 lispterm.engine.unicode:+emoji-modifier+
                                 (if (find +key-mark+ combining :key #'char-code)
                                     lispterm.engine.unicode:+variation-base+
                                     0))))

(defun emoji-presentation-p (char combining)
  "Whether the cluster is shown as an emoji rather than as text: as a selector after its
first character says, or else as Unicode has it for that character or the sequence."
  (let ((selector (and combining
                       (character-flag-p char lispterm.engine.unicode:+variation-base+)
                       (char-code (first combining)))))
    (cond ((eql selector +text-selector+) nil)
          ((eql selector +emoji-selector+) t)
          ((character-flag-p char lispterm.engine.unicode:+emoji-presentation+) t)
          ((null combining) nil)
          (t (or (and (character-flag-p char lispterm.engine.unicode:+emoji-modifier-base+)
                      (character-flag-p (first combining) lispterm.engine.unicode:+emoji-modifier+))
                 (loop for (joiner next) on combining
                       thereis (and next (= (char-code joiner) +zero-width-joiner+)
                                    (character-flag-p next lispterm.engine.unicode:+pictographic+))))))))

(defun regional-indicator-p (char) (<= #x1f1e6 (char-code char) #x1f1ff))

;;; The font.

(defparameter *color-glyph-octets* (* 16 1024 1024)
  "How much the coloured glyphs kept for one font may take.")

(defstruct (emoji-font (:include freetype-font))
  "A font of coloured glyphs, drawn in the cells of the font whose WIDTH and HEIGHT it
has. PICTURES holds what was drawn, OCTETS large in all, or :NONE where there is nothing."
  shaper (pictures (make-hash-table :test 'equal)) (octets 0))

(defun face-color-layers-p (face)
  "Whether FACE has glyphs made of plain coloured layers, which are COLR version 0."
  (cffi:with-foreign-objects ((header :unsigned-char 4) (length :unsigned-long))
    (setf (cffi:mem-ref length :unsigned-long) 4)
    (and (zerop (%ft-load-sfnt-table face #x434f4c52 0 header length))
         (plusp (+ (* 256 (cffi:mem-ref header :unsigned-char 2))
                   (cffi:mem-ref header :unsigned-char 3))))))

(defun large-enough-strike (face height)
  "The smallest bitmap strike of FACE at least HEIGHT pixels high, or else the largest."
  (let* ((sizes (loop for size in (face-strike-sizes face) for strike from 0
                      collect (cons size strike)))
         (enough (remove height sizes :key #'car :test #'>)))
    (cdr (if enough
             (reduce (lambda (a b) (if (<= (car a) (car b)) a b)) enough)
             (reduce (lambda (a b) (if (>= (car a) (car b)) a b)) sizes)))))

(defun select-color-size (font)
  "Have glyphs drawn larger than the cells, so that they are only ever made smaller."
  (let ((face (freetype-font-face font)) (height (font-height font)))
    (unless (zerop (cond ((not (face-color-p face)) 1)
                         ((face-color-layers-p face) (%ft-set-pixel-sizes face 0 (* 4 height)))
                         ((plusp (face-strike-count face))
                          (%ft-select-size face (large-enough-strike face height)))
                         (t 1)))
      (error "~A has no glyphs in colour that can be drawn, which are bitmaps and the plain ~
layers of COLR version 0" (font-path font)))))

(defun open-emoji-font (source font)
  "The font of SOURCE for the coloured glyphs in the cells of FONT."
  (let ((emoji (make-emoji-font :path (font-source-path source) :index (font-source-index source)
                                :size (font-size font) :width (font-width font)
                                :height (font-height font) :ascent (font-ascent font))))
    (open-freetype-face emoji)
    (handler-bind ((error (lambda (condition)
                            (declare (ignore condition))
                            (close-emoji-font emoji))))
      (select-color-size emoji)
      (setf (emoji-font-shaper emoji)
            (open-shaper (font-path emoji) (font-index emoji) (font-size emoji))))
    emoji))

(defun close-emoji-font (emoji)
  (let ((shaper (shiftf (emoji-font-shaper emoji) nil)))
    (when shaper (close-shaper shaper)))
  (close-freetype-font emoji))

;;; Drawing. Pixels are red, green, blue and alpha, premultiplied until they are shrunk.

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun make-pixels (width height)
  (make-array (* 4 width height) :element-type '(unsigned-byte 8) :initial-element 0))

(defstruct layer
  "A glyph as FreeType drew it, its corner at LEFT and TOP from its origin, y upwards."
  pixels width height left top advance)

(defun copy-blue-first (buffer pitch pixels width height)
  "Fill PIXELS from BUFFER, whose pixels are blue, green, red and alpha, in rows of PITCH."
  (declare (type octets pixels) (type (unsigned-byte 16) width height)
           (type (signed-byte 32) pitch) (optimize speed (safety 1)))
  (dotimes (y height)
    (dotimes (x width)
      (let ((from (+ (* y pitch) (* 4 x))) (to (* 4 (+ x (* y width)))))
        (flet ((copy (source channel)
                 (declare (type (integer 0 3) source channel))
                 (setf (aref pixels (+ to channel))
                       (cffi:mem-ref buffer :unsigned-char (+ from source)))))
          (declare (inline copy))
          (copy 2 0) (copy 1 1) (copy 0 2) (copy 3 3))))))

(defun color-layer (face glyph)
  "Glyph number GLYPH of FACE, or NIL if it has no colours."
  (when (zerop (%ft-load-glyph face glyph (logior +ft-load-render+ +ft-load-color+)))
    (let* ((slot (face-slot face)) (width (slot-width slot)) (height (slot-rows slot)))
      (when (and (= 7 (slot-pixel-mode slot)) (plusp width) (plusp height))
        (let ((pixels (make-pixels width height)))
          (copy-blue-first (slot-buffer slot) (slot-pitch slot) pixels width height)
          (make-layer :pixels pixels :width width :height height :left (slot-left slot)
                      :top (slot-top slot) :advance (pixels (slot-advance slot))))))))

(defun joined-layers (face layers)
  "LAYERS side by side, in the box of their advances and the height of a line, or in a
larger one that holds them whole: its pixels, width and height."
  (let* ((origins (loop for layer in layers
                        for x = 0 then (+ x advance)
                        for advance = (layer-advance layer)
                        collect x into origins
                        finally (return (append origins (list (+ x advance))))))
         (left (loop for layer in layers for x in origins minimize (min 0 (+ x (layer-left layer)))))
         (right (loop for layer in layers for x in origins
                      maximize (max (first (last origins))
                                    (+ x (layer-left layer) (layer-width layer)))))
         (top (max (pixels (face-ascender face)) (reduce #'max layers :key #'layer-top)))
         (bottom (reduce #'min layers :key (lambda (layer) (- (layer-top layer) (layer-height layer)))
                                      :initial-value (pixels (face-descender face))))
         (width (- right left)) (height (- top bottom))
         (out (make-pixels width height)))
    (loop for layer in layers for x in origins
          for pixels = (layer-pixels layer) for columns = (layer-width layer)
          do (dotimes (row (layer-height layer))
               (replace out pixels
                        :start1 (* 4 (+ (- (+ x (layer-left layer)) left)
                                        (* width (+ row (- top (layer-top layer))))))
                        :start2 (* 4 row columns) :end2 (* 4 (1+ row) columns))))
    (values out width height)))

(defun shrunk-pixels (pixels columns rows width height)
  "PIXELS, COLUMNS by ROWS, resampled by area to WIDTH by HEIGHT and no longer
premultiplied. All sums are of whole numbers: a dot is WIDTH by HEIGHT units large."
  (declare (type octets pixels) (type (integer 1 65535) columns rows width height)
           (optimize speed (safety 1)))
  (let ((out (make-pixels width height)) (sums (make-array 4 :element-type 'fixnum))
        (area (* columns rows)))
    (declare (type octets out))
    (flet ((share (dot pixel dots size)
             (declare (type fixnum dot pixel dots size))
             (- (min (the fixnum (* (1+ dot) size)) (the fixnum (* (1+ pixel) dots)))
                (max (the fixnum (* dot size)) (the fixnum (* pixel dots))))))
      (declare (inline share))
      (dotimes (y height out)
        (dotimes (x width)
          (fill sums 0)
          (loop for row of-type fixnum from (floor (* y rows) height)
                  below (ceiling (* (1+ y) rows) height)
                for down of-type fixnum = (share row y rows height)
                do (loop for column of-type fixnum from (floor (* x columns) width)
                           below (ceiling (* (1+ x) columns) width)
                         for weight of-type (unsigned-byte 32)
                           = (the (unsigned-byte 32) (* down (share column x columns width)))
                         for offset of-type fixnum = (* 4 (the fixnum (+ column (the fixnum (* row columns)))))
                         do (dotimes (channel 4)
                              (setf (aref sums channel)
                                    (the fixnum (+ (aref sums channel)
                                                   (* weight (aref pixels (+ offset channel)))))))))
          (let ((ink (aref sums 3)) (offset (* 4 (+ x (* y width)))))
            (declare (type (unsigned-byte 60) ink))
            (when (plusp ink)
              (dotimes (channel 3)
                (setf (aref out (+ offset channel))
                      (min 255 (the unsigned-byte
                                    (round (* 255 (the (unsigned-byte 50) (aref sums channel)))
                                           ink)))))
              (setf (aref out (+ offset 3))
                    (min 255 (the unsigned-byte (round ink area)))))))))))

(defun fitted-pixels (pixels columns rows width height)
  "PIXELS as large as they fit in WIDTH by HEIGHT without distortion, in the middle."
  (let* ((scale (min (/ width columns) (/ height rows)))
         (across (clamp (round (* scale columns)) 1 width))
         (down (clamp (round (* scale rows)) 1 height))
         (small (shrunk-pixels pixels columns rows across down))
         (left (floor (- width across) 2)) (top (floor (- height down) 2))
         (out (make-pixels width height)))
    (dotimes (row down out)
      (replace out small :start1 (* 4 (+ left (* width (+ top row))))
                         :start2 (* 4 row across) :end2 (* 4 (1+ row) across)))))

(defun color-glyph-indexes (emoji text)
  "The glyphs to show TEXT with: the one its sequence has or, where there is none, the
letters of a flag and otherwise the first glyph alone."
  (flet ((shaped (text)
           (remove 0 (mapcar #'shaped-glyph-index (shape-text (emoji-font-shaper emoji) text)))))
    (let ((glyphs (shaped text)))
      (when (rest glyphs)
        ;; Fonts differ in whether their sequences name the selector.
        (let ((plain (shaped (remove (code-char +emoji-selector+) text))))
          (when (< 0 (length plain) (length glyphs)) (setf glyphs plain))))
      (if (regional-indicator-p (char text 0))
          glyphs
          (when glyphs (list (first glyphs)))))))

(defun draw-color-glyph (emoji text span faint)
  "TEXT in SPAN cells as a COLOR-GLYPH, or NIL when the font has no colours for it."
  (let* ((face (freetype-font-face emoji))
         (layers (loop for glyph in (color-glyph-indexes emoji text)
                       for layer = (color-layer face glyph) when layer collect layer))
         (width (* span (font-width emoji))) (height (font-height emoji)))
    (when layers
      (multiple-value-bind (pixels columns rows) (joined-layers face layers)
        (let ((pixels (fitted-pixels pixels columns rows width height)))
          (when faint
            (loop for index from 3 below (length pixels) by 4
                  do (setf (aref pixels index)
                           (floor (+ (* *faint-ink* (aref pixels index)) 127) 255))))
          (make-color-glyph :pixels pixels :width width :height height :below-text t))))))

(defun color-glyph (emoji text span faint)
  "What DRAW-COLOR-GLYPH gives, kept until the glyphs of EMOJI take too much room."
  (let ((key (list text span faint)) (pictures (emoji-font-pictures emoji)))
    (or (gethash key pictures)
        (let* ((glyph (draw-color-glyph emoji text span faint))
               (size (+ 256 (* 4 (length text))
                        (if glyph (length (cell-image-pixels glyph)) 0))))
          (when (> (+ size (emoji-font-octets emoji)) *color-glyph-octets*)
            (clrhash pictures)
            (setf (emoji-font-octets emoji) 0))
          (incf (emoji-font-octets emoji) size)
          (setf (gethash key pictures) (or glyph :none))))))

;;; Cells.

(defun cell-color-glyph (font cell)
  "The COLOR-GLYPH that shows CELL, or NIL when it is drawn as text. An emoji shown as text
is still drawn in colour when no other font has it."
  (let ((char (cell-char cell)) (combining (cell-combining cell)))
    (when (and (font-emoji font) (null (cell-glyph cell)) (emoji-candidate-p char combining)
               (or (emoji-presentation-p char combining)
                   (not (font-draws-p (drawing-font font (list char)) char))))
      (let* ((emoji (font-emoji-font font))
             (glyph (and emoji (color-glyph emoji (coerce (cons char combining) 'string)
                                            (max 1 (cell-width cell))
                                            (and (cell-faint cell) t)))))
        (unless (eq glyph :none) glyph)))))

(defun glyph-with-picture (glyph image)
  "One picture of GLYPH and the part of IMAGE in its cell, the one that lies above over
the other."
  (let* ((width (cell-image-width glyph)) (height (cell-image-height glyph))
         (part (make-pixels width height)) (out (make-pixels width height))
         (columns (cell-image-width image)))
    (dotimes (y height)
      (dotimes (x width)
        (let ((from-x (+ x (cell-image-x image))) (from-y (+ y (cell-image-y image))))
          (when (and (< -1 from-x columns) (< -1 from-y (cell-image-height image)))
            (let ((from (* 4 (+ from-x (* from-y columns)))))
              (replace part (cell-image-pixels image) :start1 (* 4 (+ x (* y width)))
                                                      :start2 from :end2 (+ from 4)))))))
    (multiple-value-bind (over under)
        (if (cell-image-below-text image)
            (values (cell-image-pixels glyph) part)
            (values part (cell-image-pixels glyph)))
      (loop for start below (length out) by 4
            for over-share = (* 255 (aref over (+ start 3)))
            for under-share = (* (aref under (+ start 3)) (- 255 (aref over (+ start 3))))
            for share = (+ over-share under-share)
            when (plusp share)
              do (dotimes (channel 3)
                   (setf (aref out (+ start channel))
                         (round (+ (* over-share (aref over (+ start channel)))
                                   (* under-share (aref under (+ start channel))))
                                share)))
                 (setf (aref out (+ start 3)) (round share 255))))
    (make-color-glyph :pixels out :width width :height height
                      :below-text (cell-image-below-text image))))
