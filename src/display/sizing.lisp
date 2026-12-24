;;;; Text of the kitty text sizing protocol: a block of cells that shows its text
;;;; larger or smaller than the cells. The text is drawn once, at its own size, into
;;;; the coverage of the whole block, and each cell shows its piece of that, so the
;;;; CPU and the GPU renderer compose the same dots.

(in-package #:lispterm.display)

(defun scaled-length (length factor)
  (floor (+ (* length factor) 1/2)))

(defun resampled (glyph width height new-width new-height)
  "The coverage GLYPH, WIDTH by HEIGHT, as octets NEW-WIDTH by NEW-HEIGHT. Every new
pixel takes the most ink of the old ones it covers, so that whole multiples repeat
each dot and a thin line survives shrinking."
  (let ((out (make-array (* new-width new-height) :element-type '(unsigned-byte 8))))
    (flet ((span (position from to)
             (let ((start (min (1- from) (floor (* position from) to))))
               (values start (max (1+ start) (min from (floor (* (1+ position) from) to)))))))
      (dotimes (y new-height out)
        (multiple-value-bind (top bottom) (span y height new-height)
          (dotimes (x new-width)
            (multiple-value-bind (left right) (span x width new-width)
              (setf (aref out (+ x (* y new-width)))
                    (loop for row from top below bottom
                          maximize (loop for column from left below right
                                         maximize (coverage glyph (+ column (* row width)))))))))))))

(defun outline-font-p (font)
  "Whether FreeType can draw FONT at any size."
  (and (freetype-font-p font)
       (logtest +ft-face-scalable+ (face-flags (freetype-font-face font)))))

(defun outline-glyph (font char width height factor)
  "The coverage of CHAR drawn at FACTOR times the size of FONT, in WIDTH by HEIGHT
pixels with the baseline as much lower."
  (let ((out (make-array (* width height) :element-type '(unsigned-byte 8) :initial-element 0))
        (face (freetype-font-face font))
        (size (freetype-font-size font)))
    (unwind-protect
         (when (and (zerop (%ft-set-pixel-sizes face 0 (max 1 (scaled-length size factor))))
                    (load-face-glyph face (char-code char)))
           (let* ((slot (face-slot face)) (buffer (slot-buffer slot)) (pitch (slot-pitch slot))
                  (mode (slot-pixel-mode slot)) (left (slot-left slot))
                  (top (- (scaled-length (font-ascent font) factor) (slot-top slot))))
             (when (member mode '(1 2))
               (dotimes (y (slot-rows slot))
                 (dotimes (x (slot-width slot))
                   (let ((dx (+ left x)) (dy (+ top y)))
                     (when (and (< -1 dx width) (< -1 dy height))
                       (setf (aref out (+ dx (* dy width)))
                             (if (= mode 1)
                                 (if (logbitp (- 7 (mod x 8))
                                              (cffi:mem-ref buffer :unsigned-char
                                                            (+ (* y pitch) (floor x 8))))
                                     255 0)
                                 (cffi:mem-ref buffer :unsigned-char (+ (* y pitch) x)))))))))))
      (%ft-set-pixel-sizes face 0 size))
    out))

(defun scaled-glyph (font char span factor width height)
  "The coverage of CHAR, SPAN cells wide, at FACTOR times its size: an outline is
drawn at that size and a bitmap has its dots resized."
  (if (outline-font-p font)
      (outline-glyph font char width height factor)
      (resampled (glyph-bitmap font char span) (* span (font-width font)) (font-height font)
                 width height)))

(defun scaled-cluster (font text span factor width height bold italic)
  "The coverage of the cluster TEXT at FACTOR times its size, in its weight and slant."
  (let ((characters (cluster-characters font (char text 0) (coerce (subseq text 1) 'list))))
    (multiple-value-bind (face strike slant) (glyph-face font characters bold italic)
      (let ((dots (reduce (lambda (dots more) (map-into dots #'max dots more))
                          (mapcar (lambda (char) (scaled-glyph face char span factor width height))
                                  characters))))
        (when strike
          (loop repeat (max 1 (scaled-length 1 factor))
                do (setf dots (struck-twice dots width))))
        (when (and slant (notany #'upright-p characters))
          (setf dots (slanted dots width)))
        dots))))

(defun block-offset (room alignment)
  "Where what leaves ROOM pixels free starts: at the near end, the far end or between."
  (ecase alignment (0 0) (1 room) (2 (floor room 2))))

(defun block-coverage (font block bold italic)
  "The coverage of all the cells of BLOCK, a list as in CELL-BLOCK, by rows."
  (destructuring-bind (clusters scale columns numerator denominator vertical horizontal
                       column row strike)
      block
    (declare (ignore column row))
    (let* ((cw (font-width font)) (ch (font-height font))
           (width (* columns cw)) (height (* scale ch))
           (fraction-p (< 0 numerator denominator))
           (factor (if fraction-p (* scale (/ numerator denominator)) scale))
           (text-height (max 1 (scaled-length ch factor)))
           (spans (mapcar (lambda (cluster) (max 1 (cdr cluster))) clusters))
           (advances (mapcar (lambda (span) (max 1 (scaled-length (* span cw) factor))) spans))
           (left (if fraction-p (block-offset (- width (reduce #'+ advances)) horizontal) 0))
           (top (if fraction-p (block-offset (- height text-height) vertical) 0))
           (out (make-array (* width height) :element-type '(unsigned-byte 8) :initial-element 0)))
      (loop for (text) in clusters
            for span in spans
            for advance in advances
            for dots = (scaled-cluster font text span factor advance text-height bold italic)
            do (dotimes (y text-height)
                 (dotimes (x advance)
                   (let ((to-x (+ left x)) (to-y (+ top y)))
                     (when (and (< -1 to-x width) (< -1 to-y height))
                       (setf (aref out (+ to-x (* to-y width)))
                             (max (aref out (+ to-x (* to-y width)))
                                  (aref dots (+ x (* y advance)))))))))
               (incf left advance))
      (when strike
        (fill out 255 :start (* width (strike-row height))
                      :end (* width (min height (+ scale (strike-row height))))))
      out)))

(defun block-cell-bitmap (font cell)
  "The coverage of CELL, one cell of a text block, and a string that names it among
cells of its weight and slant. No cluster and no downloaded glyph has that name."
  (let* ((block (cell-block cell))
         (bold (and (cell-bold cell) t)) (italic (and (cell-italic cell) t))
         (key (list :block (butlast block 3) (car (last block)) bold italic))
         (styled (font-styled font))
         (whole (or (gethash key styled)
                    (progn
                      (when (> (hash-table-count styled) 4096) (clrhash styled))
                      (setf (gethash key styled) (block-coverage font block bold italic)))))
         (cw (font-width font)) (ch (font-height font))
         (columns (third block)) (column (eighth block)) (row (ninth block))
         (tile (make-array (* cw ch) :element-type '(unsigned-byte 8))))
    (dotimes (y ch)
      (replace tile whole :start1 (* y cw) :end1 (* (1+ y) cw)
                          :start2 (+ (* column cw) (* (+ y (* row ch)) columns cw))))
    (values tile
            (with-standard-io-syntax
              (format nil "~C~S" (code-char 0) block)))))
