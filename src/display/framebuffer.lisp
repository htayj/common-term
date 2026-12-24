;;;; Backend-neutral cell rasterizer and damage cache.
(in-package #:lispterm.display)

(defun resize-display (d width height)
  (assert-owner d)
  ;; Prepare all Lisp allocations before changing the renderer or public geometry.
  (let* ((new-width (max 1 width)) (new-height (max 1 height))
         (columns (max 1 (floor width (font-width (display-font d)))))
         (rows (max 1 (floor height (font-height (display-font d)))))
         (storage (when (and (eq (display-renderer-kind d) :cpu)
                             (or (eq (display-renderer-request d) :cpu)
                                 (display-renderer-fallback-reason d)))
                    (make-array (* new-width new-height)
                                :element-type '(unsigned-byte 32)
                                :initial-element (logior #xff000000 *default-background*))))
         (grid (make-array (list rows columns) :initial-element nil))
         (damage (list (list 0 0 new-width new-height)))
         (event (make-resize-event :columns columns :rows rows :width width :height height)))
    (sb-sys:without-interrupts
      (when (eq (display-renderer-kind d) :gpu)
        ;; A checked failure leaves display metadata and caches untouched.
        (gpu-call "RENDERER-RESIZE" (display-renderer-state d) new-width new-height
                  (font-width (display-font d)) (font-height (display-font d))))
      (setf (display-width d) new-width (display-height d) new-height
            (display-columns d) columns (display-rows d) rows
            (display-framebuffer-storage d) storage
            (display-grid d) grid (display-damage d) damage
            (display-margins d) (list *default-background* new-width new-height))
      (when (eq (display-renderer-kind d) :gpu)
        (setf (display-renderer-pending-p d) t (display-readback-pending-p d) t)))
    event))

(defun cell-x-scale (cell)
  (if (eq (cell-line-size cell) :single) 1 2))

(defun cursor-at-p (d row col)
  (and (display-cursor-visible d)
       (eql row (display-cursor-row d)) (eql col (display-cursor-col d))))

(defun line-cursor (d row col)
  "The shape, :UNDERLINE or :BAR, of a cursor drawn over the cell at ROW and COL.
A block cursor is the inversion of its cell instead."
  (when (and (cursor-at-p d row col) (not (eq (display-cursor-shape d) :block)))
    (display-cursor-shape d)))

(defun bar-cursor-width (cell-width) (max 1 (floor (+ cell-width 2) 5)))
(defun underline-cursor-height (cell-height) (max 1 (floor (+ cell-height 4) 8)))

(defun cell-colors (d row col cell &key (cursor-p t))
  "Resolve inverse, screen reverse and block cursor inversion exactly once."
  (let ((fg (or (cell-fg cell) *default-foreground*))
        (bg (or (cell-bg cell) *default-background*)))
    (when (oddp (count-if #'identity
                         (list (cell-inverse cell) (display-reverse-screen d)
                               (and cursor-p (cursor-at-p d row col)
                                    (eq (display-cursor-shape d) :block)))))
      (rotatef fg bg))
    (when (and cursor-p (display-cursor-color d) (cursor-at-p d row col)
               (eq (display-cursor-shape d) :block))
      (setf fg bg bg (display-cursor-color d)))
    (values fg bg)))

(defun cell-drawn-image (cell)
  "The picture slice that CELL shows.  Lines of double size show none."
  (and (eq (cell-line-size cell) :single) (cell-image cell)))

(defun cell-image-over (image dx dy color)
  "COLOR with the pixel of IMAGE for the cell's pixel DX, DY blended over it."
  (let ((x (+ (cell-image-x image) dx)) (y (+ (cell-image-y image) dy))
        (pixels (cell-image-pixels image)))
    (declare (type (simple-array (unsigned-byte 8) (*)) pixels))
    (if (and (< -1 x (cell-image-width image)) (< -1 y (cell-image-height image)))
        (let* ((offset (* 4 (+ x (* y (cell-image-width image)))))
               (alpha (aref pixels (+ offset 3))))
          (loop with result = 0
                for shift in '(16 8 0) for source from offset
                do (setf (ldb (byte 8 shift) result)
                         (floor (+ (* (aref pixels source) alpha)
                                   (* (ldb (byte 8 shift) color) (- 255 alpha))
                                   127)
                                255))
                finally (return result)))
        color)))

(defun blend-ink (foreground background ink)
  "BACKGROUND with FOREGROUND over it as far as INK, from 0 to 255, covers the pixel."
  (case ink
    (0 background)
    (255 foreground)
    (t (loop with result = 0
             for shift in '(16 8 0)
             do (setf (ldb (byte 8 shift) result)
                      (floor (+ (* (ldb (byte 8 shift) foreground) ink)
                                (* (ldb (byte 8 shift) background) (- 255 ink))
                                127)
                             255))
             finally (return result)))))

(defun wide-cell-with-second-image (cell next cell-width)
  "CELL, showing the slice of NEXT when CELL is wide and only its second half, NEXT,
has one: a wide cell is drawn whole, from its first column."
  (let ((image (and next (eql (cell-width cell) 2) (null (cell-image cell))
                    (zerop (cell-width next)) (cell-image next))))
    (if image
        (let ((cell (copy-cell cell)) (image (copy-cell-image image)))
          (decf (cell-image-x image) cell-width)
          (setf (cell-image cell) image)
          cell)
        cell)))

(defun render-gpu-cell (d row col cell)
  (assert-owner d)
  (multiple-value-bind (foreground background) (cell-colors d row col cell)
    (multiple-value-bind (glyph name) (cell-bitmap (display-font d) cell)
      (let* ((font (display-font d)) (cw (font-width font)) (ch (font-height font))
             (span (max 1 (cell-width cell))) (sx (cell-x-scale cell))
             (x (* col cw sx)) (y (* row ch))
             (right (min (display-width d)
                         (* cw sx (max 1 (floor (display-columns d) sx)))))
             ;; Only glyph coverage is built on the CPU, never frame composition.
             (mask (make-array (length glyph) :element-type '(unsigned-byte 8)))
             (image (cell-drawn-image cell)))
        (dotimes (i (length glyph))
          (setf (aref mask i) (coverage glyph i)))
        (gpu-call "RENDERER-WRITE-CELL" (display-renderer-state d) col row
                  :glyph-key (list name (not (null (cell-bold cell))) span)
                  :mask mask :foreground foreground :background background
                  :bold (cell-bold cell) :underline (cell-underline cell)
                  :hidden (and (cell-blink cell) (not (display-blink-phase d)))
                  :span span :line-size (cell-line-size cell)
                  :cursor (line-cursor d row col)
                  :picture (when image
                             (list (cell-image-pixels image)
                                   (cell-image-width image) (cell-image-height image)
                                   (cell-image-x image) (cell-image-y image)
                                   (cell-image-below-text image))))
        (setf (display-renderer-pending-p d) t (display-readback-pending-p d) t)
        (when (< x right)
          (push (list x y (min (* span cw sx) (- right x)) ch) (display-damage d)))))))

(defun render-cell (d row col cell)
  "Keep a normal function dispatch so live redefinition affects cached drawing."
  (if (eq (display-renderer-kind d) :gpu)
      (render-gpu-cell d row col cell)
      (render-cpu-cell d row col cell)))

(defun render-cpu-cell (d row col cell)
  (let* ((f (display-font d)) (cw (font-width f)) (ch (font-height f))
         (sx (cell-x-scale cell)) (size (cell-line-size cell))
         (double-height (member size '(:double-height-top :double-height-bottom)))
         (x (* col cw sx)) (y (* row ch))
         (span (max 1 (cell-width cell)))
         (right (min (display-width d)
                     (* cw sx (max 1 (floor (display-columns d) sx)))))
         (image (cell-drawn-image cell))
         (above-text (and image (not (cell-image-below-text image))))
         (cursor (line-cursor d row col))
         (cursor-left (if (eq cursor :bar) (bar-cursor-width cw) 0))
         (cursor-top (if (eq cursor :underline) (- ch (underline-cursor-height ch)) ch)))
    (multiple-value-bind (fg bg) (cell-colors d row col cell)
      (let ((glyph (cell-bitmap f cell))
            (fb (display-framebuffer d)) (stride (display-width d)))
        (dotimes (dy ch)
          (let ((gy (if double-height
                        (floor (+ dy (if (eq size :double-height-bottom) ch 0)) 2)
                        dy)))
            (dotimes (dx (* span cw sx))
              (let ((gx (floor dx sx)))
                (when (and (< (+ x dx) right) (< (+ y dy) (display-height d)))
                  (let* ((shown (or (not (cell-blink cell)) (display-blink-phase d)))
                         (ink (cond ((or (< gx cursor-left) (>= gy cursor-top)) 255)
                                    ((not shown) 0)
                                    ((and (cell-underline cell) (= gy (- ch 2))) 255)
                                    (t (max (if (< gx cw) (coverage glyph (+ gx (* gy cw))) 0)
                                            (if (and (cell-bold cell) (> gx 0) (<= gx cw))
                                                (coverage glyph (+ (1- gx) (* gy cw)))
                                                0)))))
                         (under (if (and image (not above-text))
                                    (cell-image-over image dx dy bg)
                                    bg))
                         (color (blend-ink fg under ink)))
                    (setf (aref fb (+ x dx (* (+ y dy) stride)))
                          (logior #xff000000
                                  (if above-text (cell-image-over image dx dy color) color)))))))))))
    (when (< x right)
      (push (list x y (min (* span cw sx) (- right x)) ch)
            (display-damage d)))))

(defun same-cell-p (a b)
  "Compare EVERY visible CELL field, using case-sensitive character equality."
  (and a b
       (eql (cell-char a) (cell-char b)) (eql (cell-width a) (cell-width b))
       (eql (cell-fg a) (cell-fg b)) (eql (cell-bg a) (cell-bg b))
       (eql (cell-bold a) (cell-bold b)) (eql (cell-inverse a) (cell-inverse b))
       (eql (cell-underline a) (cell-underline b))
       (eql (cell-blink a) (cell-blink b)) (eql (cell-line-size a) (cell-line-size b))
       (equal (cell-combining a) (cell-combining b)) (eq (cell-glyph a) (cell-glyph b))
       (same-cell-image-p (cell-image a) (cell-image b))))

(defun draw-cells (d row column cells)
  (assert-owner d)
  (loop with cells = (coerce cells 'vector) with cell-width = (font-width (display-font d))
        for index below (length cells) for col from column
        for cell = (wide-cell-with-second-image
                    (aref cells index)
                    (when (< (1+ index) (length cells)) (aref cells (1+ index)))
                    cell-width)
        when (and (<= 0 row) (< row (display-rows d)) (<= 0 col)
                  (< col (max 1 (floor (display-columns d) (cell-x-scale cell)))))
        do (unless (same-cell-p cell (aref (display-grid d) row col))
             ;; Publish cache success only after the selected renderer accepts the cell.
             (unless (zerop (cell-width cell)) (render-cell d row col cell))
             (setf (aref (display-grid d) row col) (copy-cell cell))))
  d)

(defun cursor-cell-column (d row col)
  "COL, or the column before it when COL is the second half of a wide cell."
  (let ((cell (and row col (< -1 row (display-rows d)) (< 0 col (display-columns d))
                   (aref (display-grid d) row col))))
    (if (and cell (zerop (cell-width cell))) (1- col) col)))

(defun set-cursor (d row col &key (visible t) (shape :block) color)
  "Show the cursor at ROW and COL as a :BLOCK, :UNDERLINE or :BAR, in COLOR or in
that of the text. On either half of a wide cell it covers both."
  (assert-owner d)
  (setf col (cursor-cell-column d row col))
  (let* ((old-row (display-cursor-row d))
         (old-col (cursor-cell-column d old-row (display-cursor-col d))))
    (setf (display-cursor-visible d) nil)
    (when (and old-row old-col (<= 0 old-row) (<= 0 old-col)
               (< old-row (display-rows d)) (< old-col (display-columns d)))
      (let ((cell (aref (display-grid d) old-row old-col)))
        (when cell (render-cell d old-row old-col cell))))
    (setf (display-cursor-row d) row (display-cursor-col d) col
          (display-cursor-visible d) visible (display-cursor-shape d) shape
          (display-cursor-color d) color)
    (when (and visible row col (<= 0 row) (< row (display-rows d))
               (<= 0 col) (< col (display-columns d)))
      (let ((cell (aref (display-grid d) row col)))
        (when cell
          (render-cell d row col cell)
          (paint-line-cursor d row col cell)))))
  d)

(defun paint-row-remainder (d row start cell)
  "Extend the last logical cell's background, excluding cursor inversion.
Cell inverse and screen reverse apply; blink affects no background pixels."
  (assert-owner d)
  (let* ((cw (font-width (display-font d))) (ch (font-height (display-font d)))
         (x (* start cw)) (y (* row ch)) (width (- (display-width d) x))
         (height (min ch (- (display-height d) y)))
         (color (logior #xff000000
                        (if (not (eql (not (null (cell-inverse cell)))
                                      (not (null (display-reverse-screen d)))))
                            (or (cell-fg cell) *default-foreground*)
                            (or (cell-bg cell) *default-background*)))))
    (if (eq (display-renderer-kind d) :gpu)
        (progn
          (gpu-call "RENDERER-WRITE-REMAINDER" (display-renderer-state d)
                    x y width height (logand color #xffffff))
          (setf (display-renderer-pending-p d) t (display-readback-pending-p d) t))
        (dotimes (dy height)
          (fill (display-framebuffer d) color
                :start (+ x (* (+ y dy) (display-width d)))
                :end (* (1+ (+ y dy)) (display-width d)))))
    (push (list x y width height) (display-damage d))))

(defun draw-frame (d grid &key cursor-row cursor-col cursor-visible
                            (cursor-shape :block) cursor-color reverse-screen (blink-phase t))
  "Draw logical rows through the common X11/Wayland framebuffer interface."
  (assert-owner d)
  (let ((global-change (or (not (eql reverse-screen (display-reverse-screen d)))
                           (not (eql blink-phase (display-blink-phase d))))))
    (setf (display-reverse-screen d) reverse-screen (display-blink-phase d) blink-phase)
    (dotimes (row (min (array-dimension grid 0) (display-rows d)))
      (let* ((first (aref grid row 0)) (previous (aref (display-grid d) row 0))
             (scale (cell-x-scale first))
             (columns (min (array-dimension grid 1)
                           (max 1 (floor (display-columns d) scale))))
             (last (aref grid row (1- columns)))
             (old-last (aref (display-grid d) row (1- columns)))
             (row-change (or global-change
                             (not (and previous (eq (cell-line-size first)
                                                     (cell-line-size previous)))))))
        (when row-change
          (dotimes (col (display-columns d))
            (setf (aref (display-grid d) row col) nil)))
        (draw-cells d row 0 (loop for col below columns collect (aref grid row col)))
        ;; Odd physical widths leave a strip outside the doubled logical cells.
        ;; A one-column display instead clips its single doubled cell in place.
        (when (and (= scale 2) (< (* columns scale) (display-columns d))
                   (or row-change (not (same-cell-p last old-last))))
          (paint-row-remainder d row (* columns scale) last)))))
  (set-cursor d cursor-row cursor-col :visible cursor-visible :shape cursor-shape
                                     :color cursor-color)
  d)
