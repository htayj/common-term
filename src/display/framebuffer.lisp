;;;; Backend-neutral cell rasterizer and damage cache.
(in-package #:lispterm.display)

(defun resize-display (d width height)
  (assert-owner d)
  ;; Prepare all Lisp allocations before changing the renderer or public geometry.
  (let* ((new-width (max 1 width)) (new-height (max 1 height))
         (layout (multiple-value-list (grid-layout d new-width new-height)))
         (columns (first layout)) (rows (second layout))
         (storage (when (and (eq (display-renderer-kind d) :cpu)
                             (or (eq (display-renderer-request d) :cpu)
                                 (display-renderer-fallback-reason d)))
                    (clear-framebuffer d new-width new-height)))
         (old-size (list (display-width d) (display-height d)))
         (old-layout (list (display-origin-x d) (display-origin-y d)
                           (display-inset-x d) (display-inset-y d)))
         (grid (make-array (list rows columns) :initial-element nil))
         (damage (list (list 0 0 new-width new-height)))
         (event (make-resize-event :columns columns :rows rows :width width :height height)))
    (sb-sys:without-interrupts
      (flet ((place (size layout)
               (setf (values (display-width d) (display-height d)) (values-list size)
                     (values (display-origin-x d) (display-origin-y d)
                             (display-inset-x d) (display-inset-y d))
                     (values-list layout))))
        (place (list new-width new-height) (cddr layout))
        (when (eq (display-renderer-kind d) :gpu)
          ;; A checked failure leaves display metadata and caches untouched.
          (let ((done-p nil))
            (unwind-protect
                 (progn
                   (apply #'gpu-call "RENDERER-RESIZE" (display-renderer-state d)
                          new-width new-height
                          (font-width (display-font d)) (font-height (display-font d))
                          (grid-area-arguments d))
                   (clear-gpu-window d)
                   (setf done-p t))
              (unless done-p (place old-size old-layout))))))
      (setf (display-columns d) columns (display-rows d) rows
            (display-framebuffer-storage d) storage
            (display-grid d) grid (display-row-inputs d) nil (display-damage d) damage (display-scrollbar d) nil
            (display-margins d) (list (backdrop-color d *default-background*)
                                      new-width new-height))
      (when (eq (display-renderer-kind d) :gpu)
        (setf (display-renderer-pending-p d) t (display-readback-pending-p d) t)))
    event))

(defun cell-x-scale (cell)
  (if (eq (cell-line-size cell) :single) 1 2))

(defun cells-right-edge (d scale)
  "Where the last cell of a line ends whose cells are SCALE times as wide. In a grid of one
column a wider cell runs on, but not over the padding."
  (min (- (display-width d) (display-inset-x d))
       (+ (display-origin-x d)
          (* (font-width (display-font d)) scale (max 1 (floor (display-columns d) scale))))))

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

(defun backdrop-cell-p (d cell)
  "Whether the background of CELL is that of the window: the default one, which on a
reversed screen is the default foreground. An inverse cell has colours of its own."
  (and (not (cell-inverse cell))
       (if (display-reverse-screen d)
           (or (null (cell-fg cell)) (cell-fg-default-p cell))
           (or (null (cell-bg cell)) (cell-bg-default-p cell)))))

(defun cell-colors (d row col cell &key (cursor-p t))
  "Resolve inverse, screen reverse, faintness and block cursor inversion exactly once. The
third value is the background as it is drawn, translucent where it is that of the window."
  (let* ((fg (or (cell-fg cell) *default-foreground*))
         (bg (or (cell-bg cell) *default-background*))
         (block-cursor-p (and cursor-p (cursor-at-p d row col)
                              (eq (display-cursor-shape d) :block))))
    (unless (eq (not (cell-inverse cell)) (not (display-reverse-screen d)))
      (rotatef fg bg))
    (when (cell-faint cell)
      (setf fg (blend-ink fg bg *faint-ink*)))
    (when block-cursor-p
      (if (display-cursor-color d)
          (setf fg bg bg (display-cursor-color d))
          (rotatef fg bg)))
    (values fg bg (if (and (not block-cursor-p) (backdrop-cell-p d cell))
                      (backdrop-color d bg)
                      bg))))

(defun underline-row (cell-height) (- cell-height 2))
(defun strike-row (cell-height) (floor (* 17 cell-height) 32))

(defun underline-dot-p (style x y cell-height)
  "Whether an underline of STYLE covers the dot in row Y of a cell, X dots from the
left end of its line. The GPU cell shader draws the same dots."
  (let ((row (underline-row cell-height)))
    (ecase style
      ((nil) nil)
      (:single (= y row))
      (:double (or (= y (1- row)) (= y (1+ row))))
      (:curly (= y (+ row (aref #(0 1 0 -1) (mod x 4)))))
      (:dotted (and (= y row) (evenp x)))
      (:dashed (and (= y row) (< (mod x 6) 3))))))

(defun cell-shown-p (d cell)
  "Whether the character of CELL and the lines through it are drawn at all."
  (and (not (cell-conceal cell))
       (or (not (cell-blink cell)) (display-blink-phase d))))

(defun cell-drawn-image (cell)
  "The picture slice that CELL shows.  Lines of double size show only coloured glyphs."
  (let ((image (cell-image cell)))
    (and (or (eq (cell-line-size cell) :single) (color-glyph-p image)) image)))

(defun cell-in-color (d cell)
  "CELL as the renderers draw it: a blank with a picture when its glyph is in colours."
  (let ((glyph (cell-color-glyph (display-font d) cell)))
    (if (null glyph)
        cell
        (let ((cell (copy-cell cell)) (image (cell-drawn-image cell)))
          (setf (cell-char cell) #\Space (cell-combining cell) nil
                (cell-image cell) (cond ((not (cell-shown-p d cell)) image)
                                        (image (glyph-with-picture glyph image))
                                        (t glyph)))
          cell))))

(defun cell-image-over (image dx dy color)
  "COLOR with the pixel of IMAGE for the cell's pixel DX, DY blended over it."
  (let ((x (+ (cell-image-x image) dx)) (y (+ (cell-image-y image) dy))
        (pixels (cell-image-pixels image)))
    (declare (type (simple-array (unsigned-byte 8) (*)) pixels))
    (if (and (< -1 x (cell-image-width image)) (< -1 y (cell-image-height image)))
        (let* ((offset (* 4 (+ x (* y (cell-image-width image)))))
               (alpha (aref pixels (+ offset 3))))
          (loop with result = 0
                for shift in '(16 8 0 24) for source from offset
                do (setf (ldb (byte 8 shift) result)
                         (floor (+ (* (if (= shift 24) 0 (aref pixels source)) alpha)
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
             for shift in '(24 16 8 0)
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

(defun cell-glyph-style (cell)
  (cond ((and (cell-bold cell) (cell-italic cell)) :bold-italic)
        ((cell-italic cell) :italic)
        ((cell-bold cell) t)))

(defun glyph-part (glyph cell-width span part)
  "The coverage of cell PART of the SPAN cells of dots in GLYPH."
  (let* ((height (floor (length glyph) (* span cell-width)))
         (mask (make-array (* cell-width height) :element-type '(unsigned-byte 8))))
    (dotimes (row height mask)
      (dotimes (column cell-width)
        (setf (aref mask (+ column (* row cell-width)))
              (coverage glyph (+ column (* part cell-width) (* row span cell-width))))))))

(defvar *glyph-parts* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "The coverage of each cell of a glyph, by the glyph: a list of the cell's width and the
vector of GLYPH-PART for each of its cells, made when first asked for.")

(defun cached-glyph-part (glyph cell-width span part)
  "GLYPH-PART, kept for as long as GLYPH lives. The octets are shared and not to be changed."
  (let ((entry (gethash glyph *glyph-parts*)))
    (unless (and entry (eql (first entry) cell-width) (= (length (second entry)) span))
      (setf entry (list cell-width (make-array span :initial-element nil))
            (gethash glyph *glyph-parts*) entry))
    (or (svref (second entry) part)
        (setf (svref (second entry) part) (glyph-part glyph cell-width span part)))))

(defun assert-owner-thread (d)
  "ASSERT-OWNER for what is called for every cell, by a caller that asserted the owner."
  (unless (eq (display-owner d) sb-thread:*current-thread*) (assert-owner d)))

(defun render-gpu-cell (d row col cell)
  "Give the GPU renderer one record for each column CELL covers: a wide cell is two
tiles of the atlas side by side."
  (assert-owner-thread d)
  (multiple-value-bind (foreground plain background) (cell-colors d row col cell)
    (declare (ignore plain))
    (multiple-value-bind (glyph name) (cell-bitmap (display-font d) cell)
      (let* ((font (display-font d)) (cw (font-width font)) (ch (font-height font))
             (span (max 1 (cell-width cell))) (sx (cell-x-scale cell))
             (x (+ (display-origin-x d) (* col cw sx))) (y (+ (display-origin-y d) (* row ch)))
             (columns (max 1 (floor (display-columns d) sx)))
             (right (cells-right-edge d sx))
             (image (cell-drawn-image cell))
             (cursor (line-cursor d row col))
             ;; A null ends no cluster, so it tells the halves of a wide cell from
             ;; a narrow cell of the same characters.
             (name (if (= span 1) name (concatenate 'string name (string (code-char 0))))))
        (dotimes (part span)
          (when (< (+ col part) columns)
            ;; Only glyph coverage is built on the CPU, never frame composition.
            (gpu-call "RENDERER-WRITE-CELL" (display-renderer-state d) (+ col part) row
                      :glyph-key (list name (cell-glyph-style cell) (1+ part))
                      :mask (cached-glyph-part glyph cw span part)
                      :foreground foreground :background background
                      :underline (cell-underline-style cell)
                      :underline-color (cell-underline-color cell)
                      :strike (and (cell-strike cell) t) :overline (and (cell-overline cell) t)
                      :hidden (not (cell-shown-p d cell))
                      :line-size (cell-line-size cell)
                      :cursor (if (and (eq cursor :bar) (plusp part)) nil cursor)
                      :picture (when image
                                 (list (cell-image-pixels image)
                                       (cell-image-width image) (cell-image-height image)
                                       (+ (cell-image-x image) (* part cw)) (cell-image-y image)
                                       (cell-image-below-text image))))))
        (setf (display-renderer-pending-p d) t (display-readback-pending-p d) t)
        (when (< x right)
          (push (list x y (min (* span cw sx) (- right x)) ch) (display-damage d)))))))

(defun render-cell (d row col cell)
  "Keep a normal function dispatch so live redefinition affects cached drawing."
  (let ((cell (cell-in-color d cell)))
    (if (eq (display-renderer-kind d) :gpu)
        (render-gpu-cell d row col cell)
        (render-cpu-cell d row col cell))))

(defun paint-plain-cell (fb stride x y width height glyph glyph-width fg bg rule-color
                         underline rule-x cell-height strike overline cursor-left cursor-top
                         shown)
  "Draw WIDTH by HEIGHT pixels of a cell of single size without a picture at X, Y of FB,
as the general loop of RENDER-CPU-CELL does."
  (declare (type (simple-array (unsigned-byte 32) (*)) fb)
           (type (integer 0 65535) stride x y width height glyph-width rule-x cell-height
                 cursor-left cursor-top)
           (type (unsigned-byte 32) fg bg rule-color)
           (optimize speed))
  (let ((ink-pixel (color-pixel fg)) (blank-pixel (color-pixel bg)))
    (declare (type (unsigned-byte 32) ink-pixel blank-pixel))
    (macrolet ((rows (coverage)
                 `(dotimes (gy height)
                    (let ((base (+ x (* (+ y gy) stride)))
                          (glyph-row (* gy glyph-width))
                          (cursor-row-p (>= gy cursor-top))
                          (stroke-row-p (or (eql gy strike) (and overline (zerop gy)))))
                      (declare (type (integer 0 #.most-positive-fixnum) base glyph-row))
                      (dotimes (gx width)
                        (let* ((cursor-dot (or (< gx cursor-left) cursor-row-p))
                               (stroke (and (not cursor-dot) stroke-row-p))
                               (rule (and underline (not cursor-dot) (not stroke)
                                          (underline-dot-p underline (+ rule-x gx) gy cell-height)))
                               (ink (cond ((or cursor-dot stroke rule) 255)
                                          ((not shown) 0)
                                          (t ,coverage))))
                          (declare (type (integer 0 255) ink))
                          (setf (aref fb (+ base gx))
                                (cond (rule (color-pixel rule-color))
                                      ((= ink 255) ink-pixel)
                                      ((= ink 0) blank-pixel)
                                      (t (color-pixel (blend-ink fg bg ink)))))))))))
      (typecase glyph
        (simple-bit-vector (rows (* 255 (sbit glyph (+ gx glyph-row)))))
        ((simple-array (unsigned-byte 8) (*)) (rows (aref glyph (+ gx glyph-row))))
        (t (rows (coverage glyph (+ gx glyph-row))))))))

(defun render-cpu-cell (d row col cell)
  (let* ((f (display-font d)) (cw (font-width f)) (ch (font-height f))
         (sx (cell-x-scale cell)) (size (cell-line-size cell))
         (double-height (member size '(:double-height-top :double-height-bottom)))
         (x (+ (display-origin-x d) (* col cw sx))) (y (+ (display-origin-y d) (* row ch)))
         (span (max 1 (cell-width cell))) (glyph-width (* span cw))
         (right (cells-right-edge d sx))
         (image (cell-drawn-image cell))
         (above-text (and image (not (cell-image-below-text image))))
         (cursor (line-cursor d row col))
         (cursor-left (if (eq cursor :bar) (bar-cursor-width cw) 0))
         (cursor-top (if (eq cursor :underline) (- ch (underline-cursor-height ch)) ch))
         (shown (cell-shown-p d cell))
         (underline (and shown (cell-underline-style cell)))
         (strike (and shown (cell-strike cell) (strike-row ch)))
         (overline (and shown (cell-overline cell))))
    (multiple-value-bind (fg plain bg) (cell-colors d row col cell)
      (declare (ignore plain))
      (let ((glyph (cell-bitmap f cell)) (rule-color (or (cell-underline-color cell) fg))
            (fb (display-framebuffer d)) (stride (display-width d)))
        (when (and (null image) (= sx 1) (not double-height)
                   (typep fb '(simple-array (unsigned-byte 32) (*)))
                   (<= 0 x right) (<= 0 y (display-height d)))
          (paint-plain-cell fb stride x y (min glyph-width (- right x))
                            (min ch (- (display-height d) y)) glyph glyph-width fg bg rule-color
                            underline (* col cw) ch strike (and overline t) cursor-left cursor-top
                            (and shown t))
          (when (< x right)
            (push (list x y (min glyph-width (- right x)) ch) (display-damage d)))
          (return-from render-cpu-cell nil))
        (dotimes (dy ch)
          (let ((gy (if double-height
                        (floor (+ dy (if (eq size :double-height-bottom) ch 0)) 2)
                        dy)))
            (dotimes (dx (* glyph-width sx))
              (let ((gx (floor dx sx)))
                (when (and (< (+ x dx) right) (< (+ y dy) (display-height d)))
                  (let* ((cursor-dot (or (< gx cursor-left) (>= gy cursor-top)))
                         (stroke (and (not cursor-dot)
                                      (or (eql gy strike) (and overline (zerop gy)))))
                         (rule (and underline (not cursor-dot) (not stroke)
                                    (underline-dot-p underline (+ (* col cw) gx) gy ch)))
                         (ink (cond ((or cursor-dot stroke rule) 255)
                                    ((not shown) 0)
                                    (t (coverage glyph (+ gx (* gy glyph-width))))))
                         (under (if (and image (not above-text))
                                    (cell-image-over image gx gy bg)
                                    bg))
                         (color (blend-ink (if rule rule-color fg) under ink)))
                    (setf (aref fb (+ x dx (* (+ y dy) stride)))
                          (color-pixel
                           (if above-text (cell-image-over image gx gy color) color)))))))))))
    (when (< x right)
      (push (list x y (min (* glyph-width sx) (- right x)) ch)
            (display-damage d)))))

(defun same-cell-p (a b)
  "Compare EVERY visible CELL field, using case-sensitive character equality."
  (and (same-content-p a b) (same-shape-p (cell-shape a) (cell-shape b))))

(defun same-content-p (a b)
  "Whether the cells A and B were given alike, however shaping has them drawn."
  (and a b
       (eq (not (cell-rtl a)) (not (cell-rtl b)))
       (eql (cell-char a) (cell-char b)) (eql (cell-width a) (cell-width b))
       (eql (cell-fg a) (cell-fg b)) (eql (cell-bg a) (cell-bg b))
       (eq (not (cell-fg-default-p a)) (not (cell-fg-default-p b)))
       (eq (not (cell-bg-default-p a)) (not (cell-bg-default-p b)))
       (eql (cell-bold a) (cell-bold b)) (eql (cell-inverse a) (cell-inverse b))
       (eql (cell-underline-style a) (cell-underline-style b))
       (eql (cell-underline-color a) (cell-underline-color b))
       (eq (not (cell-italic a)) (not (cell-italic b)))
       (eq (not (cell-faint a)) (not (cell-faint b)))
       (eq (not (cell-strike a)) (not (cell-strike b)))
       (eq (not (cell-overline a)) (not (cell-overline b)))
       (eq (not (cell-conceal a)) (not (cell-conceal b)))
       (eql (cell-blink a) (cell-blink b)) (eql (cell-line-size a) (cell-line-size b))
       (equal (cell-combining a) (cell-combining b)) (eq (cell-glyph a) (cell-glyph b))
       (equal (cell-block a) (cell-block b))
       (same-cell-image-p (cell-image a) (cell-image b))))

(defun draw-cells (d row column cells)
  (assert-owner d)
  (let ((inputs (display-row-inputs d)))
    (when (and inputs (< -1 row (length inputs))) (setf (svref inputs row) nil)))
  (multiple-value-setq (column cells) (cells-with-shapes d row column (coerce cells 'vector)))
  (loop with cell-width = (font-width (display-font d))
        for index below (length cells) for col from column
        for cell = (and (aref cells index)
                        (wide-cell-with-second-image
                         (aref cells index)
                         (when (< (1+ index) (length cells)) (aref cells (1+ index)))
                         cell-width))
        when (and cell (<= 0 row) (< row (display-rows d)) (<= 0 col)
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
    (reshape-cursor-rows d old-row old-col)
    (when (and visible row col (<= 0 row) (< row (display-rows d))
               (<= 0 col) (< col (display-columns d)))
      (let ((cell (aref (display-grid d) row col)))
        (when cell
          (render-cell d row col cell)
          (paint-line-cursor d row col cell)))))
  (paint-scrollbar d)
  d)

(defun paint-row-remainder (d row start cell)
  "Extend the last logical cell's background up to the padding, excluding cursor inversion.
Cell inverse and screen reverse apply; blink affects no background pixels."
  (assert-owner d)
  (let* ((cw (font-width (display-font d))) (ch (font-height (display-font d)))
         (x (+ (display-origin-x d) (* start cw))) (y (+ (display-origin-y d) (* row ch)))
         (right (- (display-width d) (display-inset-x d))) (width (- right x))
         (height (min ch (- (display-height d) y)))
         (color (nth-value 2 (cell-colors d row start cell :cursor-p nil))))
    (if (eq (display-renderer-kind d) :gpu)
        (progn
          (gpu-call "RENDERER-WRITE-REMAINDER" (display-renderer-state d)
                    x y width height color)
          (setf (display-renderer-pending-p d) t (display-readback-pending-p d) t))
        (dotimes (dy height)
          (fill (display-framebuffer d) (color-pixel color)
                :start (+ x (* (+ y dy) (display-width d)))
                :end (+ right (* (+ y dy) (display-width d))))))
    (push (list x y width height) (display-damage d))))

(defvar *kept-cells-p* nil
  "Bound to true around DRAW-FRAME by a caller that says that a cell it gave to an
earlier call and gives again is as it was then: a row of such cells is not looked at
again.")

(defun row-given-again-p (d grid row columns)
  "Whether the cells of ROW of GRID are the very cells DRAW-FRAME was given for that row
when it last drew it, and nothing has drawn in the row since."
  (let* ((inputs (display-row-inputs d))
         (given (and inputs (< row (length inputs)) (svref inputs row))))
    (and given (= (length (the simple-vector given)) columns)
         (loop for col below columns
               always (eq (svref given col) (aref grid row col))))))

(defun note-row-given (d grid row columns)
  (let ((inputs (display-row-inputs d)))
    (unless (and inputs (= (length inputs) (display-rows d)))
      (setf inputs (make-array (display-rows d) :initial-element nil)
            (display-row-inputs d) inputs))
    (let ((given (make-array columns)))
      (dotimes (col columns) (setf (svref given col) (aref grid row col)))
      (setf (svref inputs row) given))))

(defun draw-frame (d grid &key cursor-row cursor-col cursor-visible
                            (cursor-shape :block) cursor-color reverse-screen (blink-phase t)
                            scrollbar &aux (kept-cells-p *kept-cells-p*))
  "Draw logical rows through the common X11/Wayland framebuffer interface. SCROLLBAR
is (ABOVE SHOWN TOTAL), the lines above those shown, those shown and all there are,
or NIL to draw none."
  (assert-owner d)
  (move-scrollbar d scrollbar)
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
        ;; A row given again cell for cell is drawn already.
        (unless (and kept-cells-p (not row-change) (row-given-again-p d grid row columns))
          (draw-cells d row 0 (loop for col below columns collect (aref grid row col)))
          (when kept-cells-p (note-row-given d grid row columns))
          ;; Odd physical widths leave a strip outside the doubled logical cells.
          ;; A one-column display instead clips its single doubled cell in place.
          (when (and (= scale 2) (< (* columns scale) (display-columns d))
                     (or row-change (not (same-cell-p last old-last))))
            (paint-row-remainder d row (* columns scale) last))))))
  (set-cursor d cursor-row cursor-col :visible cursor-visible :shape cursor-shape
                                     :color cursor-color)
  d)
