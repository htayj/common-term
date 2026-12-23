;;;; Pictures placed in cells, drawn by both renderers and compared to the bit.
(in-package #:lispterm.gpu.tests)

(defun solid-picture (width height red green blue &optional (alpha 255))
  (let ((pixels (make-array (* 4 width height) :element-type '(unsigned-byte 8))))
    (loop for i from 0 below (length pixels) by 4
          do (replace pixels (list red green blue alpha) :start1 i))
    (list pixels width height)))

(defun noise-picture (width height seed)
  "Every octet differs from its neighbours, alpha included."
  (let ((pixels (make-array (* 4 width height) :element-type '(unsigned-byte 8)))
        (state (1+ seed)))
    (dotimes (i (length pixels))
      (setf state (mod (+ (* state 1103515245) 12345) (expt 2 31))
            (aref pixels i) (ldb (byte 8 16) state)))
    (list pixels width height)))

(defun picture-grid (columns rows &key (text "") (fg #xf0c832) (bg #x145aa0) (line-size :single) blink)
  "TEXT repeated over the cells, or blank cells of the default colours."
  (let ((grid (make-array (list rows columns))))
    (dotimes (i (array-total-size grid) grid)
      (setf (row-major-aref grid i)
            (if (string= text "")
                (lispterm.display:make-cell :line-size line-size)
                (lispterm.display:make-cell :char (char text (mod i (length text)))
                                            :fg (logxor fg (* 517 (mod i 256))) :bg (logxor bg (* 7919 (mod i 1024)))
                                            :bold (oddp i) :underline (zerop (mod i 3))
                                            :blink blink :line-size line-size))))))

(defun put-picture (grid row column picture &key below-text (dx 0) (dy 0))
  "Slice PICTURE, whose corner lies DX, DY pixels into the 8 by 16 cell at ROW, COLUMN."
  (destructuring-bind (pixels width height) picture
    (loop for r from row below (array-dimension grid 0) for y = (- (* (- r row) 16) dy)
          while (< y height)
          do (loop for c from column below (array-dimension grid 1) for x = (- (* (- c column) 8) dx)
                   while (< x width)
                   do (setf (lispterm.display:cell-image (aref grid r c))
                            (lispterm.display:make-cell-image
                             :pixels pixels :width width :height height :x x :y y
                             :below-text below-text)))))
  grid)

(defun call-with-picture-displays (context columns rows function)
  "Call FUNCTION with a renderer and a function that draws a grid with both renderers,
compares every pixel and returns the frame."
  (let* ((cpu (parity-display (* 8 columns) (* 16 rows)))
         (renderer (lispterm.gpu:make-renderer :context context :width (* 8 columns) :height (* 16 rows)
                                               :cell-width 8 :cell-height 16)))
    (unwind-protect
         (let ((gpu (parity-gpu-display cpu renderer)))
           (funcall function renderer
                    (lambda (label grid &rest arguments)
                      (dolist (display (list cpu gpu))
                        (apply #'lispterm.display:draw-frame display grid arguments))
                      (assert-parity cpu renderer (format nil "PICTURE ~A" label)))))
      (lispterm.gpu:renderer-close renderer))))

(defun picture-counter (renderer name) (gethash name (lispterm.gpu::renderer-counters renderer) 0))

(defun picture-objects (renderer)
  (let ((layer (lispterm.gpu::renderer-pictures renderer)))
    (list (lispterm.gpu::picture-layer-texture layer) (lispterm.gpu::picture-layer-vbo layer)
          (lispterm.gpu::picture-layer-vao layer))))

(defun assert-pictures-released (renderer)
  (assert (equal '(0 0 0) (picture-objects renderer)))
  (assert (zerop (lispterm.gpu:renderer-picture-octets renderer)))
  (assert (zerop (hash-table-count
                  (lispterm.gpu::picture-layer-tiles (lispterm.gpu::renderer-pictures renderer))))))

(defun check-opaque-rgb-placement (context)
  "The frame of kitty-graphics-protocol/graphics/opaque-rgb-placement."
  (call-with-picture-displays
   context 80 24
   (lambda (renderer draw)
     (let ((grid (picture-grid 80 24)) (rectangles '((72 #xffff0000) (152 #xff00ff00) (232 #xff0000ff))))
       (funcall draw "blank" grid)
       (assert (zerop (lispterm.gpu::picture-layer-program (lispterm.gpu::renderer-pictures renderer))))
       (assert-pictures-released renderer)
       (setf grid (picture-grid 80 24))
       (loop for (column . color) in '((9 255 0 0) (19 0 255 0) (29 0 0 255))
             do (put-picture grid 11 column (apply #'solid-picture 16 16 color)))
       (let ((frame (funcall draw "opaque-rgb-placement" grid)))
         (dotimes (y 384)
           (dotimes (x 640)
             (let ((block (and (<= 176 y 191) (find-if (lambda (r) (<= (first r) x (+ (first r) 15))) rectangles))))
               (assert (= (aref frame (+ x (* y 640))) (if block (second block) #xff000000)))))))
       (assert (= 6 (picture-counter renderer :picture-tile-uploads)))
       (assert (= 1 (picture-counter renderer :picture-draw-calls)))
       (funcall draw "opaque-rgb-placement removed" (picture-grid 80 24))
       (assert-pictures-released renderer)))))

(defun check-picture-blending (context)
  (call-with-picture-displays
   context 32 8
   (lambda (renderer draw)
     (declare (ignore renderer))
     (flet ((text (&rest arguments) (apply #'picture-grid 32 8 :text "Eg#W~" arguments)))
       (dolist (below-text '(nil t))
         (dolist (alpha '(0 1 127 128 254 255))
           (funcall draw (format nil "alpha ~D below ~A" alpha below-text)
                    (put-picture (text) 1 1 (solid-picture 100 60 200 10 123 alpha) :below-text below-text)))
         (dotimes (seed 4)
           (funcall draw (format nil "noise ~D below ~A" seed below-text)
                    (put-picture (text :bg (* seed #x3f2b17)) 0 0 (noise-picture 256 128 seed)
                                 :below-text below-text)))
         (loop for arguments in '((:reverse-screen t)
                                  (:cursor-row 2 :cursor-col 3 :cursor-visible t)
                                  (:cursor-row 2 :cursor-col 3 :cursor-visible t :cursor-shape :bar)
                                  (:cursor-row 2 :cursor-col 3 :cursor-visible t :cursor-shape :underline)
                                  (:blink-phase nil))
               do (apply draw (format nil "~S below ~A" arguments below-text)
                         (put-picture (text :blink t) 1 1 (noise-picture 100 60 9) :below-text below-text)
                         arguments))
         (dolist (size '(:double-width :double-height-top :double-height-bottom))
           (let ((plain (copy-seq (funcall draw (format nil "~A plain" size) (text :line-size size)))))
             (assert (equalp plain (funcall draw (format nil "~A below ~A" size below-text)
                                            (put-picture (text :line-size size) 0 0 (noise-picture 256 128 5)
                                                         :below-text below-text)))))))))))

(defun check-picture-edges (context)
  (call-with-picture-displays
   context 12 4
   (lambda (renderer draw)
     (flet ((text () (picture-grid 12 4 :text "Eg#")))
       (let ((plain (copy-seq (funcall draw "text" (text)))))
         (funcall draw "smaller than a cell" (put-picture (text) 1 2 (noise-picture 3 5 1)))
         (funcall draw "ends inside a cell" (put-picture (text) 1 2 (noise-picture 19 23 2)))
         (funcall draw "negative offset" (put-picture (text) 1 2 (noise-picture 19 23 3) :dx 5 :dy 9))
         (funcall draw "clipped by the screen" (put-picture (text) 2 9 (noise-picture 200 200 4)))
         (let ((grid (text)))
           (loop for (x y) in '((3 0) (0 5) (-8 0) (0 -16) (-900 700)) for column from 0
                 do (setf (lispterm.display:cell-image (aref grid 1 column))
                          (lispterm.display:make-cell-image
                           :pixels (first (solid-picture 3 5 1 2 3)) :width 3 :height 5 :x x :y y)))
           (assert (equalp plain (funcall draw "slices beyond the picture" grid))))
         (let ((grid (text)))
           (put-picture grid 0 0 (noise-picture 30 30 5))
           (put-picture grid 1 3 (noise-picture 30 30 6) :below-text t)
           (funcall draw "two pictures" grid)
           (setf (lispterm.display:cell-image (aref grid 0 1)) nil)
           (funcall draw "one slice removed" grid))
         (assert (equalp plain (funcall draw "all slices removed" (text))))
         (assert-pictures-released renderer)))
     ;; A wide cell is drawn from its first column, whichever half holds a slice.
     (dolist (column '(2 3))
       (let ((grid (picture-grid 12 4 :text "Eg#")))
         (setf (lispterm.display:cell-width (aref grid 1 2)) 2 (lispterm.display:cell-width (aref grid 1 3)) 0)
         (funcall draw (format nil "wide cell from column ~D" column)
                  (put-picture grid 1 column (noise-picture 21 16 7))))))))

(defun check-picture-memory (context)
  "Tiles are shared, bounded by the frame and released with the last cell showing them."
  (call-with-picture-displays
   context 16 4
   (lambda (renderer draw)
     (let ((bound (* 4 128 64)) (tile (noise-picture 8 16 1)) (grid (picture-grid 16 4 :text "ab")))
       (flet ((uploads () (picture-counter renderer :picture-tile-uploads)))
         (dotimes (row 4) (dotimes (column 16) (put-picture grid row column tile)))
         (funcall draw "one picture in every cell" grid)
         (assert (= 1 (uploads)))
         (assert (= (* 4 128 16) (lispterm.gpu:renderer-picture-octets renderer)))
         ;; Text elsewhere, a new glyph and a forced redraw send no picture again.
         (let ((grid (put-picture (picture-grid 16 4 :text "ab") 0 0 tile)))
           (funcall draw "one cell keeps it" grid)
           (setf (lispterm.display:cell-char (aref grid 3 3)) #\Q)
           (funcall draw "new glyph elsewhere" grid)
           (setf (lispterm.display:cell-char (aref grid 0 0)) #\R)
           (funcall draw "new glyph under it" grid)
           (setf (lispterm.gpu::renderer-dirty renderer) t)
           (funcall draw "forced redraw" grid))
         (assert (= 1 (uploads)))
         ;; A cursor or a letter in one cell of a large picture renews only that cell.
         (let ((picture (noise-picture 128 64 77)))
           (flet ((covered () (put-picture (picture-grid 16 4 :text "ab") 0 0 picture :below-text t)))
             (funcall draw "large picture" (covered))
             (let ((rebuilds (picture-counter renderer :picture-rebuilds)))
               (dotimes (column 5)
                 (funcall draw (format nil "cursor at ~D" column) (covered)
                          :cursor-row 1 :cursor-col column :cursor-visible t))
               (let ((grid (covered)))
                 (setf (lispterm.display:cell-char (aref grid 2 2)) #\Z)
                 (funcall draw "letter in a large picture" grid)
                 (assert (packing-signals-error-p
                          (lambda ()
                            (packing-call-with-failing
                             'lispterm.gpu::picture-layer-refresh
                             (lambda () (funcall draw "failing" (covered)))))))
                 (funcall draw "retried letter" (covered)))
               (assert (= rebuilds (picture-counter renderer :picture-rebuilds))))))
         (assert (= 65 (uploads)))
         ;; Each frame fills the bound with a picture of its own.
         (dotimes (seed 24)
           (funcall draw (format nil "full frame ~D" seed)
                    (put-picture (picture-grid 16 4 :text "ab") 0 0 (noise-picture 128 64 seed)))
           (assert (<= (lispterm.gpu:renderer-picture-octets renderer) bound))
           (assert (= 1 (hash-table-count (lispterm.gpu::picture-layer-tiles
                                           (lispterm.gpu::renderer-pictures renderer))))))
         (assert (= (+ 65 (* 24 64)) (uploads)))
         ;; Partly overlapping generations reuse freed slots beside live ones.
         (let ((pictures (loop for seed below 40 collect (noise-picture 24 16 (+ 100 seed)))))
           (loop for (a b c) on pictures while c for frame from 0
                 do (let ((grid (picture-grid 16 4 :text "ab")))
                      (put-picture grid (mod frame 4) 0 a)
                      (put-picture grid (mod (1+ frame) 4) 5 b)
                      (put-picture grid (mod (+ 2 frame) 4) 9 c)
                      (funcall draw (format nil "generation ~D" frame) grid)))))
       (funcall draw "no picture" (picture-grid 16 4 :text "ab"))
       (assert-pictures-released renderer)))))

(defun check-picture-glyph-eviction (context)
  "The glyph under a picture survives evictions and atlas growth made for other cells."
  (call-with-picture-displays
   context 6 2
   (lambda (renderer draw)
     (setf (slot-value (lispterm.gpu::renderer-atlas renderer) 'lispterm.gpu::maximum) 4)
     (let ((picture (noise-picture 14 16 8)))
       (dotimes (frame 12)
         (let ((grid (picture-grid 6 2 :text (string (code-char (+ 98 frame))) :bg 0)))
           (setf (aref grid 1 5) (lispterm.display:make-cell :char #\A :fg #xffffff :bg #x123456))
           (funcall draw (format nil "eviction ~D" frame) (put-picture grid 1 5 picture :below-text t))))
       (assert (< 4 (lispterm.gpu:atlas-epoch (lispterm.gpu::renderer-atlas renderer))))
       (assert (= 1 (picture-counter renderer :picture-tile-uploads)))))))

(defun check-picture-failures (context)
  "A failed upload or allocation keeps the frame retryable."
  (call-with-picture-displays
   context 8 2
   (lambda (renderer draw)
     (funcall draw "before failures" (picture-grid 8 2 :text "ab"))
     (loop for name in '(lispterm.gpu:gl-tex-image-2d lispterm.gpu:gl-tex-sub-image-2d
                         lispterm.gpu:gl-buffer-data lispterm.gpu:gl-draw-arrays-instanced)
           for seed from 0
           for grid = (put-picture (picture-grid 8 2 :text "ab") 0 0 (noise-picture 50 30 seed))
           do (when (eq name 'lispterm.gpu:gl-tex-image-2d)
                (funcall draw "no picture yet" (picture-grid 8 2 :text "ab")))
              (assert (packing-signals-error-p
                       (lambda () (packing-call-with-failing name (lambda () (funcall draw "failing" grid))))))
              (assert (lispterm.gpu::renderer-dirty renderer))
              (funcall draw (format nil "retry after ~A" name) grid))
     ;; Resizing forgets the pictures with the cells.
     (lispterm.gpu:renderer-resize renderer 64 32 8 16)
     (assert (zerop (lispterm.gpu:renderer-picture-octets renderer)))
     (lispterm.gpu:renderer-draw renderer)
     (assert-pictures-released renderer)
     (assert (packing-signals-error-p
              (lambda ()
                (lispterm.gpu:renderer-write-cell
                 renderer 0 0 :glyph-key '("a" nil 1) :mask (make-array 128 :element-type '(unsigned-byte 8)
                                                                            :initial-element 0)
                 :picture (list (make-array 3 :element-type '(unsigned-byte 8)) 1 1 0 0 nil)))))
     (assert (zerop (hash-table-count (lispterm.gpu::renderer-cells renderer)))))))

(defun check-clipped-picture-cells (context)
  "A picture cell partly overwritten outside a whole row keeps its uncovered part."
  (let* ((cpu (parity-display 48 32))
         (renderer (lispterm.gpu:make-renderer :context context :width 48 :height 32
                                               :cell-width 8 :cell-height 16)))
    (unwind-protect
         (let ((gpu (parity-gpu-display cpu renderer))
               (picture (noise-picture 40 32 3)))
           (flet ((write-cell (column width line-size picture-p)
                    (let ((cell (lispterm.display:make-cell :char #\W :width width :fg #xabcdef :bg #x123456
                                                            :line-size line-size)))
                      (when picture-p
                        (setf (lispterm.display:cell-image cell)
                              (lispterm.display:make-cell-image :pixels (first picture) :width 40 :height 32
                                                                :x (* 8 column) :y 0)))
                      (lispterm.display::draw-cells cpu 0 column (vector cell))
                      (lispterm.display::draw-cells gpu 0 column (vector cell))
                      (assert-parity cpu renderer (format nil "PICTURE CLIPPED ~S"
                                                          (list column width line-size picture-p))))))
             (loop for write in '((0 2 :single t) (2 2 :single t) (1 1 :single nil) (3 1 :single t)
                                  (1 2 :single t) (0 1 :double-width nil) (2 1 :single t))
                   do (apply #'write-cell write))))
      (lispterm.gpu:renderer-close renderer))))

(defun check-picture-scenes (context)
  (check-opaque-rgb-placement context)
  (check-picture-blending context)
  (check-picture-edges context)
  (check-picture-memory context)
  (check-picture-glyph-eviction context)
  (check-picture-failures context)
  (check-clipped-picture-cells context))
