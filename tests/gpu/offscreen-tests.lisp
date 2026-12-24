(in-package #:lispterm.gpu.tests)

(defun parity-display (width height &optional (font (lispterm.display::load-font nil 16)))
  (let ((d (lispterm.display::make-display
            :renderer-request :cpu
            :font font :owner sb-thread:*current-thread*)))
    (lispterm.display::resize-display d width height)
    d))

(defun parity-write (cpu renderer column row cell)
  "Independent reference is the existing CPU rasterizer, not the shader interpreter."
  (lispterm.display::render-cpu-cell cpu row column cell)
  (multiple-value-bind (foreground background) (lispterm.display::cell-colors cpu row column cell)
    (let* ((glyph (lispterm.display::glyph-bitmap (lispterm.display::display-font cpu)
                                                (lispterm.display::cell-char cell)))
           (mask (map '(vector (unsigned-byte 8)) (lambda (x) (if (zerop x) 0 255)) glyph)))
      (lispterm.gpu:renderer-write-cell
       renderer column row :glyph-key (list (lispterm.display::cell-char cell)
                                            (lispterm.display::cell-bold cell)
                                            (lispterm.display::cell-width cell))
       :mask mask :foreground foreground :background background
       :bold (lispterm.display::cell-bold cell) :underline (lispterm.display::cell-underline cell)
       :hidden (and (lispterm.display::cell-blink cell) (not (lispterm.display::display-blink-phase cpu)))
       :span (lispterm.display::cell-width cell) :line-size (lispterm.display::cell-line-size cell)))))

(defun assert-parity (cpu renderer label)
  (let* ((expected (lispterm.display::display-framebuffer cpu))
         (actual (lispterm.gpu:renderer-readback renderer))
         (difference (mismatch expected actual)))
    (when difference
      (error "~A pixel ~D (~D,~D): CPU ~8,'0X GPU ~8,'0X" label difference
             (mod difference (lispterm.display::display-width cpu))
             (floor difference (lispterm.display::display-width cpu))
             (aref expected difference) (aref actual difference)))
    (format t "~A: ~D exact ARGB pixels~%" label (length actual))
    actual))

(defun gpu-first-frame-check ()
  (let* ((context (lispterm.gpu:open-context))
         (cpu (parity-display 51 35)) (renderer nil))
    (unwind-protect
         (progn
           (lispterm.gpu:require-hardware-context context)
           (let ((font (lispterm.display::display-font cpu)))
             (setf renderer (lispterm.gpu:make-renderer
                             :context context :width 51 :height 35
                             :cell-width (lispterm.display::font-width font)
                             :cell-height (lispterm.display::font-height font))))
           (dotimes (row 2)
             (dotimes (column 6)
               (parity-write cpu renderer column row
                             (lispterm.display::make-cell
                              :char (char "Ag#W0 " column) :fg #xe1ab73 :bg #x123456
                              :bold (oddp column) :underline (= column 3)))))
           ;; A failed upload must leave its glyph pending and the frame retryable.
           (let ((saved (symbol-function 'lispterm.gpu:gl-tex-sub-image-2d)))
             (unwind-protect
                  (progn
                    (setf (symbol-function 'lispterm.gpu:gl-tex-sub-image-2d)
                          (lambda (&rest args) (declare (ignore args))
                            (lispterm.gpu:unavailable 'test-upload "injected transfer failure")))
                    (assert (handler-case (progn (lispterm.gpu:renderer-draw renderer) nil)
                              (lispterm.gpu:gpu-unavailable () t))))
               (setf (symbol-function 'lispterm.gpu:gl-tex-sub-image-2d) saved)))
           (assert (lispterm.gpu:atlas-pending-uploads (lispterm.gpu::renderer-atlas renderer)))
           (assert-parity cpu renderer "FIRST-HARDWARE-FRAME")
           (let ((metrics (lispterm.gpu:renderer-metrics renderer)))
             (assert (= 12 (getf metrics :instances)))
             (assert (= 1 (getf metrics :draw-calls)))
             (assert (plusp (getf metrics :glyph-uploads)))
             (format t "FIRST-FRAME-METRICS ~S~%" metrics))
           t)
      (when renderer (lispterm.gpu:renderer-close renderer))
      (lispterm.gpu:close-context context))))

(register-check "gpu-first-frame" #'gpu-first-frame-check)


(defun parity-gpu-display (cpu renderer)
  (let ((d (lispterm.display::make-display
            :font (lispterm.display::display-font cpu) :owner sb-thread:*current-thread*
            :renderer-request :gpu)))
    (lispterm.display::resize-display d (lispterm.display::display-width cpu)
                                     (lispterm.display::display-height cpu))
    (assert (null (lispterm.display::display-framebuffer-storage d)))
    (setf (lispterm.display::display-renderer-kind d) :gpu
          (lispterm.display::display-renderer-state d) renderer)
    d))

(defun corpus-grid (columns rows iteration line-size)
  (let ((grid (make-array (list rows columns))))
    (dotimes (row rows)
      (dotimes (column columns)
        (let* ((flags (mod (+ iteration column (* 3 row)) 8))
               (wide (and (evenp column) (< (1+ column) columns) (oddp iteration)))
               (continuation (and (oddp column) (oddp iteration))))
          (setf (aref grid row column)
                (lispterm.display::make-cell
                 :char (code-char (+ 33 (mod (+ (* iteration 7) column (* 3 row)) 90)))
                 :width (cond (continuation 0) (wide 2) (t 1))
                 :fg (+ #x201004 (* (mod (+ iteration column) 32) #x030507))
                 :bg (+ #x102030 (* (mod (+ iteration row) 16) #x020103))
                 :bold (logbitp 0 flags) :underline (logbitp 1 flags)
                 :blink (logbitp 2 flags) :inverse (oddp (+ column row))
                 :line-size line-size)))))
    grid))

(defun check-overlapping-cell-writes (context)
  "Rectangular CPU writes preserve uncovered pixels, even across line modes."
  (let* ((cpu (parity-display 48 32))
         (font (lispterm.display::display-font cpu))
         (cw (lispterm.display::font-width font))
         (ch (lispterm.display::font-height font))
         (renderer (lispterm.gpu:make-renderer :context context :width 48 :height 32
                                            :cell-width cw :cell-height ch)))
    (unwind-protect
         (progn
           (dolist (write '((1 0 #\W 2 :single #xabcdef #x123456)
                            (0 0 #\A 2 :single #xfedcba #x654321)
                            (1 0 #\B 1 :single #xeeeeee #x234567)
                            (0 1 #\W 2 :double-width #xabcdef #x123456)
                            (1 1 #\A 1 :single #xfedcba #x654321)
                            (0 1 #\B 1 :double-width #xffffff #x234567)
                            (1 1 #\R 1 :double-width #xabcdef #x123456)
                            (1 1 #\S 1 :single #xfedcba #x654321)))
             (destructuring-bind (column row char span size fg bg) write
               (parity-write cpu renderer column row
                             (lispterm.display::make-cell :char char :width span
                                                         :line-size size :fg fg :bg bg))
               (assert-parity cpu renderer (format nil "OVERLAP ~S" write))))
           ;; Repeated identical overwrites must not accumulate dead fragments.
           (dotimes (i 32)
             (parity-write cpu renderer 0 0
                           (lispterm.display::make-cell :char #\A :width 2
                                                       :fg #xfedcba :bg #x654321)))
           (assert (< (hash-table-count (lispterm.gpu::renderer-cells renderer)) 16))
           (assert-parity cpu renderer "OVERLAP-REPEATED")
           ;; Exercise the public damage cache too: unrelated cached cells are
           ;; not redrawn by DRAW-CELLS and cannot hide lost retained pixels.
           (setf cpu (parity-display 48 32))
           (lispterm.gpu:renderer-resize renderer 48 32 cw ch)
           (let ((gpu (parity-gpu-display cpu renderer)))
             (dolist (column '(1 0))
               (let ((cell (lispterm.display::make-cell :char (if (zerop column) #\A #\W)
                                                      :width 2 :fg #xabcdef :bg #x123456)))
                 (lispterm.display::draw-cells cpu 0 column (vector cell))
                 (lispterm.display::draw-cells gpu 0 column (vector cell))
                 (assert-parity cpu renderer (format nil "DAMAGE-OVERLAP ~D" column))))
             ;; A complete row repaint does cover the old right half, explaining
             ;; why full-grid corpus checks alone did not expose this defect.
             (let ((grid (corpus-grid 6 2 0 :single)))
               (lispterm.display::draw-frame cpu grid)
               (lispterm.display::draw-frame gpu grid)
               (assert-parity cpu renderer "OVERLAP-FULL-ROW-REPAINT"))))
      (lispterm.gpu:renderer-close renderer))))

;;;; Incremental packing controls: counters exclude oracle calls and readback.
(defparameter *packing-keys*
  '(:full-packs :incremental-packs :records-encoded :atlas-resolutions :records-compared
    :position-sorts :instance-upload-calls :instance-bytes :draw-calls :glyph-uploads))

(defun packing-counter (r key) (gethash key (lispterm.gpu::renderer-counters r) 0))
(defun packing-snapshot (r) (mapcar (lambda (key) (packing-counter r key)) *packing-keys*))
(defun packing-deltas (r before)
  (loop for key in *packing-keys* for old in before append (list key (- (packing-counter r key) old))))

(defun packing-expect (label actual expected)
  (if (equalp actual expected)
      (format t "PASS ~A ~S~%" label actual)
      (error "~A got ~S expected ~S" label actual expected)))

(defun packing-put (r column row &key (glyph "X") (mask 255) (fg #xffffff) (bg 0) (span 1) (line-size :single))
  (lispterm.gpu:renderer-write-cell
   r column row :glyph-key (list glyph nil span)
   :mask (make-array 1 :element-type '(unsigned-byte 8) :initial-element mask)
   :foreground fg :background bg :span span :line-size line-size))

(defun packing-signals-error-p (thunk)
  (handler-case (progn (funcall thunk) nil) (error () t)))

(defun packing-call-with-failing (name thunk)
  "Run THUNK while the driver function NAME signals instead of reaching GL."
  (let ((saved (symbol-function name)))
    (unwind-protect
         (progn (setf (symbol-function name)
                      (lambda (&rest arguments) (declare (ignore arguments))
                        (error "injected ~A failure" name)))
                (funcall thunk))
      (setf (symbol-function name) saved))))

(defun packing-run (context rows oraclep)
  "Return the bytes consed by the one-cell draw."
  (let* ((columns 200) (one-cell-consed nil)
         (r (lispterm.gpu:make-renderer :context context :width columns :height rows
                                        :cell-width 1 :cell-height 1))
         (twin (lispterm.gpu:make-renderer :context context :width columns :height rows
                                           :cell-width 1 :cell-height 1)))
    (unwind-protect
         (labels ((both (function) (funcall function r) (funcall function twin))
                  (label (text) (format nil "rows=~D oracle=~A ~A" rows oraclep text))
                  (paint ()
                    (both (lambda (target)
                            (dotimes (y rows) (dotimes (x columns) (packing-put target x y :fg #x808080))))))
                  (frame (name &rest expected)
                    (let* ((before (packing-snapshot r))
                           (start (sb-ext:get-bytes-consed))
                           (consed (progn (lispterm.gpu:renderer-draw r)
                                          (- (sb-ext:get-bytes-consed) start)))
                           (after (packing-deltas r before))
                           (staged (lispterm.gpu::renderer-pack-staged r)))
                      (loop for (key value) on expected by #'cddr
                            do (packing-expect (label (format nil "~A ~S" name key)) (getf after key) value))
                      (let ((lispterm.gpu::*renderer-force-full-pack* t))
                        (lispterm.gpu:renderer-draw twin))
                      (packing-expect (label (format nil "~A pixels equal forced-full twin" name))
                              (mismatch (lispterm.gpu:renderer-readback r)
                                        (lispterm.gpu:renderer-readback twin))
                              nil)
                      (packing-expect (label (format nil "~A staged equal acknowledged octets" name))
                              (mismatch staged (lispterm.gpu::renderer-octets r)) nil)
                      (assert (equalp staged (lispterm.gpu::renderer-pack-staged twin)))
                      (format t "INFO ~A staged bytes ~:[differ from~;equal~] forced-full twin; consed ~D; ~S~%"
                              (label name)
                              (equalp staged (lispterm.gpu::renderer-pack-staged twin)) consed after)
                      (when oraclep
                        (packing-expect (label (format nil "~A staged equal fresh full pack" name))
                                (mismatch staged (values (lispterm.gpu::renderer-pack-instances r))) nil))
                      consed)))
           (paint)
           (frame "cold" :full-packs 1 :incremental-packs 0 :position-sorts 1
                         :records-encoded (* columns rows) :atlas-resolutions (* 2 columns rows))
           (both (lambda (target) (packing-put target 5 3 :fg #x123456)))
           (setf one-cell-consed
                 (frame "one-cell" :full-packs 0 :incremental-packs 1 :records-encoded 1
                                   :atlas-resolutions 1 :records-compared 1 :position-sorts 0
                                   :instance-upload-calls 1 :instance-bytes 32 :draw-calls 1
                                   :glyph-uploads 0))
           (both (lambda (target) (setf (lispterm.gpu::renderer-dirty target) t)))
           (frame "forced-redraw" :full-packs 0 :incremental-packs 1 :records-encoded 0
                                  :records-compared 0 :instance-upload-calls 0 :position-sorts 0)
           (both (lambda (target) (lispterm.gpu:renderer-write-remainder target 0 0 3 2 #xabcdef)))
           (frame "remainder-only" :full-packs 0 :incremental-packs 1 :records-encoded 0
                                   :instance-upload-calls 0 :position-sorts 0)
           ;; Repeated and out-of-order writes: two adjacent records and a distant one.
           (both (lambda (target)
                   (packing-put target 10 2 :fg #x111111) (packing-put target 9 2 :fg #x222222)
                   (packing-put target 150 (1- rows) :fg #x333333) (packing-put target 10 2 :fg #x444444)))
           (frame "three-cells" :full-packs 0 :incremental-packs 1 :records-encoded 3
                                :records-compared 3 :instance-upload-calls 2 :instance-bytes 96
                                :position-sorts 0)
           ;; Atlas capacity is 1 after the cold frame: a new glyph needs growth.
           (both (lambda (target) (packing-put target 20 4 :glyph "Y" :mask 0 :bg #x00ff00)))
           (frame "new-glyph-growth-fallback" :full-packs 1 :incremental-packs 0 :position-sorts 1)
           (both (lambda (target) (packing-put target 21 4 :glyph "Z" :mask 0 :bg #x0000ff)))
           (frame "second-growth-fallback" :full-packs 1 :incremental-packs 0)
           (packing-expect (label "atlas capacity after two growths")
                   (lispterm.gpu:atlas-capacity (lispterm.gpu::renderer-atlas r)) 4)
           (both (lambda (target) (packing-put target 22 4 :glyph "W" :mask 0 :bg #xff0000)))
           (frame "free-slot-fill" :full-packs 0 :incremental-packs 1 :records-encoded 1
                                   :atlas-resolutions 1 :glyph-uploads 1 :instance-upload-calls 1
                                   :instance-bytes 32)
           (both (lambda (target) (packing-put target 23 4 :glyph "Y" :mask 0 :bg #xffff00)))
           (frame "resident-hit" :full-packs 0 :incremental-packs 1 :records-encoded 1 :glyph-uploads 0)
           ;; Layout changes. A double-width cell swallows two single cells.
           (both (lambda (target) (packing-put target 2 7 :line-size :double-width :fg #xff00ff)))
           (frame "double-width-layout-change" :full-packs 1 :incremental-packs 0)
           (both (lambda (target) (packing-put target 2 7 :line-size :double-width :fg #x00ffff)))
           (frame "double-width-in-place" :full-packs 0 :incremental-packs 1 :records-encoded 1)
           ;; A double-width span-2 cell at column 0, split by a single cell at
           ;; column 1. Its left fragment has the key of a single cell at column 0.
           (both (lambda (target)
                   (packing-put target 0 11 :glyph "D" :span 2 :line-size :double-width :fg #xabcdef)))
           (frame "wide-at-column-0" :full-packs 1 :incremental-packs 0)
           (both (lambda (target) (packing-put target 1 11 :fg #xfedcba)))
           (frame "fragmenting-write" :full-packs 1 :incremental-packs 0)
           (packing-expect (label "clipped runs retained")
                   (and (lispterm.gpu::renderer-pack-runs r) t) t)
           (both (lambda (target) (packing-put target 0 11 :fg #x135790)))
           (frame "column-0-key-collision" :full-packs 1 :incremental-packs 0)
           (both (lambda (target) (packing-put target 0 11 :fg #x975310)))
           (let ((draws (packing-counter r :draw-calls)))
             (frame "in-place-with-clipped-runs" :full-packs 0 :incremental-packs 1 :records-encoded 1)
             (packing-expect (label "scissor runs drawn from the cache") (> (- (packing-counter r :draw-calls) draws) 1) t))
           ;; Failed instance upload, then retry.
           (both (lambda (target) (packing-put target 7 7 :fg #x0a0b0c)))
           (packing-expect (label "injected instance upload failure signals")
                   (packing-call-with-failing 'lispterm.gpu::gl-buffer-sub-data
                                      (lambda () (packing-signals-error-p (lambda () (lispterm.gpu:renderer-draw r)))))
                   t)
           (packing-expect (label "pack valid, record still dirty after failed instance upload")
                   (list (lispterm.gpu::renderer-pack-valid r)
                         (hash-table-count (lispterm.gpu::renderer-pack-dirty r))
                         (lispterm.gpu::renderer-dirty r))
                   '(t 1 t))
           (frame "retry-after-instance-failure" :full-packs 0 :incremental-packs 1 :records-encoded 0
                                                 :instance-upload-calls 1 :instance-bytes 32)
           ;; Failed glyph upload on the incremental path, then retry.
           (both (lambda (target) (packing-put target 8 7 :glyph "Q" :mask 0 :bg #x112233)))
           (packing-expect (label "injected glyph upload failure signals")
                   (packing-call-with-failing 'lispterm.gpu:gl-tex-sub-image-2d
                                      (lambda () (packing-signals-error-p (lambda () (lispterm.gpu:renderer-draw r)))))
                   t)
           (packing-expect (label "pack valid, glyph pending after failed glyph upload")
                   (list (lispterm.gpu::renderer-pack-valid r)
                         (length (lispterm.gpu:atlas-pending-uploads (lispterm.gpu::renderer-atlas r))))
                   '(t 1))
           (frame "retry-after-glyph-failure" :full-packs 0 :incremental-packs 1 :records-encoded 0
                                              :glyph-uploads 1 :instance-upload-calls 1)
           ;; A changed mask for a resident key signals from both packs.
           (packing-put r 8 8 :mask 0)
           (packing-expect (label "changed mask signals on the incremental pack")
                   (packing-signals-error-p (lambda () (lispterm.gpu:renderer-draw r))) t)
           (packing-expect (label "pack dropped after the error") (lispterm.gpu::renderer-pack-valid r) nil)
           (packing-expect (label "changed mask signals on the full pack")
                   (packing-signals-error-p (lambda () (lispterm.gpu:renderer-draw r))) t)
           (both (lambda (target) (packing-put target 8 8 :fg #x5a5a5a)))
           (frame "recovery-after-changed-mask" :full-packs 1 :incremental-packs 0)
           ;; A rejected resize keeps the retained pack; a successful one resets it.
           (packing-expect (label "rejected resize signals")
                   (packing-signals-error-p (lambda () (lispterm.gpu:renderer-resize r 0 rows 1 1))) t)
           (both (lambda (target) (packing-put target 30 5 :fg #x777777)))
           (frame "after-rejected-resize" :full-packs 0 :incremental-packs 1 :records-encoded 1)
           (both (lambda (target) (lispterm.gpu:renderer-resize target columns rows 1 1)))
           (packing-expect (label "successful resize resets the pack")
                   (list (lispterm.gpu::renderer-pack-valid r) (lispterm.gpu::renderer-pack-staged r)
                         (hash-table-count (lispterm.gpu::renderer-pack-index r)))
                   '(nil nil 0))
           (paint)
           (frame "after-resize" :full-packs 1 :incremental-packs 0)
           (both (lambda (target) (packing-put target 5 3 :fg #x123456)))
           (frame "one-cell-after-resize" :full-packs 0 :incremental-packs 1 :records-encoded 1
                                          :instance-bytes 32))
      (lispterm.gpu:renderer-close twin)
      (lispterm.gpu:renderer-close r))
    one-cell-consed))

(defun check-packing-work (context &optional (row-counts '(60 120)))
  "Count existing production operations and actual GL calls, independently of new metrics."
  (dolist (rows row-counts)
    (let ((r (lispterm.gpu:make-renderer :context context :width 200 :height rows
                                       :cell-width 1 :cell-height 1)))
      (unwind-protect
           (progn
             (dotimes (y rows) (dotimes (x 200) (packing-put r x y)))
             (lispterm.gpu:renderer-draw r)
             (packing-put r 5 3 :fg #x123456)
             (let* ((names '(lispterm.gpu::renderer-pack-instances
                             lispterm.gpu::renderer-positions
                             lispterm.gpu:atlas-ensure-glyph
                             lispterm.gpu:instance-buffer-write
                             lispterm.gpu:gl-buffer-sub-data
                             lispterm.gpu:gl-draw-arrays-instanced))
                    (saved (mapcar (lambda (n) (cons n (symbol-function n))) names))
                    (counts (make-hash-table)) (bytes 0))
               (unwind-protect
                    (progn
                      (dolist (entry saved)
                        (let ((name (car entry)) (real (cdr entry)))
                          (setf (symbol-function name)
                                (lambda (&rest args)
                                  (incf (gethash name counts 0))
                                  (when (eq name 'lispterm.gpu:gl-buffer-sub-data)
                                    (incf bytes (third args)))
                                  (apply real args)))))
                      (lispterm.gpu:renderer-draw r))
                 (dolist (entry saved) (setf (symbol-function (car entry)) (cdr entry))))
               (format t "PACKING-ACTUAL-WORK rows=~D calls=~S bytes=~D~%"
                       rows (loop for n in names collect (list n (gethash n counts 0))) bytes)
               ;; These checks also run against the old production definitions.
               (dolist (name (subseq names 0 4)) (assert (zerop (gethash name counts 0))))
               (assert (= 1 (gethash 'lispterm.gpu:gl-buffer-sub-data counts 0)))
               (assert (= 32 bytes))
               (assert (= 1 (gethash 'lispterm.gpu:gl-draw-arrays-instanced counts 0)))))
        (lispterm.gpu:renderer-close r)))))
(defun check-packing-capacity-recovery (context)
  (let ((r (lispterm.gpu:make-renderer :context context :width 8 :height 4 :cell-width 1 :cell-height 1))
        (twin (lispterm.gpu:make-renderer :context context :width 8 :height 4 :cell-width 1 :cell-height 1)))
    (unwind-protect
         (labels ((both (f) (funcall f r) (funcall f twin))
                  (frame ()
                    (lispterm.gpu:renderer-draw r)
                    (let ((lispterm.gpu::*renderer-force-full-pack* t)) (lispterm.gpu:renderer-draw twin))
                    (assert (equalp (lispterm.gpu:renderer-readback r) (lispterm.gpu:renderer-readback twin)))
                    (assert (equalp (lispterm.gpu::renderer-pack-staged r) (lispterm.gpu::renderer-octets r)))
                    (assert (equalp (lispterm.gpu::renderer-pack-staged r) (lispterm.gpu::renderer-pack-staged twin)))))
           (both (lambda (target)
                   (setf (slot-value (lispterm.gpu::renderer-atlas target) 'lispterm.gpu::maximum) 2)
                   (dotimes (y 4) (dotimes (x 8) (packing-put target x y :glyph "Y")))
                   (packing-put target 1 0 :glyph "X")))
           (frame)
           (let ((epoch (lispterm.gpu:atlas-epoch (lispterm.gpu::renderer-atlas r)))
                 (full (packing-counter r :full-packs)))
             (both (lambda (target) (packing-put target 1 0 :glyph "Z" :fg #x123456)))
             (frame)
             (assert (= 1 (- (packing-counter r :full-packs) full)))
             (assert (< epoch (lispterm.gpu:atlas-epoch (lispterm.gpu::renderer-atlas r)))))
           (both (lambda (target) (packing-put target 2 0 :glyph "W")))
           (dolist (target (list r twin))
             (assert (handler-case (progn (lispterm.gpu:renderer-draw target) nil)
                       (lispterm.gpu:atlas-capacity-error () t)))
             (assert (not (lispterm.gpu::renderer-pack-valid target)))
             (assert (lispterm.gpu::renderer-dirty target)))
           (both (lambda (target) (packing-put target 2 0 :glyph "Y")))
           (frame)
           (format t "PACKING-CAPACITY: eviction fallback, capacity refusal and recovery passed~%"))
      (lispterm.gpu:renderer-close twin) (lispterm.gpu:renderer-close r))))
;;;; What a program sends, drawn by both renderers.
(defparameter *cell-scenes*
  (flet ((esc (tail) (concatenate 'string (string #\Escape) tail)))
    (let ((box (format nil "~aP0;1;0;4;1;1{ @~~@@@@@~~/NGGGGGN~a\\" #\Escape #\Escape)))
      (list (list :blank "")
            (list :soft-box (concatenate 'string box "!" (esc "( @") "!!" (esc "(B") "!"))
            (list :soft-box-bold-wide-line
                  (concatenate 'string box (esc "#6") (esc "[1;4;7m") (esc "( @") "!!"))
            (list :soft-boxes-of-two-loads
                  (concatenate 'string box (esc "( @") "!" (esc "P0;1;0;4{ @~~~~~") (esc "\\") "!"))
            (list :marks (map 'string #'code-char '(#x65 #x301 #x23 #x301 #x7c #x61 #x20dd)))
            (list :uncomposable (map 'string #'code-char
                                     '(#x1f468 #x200d #x1f469 #x7c #x915 #x94d #x937 #x7c)))
            (list :wide (map 'string #'code-char '(#x4e00 #x41)))
            (list :renditions
                  (concatenate 'string (esc "[3m") "i" (esc "[0;2m") "f" (esc "[0;9m") "s"
                               (esc "[0;53m") "o" (esc "[0;8m") "c" (esc "[0;1;3m") "B"
                               (esc "[0;2;7m") "F" (esc "[0;9;53;4m") "A"))
            (list :underlines
                  (concatenate 'string (esc "[4:1m") "1" (esc "[4:2m") "2" (esc "[4:3m") "3"
                               (esc "[4:4m") "4" (esc "[4:5m") "5" (esc "[0;21m") "D"
                               (esc "[0;4:3;58:2::255:128:0m") "c" (esc "[58:5:33m") "p"
                               (esc "[59m") "d" (esc "[4:0m") "n"))
            (list :wide-renditions
                  (concatenate 'string (esc "[4:3;9;53;3;1m")
                               (map 'string #'code-char '(#x4e2d #x3042 #x41))))
            (list :doubled (concatenate 'string (esc "#3") "AB" (string #\Return) (string #\Linefeed)
                                        (esc "#4") "AB"))
            (list :sized-double (concatenate 'string (esc "]66;s=2;Ag") (esc "\\") "x"))
            (list :sized-width-and-lines
                  (concatenate 'string "a" (esc "[4:3;9;53;1m") (esc "]66;w=3;B") (esc "\\")
                               (esc "[0;3m") (esc "]66;s=2:w=2;é") (esc "\\")))
            (list :sized-fractions
                  (concatenate 'string (esc "]66;n=1:d=2:w=1;ab") (esc "\\")
                               (esc "]66;n=1:d=2:w=1:v=1:h=1;c") (esc "\\")
                               (esc "]66;s=2:n=2:d=3:v=2:h=2;W") (esc "\\")
                               (esc "]66;s=2;") (string (code-char #x4e2d)) (esc "\\")))))))

(defparameter *translucent-png*
  (concatenate 'string
    "iVBORw0KGgoAAAANSUhEUgAAABQAAAAUCAYAAACNiR0NAAAFsklEQVR42hWT+X/XtR2A33JTmraUYyWUWqCSWmH7"
    "UmIpW5UGGFaBWLeC2GyjAmLYKlZcRvGomIGgsqVeCPhREcfGBzzYVuPBxtAg7kANuAOPKG54xY2xM7/4ernu+QOe"
    "X57XA9APAijGABUEoIYCFBhAEwdoEQBtEqBDAXRqgG4DsDED6M0BMguw1wH0eYDDAeBYBDiZAE7/33YOQucgjAaM"
    "I2jgeRQNms7Q4Is4GnKpQEMXSzTsaoWGX6dR0XqDRmzKUPE9OUIPW1SSO1T6jEdlLwY08tWIyt9MaNQHABgGIDyg"
    "BONBmOAhUygeVs9w0cUcF18mcMkSicuWK1y+RuPRNxk89o4MV9ybY/yIxZX7HK6yHle/FPCk1yKueSvhKR8CEBiI"
    "yMBSTIaMJ2Q4oaR4BiOlszkpXyDImCslqVihyPjrNam62ZCJmzNSc19OyKOW1O13ZNqznhRcIDNej6Th7URmfQRA"
    "YRCig8owHVZJaHEtpWWU0dHNnFYsFLRyqaTVKxWt6dK09hZDp27JaOH+nNJdljY+4WjTc542Hwl0no+05Z1EF34M"
    "wGAwYoNHYlY0gbDS8ykbfSFj4xhnVYsEm3yVZLXXKDbtBs3qbzVs5p0Za3ogZ+wxy+Y/6diC5z1rfTmwxccjaw+J"
    "LfsEgMMQxIeUY15cRXh5HeUVDYxXzeG8hgte1y55YZXiDWs1b+oxfM5dGW/ZlnO+2/K2pxxvf8HzjqOBrzoReee7"
    "ia/tjy1gKBJDR2FRci4RYy6gonImE5PnclF3uRDThRSN1yox+0Yt5t9mxKK7M9H2YC7E41Ysf9qJ1Qe96HoliHVv"
    "RNHzXhKbPgWQMAzJYaOxLKsmsmIqldWNTNbO47LQKmTjN6Rslkq2fFfL1g1GLt2ayY7tuZQ/srLrgJPdv/Byw6+D"
    "3PL7KHtPJbn9rwAKhiM1fAxW5ROJGj+NqppZTE37KlcNVwg1+5tStaxW6gqlVfvtRq34QaY6d+RK7bGq56dObf6l"
    "V72/CWrHH6La/X5S+/8GoKEI6aKxWI+eRHTVF6mu/TLT9fO5bvqa0PO/JXXrt5Vu/57WK7XRa36Y6e6dudY/tnrr"
    "z5zedsjrXb8Net8fo+77c9KHzgAYGIHMiC9gM3YyMRO/RM3UrzAz8xJu5nxdmEXLpFn6HWVWrNNmzfeNWW8ys/Gh"
    "3JifWLPz587s+ZU3B34XzME/RXP0L8kc/3v/lVCMsuIKnFXUkKymQLNCE8uaWnjW0iaytg6ZdXSqrLNbZ90bTbax"
    "N8t6szzL9tpsb5/L+g777PCxkB07GbOTp1N2+ixADgjlaBzO8XkkJ9NpTi9iObuU53yxyMXVMpfXqVyt17neZHJz"
    "T7/t4bwfm9tnXO5e9Ll/NeThzZjHD1Ke/gFgoQTZ/pVt5RRi6+qpbbyY2fmXcdu2RNjly6XtWqNsz03abr3D2J33"
    "ZnbvI7m1+6w9Yp098ZK3p14L9sxb0X72YbJF/wRwUIpc6Xjsqghx02ZQ1zSbuQULuGu/UrjVK6Trvl65zTdrt22z"
    "cXvuy1zfo7lz+6078axz7zvvzr4e3OdvR1fyUXIT/gXgoQz5skrsq2uJL1Dqm5uZb13IfcdS4btWSr+hS/neW7Tf"
    "tcX4A/dn/vCu3PsnrD/1nPNnj3gPPviyd6Kv/jj5wr8BAoxEYeQEHCadT8KMC2mYx1hYvIiHVVeJsO4aGbbcoMKO"
    "W3XYd6cJBx/IwrHH8hCetOHM8y58/rIPZcdDmBhiqP8khbn/AYhQjmJ5FY41dSQ2NNDYMofFds5jZ7uIPatk7F2r"
    "4u4eHfvuMvHotiye3J3H+JSNn73gYslRH6tPhFj/bozzYopL/guQYBRKo87FacoFJM2aSdPCuSwtu5yntUKkTdfK"
    "tP1GlfbfptOhu006/mCWTj+ep/S0TUUHXZrwik+FN0Ka+15MSz5NaXX6H1UtugvDsh3NAAAAAElFTkSuQmCC")
  "A 20 by 20 PNG file with every pixel of another colour and opacity.")

(defparameter *picture-scenes*
  (flet ((string-control (introducer body)
           (format nil "~c~a~a~c\\" #\Escape introducer body #\Escape)))
    (list (list :sixel (format nil "abcdefghij~c[1;2H~a" #\Escape
                               (string-control "P" "0;1q#1;2;90;5;30!9wK#4!7F$#6!20_-#9!30~~-#12!3@")))
          (list :opaque-sixel (string-control "P" "q\"1;1;33;30#1!5~~-#2!5~~"))
          (list :sixel-display-mode (format nil "~c[?80hxyz~a" #\Escape
                                            (string-control "P" "9;1q#5!40~~-!40~~-!40~~")))
          (list :kitty-png (format nil "abcdefghij~c[1;3H~a" #\Escape
                                   (string-control "_G" (format nil "a=T,f=100,q=2,C=1;~a"
                                                                *translucent-png*))))
          (list :kitty-png-below (format nil "abcdefghij~c[1;3H~a" #\Escape
                                         (string-control "_G" (format nil "a=T,f=100,q=2,C=1,z=-1;~a"
                                                                      *translucent-png*))))
          (list :inline-file (format nil "abc~a" (string-control
                                                  "]" (format nil "1337;File=inline=1;width=5;height=2:~a"
                                                              *translucent-png*))))))
  "What programs send in each picture protocol.")

(defun check-cell-scenes (context)
  "Soft characters, clusters and every cursor shape have the CPU's exact pixels, and
the shapes differ from one another on a blank."
  (let* ((cpu (parity-display 80 32)) (font (lispterm.display::display-font cpu))
         (renderer (lispterm.gpu:make-renderer :context context :width 80 :height 32
                                               :cell-width (lispterm.display::font-width font)
                                               :cell-height (lispterm.display::font-height font)))
         (gpu (parity-gpu-display cpu renderer)))
    (unwind-protect
         (loop for (name text) in (append *cell-scenes* *picture-scenes*)
               do (loop for position in '((0 0) (0 1) (1 0))
                        do (let ((frames
                                   (loop for style in '(2 4 6)
                                         collect (cell-scene-frame cpu gpu renderer name text position style))))
                             (when (eq name :blank)
                               (assert (= 3 (length (remove-duplicates frames :test #'equalp))))))))
      (lispterm.gpu:renderer-close renderer))))

(defun cell-scene-frame (cpu gpu renderer name text position style)
  (let ((screen (lispterm.engine:make-screen :columns 10 :rows 2)))
    (lispterm.engine:feed screen (babel:string-to-octets text :encoding :utf-8))
    (lispterm.engine:feed screen (babel:string-to-octets
                                  (format nil "~a[~d q" #\Escape style) :encoding :utf-8))
    (let ((grid (lispterm::screen-grid screen)))
      (dolist (display (list cpu gpu))
        (lispterm.display::draw-frame display grid :cursor-row (first position)
                                      :cursor-col (second position) :cursor-visible t
                                      :cursor-shape (lispterm.engine:cursor-shape screen))))
    (copy-seq (assert-parity cpu renderer (format nil "SCENE ~A ~S style ~D" name position style)))))

(defun test-font-file (name)
  (asdf:system-relative-pathname "lispterm" (format nil ".build/test-tools/share/fonts/~A" name)))

(defun outline-test-font (size &key faces)
  "DejaVu Sans Mono, with its bold and oblique faces when FACES."
  (apply #'lispterm.display::load-font (test-font-file "truetype/DejaVuSansMono.ttf") size
         (when faces
           (list :bold (test-font-file "truetype/DejaVuSansMono-Bold.ttf")
                 :italic (test-font-file "truetype/DejaVuSansMono-Oblique.ttf")
                 :bold-italic (test-font-file "truetype/DejaVuSansMono-BoldOblique.ttf")))))

(defparameter *rendition-characters*
  (map 'vector #'code-char
       '(#x20 #x41 #x4f #x67 #x6a #x7c #x40 #x2500 #x2502 #x2588 #x416 #xe9
         #x4e2d #x3042 #xff21 #xac00))
  "Narrow and wide characters, lines of boxes among them.")

(defun rendition-grid (columns rows seed)
  "A grid of generated cells that between them have every rendition a cell can
have, alone and together, narrow and wide, on lines of every size."
  (let ((state (sb-ext:seed-random-state seed)) (grid (make-array (list rows columns))))
    (flet ((flag (&optional (one-in 2)) (zerop (random one-in state))))
      (dotimes (row rows)
        (let* ((size (nth (random 6 state)
                          '(:single :single :single :double-width :double-height-top
                            :double-height-bottom)))
               (visible (if (eq size :single) columns (max 1 (floor columns 2))))
               (column 0))
          (loop while (< column columns)
                do (let* ((char (aref *rendition-characters*
                                      (random (length *rendition-characters*) state)))
                          (wide (and (= 2 (lispterm.display:char-cell-width char))
                                     (< (1+ column) visible)))
                          (cell (lispterm.display:make-cell
                                 :char (if (or wide (= 1 (lispterm.display:char-cell-width char)))
                                           char #\x)
                                 :width (if wide 2 1)
                                 :combining (when (flag 8) (list (code-char #x301)))
                                 :fg (random #x1000000 state) :bg (random #x1000000 state)
                                 :bold (flag) :italic (flag) :faint (flag 3) :strike (flag 3)
                                 :overline (flag 3) :conceal (flag 8) :inverse (flag 3)
                                 :blink (flag 4)
                                 :underline (nth (random 8 state)
                                                 '(nil nil t :single :double :curly :dotted :dashed))
                                 :underline-color (when (flag) (random #x1000000 state))
                                 :line-size size)))
                     (setf (aref grid row column) cell)
                     (incf column)
                     (when wide
                       (setf (aref grid row column)
                             (lispterm.display:make-cell :width 0 :line-size size))
                       (incf column)))))))
    grid))

(defun rendition-frame-arguments (columns rows seed)
  (let ((state (sb-ext:seed-random-state (+ 7919 seed))))
    (list :cursor-row (random rows state) :cursor-col (random columns state)
          :cursor-visible (zerop (random 2 state))
          :cursor-shape (nth (random 3 state) '(:block :underline :bar))
          :reverse-screen (zerop (random 4 state))
          :blink-phase (plusp (random 3 state)))))

(defun check-renditions (context)
  "Every rendition alone, then generated grids of all of them together, in bitmap
and outline fonts, with and without bold and italic faces, with wide glyphs."
  (let ((frames 0))
    (loop for (name font) in (list (list "terminus" (lispterm.display::load-font nil 16))
                                   (list "terminus+bold"
                                         (lispterm.display::load-font
                                          nil 16 :bold (test-font-file "terminus/ter-u16b.otb")))
                                   (list "unscii-wide"
                                         (lispterm.display::load-font
                                          (test-font-file "opentype/unscii-16-full.otf") 16))
                                   (list "unscii-wide-pcf+bold"
                                         (lispterm.display::load-font
                                          (test-font-file "misc/unscii-16-full.pcf.gz") 16
                                          :bold (test-font-file "terminus/ter-u16b.otb")))
                                   (list "dejavu-13" (outline-test-font 13))
                                   (list "dejavu-16+faces" (outline-test-font 16 :faces t))
                                   (list "dejavu-27+faces" (outline-test-font 27 :faces t))
                                   (list "terminus+fallbacks"
                                         (lispterm.display::load-font
                                          nil 16 :fallbacks
                                          (list (test-font-file "truetype/DejaVuSerif.ttf")
                                                (test-font-file "opentype/unscii-16-full.otf"))))
                                   (list "dejavu-21+bitmap-fallback"
                                         (lispterm.display::load-font
                                          (test-font-file "truetype/DejaVuSansMono.ttf") 21 :fallbacks
                                          (list (test-font-file "misc/unscii-16-full.pcf.gz")))))
          for index from 0
          do (let* ((cw (lispterm.display::font-width font)) (ch (lispterm.display::font-height font))
                    (columns 9) (rows 4) (width (+ 3 (* cw columns))) (height (* ch rows))
                    (cpu (parity-display width height font))
                    (renderer (lispterm.gpu:make-renderer :context context :width width :height height
                                                          :cell-width cw :cell-height ch)))
               (unwind-protect
                    (let ((gpu (parity-gpu-display cpu renderer)))
                      (flet ((draw (label grid &rest arguments)
                               (dolist (display (list cpu gpu))
                                 (apply #'lispterm.display:draw-frame display grid arguments))
                               (incf frames)
                               (copy-seq (assert-parity cpu renderer
                                                        (format nil "RENDITION ~A ~A" name label))))
                             (uniform (&rest fields)
                               (let ((grid (make-array (list rows columns))))
                                 (dotimes (i (array-total-size grid) grid)
                                   (setf (row-major-aref grid i)
                                         (apply #'lispterm.display:make-cell
                                                (append fields (list :char #\g :fg #xe0e0e0
                                                                     :bg #x202020))))))))
                        ;; Alone, each rendition is drawn alike by both and is not a no-op.
                        (let ((plain (draw "plain" (uniform))))
                          (dolist (fields '((:bold t) (:italic t) (:bold t :italic t) (:faint t)
                                            (:strike t) (:overline t) (:conceal t)
                                            (:underline :single) (:underline :double)
                                            (:underline :curly) (:underline :dotted)
                                            (:underline :dashed)
                                            (:underline :curly :underline-color #xff8000)
                                            (:underline :double :underline-color #x00c0ff :inverse t)
                                            (:faint t :inverse t) (:conceal t :underline :single)
                                            (:strike t :overline t :underline :dashed :blink t)))
                            (dolist (blink-phase '(t nil))
                              (let ((pixels (draw (format nil "alone ~S phase ~S" fields blink-phase)
                                                  (apply #'uniform fields) :blink-phase blink-phase)))
                                (when (and blink-phase (not (getf fields :blink)))
                                  (assert (not (equalp pixels plain)) ()
                                          "~S changes nothing in ~A" fields name)))))
                          ;; A wide cell of each rendition, with every cursor shape on either half.
                          (dolist (fields '(() (:bold t) (:italic t) (:underline :curly) (:strike t)))
                            (let ((grid (uniform)))
                              (dotimes (row rows)
                                (loop for column from 1 below (1- columns) by 2
                                      do (setf (aref grid row column)
                                               (apply #'lispterm.display:make-cell
                                                      :char (code-char #x4e2d) :width 2
                                                      :fg #xffffff :bg #x303030 fields)
                                               (aref grid row (1+ column))
                                               (lispterm.display:make-cell :width 0))))
                              (dolist (shape '(:block :underline :bar))
                                (dolist (cursor-col '(1 2))
                                  (draw (format nil "wide ~S ~A at ~D" fields shape cursor-col) grid
                                        :cursor-row 1 :cursor-col cursor-col :cursor-visible t
                                        :cursor-shape shape))))))
                        ;; Generated: the seed is in the label of a frame that differs.
                        (dotimes (iteration 60)
                          (let ((seed (+ iteration (* 1000 index))))
                            (apply #'draw (format nil "generated seed ~D" seed)
                                   (rendition-grid columns rows seed)
                                   (rendition-frame-arguments columns rows seed))))))
                 (lispterm.gpu:renderer-close renderer))))
    (format t "RENDITION-CORPUS ~D hardware frames, 540 of them generated~%" frames)))

(defparameter *bidi-alphabets*
  (list "abcxyz" "abcxyz"
        (coerce (loop for code from #x5D0 to #x5EA collect (code-char code)) 'string)
        (coerce (loop for code from #x627 to #x64A collect (code-char code)) 'string)
        "0123456789" "   " ".,:-+/" "()[]{}<>" (coerce '(#\U+6F22 #\U+5B57) 'string)))

(defun bidi-output (state columns)
  "Paragraphs of both directions, some wrapping, with colours, wide characters,
combining marks and changes of the paragraph direction and the bidirectional mode."
  (flet ((pick (sequence) (elt sequence (random (length sequence) state))))
    (with-output-to-string (out)
      (dotimes (paragraph 4)
        (write-string (pick (list "" "" (format nil "~c[2 k" #\Esc) (format nil "~c[ k" #\Esc)
                                  (format nil "~c[?2501h" #\Esc) (format nil "~c[?2501l" #\Esc)
                                  (format nil "~c[8l" #\Esc) (format nil "~c[8h" #\Esc)))
                      out)
        (loop with alphabet = (pick *bidi-alphabets*)
              repeat (random (floor (* 3 columns) 2) state)
              do (when (zerop (random 4 state)) (setf alphabet (pick *bidi-alphabets*)))
                 (when (zerop (random 6 state))
                   (format out "~c[~Dm" #\Esc (pick '(0 1 3 4 7 31 42 9 53))))
                 (write-char (pick alphabet) out)
                 (when (zerop (random 12 state)) (write-char (pick '(#\U+0301 #\U+05B4)) out)))
        (unless (= paragraph 3) (format out "~c~c" #\Return #\Newline))))))

(defun check-bidi (context)
  "Generated screens of mixed direction, drawn in visual order with the cursor on
its character, have the CPU's exact pixels in bitmap and outline fonts."
  (let ((frames 0) (reordered 0))
    (loop for (name font) in (list (list "terminus" (lispterm.display::load-font nil 16))
                                   (list "unscii-wide"
                                         (lispterm.display::load-font
                                          (test-font-file "opentype/unscii-16-full.otf") 16))
                                   (list "dejavu-16" (outline-test-font 16))
                                   (list "dejavu-21+bitmap-fallback"
                                         (lispterm.display::load-font
                                          (test-font-file "truetype/DejaVuSansMono.ttf") 21 :fallbacks
                                          (list (test-font-file "misc/unscii-16-full.pcf.gz")))))
          for index from 0
          do (let* ((cw (lispterm.display::font-width font)) (ch (lispterm.display::font-height font))
                    (columns 14) (rows 5) (width (+ 3 (* cw columns))) (height (* ch rows))
                    (cpu (parity-display width height font))
                    (renderer (lispterm.gpu:make-renderer :context context :width width :height height
                                                          :cell-width cw :cell-height ch)))
               (unwind-protect
                    (let ((gpu (parity-gpu-display cpu renderer)))
                      (dotimes (iteration 80)
                        (let* ((seed (+ iteration (* 1000 index)))
                               (state (sb-ext:seed-random-state seed))
                               (session (lispterm::make-session nil rows columns))
                               (screen (lispterm::session-screen session)))
                          (lispterm.engine:feed screen (babel:string-to-octets
                                                        (bidi-output state columns)
                                                        :encoding :utf-8))
                          (when (lispterm.engine:line-orders screen (lispterm.engine:top-line screen)
                                                             rows)
                            (incf reordered))
                          (let ((grid (lispterm::view-grid session))
                                (cursor (lispterm::view-cursor-state session)))
                            (dolist (display (list cpu gpu))
                              (lispterm.display:draw-frame
                               display grid :cursor-row (first cursor) :cursor-col (second cursor)
                               :cursor-visible t :cursor-shape (elt '(:block :underline :bar)
                                                                    (mod iteration 3))))
                            (incf frames)
                            (assert-parity cpu renderer
                                           (format nil "BIDI ~A generated seed ~D" name seed))))))
                 (lispterm.gpu:renderer-close renderer))))
    ;; The corpus must exercise the reordering, not only lines shown as sent.
    (assert (> reordered (floor frames 2)))
    (format t "BIDI-CORPUS ~D hardware frames, ~D of them with reordered rows~%" frames reordered)))

(defun check-font-changes (context)
  "A window whose font grows, shrinks and is replaced is drawn alike by both, in sizes
that change its cells and in fonts that do not."
  (flet ((open-font (name size)
           (lispterm.display::load-font (test-font-file name) size :fallbacks
                                        (list (test-font-file "opentype/unscii-16-full.otf")))))
    (loop for (name size) in '(("terminus/ter-u16n.otb" 16) ("truetype/DejaVuSansMono.ttf" 15))
          do (let* ((width 151) (height 99) (cpu (parity-display width height (open-font name size)))
                    (font (lispterm.display::display-font cpu))
                    (renderer (lispterm.gpu:make-renderer
                               :context context :width width :height height
                               :cell-width (lispterm.display::font-width font)
                               :cell-height (lispterm.display::font-height font)))
                    (frames 0))
               (unwind-protect
                    (let* ((gpu (parity-gpu-display cpu renderer)) (displays (list cpu gpu)))
                      ;; Each frees its own font when it changes.
                      (setf (lispterm.display::display-font gpu) (open-font name size))
                      (flet ((draw (label seed)
                               (let* ((columns (lispterm.display::display-columns cpu))
                                      (rows (lispterm.display::display-rows cpu))
                                      (grid (rendition-grid columns rows seed)))
                                 (dolist (display displays)
                                   (apply #'lispterm.display:draw-frame display grid
                                          :scrollbar (list seed rows (+ rows 40))
                                          (rendition-frame-arguments columns rows seed)))
                                 (incf frames)
                                 (assert-parity cpu renderer (format nil "FONT CHANGE ~A ~A" name label)))))
                        (draw "first" 0)
                        (loop with state = (sb-ext:seed-random-state 1)
                              for seed from 1 to 30
                              for change = (nth (random 4 state) '(:up :down :reset :other))
                              do (dolist (display displays)
                                   (if (eq change :other)
                                       (lispterm.display:change-font
                                        display :font-size 16
                                        :font-path (test-font-file (if (evenp seed)
                                                                       "terminus/ter-u16n.otb"
                                                                       "terminus/ter-u16b.otb")))
                                       (lispterm.display:change-font-size display change)))
                                 (draw (format nil "~A seed ~D" change seed) seed))))
                 (lispterm.gpu:renderer-close renderer))
               (format t "FONT-CHANGES ~A ~D hardware frames~%" name frames)))))

(defun check-scrollbar (context)
  "Generated frames one after another, with a scrollbar that moves, goes and comes
back, are the same in both renderers. In a window with no pixels beside the grid,
where doubled lines leave their background, they are also the same as in one that
never had another frame."
  (loop for (name font padding) in (list (list "terminus" (lispterm.display::load-font nil 16) 0)
                                         (list "dejavu-13" (outline-test-font 13) 0)
                                         (list "terminus-padded" (lispterm.display::load-font nil 16) 5))
        for index from 0
        do (let* ((cw (lispterm.display::font-width font)) (ch (lispterm.display::font-height font))
                  (columns 9) (rows 4) (width (+ padding (* cw columns))) (height (+ 3 (* ch rows)))
                  (cpu (parity-display width height font)) (thumbs 0)
                  (renderer (lispterm.gpu:make-renderer :context context :width width :height height
                                                        :cell-width cw :cell-height ch)))
             (unwind-protect
                  (let ((gpu (parity-gpu-display cpu renderer)) (grid nil))
                    (dotimes (iteration 80)
                      (let* ((seed (+ 70000 iteration (* 1000 index)))
                             (state (sb-ext:seed-random-state seed)) (saved (1+ (random 60 state)))
                             (scrollbar (when (plusp (random 4 state))
                                          (list (random (1+ saved) state) rows (+ saved rows))))
                             (arguments (list* :scrollbar scrollbar
                                               (rendition-frame-arguments columns rows seed))))
                        (when (or (null grid) (zerop (random 2 state)))
                          (setf grid (rendition-grid columns rows seed)))
                        (dolist (display (list cpu gpu))
                          (apply #'lispterm.display:draw-frame display grid arguments))
                        (let ((pixels (assert-parity cpu renderer
                                                     (format nil "SCROLLBAR ~A seed ~D" name seed)))
                              (fresh (parity-display width height font)))
                          (apply #'lispterm.display:draw-frame fresh grid arguments)
                          (assert (or (plusp padding)
                                      (equalp pixels (lispterm.display::display-framebuffer fresh))) ()
                                  "SCROLLBAR ~A seed ~D: something is left of an earlier frame" name seed)
                          (when scrollbar
                            (incf thumbs)
                            (destructuring-bind (x y w h) (lispterm.display::display-scrollbar cpu)
                              (dolist (at (list (+ x (* y width)) (+ x w -1 (* (+ y h -1) width))))
                                (assert (= (aref pixels at)
                                           (logior #xff000000 lispterm.display::*scrollbar-color*)))))))
                        ;; The cursor alone, over the last column and so under the thumb.
                        (dolist (display (list cpu gpu))
                          (lispterm.display:set-cursor display (random rows (sb-ext:seed-random-state seed))
                                                       (1- columns)))
                        (assert-parity cpu renderer (format nil "SCROLLBAR ~A cursor seed ~D" name seed))))
                    (assert (< 40 thumbs)))
               (lispterm.gpu:renderer-close renderer))))
  (format t "SCROLLBAR-CORPUS 480 hardware frames~%"))

(defun sized-text-grid (columns rows seed)
  "A grid of generated cells with blocks of sized text among them: of several
scales, with and without a given width, at fractions of their size in every
alignment, in every rendition. Blocks may cover each other and may be cut off by
the edges of the grid, as scrolling cuts them."
  (let ((state (sb-ext:seed-random-state seed)) (grid (make-array (list rows columns)))
        (texts (vector "A" "g" "Wj" "abc" " " (string (code-char #xe9))
                       (string (code-char #x4e2d)) (string (code-char #x2588))
                       (coerce (list #\e (code-char #x301)) 'string))))
    (flet ((flag (&optional (one-in 2)) (zerop (random one-in state))))
      (dotimes (index (array-total-size grid))
        (setf (row-major-aref grid index)
              (lispterm.display:make-cell :char (aref "x .W" (random 4 state))
                                          :fg (random #x1000000 state)
                                          :bg (random #x1000000 state))))
      (dotimes (count (+ 2 (random 4 state)))
        (let* ((scale (1+ (random 3 state)))
               (text (aref texts (random (length texts) state)))
               (clusters (if (flag)
                             (list (cons text (1+ (random 2 state))))
                             (map 'list (lambda (char)
                                          (cons (string char)
                                                (max 1 (lispterm.display:char-cell-width char))))
                                  text)))
               (width (* scale (if (flag 3)
                                   (1+ (random 3 state))
                                   (reduce #'+ clusters :key #'cdr))))
               (left (- (random (+ columns 2) state) 2))
               (top (- (random (+ rows 1) state) 1))
               (description (list clusters scale width (random 5 state) (random 5 state)
                                  (random 3 state) (random 3 state)))
               (strike (flag 3))
               (fields (list :fg (random #x1000000 state) :bg (random #x1000000 state)
                             :bold (flag) :italic (flag) :faint (flag 3) :inverse (flag 3)
                             :conceal (flag 8) :blink (flag 4) :overline (flag 3)
                             :underline (nth (random 8 state)
                                             '(nil nil t :single :double :curly :dotted :dashed))
                             :underline-color (when (flag) (random #x1000000 state)))))
          (dotimes (row scale)
            (dotimes (column width)
              (when (and (< -1 (+ top row) rows) (< -1 (+ left column) columns))
                (setf (aref grid (+ top row) (+ left column))
                      (apply #'lispterm.display:make-cell
                             :block (append description (list column row strike))
                             fields))))))))
    grid))

(defun check-sized-text (context)
  "Sized text (OSC 66): each scale alone, then generated grids of blocks, in bitmap
and outline fonts, with and without bold and italic faces, with wide glyphs."
  (let ((frames 0))
    (loop for (name font) in (list (list "terminus" (lispterm.display::load-font nil 16))
                                   (list "terminus+bold"
                                         (lispterm.display::load-font
                                          nil 16 :bold (test-font-file "terminus/ter-u16b.otb")))
                                   (list "unscii-wide-pcf"
                                         (lispterm.display::load-font
                                          (test-font-file "misc/unscii-16-full.pcf.gz") 16))
                                   (list "unscii-outline-20"
                                         (lispterm.display::load-font
                                          (test-font-file "opentype/unscii-16-full.otf") 20))
                                   (list "dejavu-13" (outline-test-font 13))
                                   (list "dejavu-16+faces" (outline-test-font 16 :faces t)))
          for index from 0
          do (let* ((cw (lispterm.display::font-width font)) (ch (lispterm.display::font-height font))
                    (columns 10) (rows 5) (width (+ 3 (* cw columns))) (height (* ch rows))
                    (cpu (parity-display width height font))
                    (renderer (lispterm.gpu:make-renderer :context context :width width :height height
                                                          :cell-width cw :cell-height ch)))
               (unwind-protect
                    (let ((gpu (parity-gpu-display cpu renderer)))
                      (flet ((draw (label grid &rest arguments)
                               (dolist (display (list cpu gpu))
                                 (apply #'lispterm.display:draw-frame display grid arguments))
                               (incf frames)
                               (copy-seq (assert-parity cpu renderer
                                                        (format nil "SIZED ~A ~A" name label))))
                             (one-block (scale &rest description)
                               (let ((grid (make-array (list rows columns))))
                                 (dotimes (i (array-total-size grid))
                                   (setf (row-major-aref grid i)
                                         (lispterm.display:make-cell :fg #xe0e0e0 :bg #x202020)))
                                 (dotimes (row scale grid)
                                   (dotimes (column (* 2 scale))
                                     (setf (aref grid row column)
                                           (lispterm.display:make-cell
                                            :fg #xe0e0e0 :bg #x202020
                                            :block (append (list '(("g" . 1) ("H" . 1)) scale (* 2 scale))
                                                           description (list column row nil)))))))))
                        ;; Each scale draws alike in both and differs from the others; so
                        ;; does each fraction and each place for it.
                        (let ((pictures
                                (append
                                 (loop for scale from 1 to 5
                                       collect (draw (format nil "scale ~D" scale)
                                                     (one-block scale 0 0 0 0)))
                                 (loop for (numerator denominator vertical horizontal)
                                         in '((1 2 0 0) (1 2 1 1) (1 2 2 2) (2 3 2 1) (1 3 1 0))
                                       collect (draw (format nil "fraction ~D/~D at ~D ~D" numerator
                                                             denominator vertical horizontal)
                                                     (one-block 3 numerator denominator
                                                                vertical horizontal))))))
                          (assert (= (length pictures)
                                     (length (remove-duplicates pictures :test #'equalp)))
                                  () "Two sizes of text look the same in ~A" name))
                        ;; A cursor of each shape on a cell of a block.
                        (dolist (shape '(:block :underline :bar))
                          (draw (format nil "cursor ~A" shape) (one-block 2 0 0 0 0)
                                :cursor-row 1 :cursor-col 2 :cursor-visible t :cursor-shape shape))
                        ;; Generated: the seed is in the label of a frame that differs.
                        (dotimes (iteration 60)
                          (let ((seed (+ 90000 iteration (* 1000 index))))
                            (apply #'draw (format nil "generated seed ~D" seed)
                                   (sized-text-grid columns rows seed)
                                   (rendition-frame-arguments columns rows seed))))))
                 (lispterm.gpu:renderer-close renderer))))
    (format t "SIZED-TEXT-CORPUS ~D hardware frames, 360 of them generated~%" frames)))

(defun blended-pixel-p (pixel foreground background)
  (and (/= (logand pixel #xffffff) foreground) (/= (logand pixel #xffffff) background)))

(defun check-antialiased-scenes (context)
  "Text of an outline font, whose edges are partly covered pixels, with every
rendition and with a picture above and below it."
  (dolist (size '(13 16 27))
    (let* ((font (outline-test-font size))
           (cw (lispterm.display::font-width font)) (ch (lispterm.display::font-height font))
           (columns 9) (rows 4) (width (* cw columns)) (height (* ch rows))
           (cpu (parity-display width height font))
           (renderer (lispterm.gpu:make-renderer :context context :width width :height height
                                                 :cell-width cw :cell-height ch)))
      (unwind-protect
           (let ((gpu (parity-gpu-display cpu renderer)))
             (flet ((draw (label grid &rest arguments)
                      (dolist (display (list cpu gpu))
                        (apply #'lispterm.display:draw-frame display grid arguments))
                      (assert-parity cpu renderer (format nil "ANTIALIASED ~D ~A" size label))))
               (let ((grid (make-array (list rows columns))))
                 (dotimes (i (array-total-size grid))
                   (setf (row-major-aref grid i)
                         (lispterm.display:make-cell :char #\O :fg #xffffff :bg #x000000)))
                 (draw "plain" grid)
                 (assert (find-if (lambda (pixel) (blended-pixel-p pixel #xffffff #x000000))
                                  (lispterm.display::display-framebuffer cpu))))
               (dotimes (iteration 12)
                 (let ((size (nth (mod iteration 4)
                                  '(:single :double-width :double-height-top :double-height-bottom))))
                   (draw (format nil "corpus ~D" iteration)
                         (corpus-grid columns rows iteration size)
                         :cursor-row 1 :cursor-col 2 :cursor-visible (oddp iteration)
                         :blink-phase (< iteration 6))))
               (dotimes (iteration 24)
                 (let ((seed (+ 50000 iteration (* 100 size))))
                   (apply #'draw (format nil "generated seed ~D" seed)
                          (rendition-grid columns rows seed)
                          (rendition-frame-arguments columns rows seed))))
               (dolist (below-text '(nil t))
                 (dolist (generated '(nil t))
                   (let ((grid (if generated
                                   (rendition-grid columns rows (+ 60000 size))
                                   (corpus-grid columns rows 2 :single))))
                     (dotimes (i (array-total-size grid))
                       (setf (lispterm.display::cell-line-size (row-major-aref grid i)) :single))
                     (destructuring-bind (pixels picture-width picture-height) (noise-picture 40 40 size)
                       (dotimes (row 2)
                         (dotimes (column 3)
                           (setf (lispterm.display:cell-image (aref grid (1+ row) (1+ column)))
                                 (lispterm.display:make-cell-image
                                  :pixels pixels :width picture-width :height picture-height
                                  :x (* column cw) :y (* row ch) :below-text below-text)))))
                     (draw (format nil "picture below text ~A generated ~A" below-text generated)
                           grid))))))
        (lispterm.gpu:renderer-close renderer)))))

;;; Cursors in a colour of their own, and the strip outside the grid, are painted
;;; over the cells instead of by them.
(defun check-cursor-color-scenes (context)
  "Generated frames whose cursor and margins change colour, shape and place."
  (loop for (width height) in '((51 35) (89 48) (7 9))
        for frames = 0
        do (let* ((cpu (parity-display width height)) (font (lispterm.display::display-font cpu))
                  (renderer (lispterm.gpu:make-renderer
                             :context context :width width :height height
                             :cell-width (lispterm.display::font-width font)
                             :cell-height (lispterm.display::font-height font))))
             (unwind-protect
                  (let ((gpu (parity-gpu-display cpu renderer))
                        (columns (lispterm.display::display-columns cpu))
                        (rows (lispterm.display::display-rows cpu)))
                    (dotimes (seed 120)
                      (let* ((*random-state* (sb-ext:seed-random-state seed))
                             (grid (corpus-grid columns rows (floor seed 4)
                                                (nth (random 4) '(:single :double-width :double-height-top
                                                                  :double-height-bottom))))
                             (margin (random #x1000000)) (picture (noise-picture 16 32 seed)))
                        (when (zerop (random 3))
                          (setf (lispterm.display:cell-image (aref grid 0 0))
                                (lispterm.display:make-cell-image
                                 :pixels (first picture) :width 16 :height 32
                                 :below-text (zerop (random 2)))))
                        (dolist (display (list cpu gpu))
                          (let ((*random-state* (sb-ext:seed-random-state seed)))
                            (lispterm.display:paint-margins display margin)
                            (lispterm.display:draw-frame
                             display grid
                             :cursor-row (random rows) :cursor-col (random columns)
                             :cursor-visible (plusp (random 5))
                             :cursor-shape (nth (random 3) '(:block :underline :bar))
                             :cursor-color (when (plusp (random 4)) (random #x1000000))
                             :reverse-screen (zerop (random 4)) :blink-phase (zerop (random 2)))
                            (loop repeat (random 3)
                                  do (lispterm.display:set-cursor
                                      display (random rows) (random columns)
                                      :shape (nth (random 3) '(:block :underline :bar))
                                      :color (when (plusp (random 4)) (random #x1000000))))))
                        (let ((*standard-output* (make-broadcast-stream)))
                          (assert-parity cpu renderer (format nil "CURSOR-COLOR ~Dx~D seed ~D"
                                                              width height seed)))
                        (incf frames)))
                    (format t "CURSOR-COLOR ~Dx~D: ~D exact frames~%" width height frames))
               (lispterm.gpu:renderer-close renderer)))))

;;; Padding, and a default background that lets through what is behind the window.
(defun chrome-grid (columns rows seed)
  "A grid of every rendition, where many cells have default colours, and some a picture."
  (let ((grid (rendition-grid columns rows seed)) (state (sb-ext:seed-random-state seed)))
    (destructuring-bind (pixels width height) (noise-picture 40 40 seed)
      (dotimes (index (array-total-size grid) grid)
        (let ((cell (row-major-aref grid index)))
          (setf (lispterm.display:cell-bg-default-p cell) (plusp (random 3 state))
                (lispterm.display:cell-fg-default-p cell) (zerop (random 3 state)))
          (when (and (zerop (random 5 state)) (eq :single (lispterm.display::cell-line-size cell)))
            (setf (lispterm.display:cell-image cell)
                  (lispterm.display:make-cell-image :pixels pixels :width width :height height
                                                    :x (random 40 state) :y (random 40 state)
                                                    :below-text (zerop (random 2 state))))))))))

(defun check-chrome (context)
  "Generated paddings, opacities, sizes and grids, drawn alike by both renderers."
  (loop with frames = 0 with translucent = 0
        for case below 72
        for state = (sb-ext:seed-random-state (+ 130000 case))
        do (let* ((font (if (zerop (mod case 3)) (outline-test-font (+ 11 (random 9 state)))
                            (lispterm.display::load-font nil 16)))
                  (padding-x (random 20 state)) (padding-y (random 20 state))
                  (width (+ 1 (random 120 state))) (height (+ 1 (random 90 state)))
                  (options (list :font font :owner sb-thread:*current-thread*
                                 :padding-x padding-x :padding-y padding-y
                                 :center-grid (zerop (random 3 state))
                                 :alpha (if (zerop (random 4 state)) 255 (random 256 state))))
                  (cpu (apply #'lispterm.display::make-display :renderer-request :cpu options))
                  (gpu (apply #'lispterm.display::make-display :renderer-request :gpu options))
                  (renderer nil))
             (lispterm.display:resize-display cpu width height)
             (lispterm.display:resize-display gpu width height)
             (setf renderer (apply #'lispterm.gpu:make-renderer :context context
                                   :width width :height height
                                   :cell-width (lispterm.display:font-width font)
                                   :cell-height (lispterm.display:font-height font)
                                   (lispterm.display::grid-area-arguments gpu))
                   (lispterm.display::display-renderer-kind gpu) :gpu
                   (lispterm.display::display-renderer-state gpu) renderer)
             (lispterm.display::clear-gpu-window gpu)
             (unwind-protect
                  (let ((*standard-output* (make-broadcast-stream)))
                    (assert-parity cpu renderer (format nil "CHROME case ~D empty" case))
                    (dotimes (step 10)
                      ;; Another size half way, for which the renderer is told of a new area.
                      (when (= step 5)
                        (setf width (+ 1 (random 120 state)) height (+ 1 (random 90 state)))
                        (lispterm.display:resize-display cpu width height)
                        (lispterm.display:resize-display gpu width height))
                      (let* ((columns (lispterm.display:display-columns cpu))
                             (rows (lispterm.display:display-rows cpu))
                             (seed (+ 130000 (* 100 case) step))
                             (grid (chrome-grid columns rows seed)) (margin (random #x1000000 state))
                             (above (random 50 state)) (scrollbar-p (zerop (random 2 state))))
                        (dolist (display (list cpu gpu))
                          (lispterm.display:paint-margins display margin)
                          (apply #'lispterm.display:draw-frame display grid
                                 :scrollbar (when scrollbar-p (list above rows (+ above rows)))
                                 (rendition-frame-arguments columns rows seed)))
                        (when (find-if (lambda (pixel) (< (ldb (byte 8 24) pixel) 255))
                                       (assert-parity cpu renderer (format nil "CHROME case ~D step ~D" case step)))
                          (incf translucent))
                        (incf frames))))
               (lispterm.gpu:renderer-close renderer)))
        finally (assert (> translucent 300))
                (format t "CHROME ~D generated hardware frames, ~D of them translucent~%"
                        frames translucent)))

(defun gpu-offscreen-check ()
  (let ((context (lispterm.gpu:open-context)) (renderer nil) (frames 0) (pixels 0))
    (unwind-protect
         (progn
           (lispterm.gpu:require-hardware-context context)
           (check-overlapping-cell-writes context)
           (check-cell-scenes context)
           (check-picture-scenes context)
           (check-antialiased-scenes context)
           (check-cursor-color-scenes context)
           (check-chrome context)
           (check-renditions context)
           (check-scrollbar context)
           (check-bidi context)
           (check-font-changes context)
           (check-emoji context)
           (check-shaping context)
           (check-preedit context)
           (check-sized-text context)
           (check-packing-work context)
           (check-packing-capacity-recovery context)
           (dolist (rows '(60 120))
             (dolist (oraclep '(nil t))
               (let ((consed (packing-run context rows oraclep)))
                 ;; A fixed ceiling allows SBCL allocation-region noise, not grid-sized packing.
                 (assert (< consed 131072))
                 (format t "PACKING-ALLOCATION rows=~D oracle=~S draw-bytes=~D ceiling=131072~%" rows oraclep consed))))
           (dolist (dimensions '((51 35) (43 33) (8 16) (7 9) (89 48)))
             (destructuring-bind (width height) dimensions
               (let* ((cpu (parity-display width height))
                      (font (lispterm.display::display-font cpu))
                      (cw (lispterm.display::font-width font)) (ch (lispterm.display::font-height font)))
                 (if renderer
                     (lispterm.gpu:renderer-resize renderer width height cw ch)
                     (setf renderer (lispterm.gpu:make-renderer :context context :width width :height height
                                                               :cell-width cw :cell-height ch)))
                 (setf (slot-value (lispterm.gpu::renderer-atlas renderer) 'lispterm.gpu::maximum) 64)
                 (let ((gpu (parity-gpu-display cpu renderer)))
                   (dotimes (iteration 24)
                     (let* ((size (nth (mod (floor iteration 3) 4)
                                       '(:single :double-width :double-height-top :double-height-bottom)))
                            (grid (corpus-grid (lispterm.display::display-columns cpu)
                                               (lispterm.display::display-rows cpu) iteration size))
                            (arguments (list :cursor-row 0 :cursor-col (mod iteration 2)
                                             :cursor-visible (logbitp 0 iteration)
                                             :reverse-screen (logbitp 1 iteration)
                                             :blink-phase (not (logbitp 2 iteration)))))
                       (apply #'lispterm.display::draw-frame cpu grid arguments)
                       (apply #'lispterm.display::draw-frame gpu grid arguments)
                       (assert-parity cpu renderer (format nil "CORPUS ~Dx~D/~D/~A" width height iteration size))
                       (incf frames) (incf pixels (* width height))))))))
           (assert (>= (getf (lispterm.gpu:renderer-metrics renderer) :generations) 5))
           (format t "OFFSCREEN-CORPUS ~D hardware frames / ~D exact pixels~%" frames pixels)
           t)
      (when renderer (lispterm.gpu:renderer-close renderer))
      (lispterm.gpu:close-context context))))

(register-check "gpu-offscreen" #'gpu-offscreen-check)
