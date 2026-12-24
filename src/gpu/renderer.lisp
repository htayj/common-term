(in-package #:lispterm.gpu)

(defstruct (place (:constructor make-place (id column row left top right bottom)))
  "Where a retained cell is: the column and row it was written at and the rectangle of
the cells' area it still covers. INDEX is its record in the retained pack."
  id column row left top right bottom cell index name)

(defun place-position (place)
  "The list that names PLACE in the tables of the picture layer."
  (or (place-name place)
      (setf (place-name place)
            (list (place-column place) (place-row place) (place-left place) (place-top place)
                  (place-right place) (place-bottom place)))))

(defun place-rectangle (place)
  (list (place-left place) (place-top place) (place-right place) (place-bottom place)))

(defstruct (retained-cell (:conc-name cell-))
  "A cell as it was written. FIELDS are the fields of its record after the column, the
row and the glyph slot. CLIPPED is true of what is left of a cell partly written over."
  place fields key mask foreground background bold underline hidden span line-size cursor
  strike overline underline-color picture clipped)

(defclass gpu-renderer ()
  ((context :initarg :context :reader renderer-context)
   (width :accessor renderer-width) (height :accessor renderer-height)
   (cw :accessor renderer-cw) (ch :accessor renderer-ch)
   ;; The part of the target that holds the cells. Cells and pictures count from its top
   ;; left corner, and remainders, readback and copies from that of the target.
   (left :accessor renderer-left) (top :accessor renderer-top)
   (area-width :accessor renderer-area-width) (area-height :accessor renderer-area-height)
   (atlas :accessor renderer-atlas) (atlas-columns :accessor renderer-atlas-columns)
   (atlas-capacity :initform 0 :accessor renderer-atlas-capacity)
   ;; The places that hold a cell, by their numbers.
   (cells :initform (make-hash-table) :reader renderer-cells)
   (place-count :initform 0 :accessor renderer-place-count)
   ;; Tiles of the size of a cell, each with the list of the places that touch it.
   (cell-index :initform (make-hash-table) :reader renderer-cell-index)
   (remainders :initform (make-hash-table :test 'equal) :reader renderer-remainders)
   (program :initform 0 :accessor renderer-program)
   (texture :initform 0 :accessor renderer-texture)
   (target :initform 0 :accessor renderer-target)
   (fbo :initform 0 :accessor renderer-fbo)
   (vao :initform 0 :accessor renderer-vao)
   (vbo :initform 0 :accessor renderer-vbo)
   (pending-textures :initform nil :accessor renderer-pending-textures)
   ;; OCTETS is the instance buffer content the GPU acknowledged, NIL while no
   ;; allocation is acknowledged. OCTETS-UNKNOWN has one bit per record, set
   ;; while an upload of that record was started and not confirmed: the buffer
   ;; may then hold either version, so the record is uploaded whatever it equals.
   (octets :initform nil :accessor renderer-octets)
   (octets-unknown :initform nil :accessor renderer-octets-unknown)
   (dirty :initform t :accessor renderer-dirty)
   (closed :initform nil :accessor renderer-closed)
   (process-checked :initform nil :accessor renderer-process-checked)
   ;; Incremental packing state, meaningful only while PACK-VALID. It is adopted
   ;; after a full pack and both its uploads succeed, and dropped by any write
   ;; that changes the cell layout. STAGED holds the wanted records; OCTETS keeps
   ;; meaning the bytes the GPU buffer acknowledged.
   (pack-valid :initform nil :accessor renderer-pack-valid)
   (pack-positions :initform nil :accessor renderer-pack-positions)
   ;; The number of a place -> its record, as the INDEX of the place says too.
   (pack-index :initform (make-hash-table) :reader renderer-pack-index)
   (pack-staged :initform nil :accessor renderer-pack-staged)
   (pack-runs :initform nil :accessor renderer-pack-runs)
   (pack-epoch :initform nil :accessor renderer-pack-epoch)
   ;; Record index -> place of cells rewritten in place since the last pack.
   (pack-changed :initform (make-hash-table) :reader renderer-pack-changed)
   ;; Record indices whose staged bytes await an acknowledged upload.
   (pack-dirty :initform (make-hash-table) :reader renderer-pack-dirty)
   (pictures :initform (make-instance 'picture-layer) :reader renderer-pictures)
   (metrics :initform (make-hash-table) :reader renderer-counters)))

(defun renderer-owner (r)
  (assert-context-owner (renderer-context r))
  (when (renderer-closed r) (error "Renderer is closed")))
(defun renderer-identity (r)
  "RENDERER-OWNER for an operation that calls no driver, so that the context need not be
made current for it."
  (let ((context (renderer-context r)))
    (cond ((not (typep context 'graphics-context)) (assert-context-owner context))
          ;; The process is asked for once between two draws, the thread every time.
          ((and (renderer-process-checked r) (eq (context-thread context) sb-thread:*current-thread*)))
          (t (check-context-identity context)
             (setf (renderer-process-checked r) t)))
    (when (and (typep context 'graphics-context) (context-closed-p context))
      (error 'gpu-ownership-error :operation 'assert-context-owner
                                  :detail "GPU context is closed")))
  (when (renderer-closed r) (error "Renderer is closed")))
(defun renderer-count (r name &optional (amount 1))
  (incf (gethash name (renderer-counters r) 0) amount))

(defvar *renderer-force-full-pack* nil
  "Test control: when true, RENDERER-DRAW takes the full pack for every dirty frame.")

(defun renderer-invalidate-pack (r)
  "Make the next dirty draw run the full pack."
  (setf (renderer-pack-valid r) nil)
  (clrhash (renderer-pack-changed r))
  (clrhash (renderer-pack-dirty r)))

(defun renderer-reset-pack (r)
  (renderer-invalidate-pack r)
  (clrhash (renderer-pack-index r))
  (setf (renderer-pack-positions r) nil (renderer-pack-staged r) nil
        (renderer-pack-runs r) nil (renderer-pack-epoch r) nil))

(defun renderer-name (generator)
  (cffi:with-foreign-object (p :unsigned-int)
    (gl-check 'before-allocate-renderer-name)
    (setf (cffi:mem-ref p :unsigned-int) 0)
    (funcall generator 1 p)
    (gl-check 'allocate-renderer-name)
    (cffi:mem-ref p :unsigned-int)))
(defun renderer-delete-name (deleter name)
  (unless (zerop name)
    ;; A stale error is not evidence about the deletion. Refuse before touching
    ;; ownership, then check the result while the caller still owns the name.
    (gl-check 'before-renderer-delete)
    (cffi:with-foreign-object (p :unsigned-int)
      (setf (cffi:mem-ref p :unsigned-int) name)
      (funcall deleter 1 p)
      (gl-check 'renderer-delete))))
(defun renderer-color (color)
  "Clear to COLOR, which has its transparency in the highest octet."
  (gl-clear-color (/ (ldb (byte 8 16) color) 255.0)
                  (/ (ldb (byte 8 8) color) 255.0)
                  (/ (ldb (byte 8 0) color) 255.0)
                  (/ (- 255 (ldb (byte 8 24) color)) 255.0)))
(defun renderer-scissor (r left top right bottom)
  "Draw only inside a rectangle of the cells' part of the target."
  (gl-scissor (+ (renderer-left r) left) (- (renderer-height r) (renderer-top r) bottom)
              (- right left) (- bottom top)))
(defun renderer-place-cells (r location)
  "Tell the current program, whose uniforms LOCATION finds, where the cells are."
  (let ((bottom (- (renderer-height r) (renderer-top r) (renderer-area-height r))))
    (gl-viewport (renderer-left r) bottom (renderer-area-width r) (renderer-area-height r))
    (gl-uniform-2i (funcall location "u_origin") (renderer-left r) bottom)
    (gl-uniform-2i (funcall location "u_target_size") (renderer-area-width r) (renderer-area-height r))
    (gl-uniform-2i (funcall location "u_cell_size") (renderer-cw r) (renderer-ch r))))

(defgeneric renderer-close (renderer))
(defmethod renderer-close :around ((r gpu-renderer))
  ;; Keep partial-construction ownership reachable while handling a cleanup error.
  (loop
    (restart-case (return (call-next-method))
      (retry-renderer-close () :report "Retry releasing the retained renderer objects."))))
(defmethod renderer-close ((r gpu-renderer))
  (sb-sys:without-interrupts
    (unless (renderer-closed r)
      (renderer-owner r)
      (picture-layer-release (renderer-pictures r) :program-too t)
      ;; Check and release each owned name atomically with respect to Lisp
      ;; interruption. Failed deletions retain their handle for a cleanup retry.
      (macrolet ((release (accessor function)
                   `(progn (renderer-delete-name #',function (,accessor r))
                           (setf (,accessor r) 0))))
        (release renderer-vbo gl-delete-buffers)
        (release renderer-vao gl-delete-vertex-arrays)
        (release renderer-fbo gl-delete-framebuffers)
        (release renderer-target gl-delete-textures)
        (release renderer-texture gl-delete-textures))
      (dolist (texture (copy-list (renderer-pending-textures r)))
        (renderer-delete-name #'gl-delete-textures texture)
        (setf (renderer-pending-textures r) (remove texture (renderer-pending-textures r))))
      (unless (zerop (renderer-program r))
        (gl-check 'before-renderer-delete-program)
        (gl-delete-program (renderer-program r))
        (gl-check 'renderer-delete-program)
        (setf (renderer-program r) 0))
      (setf (renderer-closed r) t)))
  t)

(define-condition renderer-construction-cleanup-error (error)
  ((renderer :initarg :renderer :reader construction-error-renderer)
   (cause :initarg :cause :reader construction-error-cause)
   (cleanup-error :initarg :cleanup-error :reader construction-error-cleanup-error))
  (:report (lambda (condition stream)
             (format stream "Renderer construction failed (~A); cleanup failed (~A). Retained renderer requires owner-thread close."
                     (construction-error-cause condition)
                     (construction-error-cleanup-error condition)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(renderer-construction-cleanup-error construction-error-renderer
            construction-error-cause construction-error-cleanup-error)))

(defgeneric renderer-resize (renderer width height cell-width cell-height
                             &key left top area-width area-height))
(defmethod renderer-resize ((r gpu-renderer) width height cell-width cell-height
                            &key (left 0) (top 0) (area-width (- width left))
                              (area-height (- height top)))
  (renderer-owner r)
  (sb-sys:without-interrupts
    (gl-check 'before-renderer-resize)
    (let* ((limit (gl-integer #x0D33))
           (viewport (gl-integers #x0D3A 2)))
      (dolist (v (list width height cell-width cell-height))
        (model-positive-integer v :dimension (min limit (expt 2 24))))
      (model-positive-integer area-width :area-width)
      (model-positive-integer area-height :area-height)
      (instance-unsigned left (- width area-width) :left)
      (instance-unsigned top (- height area-height) :top)
      (unless (and (<= width (first viewport)) (<= height (second viewport))
                   (<= (* width height 4) #x7fffffff)
                   (<= (* (max 1 (floor width cell-width))
                          (max 1 (floor height cell-height))) 1048576)
                   (<= (* 4 (max width cell-width)) (expt 2 24))
                   (<= (* 4 (max height cell-height)) (expt 2 24)))
        (error "Renderer dimensions exceed device or exact shader arithmetic bounds"))
      ;; Prepare Lisp storage before committing the GL target replacement too.
      (let* ((columns (min 64 (floor limit cell-width)))
             (atlas (make-atlas :tile-width cell-width :tile-height cell-height :capacity 1
                                :max-capacity (min 65536 (* columns (floor limit cell-height)))))
             (texture (renderer-name #'gl-gen-textures)) (success nil))
        ;; Retain provisional ownership if rollback deletion itself fails.
        (push texture (renderer-pending-textures r))
        (unwind-protect
             (progn
               (gl-bind-texture #x0DE1 texture)
               (gl-tex-parameter-i #x0DE1 #x2801 #x2600)
               (gl-tex-parameter-i #x0DE1 #x2800 #x2600)
               (gl-tex-image-2d #x0DE1 0 #x8058 width height 0 #x1908 #x1401 (cffi:null-pointer))
               (gl-bind-framebuffer #x8D40 (renderer-fbo r))
               (gl-framebuffer-texture-2d #x8D40 #x8CE0 #x0DE1 texture 0)
               (gl-check 'renderer-resize)
               (unless (= (gl-check-framebuffer-status #x8D40) #x8CD5)
                 (unavailable 'renderer-resize "Incomplete renderer framebuffer"))
               (renderer-delete-name #'gl-delete-textures (renderer-target r))
               (setf (renderer-target r) texture success t
                     (renderer-pending-textures r) (remove texture (renderer-pending-textures r))))
          (unless success
            (gl-bind-framebuffer #x8D40 (renderer-fbo r))
            (gl-framebuffer-texture-2d #x8D40 #x8CE0 #x0DE1 (renderer-target r) 0)
            (gl-check 'renderer-resize-rollback)
            (renderer-delete-name #'gl-delete-textures texture)
            (setf (renderer-pending-textures r) (remove texture (renderer-pending-textures r)))))
        (setf (renderer-width r) width (renderer-height r) height
              (renderer-left r) left (renderer-top r) top
              (renderer-area-width r) area-width (renderer-area-height r) area-height
              (renderer-cw r) cell-width (renderer-ch r) cell-height
              (renderer-atlas-columns r) columns (renderer-atlas r) atlas
              (renderer-atlas-capacity r) 0
              (renderer-octets r) nil (renderer-octets-unknown r) nil (renderer-dirty r) t)
        (clrhash (renderer-cells r)) (clrhash (renderer-cell-index r))
        (clrhash (renderer-remainders r))
        (picture-layer-reset (renderer-pictures r))
        (renderer-reset-pack r)
        (renderer-count r :generations))))
  r)

(defun make-renderer (&key context width height cell-width cell-height owner
                        (left 0) (top 0) (area-width (- width left)) (area-height (- height top)))
  "Expose partial ownership through OWNER before allocating any GL objects. The keywords
of RENDERER-RESIZE say which part of the target holds the cells.
If cleanup fails, the signaled condition also retains the renderer for explicit retry."
  (assert-context-owner context)
  (sb-sys:without-interrupts
    (let ((r (make-instance 'gpu-renderer :context context)) (success nil) (cause nil))
      (when owner (funcall owner r))
      (unwind-protect
           (handler-bind ((error (lambda (condition) (setf cause condition))))
             (setf (renderer-program r)
                   (link-gl-program (emit-shader (shader-form :vertex))
                                    (emit-shader (shader-form :fragment)))
                   (renderer-fbo r) (renderer-name #'gl-gen-framebuffers)
                   (renderer-texture r) (renderer-name #'gl-gen-textures)
                   (renderer-vao r) (renderer-name #'gl-gen-vertex-arrays)
                   (renderer-vbo r) (renderer-name #'gl-gen-buffers))
             (renderer-resize r width height cell-width cell-height :left left :top top
                                                                    :area-width area-width
                                                                    :area-height area-height)
             (setf success t)
             r)
        (unless success
          (handler-case (renderer-close r)
            (error (cleanup)
              (error 'renderer-construction-cleanup-error :renderer r
                     :cause (or cause "nonlocal construction exit") :cleanup-error cleanup))))))))

(defun renderer-subtract-remainders (r left top right bottom)
  "Keep only old background-strip pixels outside a newly overwritten rectangle."
  (let ((remove nil) (pieces nil))
    (maphash (lambda (rectangle color)
               (destructuring-bind (x y width height) rectangle
                 (let ((ix (max x left)) (iy (max y top))
                       (ir (min (+ x width) right)) (ib (min (+ y height) bottom)))
                   (when (and (< ix ir) (< iy ib))
                     (push rectangle remove)
                     (flet ((piece (px py pw ph)
                              (when (and (plusp pw) (plusp ph))
                                (push (cons (list px py pw ph) color) pieces))))
                       (piece x y width (- iy y))
                       (piece x ib width (- (+ y height) ib))
                       (piece x iy (- ix x) (- ib iy))
                       (piece ir iy (- (+ x width) ir) (- ib iy)))))))
             (renderer-remainders r))
    (dolist (rectangle remove) (remhash rectangle (renderer-remainders r)))
    (dolist (piece pieces) (setf (gethash (car piece) (renderer-remainders r)) (cdr piece)))))

(defun renderer-rectangle-buckets (r rectangle function)
  "Visit fixed-size spatial tiles touched by a nonempty half-open rectangle."
  (destructuring-bind (left top right bottom) rectangle
    (when (and (< left right) (< top bottom))
      (loop for y from (floor top (renderer-ch r)) below (ceiling bottom (renderer-ch r))
            do (loop for x from (floor left (renderer-cw r)) below (ceiling right (renderer-cw r))
                     do (funcall function (logior x (ash y 24))))))))

(defun renderer-index-place (r place &optional remove-p)
  (let ((index (renderer-cell-index r)))
    (renderer-rectangle-buckets
     r (place-rectangle place)
     (lambda (tile)
       (let ((bucket (gethash tile index)))
         (if remove-p
             (let ((rest (delete place bucket :test #'eq)))
               (if rest (setf (gethash tile index) rest) (remhash tile index)))
             (setf (gethash tile index) (cons place bucket))))))))

(defun renderer-add-place (r place cell)
  "Retain CELL at PLACE."
  (setf (place-cell place) cell (cell-place cell) place
        (gethash (place-id place) (renderer-cells r)) place)
  (picture-layer-note-cell (renderer-pictures r) place cell)
  (renderer-index-place r place))

(defun renderer-remove-place (r place)
  (renderer-index-place r place t)
  (remhash (place-id place) (renderer-cells r))
  (picture-layer-forget-cell (renderer-pictures r) place)
  (setf (place-cell place) nil))

(defun renderer-new-place (r column row left top right bottom)
  (make-place (incf (renderer-place-count r)) column row left top right bottom))

(defun renderer-subtract-cells (r left top right bottom)
  "Subtract coverage from nearby retained fragments without scanning the frame.
Return the removed places and the places of the clipped pieces created."
  (let ((candidates nil) (remove nil) (pieces nil))
    (renderer-rectangle-buckets
     r (list left top right bottom)
     (lambda (tile)
       (dolist (place (gethash tile (renderer-cell-index r)))
         (renderer-count r :cell-index-visits)
         (pushnew place candidates :test #'eq))))
    (dolist (place candidates)
      (renderer-count r :cell-intersection-tests)
      (let* ((cell (place-cell place))
             (x (place-left place)) (y (place-top place))
             (end-x (place-right place)) (end-y (place-bottom place))
             (ix (max x left)) (iy (max y top))
             (ir (min end-x right)) (ib (min end-y bottom)))
        (when (and (< ix ir) (< iy ib))
          (push place remove)
          (flet ((piece (px py pr pb)
                   (when (and (< px pr) (< py pb))
                     (let ((copy (copy-retained-cell cell)))
                       (setf (cell-clipped copy) t)
                       (push (cons (renderer-new-place r (place-column place) (place-row place)
                                                       px py pr pb)
                                   copy)
                             pieces)))))
            (piece x y end-x iy) (piece x ib end-x end-y)
            (piece x iy ix ib) (piece ir iy end-x ib)))))
    (dolist (place remove) (renderer-remove-place r place))
    (dolist (piece pieces) (renderer-add-place r (car piece) (cdr piece)))
    (values remove (mapcar #'car pieces))))

(defun renderer-place-at (r column row left top right bottom)
  "The place of exactly these coordinates that holds a cell, and whether it is the only
place in the tile of its top left corner."
  (let ((bucket (gethash (logior (floor left (renderer-cw r)) (ash (floor top (renderer-ch r)) 24))
                         (renderer-cell-index r))))
    (dolist (place bucket)
      (when (and (= (place-left place) left) (= (place-top place) top)
                 (= (place-right place) right) (= (place-bottom place) bottom)
                 (= (place-column place) column) (= (place-row place) row))
        (return (values place (null (rest bucket))))))))

(defun renderer-alone-in-tile-p (r place alone-p)
  "Whether the cell at PLACE is whole and covers exactly one tile of the index, of which
ALONE-P says that it holds no other, so that a cell written there touches no other."
  (let ((cw (renderer-cw r)) (ch (renderer-ch r))
        (left (place-left place)) (top (place-top place)))
    (and alone-p (not (cell-clipped (place-cell place)))
         (= (- (place-right place) left) cw) (= (- (place-bottom place) top) ch)
         (zerop (mod left cw)) (zerop (mod top ch)))))

(defun place-before-p (a b)
  "The order of the records: by row, by column, then by rectangle."
  (macrolet ((by (&rest readers)
               (if (null readers) nil
                   `(let ((x (,(first readers) a)) (y (,(first readers) b)))
                      (or (< x y) (and (= x y) (by ,@(rest readers))))))))
    (by place-row place-column place-left place-top place-right place-bottom)))

(defun renderer-positions (r)
  ;; Shared ordering for the packed records and the optional scissor draws.
  (renderer-count r :position-sorts)
  (sort (loop for place being the hash-values of (renderer-cells r) collect place)
        #'place-before-p))

(defun renderer-note-write (r place preserved)
  "Track an in-place cell rewrite for the next incremental pack, or drop the pack."
  (when (renderer-pack-valid r)
    (let ((index (and preserved (place-index place))))
      (if index
          (setf (gethash index (renderer-pack-changed r)) place)
          (renderer-invalidate-pack r)))))

(defgeneric renderer-write-cell (renderer column row &key glyph-key mask foreground background
                                                         bold underline hidden span line-size cursor picture
                                                         strike overline underline-color))
(defmethod renderer-write-cell ((r gpu-renderer) column row
                                &key glyph-key mask (foreground 0) (background 0)
                                  bold underline hidden (span 1) (line-size :single) cursor picture
                                  strike overline underline-color)
  (renderer-identity r)
  (let* ((scale (if (eq line-size :single) 1 2))
         (columns (max 1 (floor (renderer-area-width r) (renderer-cw r))))
         (rows (max 1 (floor (renderer-area-height r) (renderer-ch r))))
         (key (snapshot-glyph-key glyph-key))
         ;; Reuse the record validator without accepting huge or unvalidated fields. What
         ;; it gives after the column, row and slot is the same wherever the cell is.
         (fields (progn
                   (instance-unsigned column (1- (max 1 (floor columns scale))) :column)
                   (instance-unsigned row (1- rows) :row)
                   (cdddr (instance-record-fields
                           1 1 #x100000000 0 0 :foreground foreground :background background
                           :bold bold :underline underline :hidden hidden :span span
                           :line-size line-size :cursor cursor :strike strike :overline overline
                           :underline-color underline-color)))))
    (checked-mask (renderer-atlas r) mask)
    (checked-picture picture)
    ;; Subtract new cell coverage from retained background strips. Pixels outside
    ;; the logical grid keep their previous remainder color, exactly as the CPU.
    (renderer-subtract-remainders
     r (+ (renderer-left r) (* column (renderer-cw r) scale))
     (+ (renderer-top r) (* row (renderer-ch r)))
     (+ (renderer-left r)
        (min (renderer-area-width r) (* (renderer-cw r) scale (max 1 (floor columns scale)))
             (* (+ column span) (renderer-cw r) scale)))
     (+ (renderer-top r) (* (1+ row) (renderer-ch r))))
    (let* ((left (* column (renderer-cw r) scale))
           (top (* row (renderer-ch r)))
           (right (min (renderer-area-width r)
                       (* (renderer-cw r) scale (max 1 (floor columns scale)))
                       (* (+ column span) (renderer-cw r) scale)))
           (bottom (* (1+ row) (renderer-ch r)))
           (cell (make-retained-cell
                  :fields fields :key key :mask (copy-seq mask)
                  :foreground foreground :background background
                  :bold bold :underline underline :hidden hidden :span span :line-size line-size
                  :cursor cursor :strike strike :overline overline
                  :underline-color underline-color :picture picture))
           (place nil) (preserved nil))
      ;; The packed layout survives only a write replacing exactly one whole cell
      ;; at its own position. A clipped fragment can share that key, so the old
      ;; cell must be unclipped. Everything else, including a non-local exit from
      ;; the mutation, drops the retained pack.
      (unwind-protect
           (multiple-value-bind (old alone-p) (renderer-place-at r column row left top right bottom)
             (if (and old (renderer-alone-in-tile-p r old alone-p))
                 ;; Subtracting the cell would find and remove OLD's alone. Replace it where
                 ;; it is.
                 (progn
                   (renderer-count r :cell-index-visits)
                   (renderer-count r :cell-intersection-tests)
                   (picture-layer-forget-cell (renderer-pictures r) old)
                   (setf (place-cell old) cell (cell-place cell) old place old)
                   (picture-layer-note-cell (renderer-pictures r) old cell)
                   (setf preserved t))
                 (let ((whole-p (and old (not (cell-clipped (place-cell old))))))
                   (multiple-value-bind (removed pieces)
                       (renderer-subtract-cells r left top right bottom)
                     ;; The place that was written over keeps its record.
                     (setf place (or old (renderer-new-place r column row left top right bottom)))
                     (renderer-add-place r place cell)
                     (setf preserved (and whole-p (null pieces) (null (rest removed))
                                          (eq (first removed) old)))))))
        (if place
            (renderer-note-write r place preserved)
            (renderer-invalidate-pack r))))
    (setf (renderer-dirty r) t))
  r)

(defgeneric renderer-write-remainder (renderer x y width height background))
(defmethod renderer-write-remainder ((r gpu-renderer) x y width height background)
  (renderer-owner r)
  (dolist (v (list x y width height)) (instance-unsigned v (expt 2 24) :rectangle))
  (instance-unsigned background #xffffffff :background)
  (unless (and (<= (+ x width) (renderer-width r)) (<= (+ y height) (renderer-height r)))
    (error "Remainder outside framebuffer"))
  (renderer-subtract-remainders r x y (+ x width) (+ y height))
  (setf (gethash (list x y width height) (renderer-remainders r)) background
        (renderer-dirty r) t)
  r)

(defun renderer-upload-atlas (r)
  (let* ((atlas (renderer-atlas r)) (capacity (atlas-capacity atlas))
         (columns (renderer-atlas-columns r)) (cw (renderer-cw r)) (ch (renderer-ch r)))
    (gl-active-texture #x84C0)
    (gl-bind-texture #x0DE1 (renderer-texture r))
    (gl-pixel-store-i #x0CF5 1)
    (unless (= capacity (renderer-atlas-capacity r))
      (gl-tex-parameter-i #x0DE1 #x2801 #x2600)
      (gl-tex-parameter-i #x0DE1 #x2800 #x2600)
      (gl-tex-parameter-i #x0DE1 #x813C 0)
      (gl-tex-parameter-i #x0DE1 #x813D 0)
      (gl-tex-image-2d #x0DE1 0 #x8229 (* columns cw) (* (ceiling capacity columns) ch)
                       0 #x1903 #x1401 (cffi:null-pointer))
      (gl-check 'atlas-storage)
      (setf (renderer-atlas-capacity r) capacity)
      (renderer-count r :atlas-allocations))
    (dolist (upload (atlas-pending-uploads atlas))
      (let ((mask (getf upload :mask)) (slot (getf upload :slot)) (epoch (getf upload :epoch)))
        (unless (atlas-reference-valid-p atlas slot epoch (getf upload :key))
          (error "Stale atlas upload"))
        (cffi:with-pointer-to-vector-data (p mask)
          (gl-tex-sub-image-2d #x0DE1 0 (* (mod slot columns) cw) (* (floor slot columns) ch)
                               cw ch #x1903 #x1401 p))
        (gl-check 'atlas-upload)
        (renderer-count r :glyph-uploads) (renderer-count r :glyph-bytes (length mask))
        (atlas-acknowledge-upload atlas slot epoch)))))

(defun renderer-pack-instances (r)
  "Full pack: declare, ensure and encode every cell. The fallback for each frame
the incremental pack cannot prove safe, and its oracle. Return the packed
records and their sorted positions."
  (let* ((positions (renderer-positions r))
         (atlas (renderer-atlas r))
         (columns (max 1 (floor (renderer-area-width r) (renderer-cw r))))
         (rows (max 1 (floor (renderer-area-height r) (renderer-ch r))))
         (buffer (make-instance-buffer :columns columns :rows rows :slot-limit (atlas-max-capacity atlas)))
         (packed (make-array (* 32 (length positions)) :element-type '(unsigned-byte 8))))
    (atlas-begin-frame atlas (mapcar (lambda (p) (cell-key (place-cell p))) positions))
    ;; Complete every ensure before using an epoch or acknowledging any uploads.
    (dolist (p positions)
      (let ((cell (place-cell p)))
        (atlas-ensure-glyph atlas (cell-key cell) (cell-mask cell))))
    (loop for p in positions for index from 0
          for cell = (place-cell p)
          do (multiple-value-bind (slot epoch) (atlas-ensure-glyph atlas (cell-key cell) (cell-mask cell))
               (unless (atlas-reference-valid-p atlas slot epoch (cell-key cell)) (error "Stale instance"))
               (instance-buffer-write
                buffer (place-column p) (place-row p) :slot slot
                :foreground (cell-foreground cell) :background (cell-background cell)
                :bold (cell-bold cell) :underline (cell-underline cell) :hidden (cell-hidden cell)
                :span (cell-span cell) :line-size (cell-line-size cell) :cursor (cell-cursor cell)
                :strike (cell-strike cell) :overline (cell-overline cell)
                :underline-color (cell-underline-color cell))
               (let ((offset (* 32 (+ (place-column p) (* columns (place-row p))))))
                 (replace packed (instance-buffer-octets buffer) :start1 (* index 32)
                          :start2 offset :end2 (+ offset 32)))))
    (renderer-count r :atlas-resolutions (* 2 (length positions)))
    (renderer-count r :records-encoded (length positions))
    (values packed positions)))

(defun renderer-draw-runs (r positions)
  "Split sorted POSITIONS into (first-record count scissor-rectangle) runs.
Only a clipped fragment has a rectangle, and a run of its own. Return NIL when
nothing is clipped: the frame is one unscissored instanced draw."
  (flet ((clipped-p (place) (cell-clipped (place-cell place))))
    (when (some #'clipped-p positions)
      (loop with remaining = positions with index = 0
            while remaining
            collect (let* ((clipped (clipped-p (first remaining)))
                           (n (if clipped 1
                                  (loop for p in remaining until (clipped-p p) count t))))
                      (prog1 (list index n (and clipped (place-rectangle (first remaining))))
                        (incf index n)
                        (setf remaining (nthcdr n remaining))))))))

(defun renderer-retain-pack (r packed positions)
  "Adopt a full pack once its atlas and instance uploads have both succeeded."
  (let ((index (renderer-pack-index r)) (staged (renderer-pack-staged r)))
    (clrhash index)
    (loop for p in positions for i from 0
          do (setf (gethash (place-id p) index) i (place-index p) i))
    (clrhash (renderer-pack-changed r))
    (clrhash (renderer-pack-dirty r))
    (setf (renderer-pack-positions r) positions
          (renderer-pack-staged r) (if (and staged (= (length staged) (length packed)))
                                       (replace staged packed)
                                       (copy-seq packed))
          (renderer-pack-runs r) (renderer-draw-runs r positions)
          (renderer-pack-epoch r) (atlas-epoch (renderer-atlas r))
          (renderer-pack-valid r) t)))

(defun renderer-stage-record (r index place columns rows)
  "Resolve and re-encode one rewritten cell. Return NIL when its glyph needs the
full frame's eviction or growth."
  (let ((cell (place-cell place)) (atlas (renderer-atlas r)))
    (when cell
      (renderer-count r :atlas-resolutions)
      (multiple-value-bind (slot epoch)
          (atlas-resolve-settled-glyph atlas (cell-key cell) (cell-mask cell))
        (when slot
          (unless (atlas-reference-valid-p atlas slot epoch (cell-key cell)) (error "Stale instance"))
          (renderer-count r :records-encoded)
          ;; The record INSTANCE-ENCODE-RECORD makes of the cell, whose other fields were
          ;; validated and encoded when it was written.
          (let ((column (place-column place)) (row (place-row place)))
            (instance-unsigned column (1- columns) :column)
            (instance-unsigned row (1- rows) :row)
            (instance-unsigned slot (1- (atlas-max-capacity atlas)) :slot)
            (when (instance-store-record (renderer-pack-staged r) (* index 32)
                                         (list* column row slot (cell-fields cell)))
              (setf (gethash index (renderer-pack-dirty r)) t)))
          t)))))

(defun renderer-pack-incremental (r)
  "Re-encode only the cells rewritten in place since the retained pack.
Return true when the staged records describe the current cells. Return NIL with
the retained pack dropped when this draw must run the full pack: no valid pack,
a moved atlas epoch, or a glyph needing eviction or growth. Errors drop the
pack too and propagate."
  (let ((atlas (renderer-atlas r)) (staged (renderer-pack-staged r))
        (octets (renderer-octets r)) (changed (renderer-pack-changed r)) (current nil))
    (unwind-protect
         (when (and (renderer-pack-valid r) (not *renderer-force-full-pack*)
                    (eql (renderer-pack-epoch r) (atlas-epoch atlas))
                    staged octets (= (length staged) (length octets)))
           (let ((columns (max 1 (floor (renderer-area-width r) (renderer-cw r))))
                 (rows (max 1 (floor (renderer-area-height r) (renderer-ch r)))))
             ;; Ascending record order fills free atlas slots as the full pack would.
             (setf current
                   (loop for index in (sort (loop for index being the hash-keys of changed
                                                  collect index) #'<)
                         always (renderer-stage-record r index (gethash index changed) columns rows))))
           (when current
             (clrhash changed)
             (renderer-count r :incremental-packs)))
      (unless current (renderer-invalidate-pack r)))
    current))

(defun renderer-record-stale-p (r source offset)
  "True unless the GPU buffer is known to hold SOURCE's record at byte OFFSET."
  (or (= 1 (sbit (renderer-octets-unknown r) (floor offset 32)))
      (mismatch (renderer-octets r) source :start1 offset :end1 (+ offset 32)
                                           :start2 offset :end2 (+ offset 32))))

(defun renderer-upload-range (r source start end)
  "Upload bytes START to END of SOURCE into the bound instance buffer and
acknowledge them. The records are unknown from before the GL call until its
check passed, so every failure and non-local exit leaves them to be uploaded
again."
  (let ((unknown (renderer-octets-unknown r))
        (first (floor start 32)) (last (floor end 32)))
    (fill unknown 1 :start first :end last)
    (cffi:with-pointer-to-vector-data (p source)
      (gl-buffer-sub-data #x8892 start (- end start) (cffi:inc-pointer p start)))
    (gl-check 'instance-upload)
    (replace (renderer-octets r) source :start1 start :end1 end :start2 start)
    (fill unknown 0 :start first :end last)
    (renderer-count r :instance-upload-calls)
    (renderer-count r :instance-bytes (- end start))))

(defun renderer-upload-instances (r packed)
  "Make the GPU instance buffer hold PACKED: allocate on the first upload or a
length change, else upload the stale records as merged ranges, acknowledging
each range once its own check passed."
  (let ((old (renderer-octets r)))
    (gl-bind-buffer #x8892 (renderer-vbo r))
    (cond ((or (null old) (/= (length old) (length packed)))
           ;; Allocate the unknown bits while the old snapshot still stands.
           (let ((unknown (make-array (floor (length packed) 32)
                                      :element-type 'bit :initial-element 0)))
             ;; A failed allocation leaves the buffer's size and content unknown.
             ;; With no snapshot the retry allocates again, whatever its length.
             (setf (renderer-octets r) nil (renderer-octets-unknown r) nil)
             (if (plusp (length packed))
                 (cffi:with-pointer-to-vector-data (p packed)
                   (gl-buffer-data #x8892 (length packed) p #x88E8))
                 (gl-buffer-data #x8892 0 (cffi:null-pointer) #x88E8))
             (gl-check 'instance-allocation)
             ;; The octets are the snapshot. Publish them last, so an exit
             ;; between the two writes leaves no snapshot.
             (setf (renderer-octets-unknown r) unknown
                   (renderer-octets r) packed))
           (renderer-count r :instance-upload-calls)
           (renderer-count r :instance-bytes (length packed)))
          (t
           (renderer-count r :records-compared (floor (length packed) 32))
           (loop with start = nil for offset from 0 to (length packed) by 32
                 for stale = (and (< offset (length packed))
                                  (renderer-record-stale-p r packed offset))
                 do (cond (stale (unless start (setf start offset)))
                          (start (renderer-upload-range r packed start offset)
                                 (setf start nil))))))))

(defun renderer-upload-staged (r)
  "Upload the stale dirty staged records as merged ranges. A failure keeps the
dirty set, so the next draw retries every range the GPU buffer did not
acknowledge."
  (let ((staged (renderer-pack-staged r)) (dirty (renderer-pack-dirty r)) (ranges nil))
    (gl-bind-buffer #x8892 (renderer-vbo r))
    (dolist (index (sort (loop for index being the hash-keys of dirty collect index) #'<))
      (let ((offset (* index 32)))
        (renderer-count r :records-compared)
        (when (renderer-record-stale-p r staged offset)
          (if (and ranges (= (cdr (first ranges)) offset))
              (setf (cdr (first ranges)) (+ offset 32))
              (push (cons offset (+ offset 32)) ranges)))))
    (loop for (start . end) in (nreverse ranges)
          do (renderer-upload-range r staged start end))
    (clrhash dirty)))

(defgeneric renderer-draw (renderer))
(defmethod renderer-draw ((r gpu-renderer))
  (renderer-owner r)
  (setf (renderer-process-checked r) nil)
  (when (renderer-dirty r)
    (let ((start (get-internal-real-time)))
      (if (renderer-pack-incremental r)
          (progn (renderer-upload-atlas r)
                 (gl-bind-vertex-array (renderer-vao r))
                 (renderer-upload-staged r))
          ;; The full pack serves every frame the incremental pack declined.
          ;; Retain it only once both uploads succeeded.
          (multiple-value-bind (packed positions) (renderer-pack-instances r)
            (renderer-count r :full-packs)
            (renderer-upload-atlas r)
            (gl-bind-vertex-array (renderer-vao r))
            (renderer-upload-instances r packed)
            (renderer-retain-pack r packed positions)))
      (dotimes (attribute 2)
        (gl-enable-vertex-attrib-array attribute)
        (gl-vertex-attrib-i-pointer attribute 4 #x1405 32 (cffi:make-pointer (* attribute 16)))
        (gl-vertex-attrib-divisor attribute 1))
      (gl-bind-framebuffer #x8D40 (renderer-fbo r))
      (dolist (cap '(#x0BD0 #x0BE2 #x0C11 #x0B71 #x0B44)) (gl-disable cap))
      ;; RGBA8 is linear, not an sRGB attachment; ES3 has no desktop sRGB enable.
      (renderer-color #x000000) (gl-clear #x4000)
      (gl-use-program (renderer-program r))
      (flet ((location (name) (let ((v (gl-get-uniform-location (renderer-program r) name)))
                               (when (< v 0) (error "Missing production uniform ~A" name)) v)))
        (renderer-place-cells r #'location)
        (gl-uniform-1i (location "u_atlas_columns") (renderer-atlas-columns r))
        (gl-uniform-1i (location "u_atlas") 0))
      (let ((count (floor (length (renderer-pack-staged r)) 32))
            (runs (renderer-pack-runs r)))
        (flet ((draw (n)
                 (gl-draw-arrays-instanced #x0004 0 6 n)
                 (gl-check 'renderer-draw)
                 (renderer-count r :draw-calls) (renderer-count r :instances n)))
          (if runs
              ;; Only clipped fragments need separate scissor draws. Keep runs
              ;; of ordinary cells instanced even in a partially clipped frame.
              (loop for (index n rectangle) in runs
                    do (if rectangle
                           (destructuring-bind (x y right bottom) rectangle
                             (gl-enable #x0C11)
                             (renderer-scissor r x y right bottom))
                           (gl-disable #x0C11))
                       (dotimes (attribute 2)
                         (gl-vertex-attrib-i-pointer attribute 4 #x1405 32
                                                    (cffi:make-pointer (+ (* index 32) (* attribute 16)))))
                       (draw n))
              (when (plusp count) (draw count)))))
      (picture-layer-draw r (renderer-pictures r))
      (gl-enable #x0C11)
      (maphash (lambda (rectangle color)
                 (destructuring-bind (x y width height) rectangle
                   (gl-scissor x (- (renderer-height r) y height) width height)
                   (renderer-color color) (gl-clear #x4000)
                   (renderer-count r :remainder-clears))) (renderer-remainders r))
      (gl-disable #x0C11)
      (gl-check 'renderer-frame)
      (renderer-count r :frames)
      (renderer-count r :submission-ticks (- (get-internal-real-time) start))
      (setf (renderer-dirty r) nil)))
  r)

(defgeneric renderer-metrics (renderer))
(defmethod renderer-metrics ((r gpu-renderer))
  (append (list :renderer :gpu :driver (context-info (renderer-context r))
                :atlas-epoch (atlas-epoch (renderer-atlas r))
                :ticks-per-second internal-time-units-per-second)
          (loop for k being the hash-keys of (renderer-counters r)
                using (hash-value v) append (list k v))))
