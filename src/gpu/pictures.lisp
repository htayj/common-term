;;;; Pictures placed in cells.  A pass of its own redraws the cells that show one, so
;;;; frames without pictures run nothing from this file.
(in-package #:lispterm.gpu)

(defconstant +picture-stride+ 48
  "A cell record followed by the tile of each half of the cell, plus one, 0 for no
tile; whether the picture lies below the text; and an unused word.")
(defconstant +picture-below-text+ 1)

(defun picture-channel-form (color shift)
  `(:cast :int (:bit-and (:shift-right ,color (:uint ,shift)) (:uint 255))))

(defun picture-blend-form (color shift)
  "The channel of COLOR that starts at bit SHIFT, under the same channel of :TEXEL."
  (let ((source `(:/ (:cast :int (:+ (:* (:swizzle :texel ,(ecase shift (16 :x) (8 :y) (0 :z)))
                                         (:float 510))
                                     (:float 1)))
                     2))
        (under (picture-channel-form color shift)))
    `(:/ (:+ (:+ (:* ,source :alpha) (:* ,under (:- 255 :alpha))) 127) 255)))

(defun picture-over-form (color below-text)
  "Blend the cell's tile of a picture over COLOR, if the picture lies below the
text or not as BELOW-TEXT says."
  `(:if (:and (:>= :picture 0)
              (,(if below-text :/= :=) (:swizzle :v-picture :z) (:uint 0)))
        ((:let :vec4 :texel
           (:texel-fetch :u-pictures
                         (:ivec2 (:+ (:* (:% :picture :u-picture-columns) :cw)
                                     (:- :gx (:* :side :cw)))
                                 (:+ (:* (:/ :picture :u-picture-columns) :ch) :gy))
                         0))
         (:let :int :alpha
           (:/ (:cast :int (:+ (:* (:swizzle :texel :w) (:float 510)) (:float 1))) 2))
         (:let :int :red ,(picture-blend-form color 16))
         (:let :int :green ,(picture-blend-form color 8))
         (:let :int :blue ,(picture-blend-form color 0))
         ;; What shows through is covered as if by a channel that is 0 in the picture.
         (:let :int :clear (:/ (:+ (:* ,(picture-channel-form color 24) (:- 255 :alpha)) 127) 255))
         (:set ,color (:+ (:cast :uint (:+ (:+ (:* :red 65536) (:* :green 256)) :blue))
                          (:* (:cast :uint :clear) (:uint 16777216)))))))

(defun picture-shader-form (stage)
  "The cell program of STAGE, extended to blend the cell's tile of a picture into it:
under the ink of the text when the picture lies below it, and over everything otherwise."
  (destructuring-bind (shader kind &rest body) (shader-form stage)
    (let ((declarations (butlast body)) (statements (rest (first (last body)))))
      (ecase stage
        (:vertex
         `(,shader ,kind ,@declarations
           (:input :uvec4 :a-picture 2)
           (:output :uvec4 :v-picture 3 :flat)
           (:main ,@statements (:set :v-picture :a-picture))))
        (:fragment
         (let ((blend (position :rgb statements :key #'third)))
           `(,shader ,kind ,@declarations
             (:uniform :int :u-picture-columns)
             (:uniform :sampler2d :u-pictures)
             (:input :uvec4 :v-picture 3 :flat)
             (:main
              ,@(subseq statements 0 blend)
              (:let :int :side (:choose (:< :gx :cw) 0 1))
              (:let :int :picture (:- (:cast :int (:choose (:= :side 0) (:swizzle :v-picture :x)
                                                            (:swizzle :v-picture :y)))
                                      1))
              ,(picture-over-form :under t)
              ,(nth blend statements)
              ,(picture-over-form :rgb nil)
              ,@(subseq statements (1+ blend))))))))))

(defun checked-picture (picture)
  "PICTURE is NIL or (PIXELS WIDTH HEIGHT X Y BELOW-TEXT): octets of red, green, blue
and alpha, and the pixel of the picture at the top left corner of the cell."
  (when picture
    (destructuring-bind (pixels width height x y below-text) picture
      (declare (ignore below-text))
      (unless (and (typep pixels '(simple-array (unsigned-byte 8) (*)))
                   (typep width '(integer 0)) (typep height '(integer 0))
                   (integerp x) (integerp y)
                   (= (length pixels) (* 4 width height)))
        (error "Invalid picture of ~S by ~S pixels at ~S,~S" width height x y))))
  picture)

(defstruct (picture-tile (:constructor make-picture-tile (picture x)))
  "One cell-sized part of PICTURE, whose pixel at X lies in the first column."
  picture x slot (pending-p t))

(defclass picture-layer ()
  (;; Cells of the renderer that show a picture, by position.
   (cells :initform (make-hash-table :test 'equal) :reader picture-layer-cells)
   ;; True when every record must be made again.
   (stale :initform nil :accessor picture-layer-stale)
   ;; Position -> the cell that was there at the last draw, or NIL, for each position
   ;; that a picture came to, left or stayed at since.
   (touched :initform (make-hash-table :test 'equal) :reader picture-layer-touched)
   ;; Pixels -> table from (x y width height) to the tile, for the tiles cells show.
   (tiles :initform (make-hash-table :test 'eq) :accessor picture-layer-tiles)
   (columns :initform 0 :accessor picture-layer-columns)
   (capacity :initform 0 :accessor picture-layer-capacity)
   (records :initform nil :accessor picture-layer-records)
   (record-index :initform (make-hash-table :test 'equal) :reader picture-layer-record-index)
   (runs :initform nil :accessor picture-layer-runs)
   (program :initform 0 :accessor picture-layer-program)
   (texture :initform 0 :accessor picture-layer-texture)
   (vao :initform 0 :accessor picture-layer-vao)
   (vbo :initform 0 :accessor picture-layer-vbo)))

(defun picture-layer-touch (layer position)
  (let ((touched (picture-layer-touched layer)))
    (unless (nth-value 1 (gethash position touched))
      (setf (gethash position touched) (gethash position (picture-layer-cells layer))))))

(defun picture-layer-note-cell (layer place cell)
  (when (cell-picture cell)
    (let ((position (place-position place)))
      (picture-layer-touch layer position)
      (setf (gethash position (picture-layer-cells layer)) cell))))

(defun picture-layer-forget-cell (layer place)
  (unless (zerop (hash-table-count (picture-layer-cells layer)))
    (let ((position (place-position place)))
      (when (gethash position (picture-layer-cells layer))
        (picture-layer-touch layer position)
        (remhash position (picture-layer-cells layer))))))

(defun picture-layer-same-slices-p (layer)
  "True when every touched cell shows the part of a picture it showed at the last draw."
  (loop for position being the hash-keys of (picture-layer-touched layer) using (hash-value old)
        for new = (gethash position (picture-layer-cells layer))
        always (and old new (not (cell-clipped old)) (not (cell-clipped new))
                    (every #'eql (cell-picture old) (cell-picture new)))))

(defun picture-layer-reset (layer)
  "Forget every cell and tile.  The next draw reuses or releases the texture."
  (clrhash (picture-layer-cells layer))
  (clrhash (picture-layer-touched layer))
  (clrhash (picture-layer-record-index layer))
  (setf (picture-layer-tiles layer) (make-hash-table :test 'eq)
        (picture-layer-capacity layer) 0
        (picture-layer-records layer) nil (picture-layer-runs layer) nil
        (picture-layer-stale layer) t))

(defun picture-layer-release (layer &key program-too)
  "Delete the GL objects that hold pictures, each forgotten once its deletion succeeded."
  (macrolet ((release (accessor deleter)
               `(progn (renderer-delete-name #',deleter (,accessor layer))
                       (setf (,accessor layer) 0))))
    (release picture-layer-vbo gl-delete-buffers)
    (release picture-layer-vao gl-delete-vertex-arrays)
    (release picture-layer-texture gl-delete-textures))
  (when (and program-too (plusp (picture-layer-program layer)))
    (gl-check 'before-picture-delete-program)
    (gl-delete-program (picture-layer-program layer))
    (gl-check 'picture-delete-program)
    (setf (picture-layer-program layer) 0)))

(defun picture-layer-allocate (layer)
  (when (zerop (picture-layer-program layer))
    (setf (picture-layer-program layer)
          (link-gl-program (emit-shader (picture-shader-form :vertex))
                           (emit-shader (picture-shader-form :fragment)))))
  (macrolet ((allocate (accessor generator)
               `(when (zerop (,accessor layer))
                  (setf (,accessor layer) (renderer-name #',generator)))))
    (allocate picture-layer-vbo gl-gen-buffers)
    (allocate picture-layer-vao gl-gen-vertex-arrays)
    (allocate picture-layer-texture gl-gen-textures)))

(defun picture-cell-tiles (column cell cell-width find-tile)
  "The tile of each half of CELL.  A half outside the rectangle CELL still covers has none,
so the tiles of a frame never outnumber its cells."
  (let ((left (place-left (cell-place cell))) (right (place-right (cell-place cell))))
    (loop with picture = (cell-picture cell)
          for side below 2
          with drawn-width = (if (eq (cell-line-size cell) :single) cell-width (* 2 cell-width))
          for start = (* (+ column side) drawn-width)
          collect (when (and (< side (cell-span cell)) (< start right)
                             (< left (+ start drawn-width)))
                    (funcall find-tile picture (+ (fourth picture) (* side cell-width)))))))

(defun picture-layer-assign (layer positions cell-width limit)
  "Keep the tiles that the cells at POSITIONS show, forget the others and give each new
tile a slot.  Return the pairs of tiles in the order of POSITIONS."
  (let ((old (picture-layer-tiles layer)) (tiles (make-hash-table :test 'eq))
        (all nil) (count 0))
    (flet ((find-tile (picture x)
             (destructuring-bind (pixels width height left y below-text) picture
               (declare (ignore left below-text))
               (let* ((key (list x y width height))
                      (index (or (gethash pixels tiles)
                                 (setf (gethash pixels tiles) (make-hash-table :test 'equal)))))
                 (or (gethash key index)
                     (let* ((before (gethash pixels old))
                            (tile (or (and before (gethash key before))
                                      (make-picture-tile picture x))))
                       (incf count)
                       (push tile all)
                       (setf (gethash key index) tile)))))))
      (let ((pairs (loop for position in positions
                         collect (picture-cell-tiles (first position)
                                                     (gethash position (picture-layer-cells layer))
                                                     cell-width #'find-tile))))
        (when (> count limit) (error "~D picture tiles exceed the ~D cells" count limit))
        (when (> count (picture-layer-capacity layer))
          (setf (picture-layer-capacity layer) 0)
          (dolist (tile all) (setf (picture-tile-slot tile) nil (picture-tile-pending-p tile) t)))
        (let ((used (make-array (max count (picture-layer-capacity layer))
                                :element-type 'bit :initial-element 0))
              (next 0))
          (dolist (tile all)
            (when (picture-tile-slot tile) (setf (sbit used (picture-tile-slot tile)) 1)))
          (dolist (tile (nreverse all))
            (unless (picture-tile-slot tile)
              (setf next (position 0 used :start next)
                    (sbit used next) 1
                    (picture-tile-slot tile) next))))
        (setf (picture-layer-tiles layer) tiles)
        (values pairs count)))))

(defun picture-tile-octets (tile cell-width cell-height)
  "The pixels of TILE, transparent where it reaches outside its picture."
  (destructuring-bind (pixels width height left y below-text) (picture-tile-picture tile)
    (declare (ignore left below-text) (type (simple-array (unsigned-byte 8) (*)) pixels))
    (let* ((x (picture-tile-x tile))
           (octets (make-array (* 4 cell-width cell-height) :element-type '(unsigned-byte 8)
                                                            :initial-element 0))
           (first (max 0 (- x))) (end (min cell-width (- width x))))
      (when (< first end)
        (loop for row from (max 0 (- y)) below (min cell-height (- height y))
              for source = (* 4 (+ x first (* width (+ y row))))
              do (replace octets pixels :start1 (* 4 (+ first (* row cell-width)))
                                        :start2 source :end2 (+ source (* 4 (- end first))))))
      octets)))

(defun picture-layer-upload-tiles (r layer count limit)
  (let ((cw (renderer-cw r)) (ch (renderer-ch r)))
    (gl-active-texture #x84C0)
    (gl-bind-texture #x0DE1 (picture-layer-texture layer))
    (gl-pixel-store-i #x0CF5 1)
    (when (zerop (picture-layer-capacity layer))
      ;; As many tiles to a row as the frame has cells: no larger than the frame.
      (let* ((columns (max 1 (floor (renderer-area-width r) cw)))
             (rows (ceiling (min limit (* 2 count)) columns)))
        (loop for (name value) in '((#x2801 #x2600) (#x2800 #x2600) (#x813C 0) (#x813D 0))
              do (gl-tex-parameter-i #x0DE1 name value))
        (gl-tex-image-2d #x0DE1 0 #x8058 (* columns cw) (* rows ch)
                         0 #x1908 #x1401 (cffi:null-pointer))
        (gl-check 'picture-storage)
        (setf (picture-layer-columns layer) columns
              (picture-layer-capacity layer) (* columns rows))
        (renderer-count r :picture-allocations)))
    (loop with columns = (picture-layer-columns layer)
          for index being the hash-values of (picture-layer-tiles layer)
          do (loop for tile being the hash-values of index
                   when (picture-tile-pending-p tile)
                     do (let ((octets (picture-tile-octets tile cw ch)))
                          (multiple-value-bind (row column) (floor (picture-tile-slot tile) columns)
                            (cffi:with-pointer-to-vector-data (p octets)
                              (gl-tex-sub-image-2d #x0DE1 0 (* column cw) (* row ch) cw ch
                                                   #x1908 #x1401 p)))
                          (gl-check 'picture-upload)
                          (setf (picture-tile-pending-p tile) nil)
                          (renderer-count r :picture-tile-uploads))))))

(defun picture-layer-copy-record (r layer position records)
  "Put the packed record of the cell at POSITION into its picture record.  The glyph slot in
it stays right until the cell is written again: the atlas never evicts or moves a glyph
that a cell shows.  Return the record's offset."
  (let ((offset (* +picture-stride+ (gethash position (picture-layer-record-index layer))))
        (source (* +instance-stride+
                   (place-index (cell-place (gethash position (picture-layer-cells layer)))))))
    (replace records (renderer-pack-staged r) :start1 offset
                     :start2 source :end2 (+ source +instance-stride+))
    offset))

(defun picture-layer-encode (r layer positions pairs)
  (let ((records (make-array (* +picture-stride+ (length positions))
                             :element-type '(unsigned-byte 8) :initial-element 0))
        (index (picture-layer-record-index layer)))
    (clrhash index)
    (loop for position in positions for (first second) in pairs for i from 0
          for picture = (cell-picture (gethash position (picture-layer-cells layer)))
          do (setf (gethash position index) i)
             (loop for value in (list (if first (1+ (picture-tile-slot first)) 0)
                                      (if second (1+ (picture-tile-slot second)) 0)
                                      (if (sixth picture) +picture-below-text+ 0))
                   for field from (+ (picture-layer-copy-record r layer position records)
                                     +instance-stride+)
                     by 4
                   do (instance-put-u32 records field value)))
    records))

(defun picture-layer-upload-records (layer)
  (let ((records (picture-layer-records layer)))
    (gl-bind-buffer #x8892 (picture-layer-vbo layer))
    (cffi:with-pointer-to-vector-data (p records)
      (gl-buffer-data #x8892 (length records) p #x88E8))
    (gl-check 'picture-instances)))

(defun picture-layer-rebuild (r layer)
  "Make every tile and record again from the cells."
  (picture-layer-allocate layer)
  (let* ((cells (picture-layer-cells layer))
         (clipped-p (lambda (position) (cell-clipped (gethash position cells))))
         (all (loop for position being the hash-keys of cells collect position))
         (whole (remove-if clipped-p all)) (clipped (remove-if-not clipped-p all))
         (positions (append whole clipped))
         (limit (* (max 1 (floor (renderer-area-width r) (renderer-cw r)))
                   (max 1 (floor (renderer-area-height r) (renderer-ch r))))))
    (multiple-value-bind (pairs count) (picture-layer-assign layer positions (renderer-cw r) limit)
      (picture-layer-upload-tiles r layer count limit)
      (setf (picture-layer-records layer) (picture-layer-encode r layer positions pairs)
            (picture-layer-runs layer)
            (append (when whole (list (list 0 (length whole) nil)))
                    (loop for position in clipped for index from (length whole)
                          collect (list index 1 (place-rectangle
                                                 (cell-place (gethash position cells)))))))
      (picture-layer-upload-records layer)
      (renderer-count r :picture-rebuilds))))

(defun picture-layer-refresh (r layer)
  "Renew the records of the touched cells, whose tiles have not changed."
  (let* ((records (picture-layer-records layer))
         (offsets (loop for position being the hash-keys of (picture-layer-touched layer)
                        collect (picture-layer-copy-record r layer position records))))
    (gl-bind-buffer #x8892 (picture-layer-vbo layer))
    (dolist (offset offsets)
      (cffi:with-pointer-to-vector-data (p records)
        (gl-buffer-sub-data #x8892 offset +instance-stride+ (cffi:inc-pointer p offset))))
    (gl-check 'picture-instances)
    (renderer-count r :picture-records-refreshed (length offsets))))

(defun picture-layer-prepare (r layer)
  "Bring tiles and records up to date with the cells.  What is out of date stays marked until
all of it succeeded, and a tile until its own upload did, so a failed draw retries."
  (let ((touched (picture-layer-touched layer)))
    (when (or (picture-layer-stale layer) (plusp (hash-table-count touched)))
      (cond ((and (not (picture-layer-stale layer)) (picture-layer-same-slices-p layer))
             (picture-layer-refresh r layer))
            (t (setf (picture-layer-stale layer) t)
               (picture-layer-rebuild r layer)))
      (setf (picture-layer-stale layer) nil)
      (clrhash touched))))

(defun picture-layer-draw (r layer)
  "Draw the cells that show a picture again, picture included, over the finished cells."
  (cond
    ((zerop (hash-table-count (picture-layer-cells layer)))
     (when (or (picture-layer-stale layer) (plusp (hash-table-count (picture-layer-touched layer))))
       (picture-layer-reset layer)
       (picture-layer-release layer)
       (setf (picture-layer-stale layer) nil)))
    (t
     (picture-layer-prepare r layer)
     (gl-bind-vertex-array (picture-layer-vao layer))
     (gl-bind-buffer #x8892 (picture-layer-vbo layer))
     (dotimes (attribute 3)
       (gl-enable-vertex-attrib-array attribute)
       (gl-vertex-attrib-divisor attribute 1))
     (let ((program (picture-layer-program layer)))
       (gl-use-program program)
       (flet ((location (name)
                (let ((v (gl-get-uniform-location program name)))
                  (when (< v 0) (error "Missing picture uniform ~A" name))
                  v)))
         (renderer-place-cells r #'location)
         (gl-uniform-1i (location "u_atlas_columns") (renderer-atlas-columns r))
         (gl-uniform-1i (location "u_atlas") 0)
         (gl-uniform-1i (location "u_picture_columns") (picture-layer-columns layer))
         (gl-uniform-1i (location "u_pictures") 1)))
     (gl-active-texture #x84C1)
     (gl-bind-texture #x0DE1 (picture-layer-texture layer))
     (gl-active-texture #x84C0)
     (gl-bind-texture #x0DE1 (renderer-texture r))
     (loop for (index count rectangle) in (picture-layer-runs layer)
           do (if rectangle
                  (destructuring-bind (x y right bottom) rectangle
                    (gl-enable #x0C11)
                    (renderer-scissor r x y right bottom))
                  (gl-disable #x0C11))
              (dotimes (attribute 3)
                (gl-vertex-attrib-i-pointer attribute 4 #x1405 +picture-stride+
                                            (cffi:make-pointer (+ (* index +picture-stride+)
                                                                  (* attribute 16)))))
              (gl-draw-arrays-instanced #x0004 0 6 count)
              (gl-check 'picture-draw)
              (renderer-count r :picture-draw-calls)
              (renderer-count r :picture-instances count))
     (gl-disable #x0C11))))

(defun renderer-picture-octets (r)
  "Octets of texture storage that pictures occupy now."
  (* 4 (renderer-cw r) (renderer-ch r) (picture-layer-capacity (renderer-pictures r))))

(export '(picture-shader-form renderer-picture-octets))
