(in-package #:nerimux/terminal/actions)

(defun graphics-cell-size (screen)
  "The width and height of a cell in pixels; those of the default font while no
   window shows SCREEN."
  (let ((width (screen-cell-pixel-width screen))
        (height (screen-cell-pixel-height screen)))
    (if (or (zerop width) (zerop height))
        (values 8 16)
        (values width height))))

(defstruct (graphics-layout (:conc-name layout-))
  "Where a placement's pixels come from and go.  The source rectangle of the image
   is drawn WIDTH by HEIGHT pixels large, OFFSET-X and OFFSET-Y pixels from the top
   left corner of an area of COLUMNS by ROWS cells."
  source-x source-y source-width source-height
  offset-x offset-y width height columns rows)

(defun %source-rectangle (keys image)
  "The part of IMAGE that KEYS select, as left, top, width and height."
  (let* ((left (graphics-key keys #\x))
         (top (graphics-key keys #\y))
         (width (- (graphics-image-width image) left))
         (height (- (graphics-image-height image) top)))
    (unless (and (plusp width) (plusp height))
      (graphics-fail "EINVAL" "the source rectangle lies outside the image"))
    (flet ((limit (key available)
             (let ((asked (graphics-key keys key)))
               (if (zerop asked) available (min asked available)))))
      (values left top (limit #\w width) (limit #\h height)))))

(defun lay-out-graphics (screen keys image)
  "Work out the layout KEYS ask for.  A picture given both a width and a height in
   cells keeps its proportions, centred in them."
  (multiple-value-bind (cell-width cell-height) (graphics-cell-size screen)
    (multiple-value-bind (left top source-width source-height)
        (%source-rectangle keys image)
      (let* ((offset-x (min (graphics-key keys #\X) (1- cell-width)))
             (offset-y (min (graphics-key keys #\Y) (1- cell-height)))
             (columns (graphics-key keys #\c))
             (rows (graphics-key keys #\r))
             (box-width (- (* columns cell-width) offset-x))
             (box-height (- (* rows cell-height) offset-y))
             (width source-width)
             (height source-height))
        (flet ((fit-width ()
                 (setf width box-width
                       height (max 1 (round (* source-height box-width) source-width))))
               (fit-height ()
                 (setf height box-height
                       width (max 1 (round (* source-width box-height) source-height)))))
          (cond ((and (plusp columns) (plusp rows))
                 (if (> (* source-width box-height) (* source-height box-width))
                     (fit-width)
                     (fit-height))
                 (incf offset-x (floor (- box-width width) 2))
                 (incf offset-y (floor (- box-height height) 2)))
                ((plusp columns) (fit-width))
                ((plusp rows) (fit-height))))
        (when (> (max width height box-width box-height) +maximum-image-dimension+)
          (graphics-fail "EINVAL" "the picture would be more than ~D pixels wide or high"
                         +maximum-image-dimension+))
        (make-graphics-layout
         :source-x left :source-y top
         :source-width source-width :source-height source-height
         :offset-x offset-x :offset-y offset-y :width width :height height
         :columns (if (plusp columns) columns (ceiling (+ offset-x width) cell-width))
         :rows (if (plusp rows) rows (ceiling (+ offset-y height) cell-height)))))))

(defun %sample-positions (origin source-size size stride)
  "For each of SIZE pixels, the index of the nearest of SOURCE-SIZE pixels that
   start at ORIGIN, STRIDE octets apart."
  (let ((positions (make-array size :element-type 'fixnum)))
    (dotimes (index size positions)
      (setf (aref positions index)
            (* stride (+ origin (floor (* (1+ (* 2 index)) source-size) (* 2 size))))))))

(defun %drawn-pixels (image layout)
  "The pixels LAYOUT draws: those of IMAGE itself, or a cropped and scaled copy."
  (let ((width (layout-width layout))
        (height (layout-height layout))
        (source (graphics-image-pixels image)))
    (declare (type rgba-pixels source) (type (integer 0 10000) width height))
    (if (and (= width (graphics-image-width image) (layout-source-width layout))
             (= height (graphics-image-height image) (layout-source-height layout)))
        source
        (let ((pixels (make-array (* 4 width height) :element-type '(unsigned-byte 8)))
              (columns (%sample-positions (layout-source-x layout)
                                          (layout-source-width layout) width 4))
              (rows (%sample-positions (layout-source-y layout)
                                       (layout-source-height layout) height
                                       (* 4 (graphics-image-width image))))
              (target 0))
          (declare (type (simple-array fixnum (*)) columns rows) (type fixnum target))
          (loop for row across rows
                do (loop for column across columns
                         for start of-type fixnum = (+ row column)
                         do (macrolet ((copy (channel)
                                         `(setf (aref pixels (+ target ,channel))
                                                (aref source (+ start ,channel)))))
                              (copy 0) (copy 1) (copy 2) (copy 3))
                            (incf target 4)))
          pixels))))

(defun %show-placement-row (screen placement layout column row)
  "Give the cells of the cursor line, from COLUMN to the right margin or the edge,
   their slices of the placement's cell row ROW."
  (multiple-value-bind (cell-width cell-height) (graphics-cell-size screen)
    (loop with line = (screen-cursor-y screen)
          for index below (layout-columns layout)
          for x from column to (rightmost-column screen)
          do (let ((cell (copy-cell (screen-cell screen x line))))
               (setf (cell-image cell)
                     (make-image-slice
                      :placement placement
                      :x (- (* index cell-width) (layout-offset-x layout))
                      :y (- (* row cell-height) (layout-offset-y layout)))
                     (screen-cell screen x line) cell)))))

(defun %show-placement (screen placement layout ending)
  "Show PLACEMENT from the cursor position on.  With an ENDING of :STAY the cursor
   does not move and the rows beyond the last line are not shown.  Otherwise the
   screen scrolls as for line feeds and the cursor ends in the first column of the
   picture, on its last line for :LAST-LINE and below that for :NEXT-LINE."
  (let ((column (screen-cursor-x screen))
        (line (screen-cursor-y screen))
        (last-line (1- (screen-height screen)))
        (rows (layout-rows layout)))
    (dotimes (row rows)
      (%show-placement-row screen placement layout column row)
      (cond ((eq ending :stay)
             (when (= (screen-cursor-y screen) last-line) (return))
             (incf (screen-cursor-y screen)))
            ((or (and (eq ending :last-line) (= row (1- rows)))
                 (if (= (screen-cursor-y screen) (screen-scroll-bottom screen))
                     (not (column-in-margins-p screen))
                     (= (screen-cursor-y screen) last-line)))
             (return))
            (t (cursor-lf screen))))
    (when (eq ending :stay)
      (setf (screen-cursor-y screen) line))
    (setf (screen-dirty-p screen) t)))

(defun move-cursor-right-of-picture (screen column layout)
  "Put the cursor right of a picture that starts in COLUMN, or in the last column."
  (set-cursor screen (min (rightmost-column screen) (+ column (layout-columns layout)))
              (screen-cursor-y screen)))

(defun check-placement-keys (keys)
  "Refuse the ways of placing an image that are not supported."
  (when (plusp (graphics-key keys #\U))
    (graphics-fail "EINVAL" "Unicode placeholders are not supported"))
  (when (or (plusp (graphics-key keys #\P)) (plusp (graphics-key keys #\Q)))
    (graphics-fail "EINVAL" "relative placements are not supported")))

(defun add-graphics-placement (screen image layout ending &key (id 0) (z 0))
  "Show IMAGE at the cursor as LAYOUT says; ENDING is where that leaves the cursor."
  (make-graphics-room screen (* 4 (layout-width layout) (layout-height layout)) image)
  (let ((store (screen-graphics screen))
        (placement (make-graphics-placement
                    :image image :id id :z z :below-text-p (minusp z)
                    :width (layout-width layout) :height (layout-height layout)
                    :pixels (%drawn-pixels image layout))))
    (%show-placement screen placement layout ending)
    (push placement (graphics-store-placements store))
    (when (> (length (graphics-store-placements store)) (graphics-store-prune-at store))
      (prune-graphics screen))))

(defun place-graphics-image (screen keys image)
  "Show IMAGE at the cursor as KEYS say.  A placement with the same nonzero id of
   the same image is replaced."
  (check-placement-keys keys)
  (let* ((id (if (zerop (graphics-image-id image)) 0 (graphics-key keys #\p)))
         (layout (lay-out-graphics screen keys image))
         (column (screen-cursor-x screen))
         (stay-p (= 1 (graphics-key keys #\C)))
         (replaced (and (plusp id)
                        (find id (image-placements screen image)
                              :key #'graphics-placement-id))))
    (when replaced
      (remove-graphics-placement screen replaced))
    (add-graphics-placement screen image layout (if stay-p :stay :next-line)
                            :id id :z (graphics-key keys #\z))
    (unless stay-p
      (move-cursor-right-of-picture screen column layout))))
