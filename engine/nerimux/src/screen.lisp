(in-package #:nerimux/terminal/types)

(defun %make-blank-cells (cell-count)
  "Allocate a simple vector of CELL-COUNT blank cells.

Each call to BLANK-CELL allocates a fresh struct; MAKE-ARRAY
:initial-element cannot be used because mutations would then be shared by all
positions."
  (make-array cell-count
              :initial-contents
              (loop repeat cell-count
                    collect (blank-cell))))

(defun make-screen (width height &key profile)
  "Create a blank WIDTH by HEIGHT screen with the standalone defaults.
PROFILE is as for MAKE-PROFILE's BASE; NIL is the default profile."
  (%make-screen-with-colors width height :profile profile))

(defun %make-screen-with-colors (width height &key (foreground +osc-default-fg+)
                                                (background +osc-default-bg+) palette
                                                profile)
  "Create a blank WIDTH x HEIGHT screen with cursor at origin.

PROFILE names a terminal profile or is one; the screen keeps its own copy, so
later changes to either do not reach the other.

The mutex is allocated here, rather than in the data definition, so loading
the declarative screen state has no side effects. PALETTE is a vector of up to
256 RGB entries, with NIL entries falling back to the stock palette. The parser is
wired after all packages have loaded."
  (check-type foreground (unsigned-byte 24))
  (check-type background (unsigned-byte 24))
  (check-type palette (or null vector))
  (assert (<= (length palette) 256))
  (let ((screen
         (%make-screen :width
                       width
                       :height
                       height
                       :base-foreground foreground
                       :base-background background
                       :base-palette (when palette
                                       (map 'simple-vector
                                            (lambda (rgb)
                                              (check-type rgb (or null (unsigned-byte 24)))
                                              rgb)
                                            palette))
                       :osc-default-fg foreground
                       :osc-default-bg background
                       :cells
                       (%make-blank-cells (* width height))
                       :scroll-bottom
                       (1- height)
                       :lock
                       (make-lock :name "screen")
                       :profile (make-profile (or profile :default)))))
    (reset-profile-state screen)
    (setf (screen-parser screen) (lambda (s byte)
                                   (nerimux/terminal/parser:ground-state s byte)))
    screen))

(defun %make-blank-rows (width height)
  "The rows of a blank grid."
  (let ((rows (make-array height)))
    (dotimes (row height rows)
      (setf (svref rows row) (%make-blank-cells width)))))

(declaim (inline %row-index screen-row (setf screen-row)))

(defun %row-index (screen row)
  "The index in SCREEN-ROWS of ROW.  For a row that is not on the screen it lies
   outside that vector."
  (declare (type screen screen) (type fixnum row))
  (let ((height (length (screen-rows screen))))
    (if (< -1 row height)
        (let ((index (+ row (screen-row-base screen))))
          (if (>= index height) (- index height) index))
        row)))

(defun screen-row (screen row)
  "The vector that holds the cells of ROW.  It stays that row's while the row is on
   the screen, wherever scrolling moves it."
  (declare (type screen screen) (type fixnum row))
  (the simple-vector (svref (screen-rows screen) (%row-index screen row))))

(defun (setf screen-row) (cells screen row)
  (declare (type screen screen) (type fixnum row) (type simple-vector cells))
  (setf (svref (screen-rows screen) (%row-index screen row)) cells))

(defun screen-cells (screen)
  "The cells of the grid in a new vector, row after row from the top of the screen."
  (let* ((width (screen-width screen))
         (height (length (screen-rows screen)))
         (cells (make-array (* width height))))
    (dotimes (row height cells)
      (replace cells (screen-row screen row) :start1 (* row width)))))

(defun (setf screen-cells) (cells screen)
  "Make CELLS, row after row at the present size, the grid."
  (setf (screen-row-base screen) 0
        (screen-rows screen) (%split-cells cells (screen-width screen) (screen-height screen)))
  cells)

(defun rotate-rows (screen count)
  "Make the row COUNT rows below the top the top row, or the one above it with a
   negative COUNT.  The rows that leave at one end come back at the other."
  (declare (type screen screen) (type fixnum count))
  (setf (screen-row-base screen)
        (mod (+ (screen-row-base screen) count) (length (screen-rows screen)))))

(declaim (inline screen-cell))

(defun screen-cell (screen x y)
  "Return the cell at column X, row Y."
  (declare (type screen screen) (type fixnum x y))
  (svref (screen-row screen y) x))

(defun (setf screen-cell) (cell screen x y)
  "Store CELL at column X, row Y in SCREEN's grid.

Dirty-marking is the responsibility of the action layer; this setter is a
pure grid accessor."
  (declare (type screen screen) (type fixnum x y))
  (setf (svref (screen-row screen y) x) cell))

;;; The scrollback as lists, newest line first, for callers that want all of it.

(defun screen-scrollback (screen)
  "The cells of every line of the scrollback, newest first, in a new list."
  (let ((lines '()))
    (do-history (cells (screen-history screen))
      (push cells lines))
    (nreverse lines)))

(defun screen-scrollback-wrapped (screen)
  (let ((flags '()))
    (do-history (cells (screen-history screen) :wrapped-p wrapped-p)
      (push wrapped-p flags))
    (nreverse flags)))

(defun screen-scrollback-sizes (screen)
  (let ((sizes '()))
    (do-history (cells (screen-history screen) :size size)
      (push size sizes))
    (nreverse sizes)))

(defun (setf screen-scrollback) (lines screen)
  "Make LINES, newest first, the scrollback.  The sizes and wrap flags stay with
   the ages they had."
  (let* ((history (screen-history screen))
         (count (length lines))
         (sizes (make-array count :initial-element nil))
         (wrapped (make-array count :initial-element nil)))
    (replace sizes (screen-scrollback-sizes screen))
    (replace wrapped (screen-scrollback-wrapped screen))
    (history-clear history)
    (loop for cells in (reverse lines)
          for age downfrom (1- count)
          do (history-push history cells (aref sizes age) (aref wrapped age))))
  lines)

(defun (setf screen-scrollback-wrapped) (flags screen)
  (let ((history (screen-history screen)))
    (dotimes (age (history-count history))
      (setf (history-wrapped-p history age) (pop flags))))
  flags)

(defun (setf screen-scrollback-sizes) (sizes screen)
  (let ((history (screen-history screen)))
    (dotimes (age (history-count history))
      (setf (history-size history age) (pop sizes))))
  sizes)

(defun screen-prompt-marks (screen)
  "The numbers of the lines OSC 133 marked as the start of a prompt and that the
   scrollback still holds."
  (let ((first (screen-history-trimmed screen)))
    (setf (screen-kept-prompt-marks screen)
          (delete-if (lambda (mark) (< mark first)) (screen-kept-prompt-marks screen)))))

(defun (setf screen-prompt-marks) (marks screen)
  (setf (screen-kept-prompt-marks screen) marks))

(defun repair-wide-cells (cells start end)
  "Blank every half of a wide character in CELLS from START below END whose other
half is gone.  START and END must fall on row boundaries."
  (declare (type simple-vector cells) (type fixnum start end))
  (loop with lead-p = nil
        for index of-type fixnum from start below end
        for cell of-type cell = (svref cells index)
        do (ecase (if (cell-block cell) 1 (cell-width cell))
             (0 (unless lead-p
                  (setf (aref cells index) (make-cell :bg (cell-bg cell))))
                (setf lead-p nil))
             (1 (setf lead-p nil))
             (2 (setf lead-p (and (< (1+ index) end)
                                  (wide-tail-p (aref cells (1+ index)))))
                (unless lead-p
                  (setf (aref cells index) (make-cell :bg (cell-bg cell))))))))

(declaim (inline screen-right-margin))

(defun screen-right-margin (screen)
  "The 0-based column of the right margin."
  (declare (type screen screen))
  (or (screen-set-right-margin screen) (1- (screen-width screen))))

(defun reset-left-right-margins (screen)
  "Put the left and right margins back at the edges of the page."
  (setf (screen-left-margin screen) 0
        (screen-set-right-margin screen) nil))
