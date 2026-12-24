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

(defun screen-cell (screen x y)
  "Return the cell at column X, row Y."
  (aref (screen-cells screen) (+ (* y (screen-width screen)) x)))

(defun (setf screen-cell) (cell screen x y)
  "Store CELL at column X, row Y in SCREEN's grid.

Dirty-marking is the responsibility of the action layer; this setter is a
pure grid accessor."
  (setf (aref (screen-cells screen) (+ (* y (screen-width screen)) x)) cell))

(defun repair-wide-cells (cells start end)
  "Blank every half of a wide character in CELLS from START below END whose other
half is gone.  START and END must fall on row boundaries."
  (loop with lead-p = nil
        for index from start below end
        for cell = (aref cells index)
        do (ecase (if (cell-block cell) 1 (cell-width cell))
             (0 (unless lead-p
                  (setf (aref cells index) (make-cell :bg (cell-bg cell))))
                (setf lead-p nil))
             (1 (setf lead-p nil))
             (2 (setf lead-p (and (< (1+ index) end)
                                  (wide-tail-p (aref cells (1+ index)))))
                (unless lead-p
                  (setf (aref cells index) (make-cell :bg (cell-bg cell))))))))

(defun screen-right-margin (screen)
  "The 0-based column of the right margin."
  (or (screen-set-right-margin screen) (1- (screen-width screen))))

(defun reset-left-right-margins (screen)
  "Put the left and right margins back at the edges of the page."
  (setf (screen-left-margin screen) 0
        (screen-set-right-margin screen) nil))
