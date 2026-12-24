(in-package #:nerimux/terminal/actions)

(defparameter *display-blank-cell*
  (blank-cell)
  "Shared immutable blank cell for out-of-range display lookups.
   Safe to share because cells are never mutated in place.")

(defun %scrollback-cell (screen col offset-from-top)
  "Return the cell at COLUMN COL in the scrollback row OFFSET-FROM-TOP rows above
   the live grid top (1-based: 1 = newest scrollback row).
   Returns *display-blank-cell* when the row or column is out of range."
  (let ((vec (history-line (screen-history screen) (1- offset-from-top))))
    (if (and vec (< col (length vec)))
        (aref vec col)
        *display-blank-cell*)))

(defun %live-grid-cell (screen col live-row)
  "Return the live grid cell at COLUMN COL, ROW LIVE-ROW.
   Returns *display-blank-cell* when LIVE-ROW is beyond the screen height."
  (if (< live-row (screen-height screen))
      (screen-cell screen col live-row)
      *display-blank-cell*))

(defun screen-display-cell (screen col row &optional viewport)
  "Cell shown at viewport position (COL, ROW) for the current scroll state.
   With copy-offset 0 this is the live grid cell.  When scrolled back by N
   lines the top N rows come from the scrollback buffer and the live grid
   is shifted down by N rows.  VIEWPORT adds a client-local scroll offset
   without mutating the shared screen's copy-mode state.  Out-of-range reads
   return *display-blank-cell*."
  (let ((offset
         (+
          (if (screen-copy-mode-p screen)
              (screen-copy-offset screen)
              0)
          (max 0 (or viewport 0)))))
    (if (< row offset)
        (%scrollback-cell screen col (- offset row))
        (%live-grid-cell screen col (- row offset)))))

;;; Numbered lines. A line keeps its number while it scrolls from the grid into
;;; the scrollback, so a number names the same text until the line is dropped.

(defstruct (text-line (:constructor %make-text-line (cells size wrapped-p)))
  "One line of the scrollback or the grid.  SIZE is its entry in
   SCREEN-LINE-SIZES, and WRAPPED-P says that its text continues on the next line."
  (cells #() :type simple-vector :read-only t)
  (size nil :read-only t)
  (wrapped-p nil :read-only t))

(defun screen-first-line (screen)
  "The number of the oldest line kept.  The alternate screen has no scrollback."
  (if (screen-alt-cells screen)
      (screen-top-line screen)
      (screen-history-trimmed screen)))

(defun screen-top-line (screen)
  "The number of the line in the top row of the grid."
  (+ (screen-history-trimmed screen) (history-count (screen-history screen))))

(defun screen-text-line (screen line)
  "The TEXT-LINE numbered LINE, or NIL when there is none."
  (let* ((width (screen-width screen))
         (row (- line (screen-top-line screen))))
    (cond ((or (< line (screen-first-line screen)) (>= row (screen-height screen))) nil)
          ((minusp row)
           (let ((age (- -1 row)) (history (screen-history screen)))
             (%make-text-line (history-line history age)
                              (history-size history age)
                              (history-wrapped-p history age))))
          (t (%make-text-line (subseq (screen-grid screen) (row-start screen row)
                                      (+ (row-start screen row) width))
                              (gethash row (screen-line-sizes screen))
                              (%line-wrapped-p screen row))))))

(defun screen-text-lines (screen first)
  "The TEXT-LINEs from the one numbered FIRST on, oldest first, in time proportional
   to their number."
  (let* ((top (screen-top-line screen))
         (first (max first (screen-first-line screen)))
         (history (screen-history screen))
         (lines (loop for line from (max first top) below (+ top (screen-height screen))
                      collect (screen-text-line screen line))))
    (loop for age from 0 below (min (- top first) (history-count history))
          do (push (%make-text-line (history-line history age)
                                    (history-size history age)
                                    (history-wrapped-p history age))
                   lines))
    lines))

(defun text-line-cell (line column)
  "The cell at COLUMN, blank beyond the width LINE was written at."
  (if (< column (length (text-line-cells line)))
      (aref (text-line-cells line) column)
      *display-blank-cell*))

(defun text-line-last-column (line)
  "The last column of LINE a character was written to, or -1."
  (or (position-if (lambda (cell)
                     (or (logtest +mark-occupied+ (cell-marks cell)) (zerop (cell-width cell))))
                   (text-line-cells line) :from-end t)
      -1))
