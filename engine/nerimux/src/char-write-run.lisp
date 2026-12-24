(in-package #:nerimux/terminal/actions)

;;; Runs of printable ASCII.  WRITE-ASCII-RUN leaves the screen as
;;; WRITE-CHAR-AT-CURSOR would for each character in turn.  It writes cells that
;;; are shared between positions, which is safe because a cell in the grid is never
;;; changed in place, and it keeps the cluster up to date only where something can
;;; read it: at the end of a run.

(declaim (inline %printable-ascii-p))

(defun %printable-ascii-p (byte)
  (declare (type (unsigned-byte 8) byte))
  (<= #x20 byte #x7E))

(defun %ascii-run-ready-p (screen after-run-p)
  "Whether a printable ASCII character written now is a new cluster of one column,
   put where the cursor is in a cell of the pen, with nothing else to do.
   AFTER-RUN-P says that the character before it was written by a run, which
   nothing joins."
  (declare (type screen screen))
  (and (eq (screen-charset screen) :ascii)
       (null (screen-single-shift screen))
       (not (screen-vt52-mode screen))
       (not (screen-insert-mode screen))
       (not (screen-text-blocks-near screen))
       (not (logtest +mark-zone-start+ (screen-zone-marks screen)))
       (zerop (hash-table-count (screen-line-sizes screen)))
       (or after-run-p
           (not (ascii-joins-p (screen-cluster screen) (screen-grapheme-clusters screen))))))

(defconstant +ascii-pen-index+ 95
  "Where a vector of SCREEN-ASCII-CELLS holds the cell that says its pen.")

(declaim (inline %in-pen-p))

(defun %in-pen-p (screen cells marks)
  "Whether CELLS, an element of SCREEN-ASCII-CELLS, is in the pen of SCREEN, which
   gives the cells it writes MARKS."
  (declare (type screen screen))
  (and cells
       (let ((pen (svref cells +ascii-pen-index+)))
         (declare (type cell pen))
         (and (= (cell-fg pen) (screen-cur-fg screen))
              (= (cell-bg pen) (screen-cur-bg screen))
              (= (cell-attrs pen) (screen-cur-attrs screen))
              (= (cell-attrs2 pen) (screen-cur-attrs2 screen))
              (= (cell-ul-color pen) (screen-cur-ul-color screen))
              (= (cell-marks pen) marks)
              (eq (cell-hyperlink pen) (screen-current-hyperlink screen))))))

(declaim (inline %pen-place))

(defun %pen-place (screen marks)
  "Where SCREEN-ASCII-CELLS keeps the cells of the pen of SCREEN, from 1 up."
  (declare (type screen screen) (type (unsigned-byte 16) marks))
  (let ((hash (logand (+ (* (screen-cur-fg screen) 40503)
                         (* (screen-cur-bg screen) 2654435761)
                         (* (screen-cur-attrs screen) 97)
                         (* (screen-cur-attrs2 screen) 389)
                         (* (screen-cur-ul-color screen) 769)
                         (* marks 12289))
                      most-positive-fixnum)))
    (declare (type (and fixnum unsigned-byte) hash))
    (1+ (logand (logxor hash (ash hash -10) (ash hash -20)) 1023))))

(defun %find-ascii-cells (screen marks)
  "Make the cells of the pen of SCREEN the first of SCREEN-ASCII-CELLS.  A pen that
   has none yet gets the vector of the pen that had its place."
  (declare (type screen screen) (type (unsigned-byte 16) marks))
  (let* ((sets (screen-ascii-cells screen))
         (place (%pen-place screen marks))
         (cells (svref sets place)))
    (unless (%in-pen-p screen cells marks)
      (note-protection-written screen)
      (if cells
          (fill (the simple-vector cells) nil)
          (setf cells (make-array (1+ +ascii-pen-index+) :initial-element nil)
                (svref sets place) cells))
      (setf (svref cells +ascii-pen-index+)
            (%make-pen-cell #\Space
                            (screen-cur-fg screen)
                            (screen-cur-bg screen)
                            (screen-cur-attrs screen)
                            (screen-cur-attrs2 screen)
                            (screen-cur-ul-color screen)
                            (screen-current-hyperlink screen)
                            1
                            marks)))
    (setf (svref sets 0) cells)))

(defun %ascii-cells (screen)
  "The vector of SCREEN-ASCII-CELLS for the pen of SCREEN."
  (declare (type screen screen))
  (let ((marks (logior +mark-occupied+ (screen-cur-protection screen)
                       (screen-bidi-marks screen) (screen-zone-marks screen)))
        (cells (svref (screen-ascii-cells screen) 0)))
    (if (%in-pen-p screen cells marks)
        cells
        (%find-ascii-cells screen marks))))

(declaim (inline %pen-copy))

(defun %pen-copy (pen character)
  "A new cell in the pen of PEN that shows CHARACTER."
  (declare (type cell pen))
  (%make-pen-cell character (cell-fg pen) (cell-bg pen) (cell-attrs pen) (cell-attrs2 pen)
                  (cell-ul-color pen) (cell-hyperlink pen) 1 (cell-marks pen)))

(declaim (inline %ascii-cell))

(defun %ascii-cell (cells byte)
  "The shared cell for the printable ASCII character BYTE in the pen of CELLS."
  (declare (type simple-vector cells) (type (unsigned-byte 8) byte))
  (let ((index (- byte #x20)))
    (or (svref cells index)
        (setf (svref cells index)
              (%pen-copy (svref cells +ascii-pen-index+) (code-char byte))))))

(defun %end-ascii-run (screen row x y)
  "Record the character at column X of ROW, which is row Y, as the cluster being
   written.  It gets a cell of its own, as the cluster is known by its cell."
  (declare (type screen screen) (type simple-vector row) (type fixnum x y))
  (let* ((shared (svref row x))
         (cell (%pen-copy shared (cell-char shared))))
    (declare (type cell shared))
    (setf (svref row x) cell
          (screen-last-char screen) (cell-char cell))
    (begin-cluster (screen-cluster screen) (cell-char cell))
    (%note-cluster-position screen cell x y)))

(declaim (inline forget-run))

(defun forget-run (screen)
  "Leave the last character of a run unrecorded: what comes next ends its cluster
   before anything reads it."
  (declare (type screen screen))
  (setf (screen-run-row screen) nil))

(defun settle-run (screen)
  "Record the last character of a run as the cluster being written, if that is
   still to be done."
  (declare (type screen screen))
  (let ((row (screen-run-row screen)))
    (when row
      (setf (screen-run-row screen) nil)
      (%end-ascii-run screen row (screen-run-x screen) (screen-run-y screen)))))

(defun write-ascii-run (screen bytes start end)
  "Write the printable ASCII characters of BYTES from START up to the first byte
   that is not one, or to END.  Return the index of that byte.  The last character
   written is left for SETTLE-RUN to record or FORGET-RUN to leave unrecorded."
  (declare (type screen screen)
           (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type (and fixnum unsigned-byte) start end))
  (let ((index start)
        (width (screen-width screen))
        (last-row (screen-run-row screen))
        (last-x (screen-run-x screen))
        (last-y (screen-run-y screen)))
    (declare (type (and fixnum unsigned-byte) index width last-x last-y)
             (type (or null simple-vector) last-row))
    (setf (screen-run-row screen) nil)
    (flet ((end-run ()
             (when last-row
               (%end-ascii-run screen last-row last-x last-y)
               (setf last-row nil))))
      (declare (inline end-run))
      (loop while (and (< index end) (%printable-ascii-p (aref bytes index)))
            do (cond
                 ((not (%ascii-run-ready-p screen (and last-row t)))
                  (end-run)
                  (write-char-at-cursor screen (code-char (aref bytes index)))
                  (incf index))
                 (t
                  (when (screen-pending-wrap screen)
                    (%wrap-line screen))
                  (let* ((y (screen-cursor-y screen))
                         (x (screen-cursor-x screen))
                         (margin (min (screen-right-margin screen) (1- width)))
                         (limit (if (> x margin) (1- width) margin))
                         (row (screen-row screen y))
                         (cells (%ascii-cells screen))
                         (autowrap (screen-autowrap screen)))
                    (declare (type simple-vector row cells)
                             (type (and fixnum unsigned-byte) y x limit margin))
                    (loop
                      (let* ((byte (aref bytes index))
                             (old (svref row x)))
                        (declare (type cell old))
                        (when (and (plusp x) (wide-tail-p old))
                          (setf (svref row (1- x))
                                (make-cell :bg (cell-bg (svref row (1- x))))))
                        (when (and (< (1+ x) width) (wide-tail-p (svref row (1+ x))))
                          (setf (svref row (1+ x))
                                (make-cell :bg (cell-bg (svref row (1+ x))))))
                        (setf (svref row x) (%ascii-cell cells byte)
                              last-row row last-x x last-y y)
                        (incf index)
                        (when (cell-block old)
                          (repair-text-blocks screen))
                        (cond ((< x limit) (incf x))
                              (t (%clear-line-wrapped screen y)
                                 (when autowrap
                                   (setf (screen-pending-wrap screen) t)
                                   (return))))
                        (unless (and (< index end) (%printable-ascii-p (aref bytes index)))
                          (return))))
                    (setf (screen-cursor-x screen) x)
                    (screen-mark-rows-dirty screen)))))
      (when last-row
        (setf (screen-last-char screen) (cell-char (svref last-row last-x))
              (screen-run-row screen) last-row
              (screen-run-x screen) last-x
              (screen-run-y screen) last-y)))
    index))
