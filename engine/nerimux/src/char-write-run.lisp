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

(defun %ascii-run-ready-p (screen)
  "Whether a printable ASCII character written now is a new cluster of one column,
   put where the cursor is in a cell of the pen, with nothing else to do."
  (declare (type screen screen))
  (and (eq (screen-charset screen) :ascii)
       (null (screen-single-shift screen))
       (not (screen-vt52-mode screen))
       (not (screen-insert-mode screen))
       (not (screen-text-blocks-near screen))
       (not (logtest +mark-zone-start+ (screen-zone-marks screen)))
       (zerop (hash-table-count (screen-line-sizes screen)))
       (not (ascii-joins-p (screen-cluster screen) (screen-grapheme-clusters screen)))))

(defun %ascii-pen (screen)
  "The cell that says which pen the cells of SCREEN-ASCII-CELLS are in, after
   making it the current one."
  (declare (type screen screen))
  (let ((pen (screen-ascii-pen screen))
        (marks (logior +mark-occupied+ (screen-cur-protection screen)
                       (screen-bidi-marks screen) (screen-zone-marks screen))))
    (if (and pen
             (= (cell-fg pen) (screen-cur-fg screen))
             (= (cell-bg pen) (screen-cur-bg screen))
             (= (cell-attrs pen) (screen-cur-attrs screen))
             (= (cell-attrs2 pen) (screen-cur-attrs2 screen))
             (= (cell-ul-color pen) (screen-cur-ul-color screen))
             (= (cell-marks pen) marks)
             (eq (cell-hyperlink pen) (screen-current-hyperlink screen)))
        pen
        (progn
          (fill (screen-ascii-cells screen) nil)
          (setf (screen-ascii-pen screen)
                (make-cell :fg (screen-cur-fg screen)
                           :bg (screen-cur-bg screen)
                           :attrs (screen-cur-attrs screen)
                           :attrs2 (screen-cur-attrs2 screen)
                           :ul-color (screen-cur-ul-color screen)
                           :hyperlink (screen-current-hyperlink screen)
                           :marks marks))))))

(declaim (inline %ascii-cell))

(defun %ascii-cell (cells pen byte)
  "The shared cell for the printable ASCII character BYTE in the pen of PEN."
  (declare (type simple-vector cells) (type cell pen) (type (unsigned-byte 8) byte))
  (let ((index (- byte #x20)))
    (or (svref cells index)
        (setf (svref cells index)
              (let ((cell (copy-cell pen)))
                (setf (cell-char cell) (code-char byte))
                cell)))))

(defun %end-ascii-run (screen index x y)
  "Record the character at INDEX of the grid, column X of row Y, as the cluster
   being written.  It gets a cell of its own, as the cluster is known by its cell."
  (declare (type screen screen) (type fixnum index x y))
  (let* ((grid (screen-grid screen))
         (cell (copy-cell (svref grid index))))
    (setf (svref grid index) cell
          (screen-last-char screen) (cell-char cell))
    (begin-cluster (screen-cluster screen) (cell-char cell))
    (%note-cluster-position screen cell x y)))

(defun write-ascii-run (screen bytes start end)
  "Write the printable ASCII characters of BYTES from START up to the first byte
   that is not one, or to END.  Return the index of that byte."
  (declare (type screen screen)
           (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type (and fixnum unsigned-byte) start end))
  (let ((index start)
        (width (screen-width screen))
        (last-index -1) (last-x 0) (last-y 0))
    (declare (type (and fixnum unsigned-byte) index width last-x last-y)
             (type fixnum last-index))
    (flet ((end-run ()
             (unless (minusp last-index)
               (%end-ascii-run screen last-index last-x last-y)
               (setf last-index -1))))
      (declare (inline end-run))
      (loop while (and (< index end) (%printable-ascii-p (aref bytes index)))
            do (cond
                 ((not (%ascii-run-ready-p screen))
                  (end-run)
                  (write-char-at-cursor screen (code-char (aref bytes index)))
                  (incf index))
                 (t
                  (when (screen-pending-wrap screen)
                    (%wrap-line screen))
                  (let* ((grid (screen-grid screen))
                         (y (screen-cursor-y screen))
                         (x (screen-cursor-x screen))
                         (limit (rightmost-column screen x))
                         (row (row-start screen y))
                         (pen (%ascii-pen screen))
                         (cells (screen-ascii-cells screen))
                         (autowrap (screen-autowrap screen)))
                    (declare (type simple-vector grid cells)
                             (type (and fixnum unsigned-byte) y x limit row))
                    (loop
                      (let* ((byte (aref bytes index))
                             (place (+ row x))
                             (old (svref grid place)))
                        (declare (type fixnum place) (type cell old))
                        (when (and (plusp x) (wide-tail-p old))
                          (setf (svref grid (1- place))
                                (make-cell :bg (cell-bg (svref grid (1- place))))))
                        (when (and (< (1+ x) width) (wide-tail-p (svref grid (1+ place))))
                          (setf (svref grid (1+ place))
                                (make-cell :bg (cell-bg (svref grid (1+ place))))))
                        (setf (svref grid place) (%ascii-cell cells pen byte)
                              last-index place last-x x last-y y)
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
                    (setf (screen-cursor-x screen) x
                          (screen-dirty-p screen) t)))))
      (end-run))
    index))
