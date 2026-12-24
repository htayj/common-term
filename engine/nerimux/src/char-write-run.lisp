(in-package #:nerimux/terminal/actions)

;;; Runs of text.  WRITE-TEXT-RUN leaves the screen as WRITE-CHAR-AT-CURSOR would for
;;; each character in turn.  It takes printable ASCII and, decoded from UTF-8 where
;;; they stand, the characters of one or two columns that neither join the character
;;; before them nor are joined by a character like themselves; every other character
;;; it hands to WRITE-CHAR-AT-CURSOR.  It writes cells that are shared between
;;; positions, which is safe because a cell in the grid is never changed in place,
;;; and it keeps the cluster up to date only where something can read it: at the end
;;; of a run.

(declaim (inline %printable-ascii-p))

(defun %printable-ascii-p (byte)
  (declare (type (unsigned-byte 8) byte))
  (<= #x20 byte #x7E))

(declaim (inline %run-ready-p))

(defun %run-ready-p (screen)
  "Whether a character written now is put where the cursor is in a cell of the pen,
   with nothing else to do but to see whether it joins the cluster before it."
  (declare (type screen screen))
  (and (eq (screen-charset screen) :ascii)
       (null (screen-single-shift screen))
       (not (screen-vt52-mode screen))
       (not (screen-insert-mode screen))
       (not (screen-text-blocks-near screen))
       (not (logtest +mark-zone-start+ (screen-zone-marks screen)))
       (plain-lines-p screen)))

(defconstant +joining-flags+
  (logior lispterm.engine.unicode:+virama+ lispterm.engine.unicode:+emoji-modifier+
          lispterm.engine.unicode:+spacing-mark+ lispterm.engine.unicode:+consonant+)
  "The flags of a property word that can make its character join what is before it.")

(declaim (inline %plain-word-p))

(defun %plain-word-p (word graphemes-p)
  "Whether the character with the property word WORD takes one or two columns and,
   written after a character of which this is true as well, starts a cluster of its
   own.  GRAPHEMES-P selects the policy, as for JOINED-WIDTH."
  (declare (type (unsigned-byte 16) word))
  (and (plusp (ldb (byte 2 0) word))
       (not (logtest word +joining-flags+))
       (if graphemes-p
           (zerop (ldb (byte 6 2) word))
           (let ((class (ldb (byte 4 2) word)))
             (not (or (= class #.(position "ZWJ" lispterm.engine.unicode:+break-classes+
                                           :test #'string=))
                      (= class #.(position "Regional_Indicator"
                                           lispterm.engine.unicode:+break-classes+
                                           :test #'string=))))))))

(declaim (inline %decode-utf-8))

(defun %decode-utf-8 (bytes index end)
  "The code point that the parser makes of the octets of BYTES from INDEX, where
   there is one of #x80 or above, and the index after them.  Octets that are not
   UTF-8 give U+FFFD, as far as the parser would take them.  When END comes before
   the character is complete, the second value is INDEX."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type (and fixnum unsigned-byte) index end))
  (let ((lead (aref bytes index)))
    (if (or (< lead #xC0) (= lead #xFF))
        (values #xFFFD (1+ index))
        (let* ((count (cond ((< lead #xE0) 1) ((< lead #xF0) 2) (t 3)))
               (code (logand lead (cond ((< lead #xE0) #x1F) ((< lead #xF0) #x0F) (t #x07))))
               (next (1+ index)))
          (declare (type (and fixnum unsigned-byte) code next))
          (loop repeat count
                do (when (>= next end)
                     (return-from %decode-utf-8 (values 0 index)))
                   (let ((byte (aref bytes next)))
                     (unless (= (logand byte #xC0) #x80)
                       (return-from %decode-utf-8 (values #xFFFD next)))
                     (setf code (logior (ash code 6) (logand byte #x3F))
                           next (1+ next))))
          (values (if (or (>= code char-code-limit) (<= #xD800 code #xDFFF)) #xFFFD code)
                  next)))))

(defconstant +ascii-pen-index+ 95
  "Where a vector of SCREEN-ASCII-CELLS holds the cell that says its pen.")

(defconstant +pen-tail-index+ 96
  "Where a vector of SCREEN-ASCII-CELLS holds the second half of the wide characters
   of its pen.")

(defconstant +pen-set-length+ 97)

(defconstant +text-cell-count+ 2048
  "How many cells SCREEN-TEXT-CELLS holds at first.")

(defconstant +text-cell-limit+ 65536
  "How many cells SCREEN-TEXT-CELLS holds at most.")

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
          (setf cells (make-array +pen-set-length+ :initial-element nil)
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

(declaim (inline %ascii-cells))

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

(defun %new-text-cell (screen cache place pen character width)
  "Put a new cell for CHARACTER at PLACE of CACHE, which is SCREEN-TEXT-CELLS.  When
   as many cells have been put out of their places as there are places, the text has
   more characters than the places can keep apart, and the next cells get twice as
   many."
  (declare (type screen screen) (type simple-vector cache) (type cell pen)
           (type fixnum place))
  (let ((cell (%make-pen-cell character (cell-fg pen) (cell-bg pen) (cell-attrs pen)
                              (cell-attrs2 pen) (cell-ul-color pen) (cell-hyperlink pen)
                              width (cell-marks pen))))
    (cond ((null (svref cache place))
           (setf (svref cache place) cell))
          ((and (>= (incf (screen-text-cells-lost screen)) (length cache))
                (< (length cache) +text-cell-limit+))
           (setf (screen-text-cells-lost screen) 0
                 (screen-text-cells screen)
                 (make-array (* 2 (length cache)) :initial-element nil)))
          (t (setf (svref cache place) cell)))
    cell))

(declaim (inline %text-cell))

(defun %text-cell (screen pen character width)
  "The shared cell of WIDTH columns for CHARACTER, which is not ASCII, in the pen of
   the cell PEN."
  (declare (type screen screen) (type cell pen) (type character character)
           (type (integer 1 2) width))
  (let* ((cache (or (screen-text-cells screen)
                    (setf (screen-text-cells screen)
                          (make-array +text-cell-count+ :initial-element nil))))
         (code (char-code character))
         (place (logand (logxor code (ash code -11) (* 31 (cell-fg pen)) (* 131 (cell-bg pen)))
                        (1- (length cache))))
         (cell (svref cache place)))
    (declare (type simple-vector cache))
    (if (and cell
             (let ((cell cell))
               (declare (type cell cell))
               (and (char= (cell-char cell) character)
                    (= (cell-fg cell) (cell-fg pen))
                    (= (cell-bg cell) (cell-bg pen))
                    (= (cell-attrs cell) (cell-attrs pen))
                    (= (cell-attrs2 cell) (cell-attrs2 pen))
                    (= (cell-ul-color cell) (cell-ul-color pen))
                    (= (cell-marks cell) (cell-marks pen))
                    (eq (cell-hyperlink cell) (cell-hyperlink pen)))))
        cell
        (%new-text-cell screen cache place pen character width))))

(declaim (inline %tail-cell))

(defun %tail-cell (cells)
  "The shared second half of the wide characters in the pen of CELLS."
  (declare (type simple-vector cells))
  (or (svref cells +pen-tail-index+)
      (setf (svref cells +pen-tail-index+)
            (let ((pen (svref cells +ascii-pen-index+)))
              (declare (type cell pen))
              (%make-pen-cell #\Space (cell-fg pen) (cell-bg pen) (cell-attrs pen)
                              (cell-attrs2 pen) (cell-ul-color pen) (cell-hyperlink pen)
                              0 (cell-marks pen))))))

(defun %end-run (screen row x y)
  "Record the character at column X of ROW, which is row Y, as the cluster being
   written.  It gets a cell of its own, as the cluster is known by its cell."
  (declare (type screen screen) (type simple-vector row) (type fixnum x y))
  (let* ((shared (svref row x))
         (cell (%make-pen-cell (cell-char shared) (cell-fg shared) (cell-bg shared)
                               (cell-attrs shared) (cell-attrs2 shared)
                               (cell-ul-color shared) (cell-hyperlink shared)
                               (cell-width shared) (cell-marks shared))))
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
      (%end-run screen row (screen-run-x screen) (screen-run-y screen)))))

(defun write-ascii-stretch (screen bytes start end)
  "Write the printable ASCII characters of BYTES from START that come before the
   last column the cursor can reach, if there is nothing to do for them but to put
   them where the cursor is.  Return the index after them, or START when nothing was
   done; WRITE-TEXT-RUN takes whatever text is left.  This is the common case of
   WRITE-TEXT-RUN with few enough variables to stay in registers."
  (declare (type screen screen)
           (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type (and fixnum unsigned-byte) start end))
  (let* ((width (screen-width screen))
         (x (screen-cursor-x screen))
         (margin (min (screen-right-margin screen) (1- width)))
         (limit (if (> x margin) (1- width) margin)))
    (declare (type fixnum width x margin limit))
    (if (not (and (< -1 x limit)
                  (< start end)
                  (%printable-ascii-p (aref bytes start))
                  (not (screen-pending-wrap screen))
                  (%run-ready-p screen)
                  (or (screen-run-row screen)
                      (not (screen-grapheme-clusters screen))
                      (not (ascii-joins-p (screen-cluster screen) t)))))
        start
        (let* ((y (screen-cursor-y screen))
               (row (screen-row screen y))
               (cells (%ascii-cells screen))
               (index start))
          (declare (type simple-vector row cells) (type (and fixnum unsigned-byte) index))
          (when (and (plusp x) (wide-tail-p (svref row x)))
            (setf (svref row (1- x)) (make-cell :bg (cell-bg (svref row (1- x))))))
          (loop
            (let ((byte (aref bytes index)))
              (unless (%printable-ascii-p byte)
                (return))
              (setf (svref row x) (%ascii-cell cells byte))
              (incf x)
              (incf index)
              (unless (and (< x limit) (< index end))
                (return))))
          (when (wide-tail-p (svref row x))
            (setf (svref row x) (make-cell :bg (cell-bg (svref row x)))))
          (setf (screen-cursor-x screen) x
                (screen-last-char screen) (cell-char (svref row (1- x)))
                (screen-run-row screen) row
                (screen-run-x screen) (1- x)
                (screen-run-y screen) y)
          (screen-mark-rows-dirty screen)
          index))))

(defun write-text-run (screen bytes start end)
  "Write the characters of BYTES from START up to the first octet that is a control,
   or the first that begins a character of which END cuts a part off, or to END.
   Return the index of that octet.  The last character written is left for
   SETTLE-RUN to record or FORGET-RUN to leave unrecorded."
  (declare (type screen screen)
           (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type (and fixnum unsigned-byte) start end))
  (let ((index start)
        (width (screen-width screen))
        (graphemes-p (screen-grapheme-clusters screen))
        (last-row (screen-run-row screen))
        (last-x (screen-run-x screen))
        (last-y (screen-run-y screen)))
    (declare (type (and fixnum unsigned-byte) index width last-x last-y)
             (type (or null simple-vector) last-row))
    (setf (screen-run-row screen) nil)
    (flet ((end-run ()
             (when last-row
               (%end-run screen last-row last-x last-y)
               (setf last-row nil))))
      (declare (inline end-run))
      (loop
        (when (>= index end)
          (return))
        (let ((code (aref bytes index))
              (next (1+ index))
              (wide-p nil)
              (plain-p t))
          (declare (type (and fixnum unsigned-byte) code next))
          (cond ((%printable-ascii-p code))
                ((< code #x80) (return))
                (t
                 (multiple-value-setq (code next) (%decode-utf-8 bytes index end))
                 (when (= next index)
                   (return))
                 (let ((word (aref lispterm.engine.unicode::*property-words* code)))
                   (setf plain-p (%plain-word-p word graphemes-p)
                         wide-p (= (ldb (byte 2 0) word) 2)))))
          (cond
            ((not (and plain-p
                       (%run-ready-p screen)
                       (not (and wide-p (< width 2)))
                       (or last-row
                           (if (< code #x80)
                               (not (and graphemes-p
                                         (ascii-joins-p (screen-cluster screen) graphemes-p)))
                               (not (and (%open-cluster-p screen)
                                         (joined-width (screen-cluster screen) (code-char code)
                                                       (cell-width
                                                        (cluster-cell (screen-cluster screen)))
                                                       graphemes-p)))))))
             (end-run)
             (write-char-at-cursor screen (code-char code))
             (setf index next))
            (t
             (when (screen-pending-wrap screen)
               (%wrap-line screen))
             (let* ((y (screen-cursor-y screen))
                    (x (screen-cursor-x screen))
                    (margin (min (screen-right-margin screen) (1- width)))
                    (limit (if (> x margin) (1- width) margin))
                    (autowrap (screen-autowrap screen)))
               (declare (type (and fixnum unsigned-byte) y x limit margin))
               (when (and wide-p autowrap (>= x limit))
                 (end-run)
                 (%place-cell screen x y (%wrap-padding-cell))
                 (%wrap-line screen)
                 (setf y (screen-cursor-y screen)
                       x (screen-cursor-x screen)
                       limit (if (> x margin) (1- width) margin)))
               (let* ((row (screen-row screen y))
                      (cells (%ascii-cells screen))
                      (pen (svref cells +ascii-pen-index+))
                      ;; The column the run itself has brought the cursor to, where
                      ;; no wide character of before can end, or -1.
                      (clean-x -1)
                      ;; The last column the run has written in this row.
                      (end-x x))
                 (declare (type simple-vector row cells) (type cell pen)
                          (type fixnum clean-x end-x))
                 (flet ((blank-half (column)
                          (setf (svref row column)
                                (make-cell :bg (cell-bg (svref row column))))))
                   (declare (inline blank-half))
                   (loop
                     (cond
                       ((not wide-p)
                        (when (and (/= x clean-x) (plusp x) (wide-tail-p (svref row x)))
                          (blank-half (1- x)))
                        (setf (svref row x)
                              (if (< code #x80)
                                  (%ascii-cell cells code)
                                  (%text-cell screen pen (code-char code) 1))
                              last-row row last-x x last-y y
                              end-x x
                              index next)
                        (cond ((< x limit)
                               (incf x)
                               ;; The printable ASCII that follows, up to the column
                               ;; before the limit, needs nothing looked at.
                               (loop while (and (< x limit) (< index end))
                                     do (let ((byte (aref bytes index)))
                                          (unless (%printable-ascii-p byte)
                                            (return))
                                          (setf (svref row x) (%ascii-cell cells byte))
                                          (incf x)
                                          (incf index)))
                               (setf clean-x x
                                     last-x (1- x)
                                     end-x (1- x)))
                              (t
                               (%clear-line-wrapped screen y)
                               (setf clean-x -1)
                               (when autowrap
                                 (setf (screen-pending-wrap screen) t)
                                 (return)))))
                       (t
                        (when (>= x limit)
                          (when autowrap
                            (return))
                          ;; Stepping back may bring the cursor inside the margins.
                          (setf x (max 0 (1- limit))
                                limit (if (> x margin) (1- width) margin)
                                clean-x -1))
                        (when (and (/= x clean-x) (plusp x) (wide-tail-p (svref row x)))
                          (blank-half (1- x)))
                        (setf (svref row x) (%text-cell screen pen (code-char code) 2)
                              (svref row (1+ x)) (%tail-cell cells)
                              last-row row last-x x last-y y
                              end-x (1+ x)
                              index next)
                        (when (>= (1+ x) limit)
                          (%clear-line-wrapped screen y))
                        (let ((after (+ x 2)))
                          (cond ((<= after limit)
                                 (setf x after
                                       clean-x after))
                                (autowrap
                                 (setf x limit
                                       (screen-pending-wrap screen) t)
                                 (return))
                                (t
                                 (setf x limit
                                       clean-x -1))))))
                     (when (>= index end)
                       (return))
                     (setf code (aref bytes index)
                           next (1+ index)
                           wide-p nil)
                     (cond ((%printable-ascii-p code))
                           ((< code #x80) (return))
                           (t
                            (multiple-value-setq (code next) (%decode-utf-8 bytes index end))
                            (when (= next index)
                              (return))
                            (let ((word (aref lispterm.engine.unicode::*property-words* code)))
                              (unless (%plain-word-p word graphemes-p)
                                (return))
                              (setf wide-p (= (ldb (byte 2 0) word) 2))
                              (when (and wide-p (< width 2))
                                (return))))))
                   ;; A wide character that has lost its first half to the run loses
                   ;; the other half as well.
                   (when (and (< (1+ end-x) width) (wide-tail-p (svref row (1+ end-x))))
                     (blank-half (1+ end-x))))
                 (setf (screen-cursor-x screen) x)
                 (screen-mark-rows-dirty screen)))))))
      (when last-row
        (setf (screen-last-char screen) (cell-char (svref last-row last-x))
              (screen-run-row screen) last-row
              (screen-run-x screen) last-x
              (screen-run-y screen) last-y)))
    index))
