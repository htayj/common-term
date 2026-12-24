(in-package #:nerimux/terminal/actions)

(defun decsca (screen parameter)
  "DECSCA, CSI Ps \" q: 1 protects the characters written from now on against
   selective erase, 0 and 2 stop protecting them."
  (case parameter
    ((0 2) (setf (screen-cur-protection screen) 0))
    (1 (setf (screen-cur-protection screen) +mark-protected+))))

(defun set-guarded-area (screen on-p)
  "SPA (ESC V) when ON-P, otherwise EPA (ESC W)."
  (when (profile-guarded-areas (screen-profile screen))
    (setf (screen-cur-protection screen) (if on-p +mark-guarded+ 0))))

(defun %wiped-cell (cell)
  "CELL with its character replaced by a Space and all else kept.  An unoccupied
   position stays one."
  (if (or (logtest +mark-occupied+ (cell-marks cell)) (cell-image cell))
      (let ((wiped (copy-cell cell)))
        (setf (cell-char wiped) #\Space
              (cell-combining wiped) nil
              (cell-glyph wiped) nil
              (cell-hyperlink wiped) nil
              (cell-image wiped) nil
              (cell-block wiped) nil
              (cell-width wiped) 1)
        wiped)
      cell))

(defun %erased-cell (screen cell selective-p)
  (if (and selective-p
           (eq (profile-selective-erase-rendition (screen-profile screen)) :keep))
      (%wiped-cell cell)
      (%erase-cell screen)))

(defun erase-region (screen x0 y0 x1 y1 &optional (spared 0))
  "Erase the cells from (X0,Y0) to (X1,Y1) inclusive, treating the range as
   a linear span across rows, except those carrying a mark in SPARED.  An erase
   that spares DECSCA protection is a selective erase.
   Sets screen-dirty-p whenever any cell is written."
  (declare (type screen screen) (type fixnum x0 y0 x1 y1) (type (unsigned-byte 16) spared))
  (loop with blank-row-p = nil
        for y of-type fixnum from y0 to y1
        do (%clear-line-wrapped screen y)   ; erased content no longer wraps (capture -J)
           (let ((bx (if (= y y0) x0 0))
                 (ex (min (1- (row-columns screen y))
                          (if (= y y1) x1 (1- (screen-width screen))))))
             (declare (type fixnum bx ex))
             (setf blank-row-p nil)
             (if (logtest spared +mark-protected+)
                 (loop for x from bx to ex
                       for cell = (screen-cell screen x y)
                       unless (logtest spared (cell-marks cell))
                         do (setf (screen-cell screen x y) (%erased-cell screen cell t)))
                 (let ((cells (screen-row screen y))
                       (blank (%row-blank screen)))
                   (declare (type simple-vector cells))
                   (cond ((> bx ex))
                         ((and (logtest spared (screen-protection-written screen))
                               (loop for x of-type fixnum from bx to ex
                                     thereis (logtest spared
                                                      (cell-marks (the cell (svref cells x))))))
                          (loop for x of-type fixnum from bx to ex
                                unless (logtest spared (cell-marks (the cell (svref cells x))))
                                  do (setf (svref cells x) blank)))
                         (t
                          (fill cells blank :start bx :end (1+ ex))
                          (setf blank-row-p (and (zerop bx) (= ex (1- (screen-width screen)))))))))
             ;; A row that is blank from end to end has no wide character to repair.
             (unless blank-row-p
               (repair-row screen y))))
  (repair-text-blocks screen)
  (screen-mark-rows-dirty screen))

(defun erase-display-region (screen x0 y0 x1 y1 &optional (spared 0))
  "ED restores single width on every completely erased line (VT100 UG ED); a
   selective erase leaves the line renditions alone (DEC STD 070 DECSED)."
  (loop for row from y0 to y1
        for first = (if (= row y0) x0 0)
        for last = (if (= row y1) x1 (1- (screen-width screen)))
        do (when (and (not (logtest spared +mark-protected+))
                      (zerop first) (>= last (1- (row-columns screen row))))
             (remhash row (screen-line-sizes screen))
             (when (= row y0) (%end-line-above screen row))
             (setf last (1- (screen-width screen))))
           (erase-region screen first row last row spared)))

(defmacro define-erase-display-rules (&rest specs)
  "Build ERASE-DISPLAY from a Prolog-like mode rule table.
   Each SPEC is (mode &rest body).
   CX, CY, W, H, SCREEN are available via a WITH-SCREEN-COORDS helper;
   each arm uses a local let for only the variables it needs, so no
   global (declare (ignorable ...)) is required."
  `(defun erase-display (screen mode &optional (spared 0))
     "Erase part or all of the display (ED: ESC[Jn), except cells marked SPARED.
      Mode 0: cursor to end.  Mode 1: start to cursor.
      Mode 2: entire screen.  Mode 3: scrollback only (xterm)."
     (case mode
       ,@(mapcar
          (lambda (spec)
            (destructuring-bind (mode-val &rest body) spec
              `(,mode-val ,@body)))
          specs))))

(define-erase-display-rules
  (0
   (let ((cx (screen-cursor-x screen)) (cy (screen-cursor-y screen))
         (w  (screen-width    screen)) (h  (screen-height   screen)))
     (erase-display-region screen cx cy (1- w) cy spared)
     (when (< (1+ cy) h)
       (erase-display-region screen 0 (1+ cy) (1- w) (1- h) spared))))
  (1
   (let ((cx (screen-cursor-x screen)) (cy (screen-cursor-y screen))
         (w  (screen-width    screen)))
     (when (> cy 0)
       (erase-display-region screen 0 0 (1- w) (1- cy) spared))
     (erase-display-region screen 0 cy cx cy spared)))
  (2
   (let ((w (screen-width screen)) (h (screen-height screen)))
     (when (and (profile-erase-display-saves-screen (screen-profile screen))
                (not (logtest spared +mark-protected+)))
       (scroll-screen-to-history screen))
     (erase-display-region screen 0 0 (1- w) (1- h) spared)))
  (3
   (clear-scrollback screen)
   (setf (screen-dirty-p screen) t)))

(defmacro define-erase-line-rules (&rest specs)
  "Build ERASE-LINE from a declarative range table.
   Each SPEC is (mode x0-expr x1-expr); CX (cursor-x), CY (cursor-y), W are bound.
   All three variables are referenced across the rule arms so no ignorable is needed."
  `(defun erase-line (screen mode &optional (spared 0))
     "Erase part or all of the current line (EL: ESC[Kn), except cells marked SPARED.
      Mode 0: cursor to end.  Mode 1: start to cursor.  Mode 2: entire line."
     (let ((cx (screen-cursor-x screen))
           (cy (screen-cursor-y screen))
           (w (row-columns screen)))
       (case mode
         ,@(mapcar
            (lambda (s)
              `(,(first s) (erase-region screen ,(second s) cy ,(third s) cy spared)))
            specs)))))

(define-erase-line-rules
  (0  cx     (1- w))
  (1  0       cx)
  (2  0      (1- w)))

(defun %rect-bounds (screen top1 left1 bottom1 right1)
  "Convert 1-based inclusive DEC rectangle parameters to 0-based inclusive bounds,
   returning (values t0 l0 b0 r0).  0 stands for the default, the edge of the
   page.  In origin mode lines count from the top margin and columns from the left
   margin; a line or column beyond the page is treated as its last one.
   A degenerate rectangle (top > bottom or left > right) returns (values 0 0 -1 -1)."
  (let* ((last-row (1- (screen-height screen)))
         (last-column (1- (screen-width screen)))
         (origin (origin-row screen))
         (origin-column (origin-column screen))
         (t0 (min last-row (+ origin (1- (max 1 top1)))))
         (l0 (min last-column (+ origin-column (1- (max 1 left1)))))
         (b0 (if (zerop bottom1) last-row (min last-row (+ origin (1- bottom1)))))
         (r0 (if (zerop right1)
                 last-column
                 (min last-column (+ origin-column (1- right1))))))
    (if (or (> t0 b0) (> l0 r0))
        (values 0 0 -1 -1)
        (values t0 l0 b0 r0))))

(defun decera (screen top1 left1 bottom1 right1)
  "DECERA, Erase Rectangular Area (CSI Pt;Pl;Pb;Pr $ z).
   Parameters are 1-based and inclusive.  Cells are replaced with BCE blanks
   (background-colour-erase), protected or not; unoccupied positions stay so."
  (multiple-value-bind (t0 l0 b0 r0)
      (%rect-bounds screen top1 left1 bottom1 right1)
    (when (and (<= t0 b0) (<= l0 r0))
      (loop for y from t0 to b0
            do (loop for x from l0 to r0
                     do (let ((erased (%erase-cell screen)))
                          (setf (cell-marks erased)
                                (logior (cell-marks erased)
                                        (logand +mark-occupied+
                                                (cell-marks (screen-cell screen x y))))
                                (screen-cell screen x y) erased)))
               (repair-row screen y))
      (repair-text-blocks screen)
      (setf (screen-dirty-p screen) t))))

(defun %fill-character (screen code)
  "The character DECFRA fills with for CODE, read through the character set in
   use, and its downloaded glyph, or NIL when CODE names no fill character."
  (let ((ch (safe-code-char (if (zerop code) 32 code))))
    (cond ((<= code 126) (unless (< 0 code 32) (%charset-char screen (screen-charset screen) ch)))
          ((< code 160) nil)
          ((= (char-width ch) 1) ch))))

(defun decfra (screen char-code top1 left1 bottom1 right1)
  "DECFRA, Fill Rectangular Area (CSI Pc;Pt;Pl;Pb;Pr $ x).
   CHAR-CODE is the character to fill with (e.g. 65 for 'A').
   Uses the current SGR pen for fg/bg/attrs and the current protection."
  (multiple-value-bind (t0 l0 b0 r0)
      (%rect-bounds screen top1 left1 bottom1 right1)
    (multiple-value-bind (ch glyph) (%fill-character screen char-code)
      (when (and ch (<= t0 b0) (<= l0 r0))
        (let ((cell (%pen-cell screen ch 1 glyph)))
          (setf (cell-hyperlink cell) nil)
          (loop for y from t0 to b0
                do (loop for x from l0 to r0
                         do (setf (screen-cell screen x y) cell))
                   (repair-row screen y)))
        (repair-text-blocks screen)
        (setf (screen-dirty-p screen) t)))))

(defun %whole-cell (cell first-p last-p)
  "CELL, or a blank when it is half of a wide character whose other half lies
   outside a copied rectangle that starts (FIRST-P) or ends (LAST-P) with it."
  (if (or (and first-p (wide-tail-p cell))
          (and last-p (= (cell-width cell) 2)))
      (make-cell :bg (cell-bg cell))
      cell))

(defun %copy-rect-buffered (screen src-top src-left rows cols tgt-top tgt-left)
  "Copy a ROWS × COLS rectangle from (SRC-TOP, SRC-LEFT) to (TGT-TOP, TGT-LEFT).
   All coordinates are 0-based.  Source cells are buffered before writing so that
   overlapping source/target regions are handled correctly.  Marks screen dirty."
  (let* ((w   (screen-width  screen))
         (h   (screen-height screen))
         (tb0 (min (1- h) (+ tgt-top  rows -1)))
         (tr0 (min (1- w) (+ tgt-left cols -1)))
         (buffer (make-array (* rows cols))))
    (loop for sy from src-top to (+ src-top rows -1)
          for ri from 0 do
      (loop for sx from src-left to (+ src-left cols -1)
            for ci from 0 do
        (setf (aref buffer (+ (* ri cols) ci))
              (%whole-cell (screen-cell screen sx sy) (zerop ci) (= ci (1- cols))))))
    (loop for ty from tgt-top to tb0
          for ri from 0 do
      (loop for tx from tgt-left to tr0
            for ci from 0 do
        (setf (screen-cell screen tx ty)
              (aref buffer (+ (* ri cols) ci))))
      (repair-row screen ty))
    (note-text-blocks screen)
    (repair-text-blocks screen)
    (setf (screen-dirty-p screen) t)))

(defun deccra (screen src-top1
                      src-left1
                      src-bottom1
                      src-right1
                      tgt-top1
                      tgt-left1)
  "DECCRA, Copy Rectangular Area (CSI Pt;Pl;Pb;Pr;Pp;Ptp;Plp;Ppp $ v).
   Page parameters are ignored (only page 0 exists).
   Source and target rectangles are clamped independently; overlapping regions
   are handled correctly by buffering source cells before writing."
  (multiple-value-bind (st sl sb sr)
      (%rect-bounds screen src-top1 src-left1 src-bottom1 src-right1)
    (when (and (<= st sb) (<= sl sr))
      (let* ((rows (1+ (- sb st)))
             (cols (1+ (- sr sl))))
        (multiple-value-bind (tt0 tl0) (%rect-bounds screen tgt-top1 tgt-left1 0 0)
          (%copy-rect-buffered screen st sl rows cols tt0 tl0))))))
