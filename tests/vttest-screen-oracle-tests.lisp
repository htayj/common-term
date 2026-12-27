;;;; Narrow in-memory attributed-oracle controls. No product or image files.
(load (merge-pathnames "vttest-screen-oracle.lisp" *load-truename*))
(defpackage #:vttest-screen-oracle-tests
  (:use #:cl)
  (:local-nicknames (#:s #:vttest-screen-oracle))
  (:export #:run-tests #:blink-content-controls))
(in-package #:vttest-screen-oracle-tests)

(defvar *checks* 0)
(defun check (truth &optional context)
  (incf *checks*)
  (unless truth (error "Attributed oracle control failed: ~s" context)))
(defmacro refuses (&body body)
  `(check (handler-case (progn ,@body nil) (s:profile-error () t))))

(defun reference-cell (character &optional attributes)
  (s:make-cell :code (char-code character)
               :bold (not (null (member :b attributes)))
               :underline (not (null (member :u attributes)))
               :blink (not (null (member :k attributes)))
               :inverse (not (null (member :i attributes)))))
(defun description (cell)
  (list (s:cell-code cell) (s:cell-width cell) (s:cell-foreground cell)
        (s:cell-background cell) (s:cell-bold cell) (s:cell-underline cell)
        (s:cell-blink cell) (s:cell-inverse cell) (s:cell-line-size cell)))

(defun reference-cells (pause)
  ;; Separate expected spans with named attributes, not the implementation's flags.
  (let ((cells (make-array 1920 :initial-element (reference-cell #\Space))))
    (labels ((put (row col text &optional attrs)
               (loop for char across text for column from col do
                 (setf (aref cells (+ (* (1- row) 80) (1- column)))
                       (reference-cell char attrs)))))
      (case pause
        (1
         (dolist (row '(1 2 3)) (put row 1 "********************************************************************************"))
         (put 5 1 "This should be three identical lines of *'s completely filling")
         (put 6 1 "the top of the screen without any empty lines between.")
         (put 7 1 "(Test of WRAP AROUND mode setting.)")
         (put 8 1 "Push <RETURN>"))
        (2
         (dolist (column '(7 13 19 25 31 37 43 49 55 61 67 73 79))
           (put 1 column "*") (put 2 column "*"))
         (put 4 1 "Test of TAB setting/resetting. These two lines")
         (put 5 1 "should look the same. Push <RETURN>"))
        ((13 14)
         (put 1 20 "Graphic rendition test pattern:")
         (dolist (row '((4 1 "vanilla" () 40 "bold" (:b))
                        (6 6 "underline" (:u) 45 "bold underline" (:b :u))
                        (8 1 "blink" (:k) 40 "bold blink" (:b :k))
                        (10 6 "underline blink" (:u :k) 45 "bold underline blink" (:b :u :k))
                        (12 1 "negative" (:i) 40 "bold negative" (:b :i))
                        (14 6 "underline negative" (:u :i) 45 "bold underline negative" (:b :u :i))
                        (16 1 "blink negative" (:k :i) 40 "bold blink negative" (:b :k :i))
                        (18 6 "underline blink negative" (:u :k :i)
                            45 "bold underline blink negative" (:b :u :k :i))))
           (destructuring-bind (r c1 text1 a1 c2 text2 a2) row
             (put r c1 text1 a1) (put r c2 text2 a2)))
         (put 23 1 (ecase pause (13 "Dark background. Push <RETURN>")
                                (14 "Light background. Push <RETURN>"))))
        (15
         (put 1 1 "AAAAA") (put 2 1 "AAAAA") (put 3 1 "AAAAA") (put 4 1 "AAAAA")
         (put 8 12 "normal") (put 8 24 "bold") (put 8 36 "underscored")
         (put 8 48 "blinking") (put 8 60 "reversed")
         (put 10 1 "stars:") (put 12 1 "line:") (put 14 1 "x'es:") (put 16 1 "diamonds:")
         (dolist (row '((10 42) (12 9472) (14 120) (16 9670)))
           (let ((ten (make-string 10 :initial-element (code-char (second row)))))
             (put (first row) 12 ten) (put (first row) 24 ten '(:b))
             (put (first row) 36 ten '(:u)) (put (first row) 48 ten '(:k))
             (put (first row) 60 ten '(:i))))
         (put 21 1 "Test of the SAVE/RESTORE CURSOR feature. There should")
         (put 22 1 "be ten characters of each flavour, and a rectangle")
         (put 23 1 "of 5 x 4 A's filling the top left of the screen.")
         (put 24 1 "Push <RETURN>"))))
    cells))

(defun reference-metadata (pause)
  (list :cursor (list :row (if (= pause 15) 24 23)
                      :column (ecase pause (13 31) (14 32) (15 14)) :visible t)
        :screen-reverse (= pause 14) :blink-visible t
        :current-pen '(:bold nil :underline nil :blink nil :inverse nil
                       :foreground :default :background :default)
        :current-charset '(:g0 :ascii :g1 :ascii :invoked :g0)
        :pending-wrap nil :origin nil :margins '(1 24) :autowrap t :insert nil
        :saved-slot (if (= pause 15)
                        '(:row 16 :column 65 :pen (:bold nil :underline nil :blink nil :inverse t
                                                :foreground :default :background :default)
                          :charset (:g0 :graphics :g1 :ascii :invoked :g0) :origin nil :pending-wrap nil)
                        :inherited-unbound)
        :source-main-sha256 "4bd1d88d41c2cc346ae9ec858f11d87243eafbb829b4a0bf40168c45a364c3c1"))

(defun semantic-controls ()
  (dolist (pause '(13 14 15))
    (let ((snapshot (s:screen-snapshot pause)) (cells (reference-cells pause))
          (meta (reference-metadata pause)))
      (check (= pause (s:snapshot-pause snapshot)))
      (check (= 24 (s:snapshot-rows snapshot))) (check (= 80 (s:snapshot-columns snapshot)))
      (dotimes (i 1920)
        (check (equal (description (aref cells i))
                      (description (s:snapshot-cell snapshot (1+ (floor i 80)) (1+ (mod i 80)))))
               (list :pause pause :cell i)))
      (check (equal meta (s:snapshot-metadata snapshot)))
      (check (getf (s:compare-snapshot snapshot cells meta) :pass))
      ;; Public copies must not change the snapshot, even through a metadata string.
      (let ((copy (s:snapshot-cells snapshot)) (copy-meta (s:snapshot-metadata snapshot)))
        (setf (aref copy 0) (reference-cell #\Z '(:b :u :k :i))
              (getf copy-meta :current-charset) '(:g0 :graphics)
              (char (getf copy-meta :source-main-sha256) 0) #\X)
        (check (getf (s:compare-snapshot snapshot cells meta) :pass)))
      ;; Well-formed but wrong references must reach semantic rejection.
      (dolist (change (if (= pause 15)
                          '((12 12 113 ()) (16 60 96 (:i)) (14 12 9474 ())
                            (10 29 42 ()) (1 1 65 (:i)) (12 22 32 (:u)))
                          '((12 1 110 (:b :u :k :i)) (16 1 98 (:b :u :k :i))
                            (6 45 98 (:u)) (6 49 32 ()) (23 1 68 (:i)))))
        (destructuring-bind (r c code attrs) change
          (let ((wrong (copy-seq cells)))
            (setf (aref wrong (+ (* (1- r) 80) (1- c))) (reference-cell (code-char code) attrs))
            (check (not (getf (s:compare-snapshot snapshot wrong meta) :pass)) change))))
      (dolist (field '(:cursor :screen-reverse :current-pen :current-charset :saved-slot :pending-wrap))
        (let ((wrong (copy-tree meta)))
          (setf (getf wrong field) :wrong-reference)
          (check (not (getf (s:compare-snapshot snapshot cells wrong) :pass)) field)))))
  ;; Decisive reset and attributed-space assertions, separate from full-array comparison.
  (let ((a (s:screen-snapshot 13)) (b (s:screen-snapshot 14)) (c (s:screen-snapshot 15)))
    (check (equal (description (s:snapshot-cell a 12 1)) '(110 1 :default :default nil nil nil t :single)))
    (check (equal (description (s:snapshot-cell a 16 1)) '(98 1 :default :default nil nil t t :single)))
    (check (s:cell-underline (s:snapshot-cell a 6 49))) ; internal BU-space
    (check (s:cell-bold (s:snapshot-cell a 6 49)))
    (loop for r from 1 to 24 unless (= r 23) do
      (loop for col from 1 to 80 do
        (check (equal (description (s:snapshot-cell a r col))
                      (description (s:snapshot-cell b r col))))))
    (check (equal (description (s:snapshot-cell c 18 45)) '(32 1 :default :default nil nil nil nil :single)))
    (loop for row in '(10 12 14 16) for code in '(42 9472 120 9670) do
      (loop for start in '(12 24 36 48 60) do
        (dotimes (i 10) (check (= code (s:cell-code (s:snapshot-cell c row (+ start i)))))))))
  (dolist (pause '(0 16 197 nil :13)) (refuses (s:screen-snapshot pause)))
  (refuses (s:screen-snapshot 13 :columns 132))
  (refuses (s:screen-snapshot 15 :cell-height 15))
  (dolist (args '((:bold 1) (:underline :yes) (:blink 0) (:inverse 1) (:width 2)
                  (:foreground 235) (:background :black) (:line-size :double) (:code 55296)))
    (refuses (apply #'s:make-cell args)))
  (refuses (s:snapshot-cell (s:screen-snapshot 13) 0 1)))

(defun golden-tile (lit &optional inverse)
  ;; Hand-specified lit coordinates, no bitmap or attribute interpretation.
  (let ((tile (make-array 512 :element-type '(unsigned-byte 8))))
    (dotimes (p 128)
      (let* ((on (member p lit))
             (rgb (if (if inverse (not on) on) '(235 219 178) '(29 32 33))))
        (dotimes (ch 3) (setf (aref tile (+ (* p 4) ch)) (nth ch rgb)))
        (setf (aref tile (+ (* p 4) 3)) 255))) tile))
(defun bytes-equal (a b) (equalp a b))
(defun pixel-controls ()
  (let ((rows (make-array 16 :initial-element 0)))
    ;; x0,x7 on row0; x2,x5 on row1. These explicit goldens expose direction/clipping.
    (setf (aref rows 0) #x81 (aref rows 1) #x24)
    (check (bytes-equal (s:cell-rgba (s:make-cell) rows :blink-phase t)
                        (golden-tile '(0 7 10 13))))
    (check (bytes-equal (s:cell-rgba (s:make-cell :bold t) rows :blink-phase t)
                        (golden-tile '(0 1 7 10 11 13 14))))
    (check (bytes-equal (s:cell-rgba (s:make-cell :bold t :underline t) rows :blink-phase t)
                        (golden-tile '(0 1 7 10 11 13 14 112 113 114 115 116 117 118 119))))
    ;; All eight parity combinations, with independently enumerated odd cases.
    (dolist (case '((nil nil nil nil) (nil nil t t) (nil t nil t) (nil t t nil)
                    (t nil nil t) (t nil t nil) (t t nil nil) (t t t t)))
      (destructuring-bind (inverse reverse cursor odd) case
        (check (bytes-equal (s:cell-rgba (s:make-cell :inverse inverse) rows
                                       :screen-reverse reverse :cursor cursor :blink-phase t)
                            (golden-tile '(0 7 10 13) odd)) case)))
    (dolist (phase '(nil t))
      (check (bytes-equal (s:cell-rgba (s:make-cell) rows :blink-phase phase :cursor t)
                          (golden-tile '(0 7 10 13) t)))
      (check (bytes-equal (s:cell-rgba (s:make-cell) rows :blink-phase phase)
                          (golden-tile '(0 7 10 13)))))
    (check (bytes-equal (s:cell-rgba (s:make-cell :blink t :bold t :underline t) rows :blink-phase nil)
                        (golden-tile nil)))
    (refuses (s:cell-rgba (s:make-cell) rows))
    (refuses (s:cell-rgba (s:make-cell) rows :blink-phase 0))
    (refuses (s:cell-rgba (s:make-cell) rows :blink-phase t :cursor 1))
    (refuses (s:cell-rgba (s:make-cell) rows :blink-phase t :screen-reverse 1))
    (refuses (s:cell-rgba (s:make-cell) #(0 0) :blink-phase t))
    ;; Wrong but well-formed pixel references, not malformed source or hash errors.
    (let ((right (s:cell-rgba (s:make-cell :bold t :underline t) rows :blink-phase t)))
      (dolist (wrong (list (golden-tile '(0 6 7 9 10 12 13 112 113 114 115 116 117 118 119)) ; left bold
                           (golden-tile '(0 1 7 10 11 13 14 104 105 106 107 108 109 110 111)) ; y13
                           (golden-tile '(0 1 7 10 11 13 14 120 121 122 123 124 125 126 127)) ; y15
                           (golden-tile '(0 1 7 10 11 13 14 112 113 114 115 116 117 118 119) t)))
        (check (not (bytes-equal right wrong))))
      (let ((wrong (copy-seq right))) (setf (aref wrong 0) 255) ; brightened/red palette
        (check (not (bytes-equal right wrong))))))
  (let ((blank (make-array 16 :initial-element 0)))
    (dolist (case '((() nil) ((:k) nil) ((:u) (112 113 114 115 116 117 118 119))
                    ((:k :u) (112 113 114 115 116 117 118 119))
                    ((:k :i) nil) ((:k :b :u) (112 113 114 115 116 117 118 119))))
      (destructuring-bind (attrs lit) case
        (dolist (phase '(nil t))
          (dolist (reverse '(nil t))
            (dolist (cursor '(nil t))
              (let* ((inverse (not (null (member :i attrs))))
                     (odd (not (eq (not (eq inverse reverse)) cursor)))
                     (ink (if (and (member :k attrs) (not phase)) nil lit)))
                (check (bytes-equal (s:cell-rgba (reference-cell #\Space attrs) blank
                                               :blink-phase phase :screen-reverse reverse :cursor cursor)
                                    (golden-tile ink odd)))))))))
    ;; Plain blinking space is deliberately phase invariant, not a false refusal.
    (check (bytes-equal (s:cell-rgba (s:make-cell :blink t) blank :blink-phase nil)
                        (s:cell-rgba (s:make-cell :blink t) blank :blink-phase t)))))

(defun reference-image (cells metadata font phase &optional (width-in-cells 80))
  ;; Independent set-of-lit-columns reference. No call to the attributed raster.
  (let ((out (make-array (* width-in-cells 8 384 4) :element-type '(unsigned-byte 8)))
        (cache (make-hash-table)) (cur (getf metadata :cursor)))
    (dotimes (index (length cells))
      (let* ((cell (aref cells index)) (r (floor index width-in-cells)) (c (mod index width-in-cells))
             (char (code-char (s:cell-code cell)))
             (glyph (or (gethash char cache)
                        (setf (gethash char cache) (vttest-cursor-oracle:glyph-rows font char))))
             (swaps (+ (if (s:cell-inverse cell) 1 0) (if (getf metadata :screen-reverse) 1 0)
                       (if (and (getf cur :visible) (= (1+ r) (getf cur :row))
                                (= (1+ c) (getf cur :column))) 1 0))))
        (dotimes (y 16)
          (let* ((base (loop for x below 8 when (= 1 (mod (floor (aref glyph y) (expt 2 (- 7 x))) 2)) collect x))
                 (bold (if (s:cell-bold cell) (remove 8 (mapcar #'1+ base)) nil))
                 (columns (union base bold)))
            (when (and (s:cell-underline cell) (= y 14)) (setf columns '(0 1 2 3 4 5 6 7)))
            (when (and (s:cell-blink cell) (not phase)) (setf columns nil))
            (dotimes (x 8)
              (let* ((lit (member x columns))
                     (rgb (if (if (evenp swaps) lit (not lit)) '(235 219 178) '(29 32 33)))
                     (p (* 4 (+ (* (+ (* r 16) y) (* width-in-cells 8)) (* c 8) x))))
                (loop for value in rgb for ch from p do (setf (aref out ch) value))
                (setf (aref out (+ p 3)) 255))))))) out))

(defun raster-controls (font)
  (check (= 8 (getf (vttest-cursor-oracle:font-info font) :width)))
  (check (= 16 (getf (vttest-cursor-oracle:font-info font) :height)))
  ;; Decoder basis: retained authoritative regular E rows and the blank strike.
  (check (= 12 (getf (vttest-cursor-oracle:font-info font) :ascent)))
  (check (= -4 (getf (vttest-cursor-oracle:font-info font) :descent)))
  (check (equal '(0 0 126 64 64 64 120 64 64 64 64 126 0 0 0 0)
                (coerce (vttest-cursor-oracle:glyph-rows font #\E) 'list)))
  (check (equalp (vttest-cursor-oracle:glyph-rows font #\Space) (make-array 16 :initial-element 0)))
  (dolist (pause '(13 14 15))
    (let* ((snapshot (s:screen-snapshot pause)) (cells (reference-cells pause))
           (metadata (reference-metadata pause))
           (on (s:rasterize-attributed snapshot font :blink-phase t))
           (off (s:rasterize-attributed snapshot font :blink-phase nil)))
      (check (not (bytes-equal on off)))
      (dolist (phase '(nil t))
        (let* ((actual (if phase on off)) (reference (reference-image cells metadata font phase))
               (comparison (s:compare-screen-snapshot snapshot reference font :blink-phase phase)))
          (check (bytes-equal actual reference) (list pause phase :independent-raster))
          (check (getf comparison :pass))
          (check (= 245760 (getf comparison :compared-pixels)))
          (check (zerop (getf comparison :different-pixels)))
          (check (zerop (getf comparison :tolerance)))
          (check (zerop (getf comparison :masked-pixels)))
          (check (not (getf (s:compare-screen-snapshot snapshot reference font :blink-phase (not phase)) :pass)))
          (let ((wrong (copy-seq reference)))
            (setf (aref wrong 0) (logxor 1 (aref wrong 0)))
            (let ((result (s:compare-screen-snapshot snapshot wrong font :blink-phase phase)))
              (check (not (getf result :pass))) (check (= 1 (getf result :different-pixels)))))
          (let ((wrong (copy-seq reference)))
            (setf (aref wrong 3) 254)
            (refuses (s:compare-screen-snapshot snapshot wrong font :blink-phase phase)))))
      (refuses (s:rasterize-attributed snapshot font))
      (refuses (s:rasterize-attributed snapshot font :blink-phase :on))
      (refuses (s:compare-screen-snapshot snapshot on font))
      (refuses (s:compare-screen-snapshot snapshot #() font :blink-phase nil)))))

(defun normal-reference-metadata (pause)
  ;; Entry and output predicates are requirements, never observations of a live run.
  (list :cursor (ecase pause (1 '(:row 8 :column 14 :visible t))
                            (2 '(:row 5 :column 36 :visible t)))
        :screen-reverse nil :blink-visible nil
        :current-pen '(:bold nil :underline nil :blink nil :inverse nil
                       :foreground :default :background :default)
        :current-charset '(:g0 :ascii :g1 :inherited-unbound :invoked :g0)
        :pending-wrap nil :origin nil :margins '(1 24) :autowrap t
        :insert :inherited-unbound :saved-slot :inherited-unbound
        :visible-tabs (ecase pause (1 (loop for col from 9 to 73 by 8 collect col))
                                  (2 (loop for col from 7 to 79 by 6 collect col)))
        :source-main-sha256 "4bd1d88d41c2cc346ae9ec858f11d87243eafbb829b4a0bf40168c45a364c3c1"
        :source-main-lines (ecase pause (1 '(621 634)) (2 '(636 660)))
        :requirements
        (list :status :conditional
              :entry '(:80x24 :single-lines :normal-sgr :ascii-g0-gl :full-margins
                       :absolute-origin :normal-screen :lnm-reset :default-visible-tabs)
              :predecessor (ecase pause (1 :fresh-area-cleared)
                                       (2 :pause1-then-return-before-explicit-ed2))
              :output :complete-source-wire-lf-to-crlf-preserve-other-octets
              :boundary :post-prompt-before-reply-or-extraneous-output
              :terminal '(:delayed-wrap :positioning-cancels-wrap :cuf-clamp
                          :ht-next-or-margin :tbc1-and2-ignored)
              :cursor :externally-admitted-visible-steady)))

(defun normal-controls (font)
  (dolist (pause '(1 2))
    (let* ((snapshot (s:screen-snapshot pause)) (cells (reference-cells pause))
           (meta (normal-reference-metadata pause))
           (on (s:rasterize-attributed snapshot font :blink-phase t))
           (off (s:rasterize-attributed snapshot font :blink-phase nil)))
      (check (= pause (s:snapshot-pause snapshot)))
      (check (= 24 (s:snapshot-rows snapshot))) (check (= 80 (s:snapshot-columns snapshot)))
      (dotimes (i 1920)
        (check (equal (description (aref cells i))
                      (description (s:snapshot-cell snapshot (1+ (floor i 80)) (1+ (mod i 80)))))
               (list pause i)))
      (check (equal meta (s:snapshot-metadata snapshot)))
      (check (getf (s:compare-snapshot snapshot cells meta) :pass))
      (check (bytes-equal on off) :normal-phase-invariant-including-cursor)
      (dolist (phase '(nil t))
        (let ((reference (reference-image cells meta font phase)))
          (check (bytes-equal reference (if phase on off)))
          (let ((result (s:compare-screen-snapshot snapshot reference font :blink-phase phase)))
            (check (getf result :pass))
            (check (= 245760 (getf result :compared-pixels)))
            (check (zerop (getf result :different-pixels))))))
      (let ((copy (s:snapshot-metadata snapshot)))
        (setf (car (getf copy :visible-tabs)) 80
              (car (getf (getf copy :requirements) :entry)) :wrong-entry)
        (check (equal meta (s:snapshot-metadata snapshot))))
      ;; Every wrong grid is well-formed and reaches BOTH semantic and pixel rejection.
      (labels ((reject-grid (wrong label)
                 (check (not (getf (s:compare-snapshot snapshot wrong meta) :pass)) label)
                 (let ((result (s:compare-screen-snapshot
                                snapshot (reference-image wrong meta font t) font :blink-phase t)))
                   (check (not (getf result :pass)) label)
                   (check (plusp (getf result :different-pixels)) label)))
               (at (grid row col cell)
                 (setf (aref grid (+ (* (1- row) 80) (1- col))) cell)))
        (dolist (change (append '((24 80 #\X nil) (24 79 #\Space (:i))
                                  (24 78 #\Space (:u)))
                                (if (= pause 1) '((1 80 #\Space nil) (5 1 #\Space nil)
                                                 (8 1 #\Space nil))
                                    '((1 79 #\Space nil) (1 80 #\* nil)
                                      (4 1 #\Space nil) (5 23 #\Space nil)))))
          (destructuring-bind (row col char attrs) change
            (let ((wrong (copy-seq cells)))
              (at wrong row col (reference-cell char attrs)) (reject-grid wrong change))))
        (if (= pause 1)
            (let ((wrong (copy-seq cells)))
              (loop for col from 1 to 80 do (at wrong 4 col (reference-cell #\*)))
              (reject-grid wrong :fourth-star-row))
            (dolist (columns '((8 14 20 26 32 38 44 50 56 62 68 74 80)
                               (7 14 21 28 35 42 49 56 63 70 77)))
              (let ((wrong (copy-seq cells)))
                (dolist (row '(1 2))
                  (loop for col from 1 to 80 do (at wrong row col (reference-cell #\Space)))
                  (dolist (col columns) (at wrong row col (reference-cell #\*))))
                (reject-grid wrong columns))))
        ;; Shift complete caption/prompt spans, rather than relying only on a missing glyph.
        (dolist (row (if (= pause 1) '(5 8) '(4 5)))
          (let ((wrong (copy-seq cells)))
            (loop for col from 2 to 80 do
              (at wrong row col (aref cells (+ (* (1- row) 80) (- col 2)))))
            (at wrong row 1 (reference-cell #\Space)) (reject-grid wrong (list :shift row)))))
      ;; Well-formed mode/cursor metadata, independent of cells and hashes.
      (dolist (change '((:origin t) (:autowrap nil) (:margins (2 23))
                        (:pending-wrap t) (:screen-reverse t)))
        (let ((wrong (copy-tree meta)))
          (setf (getf wrong (first change)) (second change))
          (check (not (getf (s:compare-snapshot snapshot cells wrong) :pass)) change)))
      (dolist (field '(:row :column))
        (let ((wrong (copy-tree meta)))
          (incf (getf (getf wrong :cursor) field))
          (check (not (getf (s:compare-snapshot snapshot cells wrong) :pass)))
          (check (not (getf (s:compare-screen-snapshot
                            snapshot (reference-image cells wrong font t) font :blink-phase t) :pass)))))
      (refuses (s:rasterize-attributed snapshot font))
      (refuses (s:rasterize-attributed snapshot font :blink-phase :on))
      (refuses (s:screen-snapshot pause :columns 132)))))

(defmacro refuses-field (field &body body)
  `(check (handler-case (progn ,@body nil)
            (s:profile-error (condition) (eq ,field (s:profile-error-field condition))))))

(defun width-case (pause)
  ;; Literal captions/next-cursor columns independently counted from main.c.
  (ecase pause
    (3 '(132 t "This is 132 column mode, light background." 75))
    (4 '(80 t "This is 80 column mode, light background." 74))
    (5 '(132 nil "This is 132 column mode, dark background." 74))
    (6 '(80 nil "This is 80 column mode, dark background." 73))))

(defun width-reference-cells (columns caption)
  ;; Enumerate every coordinate, rather than using the oracle's span writes.
  (map 'vector #'reference-cell
       (loop for row from 1 to 24 append
         (loop for col from 1 to columns collect
           (cond ((and (= row 1) (< col columns)) (digit-char (mod col 10)))
                 ((and (<= 3 row 20) (<= row col) (< col (+ row (length caption))))
                  (char caption (- col row)))
                 ((and (= row 20) (<= (+ 20 (length caption)) col)
                       (< col (+ 33 (length caption))))
                  (char "Push <RETURN>" (- col 20 (length caption))))
                 (t #\Space))))))

(defun width-reference-metadata (pause)
  (destructuring-bind (columns light caption cursor) (width-case pause)
    (declare (ignore caption))
    (list :cursor (list :row 20 :column cursor :visible t)
          :screen-reverse light :blink-visible nil
          :current-pen '(:bold nil :underline nil :blink nil :inverse nil
                         :foreground :default :background :default)
          :current-charset '(:g0 :ascii :g1 :inherited-unbound :invoked :g0)
          :pending-wrap nil :origin nil :margins '(1 24) :autowrap t
          :insert :inherited-unbound :saved-slot :inherited-unbound
          :column-mode columns :lnm nil :smooth-scroll nil
          :visible-tabs (if (= columns 132)
                            '(9 17 25 33 41 49 57 65 73 81 89 97 105 113 121 129 132)
                            '(9 17 25 33 41 49 57 65 73))
          :source-main-sha256 "4bd1d88d41c2cc346ae9ec858f11d87243eafbb829b4a0bf40168c45a364c3c1"
          :source-main-lines (if (= columns 132) '(661 682) '(683 693))
          :source-members
          '((:member "vttest-20251205/main.c" :lines (661 693))
            (:member "vttest-20251205/esc.c" :lines (164 184)
             :sha256 "de36d3e70cf0d750ab9a444af9419b0fc45f08415430474e66b5e54a687a645d")
            (:member "vttest-20251205/unix_io.c" :lines (237 270)
             :sha256 "a92b41cc23ae55fdd35a36818a4ec1a69e9f0d2c6606d1dbb3f1e6f732f2ab73"))
          :requirements
          (list :status :conditional
                :entry '(:fresh-area-80x24 :single-lines :normal-sgr :ascii-g0-gl
                         :full-margins :absolute-origin :autowrap :lnm-reset :jump-scroll)
                :predecessor (ecase pause
                               (3 '(:pause 2 :reply :return :then :explicit-background-deccolm132-ed2-cup-tbc3-hts))
                               (4 '(:pause 3 :reply :return :then :deccolm80-ed2-cup))
                               (5 '(:pause 4 :reply :return :then :explicit-background-deccolm132-ed2-cup-tbc3-hts))
                               (6 '(:pause 5 :reply :return :then :deccolm80-ed2-cup)))
                :dimensions (list 24 columns 8 16)
                :output :complete-source-wire-lf-to-crlf-preserve-other-octets
                :input-echo-profile :inherited-canonical-echo-crlf-v1
                :boundary :post-prompt-before-reply-or-extraneous-output
                :terminal '(:deccolm-exact-width :single-lines :ed2-normal-spaces
                            :positioning-cancels-wrap :cuf-clamp :global-screen-reversal)
                :tabs :visible-projection-only
                :cursor :externally-admitted-visible-steady))))

(defun width-background-controls (font)
  (let ((enumerated 0) (positive 0) (grid-negatives 0) (pixel-negatives 0)
        (mode-negatives 0))
    (dolist (pause '(3 4 5 6))
      (destructuring-bind (columns light caption cursor) (width-case pause)
        (let* ((snapshot (s:screen-snapshot pause :columns columns))
               (other (s:screen-snapshot pause :columns columns))
               (cells (width-reference-cells columns caption))
               (meta (width-reference-metadata pause))
               (on (s:rasterize-attributed snapshot font :blink-phase t))
               (off (s:rasterize-attributed snapshot font :blink-phase nil)))
          (check (= pause (s:snapshot-pause snapshot)))
          (check (= columns (s:snapshot-columns snapshot)))
          (check (= 24 (s:snapshot-rows snapshot)))
          (dotimes (index (* 24 columns))
            (incf enumerated)
            (check (equal (description (aref cells index))
                          (description (s:snapshot-cell snapshot
                                       (1+ (floor index columns)) (1+ (mod index columns)))))
                   (list pause :cell index)))
          (let ((result (s:compare-snapshot snapshot cells meta)))
            (check (getf result :pass))
            (check (= (* 24 columns) (getf result :compared-cells))))
          (check (bytes-equal on off) :normal-steady-cursor-phase-invariance)
          (dolist (phase '(nil t))
            (let* ((reference (reference-image cells meta font phase columns))
                   (result (s:compare-screen-snapshot snapshot reference font :blink-phase phase)))
              (incf positive)
              (check (bytes-equal reference (if phase on off)))
              (check (getf result :pass))
              (check (= (* columns 8 384) (getf result :compared-pixels))))
            ;; Independently inspect every component of the entire blank cursor tile.
            (dotimes (y 16)
              (dotimes (x 8)
                (loop for channel below 4
                      for expected in (if light '(29 32 33 255) '(235 219 178 255)) do
                  (check (= expected (aref (if phase on off)
                                          (+ (* 4 (+ (* (+ (* 19 16) y) (* columns 8))
                                                       (* (1- cursor) 8) x)) channel)))
                         (list pause phase :cursor-tile y x channel))))))
          ;; Fresh vector, nested list, and string copies cannot affect either instance.
          (let* ((copy (s:snapshot-cells snapshot)) (m (s:snapshot-metadata snapshot))
                 (requirements (getf m :requirements)) (members (getf m :source-members)))
            (setf (aref copy (1- (length copy))) (reference-cell #\X '(:b :u :k :i))
                  (getf (getf m :cursor) :column) 1
                  (car (getf m :margins)) 2
                  (car (getf m :visible-tabs)) 80
                  (char (getf m :source-main-sha256) 0) #\X
                  (char (getf (first members) :member) 0) #\X
                  (car (getf (first members) :lines)) 0
                  (char (getf (second members) :sha256) 0) #\X
                  (car (getf requirements :dimensions)) 1
                  (getf (getf requirements :predecessor) :pause) 100
                  (car (getf requirements :terminal)) :wrong)
            (check (getf (s:compare-snapshot snapshot cells meta) :pass))
            (check (getf (s:compare-snapshot other cells meta) :pass)))
          (labels ((reject (wrong wrong-meta label &optional (grid t))
                     (if grid (incf grid-negatives) (incf mode-negatives))
                     (check (not (getf (s:compare-snapshot snapshot wrong wrong-meta) :pass)) label)
                     (let ((result (s:compare-screen-snapshot
                                    snapshot (reference-image wrong wrong-meta font t columns)
                                    font :blink-phase t)))
                       (incf pixel-negatives)
                       (check (not (getf result :pass)) label)
                       (check (plusp (getf result :different-pixels)) label)))
                   (at (grid row col char &optional attrs)
                     (setf (aref grid (+ (* (1- row) columns) (1- col)))
                           (reference-cell char attrs))))
            ;; Blank/attributed spaces, ruler final column, caption and prompt witnesses.
            (dolist (change (list (list 1 columns #\0 nil) '(1 1 #\Space nil)
                                  '(2 1 #\X nil) '(24 1 #\Space (:i))
                                  '(24 2 #\Space (:u)) '(3 3 #\Space nil)
                                  (list 20 (+ 20 (length caption)) #\Space nil)))
              (destructuring-bind (row col char attrs) change
                (let ((wrong (copy-seq cells)))
                  (at wrong row col char attrs) (reject wrong meta change))))
            ;; Wrong but same-size width caption, and an actual wrong background word.
            (dolist (wrong-caption
                     (list (third (width-case (ecase pause (3 4) (4 3) (5 6) (6 5))))
                           (third (width-case (ecase pause (3 5) (4 6) (5 3) (6 4))))))
              (reject (width-reference-cells columns wrong-caption) meta :wrong-caption))
            ;; Shift the full row20 prompt by one, inserting a forbidden separator.
            (let ((wrong (copy-seq cells)))
              (loop for col from (+ 20 (length caption)) to cursor do (at wrong 20 col #\Space))
              (loop for char across "Push <RETURN>" for col from (+ 21 (length caption)) do
                (at wrong 20 col char))
              (reject wrong meta :prompt-separator))
            ;; Wrong ruler lengths: truncate at79 in132, and at40 in80.
            (let ((wrong (copy-seq cells)))
              (loop for col from (if (= columns 132) 80 41) below columns do
                (at wrong 1 col #\Space))
              (reject wrong meta :wrong-width-ruler))
            (dolist (field '(:row :column))
              (let ((wrong (copy-tree meta)))
                (incf (getf (getf wrong :cursor) field))
                (reject cells wrong (list :cursor field) nil)))
            (let ((wrong (copy-tree meta)))
              (setf (getf wrong :screen-reverse) (not light))
              (reject cells wrong :whole-screen-reversal nil)))
          ;; Other mode changes affect semantic requirements, not necessarily pixels.
          (dolist (change (list '(:origin t) '(:autowrap nil) '(:margins (2 23))
                                '(:pending-wrap t) '(:lnm t) '(:smooth-scroll t)
                                (list :column-mode (if (= columns 132) 80 132))))
            (let ((wrong (copy-tree meta)))
              (setf (getf wrong (first change)) (second change))
              (incf mode-negatives)
              (check (not (getf (s:compare-snapshot snapshot cells wrong) :pass)) change)))
          (refuses-field :dimensions (s:screen-snapshot pause :columns (if (= columns 132) 80 132)))
          (refuses-field :dimensions (s:screen-snapshot pause :columns columns :rows 25))
          (refuses-field :dimensions (s:screen-snapshot pause :columns columns :cell-width 9))
          (refuses-field :dimensions (s:screen-snapshot pause :columns columns :cell-height 15))
          (when (= columns 132) (refuses-field :dimensions (s:screen-snapshot pause)))
          (refuses-field :column (s:snapshot-cell snapshot 1 (1+ columns)))
          (refuses-field :cell-count (s:compare-snapshot snapshot #() meta))
          (refuses-field :blink-phase (s:rasterize-attributed snapshot font))
          (refuses-field :blink-phase (s:rasterize-attributed snapshot font :blink-phase :on))
          (refuses-field :blink-phase (s:compare-screen-snapshot snapshot on font))
          (refuses-field :blink-phase (s:compare-screen-snapshot snapshot on font :blink-phase 0))
          (refuses-field :rgba-profile
            (s:compare-screen-snapshot snapshot
             (make-array (* (if (= columns 132) 80 132) 8 384 4) :initial-element 255)
             font :blink-phase nil)))))
    (format t "Width/background: ~d cells, ~d positive full rasters, ~d wrong grids, ~d pixel negatives, ~d metadata negatives.~%"
            enumerated positive grid-negatives pixel-negatives mode-negatives)))

(defun middle-case (pause)
  ;; Literal physical rows, margins, mode and cursor from the approved contract.
  (ecase pause
    (7 '(12 (12 13) t t 14 "Soft"))
    (8 '(1 (1 24) t t 14 "Soft"))
    (9 '(12 (12 13) t nil 14 "Jump"))
    (10 '(1 (1 24) t nil 14 "Jump"))
    (11 '(23 (23 24) t nil 74 nil))
    (12 '(1 (23 24) nil nil 60 nil))))

(defun middle-reference-cells (pause)
  ;; Coordinate enumeration independent of the builder's writes. Every tail and
  ;; every unlisted row is explicitly space. D29..D7 are final DOWN residuals.
  (destructuring-bind (top margins origin smooth cursor word) (middle-case pause)
    (declare (ignore origin smooth cursor))
    (map 'vector #'reference-cell
         (loop for row from 1 to 24 append
           (let ((line
                   (if word
                       (cond ((= row top) "Push <RETURN>")
                             ((< top row (1+ (second margins)))
                              (format nil "~a scroll down region [~d..~d] size ~d Line ~d"
                                      word (first margins) (second margins)
                                      (if (= top 12) 2 24)
                                      (if (= top 12) 29 (- 31 row))))
                             (t ""))
                       (cond ((= row 24)
                              "Origin mode test. This line should be at the bottom of the screen.")
                             ((= row top)
                              (ecase pause
                                (11 "This line should be the one above the bottom of the screen. Push <RETURN>")
                                (12 "This line should be at the top of the screen. Push <RETURN>")))
                             (t "")))))
             (loop for col from 0 below 80 collect
               (if (< col (length line)) (char line col) #\Space)))))))

(defun middle-reference-metadata (pause)
  (destructuring-bind (top margins origin smooth cursor word) (middle-case pause)
    (declare (ignore word))
    (list :cursor (list :row top :column cursor :visible t)
          :screen-reverse nil :blink-visible nil
          :current-pen '(:bold nil :underline nil :blink nil :inverse nil
                         :foreground :default :background :default)
          :current-charset '(:g0 :ascii :g1 :inherited-unbound :invoked :g0)
          :pending-wrap nil :origin origin :margins (copy-list margins) :autowrap t
          :insert :inherited-unbound :saved-slot :inherited-unbound
          :column-mode 80 :lnm nil :smooth-scroll smooth
          :visible-tabs '(9 17 25 33 41 49 57 65 73)
          :source-main-sha256 "4bd1d88d41c2cc346ae9ec858f11d87243eafbb829b4a0bf40168c45a364c3c1"
          :source-main-lines (ecase pause ((7 8 9 10) '(549 591 695))
                                      (11 '(696 703)) (12 '(704 711)))
          :requirements
          (list :status :conditional :predecessor (list :pause (1- pause) :reply :return)
                :entry '(:source-sequence-from-fresh-area :single-lines :normal-sgr
                         :ascii-g0-gl :autowrap :lnm-reset :80x24)
                :output :complete-source-wire-lf-to-crlf-preserve-other-octets
                :input-echo-profile :inherited-canonical-echo-crlf-v1
                :boundary :post-prompt-before-reply-or-extraneous-output
                :terminal '(:ed2-whole-display :decom-relative-cup :margin-clamped-cuu-cud
                            :two-ri-per-down-iteration :positioning-cancels-wrap)
                :tabs :visible-projection-only
                :cursor :externally-admitted-visible-steady))))

(defun scrolling-counterexample (pause reverse-indices &optional (cr-insertion t))
  "Separate small source-command model, only to challenge incorrect RI/LF rules.
It runs BOTH directions, including the up residual that a missing RI preserves."
  (destructuring-bind (top margins origin smooth cursor word) (middle-case pause)
    (declare (ignore origin smooth cursor))
    (let* ((bottom (second margins)) (row bottom) (col 1) (wrap nil)
           (cells (make-array 1920 :initial-element (reference-cell #\Space))))
      (labels ((scroll-up ()
                 (loop for r from top below bottom do
                   (replace cells cells :start1 (* (1- r) 80) :start2 (* r 80) :end2 (* (1+ r) 80)))
                 (fill cells (reference-cell #\Space) :start (* (1- bottom) 80) :end (* bottom 80)))
               (scroll-down ()
                 (loop for r downfrom bottom above top do
                   (replace cells cells :start1 (* (1- r) 80) :start2 (* (- r 2) 80) :end2 (* (1- r) 80)))
                 (fill cells (reference-cell #\Space) :start (* (1- top) 80) :end (* top 80)))
               (lf () (if (= row bottom) (scroll-up) (incf row))
                      (when cr-insertion (setf col 1)) (setf wrap nil))
               (ri () (if (= row top) (scroll-down) (decf row)) (setf wrap nil))
               (write-text (text)
                 (loop for ch across text do
                   (when wrap (setf col 1) (lf))
                   (setf (aref cells (+ (* (1- row) 80) (1- col))) (reference-cell ch))
                   (if (= col 80) (setf wrap t) (incf col))))
               (caption (direction n)
                 (format nil "~a scroll ~a region [~d..~d] size ~d Line ~d"
                         word direction top bottom (1+ (- bottom top)) n)))
        (loop for n from 1 to 29 do (write-text (caption "up" n)) (lf))
        (setf row top wrap nil)
        (loop for n from 1 to 29 do
          (write-text (caption "down" n)) (lf)
          (dotimes (i reverse-indices) (ri)))
        (write-text "Push <RETURN>")
        cells))))

(defun middle-controls (font)
  (let ((enumerated 0) (positive 0) (wrong-grids 0) (pixel-negatives 0) (mode-negatives 0))
    (dolist (pause '(7 8 9 10 11 12))
      (let ((snapshot (s:screen-snapshot pause)) (cells (middle-reference-cells pause))
            (meta (middle-reference-metadata pause)) (top (first (middle-case pause))))
        (check (= pause (s:snapshot-pause snapshot)))
        (check (= 80 (s:snapshot-columns snapshot))) (check (= 24 (s:snapshot-rows snapshot)))
        (dotimes (i 1920)
          (incf enumerated)
          (check (equal (description (aref cells i))
                        (description (s:snapshot-cell snapshot (1+ (floor i 80)) (1+ (mod i 80)))))
                 (list pause :cell i)))
        (check (equal meta (s:snapshot-metadata snapshot)))
        (check (getf (s:compare-snapshot snapshot cells meta) :pass))
        (dolist (phase '(t nil))
          (let ((result (s:compare-screen-snapshot snapshot (reference-image cells meta font phase)
                                                    font :blink-phase phase)))
            (incf positive) (check (getf result :pass))))
        ;; Fresh public trees and vectors, including nested modes and provenance.
        (let ((copy (s:snapshot-cells snapshot)) (m (s:snapshot-metadata snapshot)))
          (setf (aref copy 0) (reference-cell #\Z)
                (getf (getf m :cursor) :column) 2
                (first (getf m :margins)) 2
                (first (getf (getf m :requirements) :entry)) :wrong
                (char (getf m :source-main-sha256) 0) #\X)
          (check (getf (s:compare-snapshot snapshot cells meta) :pass))
          (check (getf (s:compare-snapshot (s:screen-snapshot pause) cells meta) :pass)))
        (labels ((at (grid row column ch)
                   (setf (aref grid (+ (* (1- row) 80) (1- column))) (reference-cell ch)))
                 (reject (wrong &optional (wrong-meta meta) (grid-p t))
                   (let ((semantic (s:compare-snapshot snapshot wrong wrong-meta))
                         (raster (s:compare-screen-snapshot snapshot
                                  (reference-image wrong wrong-meta font t) font :blink-phase t)))
                     (check (not (getf semantic :pass)))
                     (when grid-p
                       (incf wrong-grids) (check (plusp (getf semantic :different-cells))))
                     (incf pixel-negatives)
                     (check (not (getf raster :pass)))
                     (check (plusp (getf raster :different-pixels))))))
          ;; Wrong prompt adjacency, blank tail and a row outside the cleared region.
          (dolist (coordinate (list (list top (if (<= pause 10) 1 (if (= pause 11) 61 47)))
                                    (list top 80) '(2 80)))
            (let ((wrong (copy-seq cells)))
              (at wrong (first coordinate) (second coordinate) #\Z) (reject wrong)))
          (if (<= pause 10)
              (progn
                ;; The command-model positive binds the counterexamples to source operations.
                (check (getf (s:compare-snapshot snapshot (scrolling-counterexample pause 2) meta) :pass))
                (reject (scrolling-counterexample pause 1))
                (reject (scrolling-counterexample pause 0))
                (reject (scrolling-counterexample pause 2 nil))
                (reject (middle-reference-cells (ecase pause (7 8) (8 7) (9 10) (10 9))))
                ;; End direction/line number: a recognizable but wrong residual.
                (let ((wrong (copy-seq cells))) (at wrong (1+ top) 13 #\u) (reject wrong)))
              (let ((wrong (copy-seq cells)) (other-row (if (= pause 11) 1 23)))
                (replace wrong cells :start1 (* (1- other-row) 80)
                                     :start2 (* (1- top) 80) :end2 (* top 80))
                (fill wrong (reference-cell #\Space) :start (* (1- top) 80) :end (* top 80))
                (reject wrong)))
          (dolist (field '(:row :column))
            (let ((wrong (copy-tree meta)))
              (incf (getf (getf wrong :cursor) field)) (reject cells wrong nil))))
        ;; Modes need exact semantic rejection even where the raster is invariant.
        (dolist (change (list (list :origin (not (getf meta :origin)))
                              (list :smooth-scroll (not (getf meta :smooth-scroll)))
                              '(:margins (2 22)) '(:pending-wrap t) '(:lnm t)
                              '(:autowrap nil) '(:visible-tabs (9 17))))
          (let ((wrong (copy-tree meta)))
            (setf (getf wrong (first change)) (second change))
            (incf mode-negatives)
            (check (not (getf (s:compare-snapshot snapshot cells wrong) :pass)))))
        (refuses-field :dimensions (s:screen-snapshot pause :columns 132))
        (refuses-field :dimensions (s:screen-snapshot pause :rows 25))))
    (check (= enumerated 11520))
    (format t "Middle six: ~d cells, ~d positive full rasters, ~d wrong grids, ~d pixel negatives, ~d metadata negatives.~%"
            enumerated positive wrong-grids pixel-negatives mode-negatives)))

(defun blink-content-controls (visible-p)
  "Exercise the renderer content helper through an inert screen adapter.
VISIBLE-P accepts (:CELLS rank-two-array :LOGICAL-COLUMNS vector); cells
are (:CHAR character :WIDTH integer :BLINK boolean :UNDERLINE boolean).
The finite runner supplies the source-defined renderer helper, not a copy."
  (labels ((cell (character &key (width 1) blink underline)
             (list :char character :width width :blink blink :underline underline))
           (screen (cells &optional (logical-columns (length cells)))
             (list :cells (make-array (list 1 (length cells)) :initial-contents (list cells))
                   :logical-columns (vector logical-columns)))
           (snapshot-screen (pause)
             (let ((snapshot (s:screen-snapshot pause))
                   (grid (make-array '(24 80))))
               (dotimes (row 24)
                 (dotimes (column 80)
                   (let ((source (s:snapshot-cell snapshot (1+ row) (1+ column))))
                     (setf (aref grid row column)
                           (cell (code-char (s:cell-code source))
                                 :width (s:cell-width source) :blink (s:cell-blink source)
                                 :underline (s:cell-underline source))))))
               (list :cells grid :logical-columns (make-array 24 :initial-element 80)))))
    (dolist (pause '(1 2))
      (let ((snapshot (s:screen-snapshot pause)))
        (check (not (funcall visible-p (snapshot-screen pause))) (list pause :normal-content))
        (check (null (getf (s:snapshot-metadata snapshot) :blink-visible))
               (list pause :normal-expectation))
        (check (getf (s:compare-snapshot snapshot (reference-cells pause)
                                        (normal-reference-metadata pause)) :pass)
               (list pause :normal-contract))))
    (check (funcall visible-p (screen (list (cell #\A :blink t)))) :blinking-glyph)
    (check (funcall visible-p (screen (list (cell #\Space :blink t :underline t))))
           :blinking-underline)
    (check (not (funcall visible-p (screen (list (cell #\Space :blink t))))) :blank-blink)
    (check (not (funcall visible-p
                        (screen (list (cell #\Space) (cell #\A :blink t)) 1)))
           :hidden-blinking-column)
    (check (not (funcall visible-p
                        (screen (list (cell #\A :width 0 :blink t :underline t)))))
           :doublewidth-tail-only)
    (let* ((snapshot (s:screen-snapshot 14))
           (metadata (s:snapshot-metadata snapshot)))
      (check (funcall visible-p (snapshot-screen 14)) :pause14-required-blink-content)
      (check (eq t (getf metadata :blink-visible)) :pause14-blink-on-expectation)
      (check (getf (s:compare-snapshot snapshot (reference-cells 14) metadata) :pass)
             :pause14-content-contract)
      ;; Use pause14's actual underlined blinking cell with an inert blank glyph.
      ;; The shared oracle requires the visible phase on either native backend.
      (let ((source (s:snapshot-cell snapshot 10 6))
            (blank (make-array 16 :initial-element 0)))
        (check (and (s:cell-blink source) (s:cell-underline source)
                    (getf metadata :screen-reverse)) :pause14-underlined-blink)
        (check (bytes-equal (s:cell-rgba source blank :screen-reverse t :blink-phase t)
                            (golden-tile '(112 113 114 115 116 117 118 119) t))
               :pause14-blink-on-underline)
        (check (bytes-equal (s:cell-rgba source blank :screen-reverse t :blink-phase nil)
                            (golden-tile nil t))
               :pause14-blink-off-has-no-underline)))))

(defun run-tests (verified-font-path)
  "Only assigned modules and the reviewed pure decoder/comparator are evaluated.
The external finite runner must pin VERIFIED-FONT-PATH before this binary read."
  (let ((*checks* 0))
    (semantic-controls)
    (pixel-controls)
    (let ((font (vttest-cursor-oracle:read-bytes verified-font-path)))
      (raster-controls font)
      (normal-controls font)
      (width-background-controls font)
      (middle-controls font))
    (format t "~d screen oracle controls passed; 31296 cells, thirty positive full rasters, no images.~%" *checks*)
    *checks*))
