;;;; Fonts opened only when a character needs them: the ones that stand in for what
;;;; a font lacks, and the bold and italic faces a family turns out to have.

(in-package #:lispterm.display)

(defstruct (lookup (:constructor make-lookup (name function)))
  "Something found at most once, by FUNCTION, however many sizes of a font use it.
NAME is what to call it in a report."
  name function (value nil))

(defun found-lookup (value)
  (let ((lookup (make-lookup nil nil)))
    (setf (lookup-value lookup) value)
    lookup))

(defun report-lookup-failure (lookup condition)
  (setf (lookup-value lookup) nil)
  (format *error-output* "common-term: cannot use ~A: ~A~%" (lookup-name lookup) condition)
  (finish-output *error-output*))

(defun lookup-result (lookup)
  "What LOOKUP finds. A failure is reported once and finds nothing from then on."
  (let ((function (shiftf (lookup-function lookup) nil)))
    (when function
      (handler-case (setf (lookup-value lookup) (funcall function))
        (error (condition) (report-lookup-failure lookup condition))))
    (lookup-value lookup)))

(defstruct (deferred-font (:constructor make-deferred-font (lookup finish)))
  "A font not opened yet. LOOKUP finds its source, and FINISH opens that."
  lookup finish (font nil))

(defun open-deferred-font (deferred on-open)
  "The font DEFERRED stands for, opened now if need be and given to ON-OPEN, or NIL."
  (let ((finish (shiftf (deferred-font-finish deferred) nil))
        (lookup (deferred-font-lookup deferred)))
    (when finish
      (let ((source (lookup-result lookup)))
        (when source
          (handler-case
              (let ((font (funcall finish source)))
                (setf (deferred-font-font deferred) font)
                (when on-open (funcall on-open font)))
            (error (condition) (report-lookup-failure lookup condition))))))
    (deferred-font-font deferred)))

(defstruct (system-fallback (:constructor make-system-fallback (lookup finish)))
  "The fonts of the system. LOOKUP finds their sources and characters, and FINISH
opens one. ENTRIES are (RANGES . DEFERRED-FONT)."
  lookup finish (entries nil) (listed-p nil))

(defun list-system-fonts (system)
  (unless (shiftf (system-fallback-listed-p system) t)
    (setf (system-fallback-entries system)
          (loop for (source . ranges) in (lookup-result (system-fallback-lookup system))
                collect (cons ranges
                              (make-deferred-font
                               (let ((source source))
                                 (make-lookup (font-source-path source) (constantly source)))
                               (system-fallback-finish system))))))
  (system-fallback-entries system))

(defun in-ranges-p (char ranges)
  (loop with code = (char-code char)
        for (first . last) in ranges thereis (<= first code last)))

(defun find-fallback (font suits-p on-open)
  "The first fallback of FONT for which SUITS-P, given a predicate of the characters it
draws, is true. None after it is opened, and of the system's only one that
fontconfig says will suit."
  (flet ((suitable (deferred)
           (let ((face (open-deferred-font deferred on-open)))
             (and face
                  (funcall suits-p (lambda (char) (font-draws-p face char)))
                  face))))
    (dolist (fallback (font-fallbacks font))
      (let ((face (etypecase fallback
                    (deferred-font (suitable fallback))
                    (system-fallback
                     (loop for (ranges . deferred) in (list-system-fonts fallback)
                           thereis (and (funcall suits-p
                                                 (let ((ranges ranges))
                                                   (lambda (char) (in-ranges-p char ranges))))
                                        (suitable deferred)))))))
        (when face (return face))))))

(defun inkless-p (char)
  "Whether CHAR shows nothing, so that no font has to be found for it."
  (or (member (sb-unicode:general-category char) '(:cc :cf :cs :zs :zl :zp))
      (<= #xfe00 (char-code char) #xfe0f)
      (<= #xe0100 (char-code char) #xe01ef)
      (= #x34f (char-code char))))

;;; A fallback draws in the cells of another font, on its baseline.

(defstruct (fitted-font (:include font))
  "INNER, a font with measures of its own, drawn in cells of these."
  inner)

(defstruct (enlarged-font (:include font))
  "SOURCE, a bitmap font that comes in no other fitting size, with all it draws
stretched to the cells of this one. SHOWN-FACES is a plist of its faces, likewise."
  source (shown-faces nil))

(defun fit-font (inner font)
  "INNER as a fallback of FONT. An outline font is drawn as high as FONT, or less so
that its digits are no wider."
  (when (and (font-scalable-p inner) (freetype-draws-p inner #\0))
    (loop while (and (> (font-width inner) (font-width font)) (> (font-size inner) 1))
          do (measure-freetype-font
              inner (max 1 (min (1- (font-size inner))
                                (floor (* (font-size inner) (font-width font))
                                       (font-width inner)))))))
  (make-fitted-font :inner inner :path (font-path inner) :index (font-index inner)
                    :bytes (font-bytes inner) :size (font-size font)
                    :width (font-width font) :height (font-height font)
                    :ascent (font-ascent font)))

(defun fitted-glyph (font char span)
  (let ((inner (fitted-font-inner font)))
    (cond ((upright-p char) (stretched-glyph font char span))
          ((font-scalable-p inner) (fitted-outline font char span))
          (t (scaled-dots font char span)))))

(defun clamp (value low high) (max low (min value high)))

(defun fitted-outline (font char span)
  "CHAR in the middle of its cells and on the baseline. One that would not fit whole is
moved, or drawn smaller."
  (let* ((width (* span (font-width font))) (height (font-height font))
         (out (blank-coverage width height))
         (inner (fitted-font-inner font)) (face (freetype-font-face inner)) (slot (face-slot face))
         (size (if (= span 1) (font-size inner) (min width (font-size font)))))
    (unwind-protect
         (loop
           (select-face-size face size (font-path inner))
           (unless (load-face-glyph face (char-code char)) (return out))
           (let ((columns (slot-width slot)) (rows (slot-rows slot)))
             (when (and (<= columns width) (<= rows height))
               (let* ((advance (pixels (slot-advance slot)))
                      (left (if (or (mark-p char) (zerop advance))
                                (floor (- width columns) 2)
                                (+ (slot-left slot) (floor (- width advance) 2)))))
                 (return (draw-slot slot out width height
                                    (clamp left 0 (- width columns))
                                    (clamp (- (font-ascent font) (slot-top slot))
                                           0 (- height rows))))))
             (when (= size 1) (return out))
             (setf size (clamp (floor (* size (min (/ width columns) (/ height rows))))
                               1 (1- size)))))
      (select-face-size face (font-size inner) (font-path inner)))))

(defun axis-shares (count offset scale from-count)
  "For each of COUNT pixels, the dots of FROM-COUNT that lie in it, when they are SCALE
pixels long and begin at OFFSET, as (DOT . SHARE) of the pixel each covers."
  (coerce
   (loop for pixel below count
         for start = (max 0 (/ (- pixel offset) scale))
         for end = (min from-count (/ (- (1+ pixel) offset) scale))
         collect (loop for dot from (floor start) below (ceiling end)
                       for share = (* scale (- (min end (1+ dot)) (max start dot)))
                       when (plusp share) collect (cons dot share)))
   'vector))

(defun resampled (glyph columns rows width height left top x-scale y-scale)
  "The coverage, WIDTH by HEIGHT, of GLYPH, COLUMNS by ROWS, with its corner at LEFT and
TOP and its dots X-SCALE by Y-SCALE pixels large."
  (let ((out (blank-coverage width height))
        (across (axis-shares width left x-scale columns))
        (down (axis-shares height top y-scale rows)))
    (flet ((row-ink (row x)
             (loop for (column . share) in (aref across x)
                   sum (* share (coverage glyph (+ column (* row columns)))))))
      (dotimes (y height out)
        (dotimes (x width)
          (setf (aref out (+ x (* y width)))
                (min 255 (round (loop for (row . share) in (aref down y)
                                      sum (* share (row-ink row x)))))))))))

(defun joining-box (inner)
  "Where the pieces of lines and blocks of the outline font INNER meet, in the size
selected: the left, top, width and height of its full block, or else of its cell."
  (let* ((face (freetype-font-face inner)) (slot (face-slot face)) (block #x2588))
    (if (and (plusp (%ft-char-index face block)) (load-face-glyph face block)
             (plusp (slot-width slot)) (plusp (slot-rows slot)))
        (values (slot-left slot) (slot-top slot) (slot-width slot) (slot-rows slot))
        (values 0 (pixels (face-ascender face)) (face-cell-width face)
                (max 1 (pixels (- (face-ascender face) (face-descender face))))))))

(defun stretched-outline (font char span)
  "CHAR is drawn much larger and then brought down to the cells, which leaves its edges
where they belong to a fraction of a pixel."
  (let* ((inner (fitted-font-inner font)) (face (freetype-font-face inner)) (slot (face-slot face))
         (width (* span (font-width font))) (height (font-height font)))
    (unwind-protect
         (progn
           (select-face-size face (* 8 (font-size inner)) (font-path inner))
           (multiple-value-bind (left top columns rows) (joining-box inner)
             (let* ((columns (* span columns)) (glyph (blank-coverage columns rows)))
               (when (load-face-glyph face (char-code char))
                 (draw-slot slot glyph columns rows
                            (- (slot-left slot) left) (- top (slot-top slot))))
               (resampled glyph columns rows width height
                          0 0 (/ width columns) (/ height rows)))))
      (select-face-size face (font-size inner) (font-path inner)))))

(defun stretched-glyph (font char span)
  "CHAR, a piece of a line or a block, reaching the edges of its cells as in its own
font, so that it still joins its neighbours."
  (let ((inner (fitted-font-inner font)))
    (if (font-scalable-p inner)
        (stretched-outline font char span)
        (let ((columns (* span (font-width inner))) (rows (font-height inner))
              (width (* span (font-width font))) (height (font-height font)))
          (resampled (glyph-bitmap inner char span) columns rows width height
                     0 0 (/ width columns) (/ height rows))))))

(defun scaled-dots (font char span)
  "CHAR, from a bitmap font, as large as its cells become when they fit in those of
FONT, on the baseline."
  (let* ((inner (fitted-font-inner font))
         (columns (* span (font-width inner))) (rows (font-height inner))
         (width (* span (font-width font))) (height (font-height font))
         (scale (min (/ width columns) (/ height rows))))
    (resampled (glyph-bitmap inner char span) columns rows width height
               (floor (- width (* scale columns)) 2)
               (clamp (round (- (font-ascent font) (* scale (font-ascent inner))))
                      0 (floor (- height (* scale rows))))
               scale scale)))
