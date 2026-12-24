;;;; Sized text (the kitty text sizing protocol) in the CPU rasterizer, no display connection.
(in-package #:lispterm.display)

(defun sizing-test-cells (text scale columns &key (numerator 0) (denominator 0) (vertical 0)
                                               (horizontal 0) strike fields)
  "The cells of one block, as a list of its rows, each a list of cells. TEXT is a
string, one cluster for each character, or a list of clusters."
  (let ((clusters (if (stringp text)
                      (map 'list (lambda (char) (cons (string char) (char-cell-width char))) text)
                      text)))
    (loop for row below scale
          collect (loop for column below columns
                        collect (apply #'make-cell
                                       :block (list clusters scale columns numerator denominator
                                                    vertical horizontal column row strike)
                                       fields)))))

(defun sizing-test-frame (font rows &key (columns (length (first rows))))
  "The pixels of ROWS of cells drawn from the top left corner of a display."
  (let ((d (rendition-test-display font columns (length rows))))
    (loop for row in rows for index from 0
          do (draw-cells d index 0 row))
    (copy-seq (display-framebuffer d))))

(defun sizing-test-ink (font pixels columns)
  "The rows and columns of the pixels of PIXELS, COLUMNS cells across, that are not
background: first row, last row, first column, last column, or NIL without any."
  (let ((width (* columns (font-width font)))
        (background (logior #xff000000 *default-background*))
        top bottom left right)
    (dotimes (index (length pixels))
      (unless (= background (aref pixels index))
        (multiple-value-bind (y x) (floor index width)
          (setf top (min y (or top y)) bottom (max y (or bottom y))
                left (min x (or left x)) right (max x (or right x))))))
    (and top (list top bottom left right))))

(defun sizing-test-fonts ()
  (list (load-font nil 16)
        (load-font (rendition-test-font "opentype/unscii-16-full.otf") 20
                   :bold (rendition-test-font "terminus/ter-u16b.otb"))
        (load-font (rendition-test-font "misc/unscii-16-full.pcf.gz") 16)))

;;; In a bitmap font a whole scale repeats each dot of the glyph.
(let* ((font (load-font nil 16)) (cw (font-width font)) (ch (font-height font))
       (fg (logior #xff000000 *default-foreground*)) (bg (logior #xff000000 *default-background*)))
  (dolist (scale '(1 2 3 5))
    (let ((pixels (sizing-test-frame font (sizing-test-cells "E" scale scale)))
          (glyph (glyph-bitmap font #\E)))
      (dotimes (y (* scale ch))
        (dotimes (x (* scale cw))
          (assert (= (aref pixels (+ x (* y scale cw)))
                     (if (= 1 (aref glyph (+ (floor x scale) (* cw (floor y scale))))) fg bg)))))))
  ;; A block at the size of its cells looks like the same text written plainly.
  (assert (equalp (sizing-test-frame font (sizing-test-cells "A" 1 3))
                  (rendition-test-frame font (list (make-cell :char #\A) (make-cell) (make-cell)))))
  (assert (equalp (sizing-test-frame font (sizing-test-cells "ab" 1 2))
                  (rendition-test-frame font (list (make-cell :char #\a) (make-cell :char #\b)))))
  ;; A wide character takes two scaled cells.
  (let ((wide (load-font (rendition-test-font "misc/unscii-16-full.pcf.gz") 16)))
    (assert (equalp (sizing-test-frame wide (sizing-test-cells (string (code-char #x4e2d)) 1 2))
                    (rendition-test-frame wide (list (make-cell :char (code-char #x4e2d) :width 2)
                                                     (make-cell :width 0))))))
  ;; Half the size takes a quarter of a block of two, at the place the alignment names.
  (loop for (vertical horizontal top bottom left right)
          in `((0 0 0 ,ch 0 ,cw) (1 1 ,ch ,(* 2 ch) ,cw ,(* 2 cw))
               (2 2 ,(floor ch 2) ,(+ ch (floor ch 2)) ,(floor cw 2) ,(+ cw (floor cw 2)))
               (0 1 0 ,ch ,cw ,(* 2 cw)))
        do (destructuring-bind (ink-top ink-bottom ink-left ink-right)
               (sizing-test-ink font
                                (sizing-test-frame
                                 font (sizing-test-cells (string (code-char #x2588)) 2 2
                                                         :numerator 1 :denominator 2
                                                         :vertical vertical :horizontal horizontal))
                                2)
             (assert (equal (list top (1- bottom) left (1- right))
                            (list ink-top ink-bottom ink-left ink-right)))))
  ;; A fraction that is no fraction changes nothing.
  (assert (equalp (sizing-test-frame font (sizing-test-cells "g" 2 2))
                  (sizing-test-frame font (sizing-test-cells "g" 2 2 :numerator 3 :denominator 2
                                                                    :vertical 1 :horizontal 1))))
  ;; The line through the text is drawn once, as thick as the scale.
  (let ((plain (sizing-test-frame font (sizing-test-cells " " 3 3)))
        (struck (sizing-test-frame font (sizing-test-cells " " 3 3 :strike t)))
        (width (* 3 cw)))
    (assert (every (lambda (pixel) (= pixel bg)) plain))
    (assert (equal (loop for row from (strike-row (* 3 ch)) repeat 3 collect row)
                   (rendition-test-rows struck width fg)))
    (assert (= (* 3 width) (count fg struck))))
  ;; The block takes part in the damage cache.
  (let ((cell (first (first (sizing-test-cells "E" 2 2)))))
    (assert (same-cell-p cell (first (first (sizing-test-cells "E" 2 2)))))
    (assert (not (same-cell-p cell (first (first (sizing-test-cells "F" 2 2))))))
    (assert (not (same-cell-p cell (second (first (sizing-test-cells "E" 2 2))))))
    (assert (not (same-cell-p cell (make-cell))))))
(format t "DISPLAY SIZED TEXT PASS~%")

;;; An outline font draws the text at its size, in the same place, and at a size
;;; between two whole ones with partly covered pixels.
(let* ((font (load-font (rendition-test-font "opentype/unscii-16-full.otf") 20))
       (cw (font-width font)) (ch (font-height font))
       (one (sizing-test-ink font (sizing-test-frame font (sizing-test-cells "H" 1 1)) 1))
       (pixels (sizing-test-frame font (sizing-test-cells "H" 3 3)))
       (three (sizing-test-ink font pixels 3)))
  (assert (and one three))
  (loop for small in one for large in three for limit in (list ch ch cw cw)
        do (assert (<= (abs (- large (* 3 small))) 4))
           (assert (< -1 large (* 3 limit))))
  (assert (font-scalable-p font))
  (assert (find-if (lambda (pixel)
                     (not (member (logand pixel #xffffff)
                                  (list *default-foreground* *default-background*))))
                   (sizing-test-frame font (sizing-test-cells "H" 3 3 :numerator 2 :denominator 3))))
  (assert (equalp (sizing-test-frame font (sizing-test-cells "H" 1 1))
                  (rendition-test-frame font (list (make-cell :char #\H))))))
(format t "DISPLAY SIZED OUTLINE TEXT PASS~%")

;;; Generated blocks: drawing never fails, each cell draws its own piece whatever
;;; the order, nothing lands outside the block, and concealed text is blank.
(let ((fonts (sizing-test-fonts))
      (texts (vector "A" "g" "Wj" "é" (string (code-char #x4e2d)) (string (code-char #x2588))
                     (coerce (list #\e (code-char #x301)) 'string) " " "abc" (string (code-char #x10ffff)))))
  (dotimes (seed 400)
    (let* ((state (sb-ext:seed-random-state seed))
           (font (nth (random (length fonts) state) fonts))
           (cw (font-width font)) (ch (font-height font))
           (scale (1+ (random 4 state)))
           (text (aref texts (random (length texts) state)))
           (clusters (if (zerop (random 2 state))
                         (list (cons text (1+ (random 2 state))))
                         (map 'list (lambda (char) (cons (string char) (char-cell-width char))) text)))
           (columns (* scale (max 1 (if (zerop (random 3 state))
                                        (1+ (random 4 state))
                                        (reduce #'+ clusters :key #'cdr)))))
           (fields (list :bold (zerop (random 2 state)) :italic (zerop (random 2 state))
                         :fg (random #x1000000 state) :bg #x102030
                         :faint (zerop (random 4 state)) :inverse nil))
           (rows (sizing-test-cells clusters scale columns
                                    :numerator (random 16 state) :denominator (random 16 state)
                                    :vertical (random 3 state) :horizontal (random 3 state)
                                    :strike (zerop (random 4 state)) :fields fields))
           (grid-columns (+ 2 columns)) (grid-rows (+ 2 scale))
           (d (rendition-test-display font grid-columns grid-rows))
           (width (display-width d))
           (cells (loop for row in rows for y from 1
                        append (loop for cell in row for x from 1 collect (list y x cell))))
           (bg (logior #xff000000 #x102030)))
      (handler-bind ((error (lambda (condition)
                              (format *error-output* "~&Sized text seed ~D: ~A~%" seed condition))))
        (fill (display-framebuffer d) #xff000000)
        (loop for (y x cell) in cells do (draw-cells d y x (list cell)))
        (let ((in-order (copy-seq (display-framebuffer d)))
              (shuffled (sort (copy-list cells) #'< :key (lambda (cell) (declare (ignore cell))
                                                           (random 1000 state))))
              (again (rendition-test-display font grid-columns grid-rows)))
          (fill (display-framebuffer again) #xff000000)
          (loop for (y x cell) in shuffled do (draw-cells again y x (list cell)))
          (assert (equalp in-order (display-framebuffer again)) () "order matters")
          (dotimes (index (length in-order))
            (multiple-value-bind (y x) (floor index width)
              (let ((inside (and (<= ch y (1- (* (1+ scale) ch))) (<= cw x (1- (* (1+ columns) cw))))))
                (assert (eq inside (/= #xff000000 (aref in-order index))) ()
                        "pixel ~D,~D inside ~A" x y inside)))))
        (let ((hidden (rendition-test-display font grid-columns grid-rows)))
          (loop for (y x cell) in cells
                do (let ((cell (copy-cell cell)))
                     (setf (cell-conceal cell) t)
                     (draw-cells hidden y x (list cell))))
          (loop for (y x) in cells
                do (dotimes (dy ch)
                     (dotimes (dx cw)
                       (assert (= bg (aref (display-framebuffer hidden)
                                           (+ (* x cw) dx (* width (+ (* y ch) dy)))))
                               () "concealed text shows")))))))))
(format t "DISPLAY 400 GENERATED BLOCKS OF SIZED TEXT PASS~%")
