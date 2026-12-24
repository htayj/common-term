;;;; Coloured glyphs in the CPU rasterizer, with no display connection.
(in-package #:lispterm.display)

(defparameter *colour-font* (emoji-test-font-file "common-term/CommonTermColour.ttf")
  "Squares of known colours, with a few sequences; see tests/fonts/make-fonts.py.")
(defparameter *noto-font* (emoji-test-font-file "noto/NotoColorEmoji.ttf"))

(defun emoji-test-main-font (&rest arguments)
  (apply #'load-font (emoji-test-font-file "terminus/ter-u16n.otb") 16 arguments))

(defun text-cell (codes &rest fields)
  (apply #'make-cell :char (code-char (first codes)) :combining (mapcar #'code-char (rest codes))
         (append fields '(:width 2 :fg #xffffff :bg #x000000))))

(defun emoji-test-display (font columns &optional (rows 1))
  (let ((d (make-display :font font :owner sb-thread:*current-thread*)))
    (resize-display d (* columns (font-width font)) (* rows (font-height font)))
    d))

(defun emoji-test-pixels (font cell &rest arguments)
  "CELL and its continuation in a row of their own, one 24-bit colour for each pixel."
  (let ((d (emoji-test-display font (* 2 (cell-x-scale cell)))) (grid (make-array '(1 4))))
    (dotimes (column 4)
      (setf (aref grid 0 column) (if (zerop column) cell
                                     (make-cell :width (if (= column 1) 0 1) :bg #x000000
                                                :line-size (cell-line-size cell)))))
    (apply #'draw-frame d grid arguments)
    (map 'vector (lambda (pixel) (logand pixel #xffffff)) (display-framebuffer d))))

(defun halves (pixels &key (row 8) (width 16))
  "The colours in the middle of the left and of the right half of ROW."
  (list (aref pixels (+ (* row width) (floor width 4)))
        (aref pixels (+ (* row width) (floor (* 3 width) 4)))))

;;; The shaper.
(let ((shaper (open-shaper *colour-font* 0 100)))
  (flet ((shape (text &rest features) (shape-text shaper text :features features)))
    (let ((joined (shape "fi")) (apart (shape "fi1" "-liga")))
      (assert (= 1 (length joined)))
      (assert (= 120 (shaped-glyph-x-advance (first joined))))
      (assert (equal '(0 1 2) (mapcar #'shaped-glyph-cluster apart)))
      (assert (equal '(60 60 60) (mapcar #'shaped-glyph-x-advance apart)))
      (assert (every #'zerop (mapcar #'shaped-glyph-x-offset apart)))
      (assert (equal '(0 2) (mapcar #'shaped-glyph-cluster (shape "fi1")))))
    (assert (null (shape "")))
    (assert (equal '(0) (mapcar #'shaped-glyph-index (shape "Z"))))
    (assert (handler-case (progn (shape "f" "no such feature") nil) (error () t))))
  (close-shaper shaper)
  (close-shaper shaper))
(assert (handler-case (progn (open-shaper "/nowhere/font.ttf" 0 16) nil) (error () t)))
(format t "DISPLAY SHAPER PASS~%")

;;; Each sequence the font joins is one glyph over both cells.
(let ((font (emoji-test-main-font :emoji-font *colour-font*)))
  (loop for (codes left right) in '(((#x1f600) #xff0000 #xff0000)
                                    ((#x1f44d) #xffff00 #xffff00)
                                    ((#x1f44d #x1f3fd) #xffff00 #x00ffff)
                                    ((#x1f468 #x200d #x1f469) #x0000ff #x00ff00)
                                    ((#x1f1e9 #x1f1ea) #xff0000 #xffff00)
                                    ((#x1f1ea #x1f1e9) #x00ff00 #xff0000)
                                    ((#x31 #xfe0f #x20e3) #x00ffff #x00ffff)
                                    ((#x2764 #xfe0f) #xff00ff #xff00ff)
                                    ;; No glyph for the sequence: its first glyph.
                                    ((#x1f468 #x200d #x1f525) #x0000ff #x0000ff))
        do (assert (equal (list left right) (halves (emoji-test-pixels font (text-cell codes)))) ()
                   "~X is drawn ~X" codes (halves (emoji-test-pixels font (text-cell codes)))))
  ;; Text stays text: digits, a selector, and what no font has in colour.
  (loop for codes in '((#x31) (#x31 #xfe0f) (#x31 #xfe0e #x20e3) (#x41) (#xa9 #xfe0e))
        do (assert (null (cell-color-glyph font (text-cell codes))) () "~X is in colour" codes))
  ;; What only the emoji font has is drawn from it, whatever its presentation.
  (assert (not (font-draws-p font (code-char #x2600))))
  (assert (cell-color-glyph font (text-cell '(#x2600))))
  (assert (cell-color-glyph font (text-cell '(#x2600 #xfe0e))))
  (assert (null (cell-color-glyph (emoji-test-main-font) (text-cell '(#x1f600)))))
  (flet ((look (fields &rest arguments)
           (halves (apply #'emoji-test-pixels font (apply #'text-cell '(#x1f600) fields) arguments))))
    (assert (equal '(#xff0000 #xff0000) (look '(:inverse t :bold t :italic t))))
    (assert (equal '(#xaa0000 #xaa0000) (look '(:faint t))))
    (assert (equal '(0 0) (look '(:conceal t))))
    (assert (equal '(0 0) (look '(:blink t) :blink-phase nil)))
    (assert (equal '(#xffffff #xffffff) (look '(:strike t))))
    ;; The line cursors lie over the glyph.
    (let ((pixels (emoji-test-pixels font (text-cell '(#x1f600)) :cursor-row 0 :cursor-col 0
                                     :cursor-visible t :cursor-shape :underline)))
      (assert (equal '(#xffffff #xffffff) (halves pixels :row 15)))
      (assert (equal '(#xff0000 #xff0000) (halves pixels :row 8)))))
  ;; Lines of double size show it as large as their text.
  (dolist (size '(:double-width :double-height-top :double-height-bottom))
    (assert (equal '(#x0000ff #x00ff00)
                   (halves (emoji-test-pixels font (text-cell '(#x1f468 #x200d #x1f469) :line-size size))
                           :width 32))))
  ;; The picture of an application lies over or under it.
  (flet ((with-picture (below-text alpha)
           (let ((pixels (make-pixels 16 16)))
             (loop for start below (length pixels) by 4
                   do (setf (aref pixels (+ 2 start)) 255 (aref pixels (+ 3 start)) alpha))
             (halves (emoji-test-pixels
                      font (text-cell '(#x1f600) :image (make-cell-image :pixels pixels :width 16 :height 16
                                                                          :below-text below-text)))))))
    (assert (equal '(#xff0000 #xff0000) (with-picture t 255)))
    (assert (equal '(#x0000ff #x0000ff) (with-picture nil 255)))
    (assert (equal '(#xff0000 #xff0000) (with-picture nil 0))))
  (close-font font))
(format t "DISPLAY COLOURED GLYPHS PASS~%")

;;; The emoji font is opened by the first emoji, and never where there is none.
(let ((opened '()))
  (flet ((font (&rest arguments)
           (setf opened '())
           (apply #'emoji-test-main-font
                  :on-open (lambda (font) (push (native-file-name (uiop:parse-native-namestring
                                                                   (font-path font)))
                                                opened))
                  arguments)))
    (let ((font (font :emoji-font *noto-font*)))
      (dolist (codes '((#x41) (#x31) (#x23 #x301) (#x4e2d) (#x2500)))
        (emoji-test-pixels font (text-cell codes)))
      (assert (null opened))
      (emoji-test-pixels font (text-cell '(#x1f600)))
      (emoji-test-pixels font (text-cell '(#x1f44d)))
      (assert (equal '("NotoColorEmoji.ttf") opened))
      ;; Another size has glyphs of its own from the same file.
      (let ((larger (resized-font font 32)))
        (assert (= 32 (cell-image-width (cell-color-glyph larger (text-cell '(#x1f600))))))
        (close-font larger))
      (close-font font))
    (emoji-test-pixels (font) (text-cell '(#x1f600)))
    (assert (null opened))
    ;; A font whose colours cannot be drawn is reported once, and the text glyph stays.
    (dolist (name (list (emoji-test-font-file "common-term/CommonTermGradient.ttf")
                        (emoji-test-font-file "truetype/DejaVuSansMono.ttf") "/nowhere/font.ttf"))
      (let* ((*error-output* (make-string-output-stream)) (font (font :emoji-font name)))
        (dotimes (i 3)
          (assert (equalp (emoji-test-pixels font (text-cell '(#x1f600)))
                          (emoji-test-pixels (font) (text-cell '(#x1f600))))))
        (assert (= 1 (count #\Newline (get-output-stream-string *error-output*))))
        (assert (null opened))))))

(call-with-test-fontconfig
 (lambda ()
   ;; The system of the tests has no font in colour, which is no error.
   (let* ((*error-output* (make-string-output-stream)) (font (emoji-test-main-font :system-fallback t)))
     (assert (null (cell-color-glyph font (text-cell '(#x1f600)))))
     (assert (string= "" (get-output-stream-string *error-output*))))
   (with-open-file (out (uiop:getenv "FONTCONFIG_FILE") :direction :output :if-exists :supersede)
     (format out "<?xml version=\"1.0\"?><!DOCTYPE fontconfig SYSTEM \"fonts.dtd\"><fontconfig>~{<dir>~A</dir>~}<alias binding=\"same\"><family>emoji</family><prefer><family>Noto Color Emoji</family></prefer></alias></fontconfig>"
             (mapcar (lambda (file) (string-right-trim "/" (directory-namestring file)))
                     (list *noto-font* *colour-font* (emoji-test-font-file "truetype/DejaVuSans.ttf")))))
   (flet ((emoji-path (&rest arguments)
            (let ((emoji (font-emoji-font (apply #'emoji-test-main-font arguments))))
              (and emoji (native-file-name (uiop:parse-native-namestring (font-path emoji)))))))
     (assert (equal "NotoColorEmoji.ttf" (emoji-path :system-fallback t)))
     (assert (equal "CommonTermColour.ttf" (emoji-path :system-fallback t :emoji-font "Common Term Colour")))
     (assert (equal "CommonTermColour.ttf" (emoji-path :emoji-font "Common Term Colour")))
     (assert (null (emoji-path))))))
(format t "DISPLAY EMOJI FONT CHOICE PASS~%")

;;; Property: for every character with both presentations, the selectors choose between
;;; them, and without one it has the presentation Unicode gives it.
(let ((font (load-font (emoji-test-font-file "truetype/DejaVuSans.ttf") 16 :emoji-font *noto-font*))
      (count 0) (both 0))
  (loop for code below #x110000 for char = (code-char code)
        when (and (character-flag-p char lispterm.engine.unicode:+variation-base+)
                  (character-flag-p char lispterm.engine.unicode:+pictographic+))
          do (incf count)
             (flet ((colour (&rest selectors) (cell-color-glyph font (text-cell (cons code selectors)))))
               (let ((emoji (colour +emoji-selector+)) (text (colour +text-selector+)) (plain (colour)))
                 (assert emoji () "~X has no coloured glyph" code)
                 (when (font-draws-p font char)
                   (incf both)
                   (assert (null text) () "~X is in colour as text" code)
                   (assert (eq (not plain)
                               (not (character-flag-p char lispterm.engine.unicode:+emoji-presentation+)))
                           () "~X has the wrong presentation" code))
                 (dolist (glyph (list text plain))
                   (when glyph
                     (assert (equalp (cell-image-pixels glyph) (cell-image-pixels emoji))))))))
  (assert (and (> count 300) (> both 100)))
  (close-font font)
  (format t "DISPLAY ~D CHARACTERS WITH TWO PRESENTATIONS PASS (~D in both fonts)~%" count both))

;;; Property: whatever is drawn, the glyphs kept stay under their limit, and one that was
;;; forgotten is drawn again as it was.
(let* ((*color-glyph-octets* 40000) (font (emoji-test-main-font :emoji-font *noto-font*))
       (emoji (font-emoji-font font)) (forgotten 0) (first (cell-color-glyph font (text-cell '(#x1f600))))
       (state (sb-ext:seed-random-state 11)))
  (dotimes (i 1500)
    (let ((before (emoji-font-octets emoji)) (cluster (generated-emoji-cluster state)))
      (cell-color-glyph font (text-cell (mapcar #'char-code cluster) :width (1+ (random 2 state))
                                                                     :faint (zerop (random 3 state))))
      (when (< (emoji-font-octets emoji) before) (incf forgotten))
      (assert (<= (loop for glyph being the hash-values of (emoji-font-pictures emoji)
                        sum (if (eq glyph :none) 0 (length (cell-image-pixels glyph))))
                  (emoji-font-octets emoji) *color-glyph-octets*))
      (assert (<= (hash-table-count (emoji-font-pictures emoji)) (floor *color-glyph-octets* 256)))))
  (assert (> forgotten 5))
  (assert (equalp first (cell-color-glyph font (text-cell '(#x1f600)))))
  (format t "DISPLAY 1500 GLYPHS IN A BOUNDED CACHE PASS (emptied ~D times)~%" forgotten))

;;; Property: shrinking keeps an even colour even, and opaque pixels in their own size exact.
(dotimes (seed 300)
  (let* ((state (sb-ext:seed-random-state seed))
         (columns (1+ (random 90 state))) (rows (1+ (random 90 state)))
         (width (1+ (random 40 state))) (height (1+ (random 40 state)))
         (alpha (1+ (random 255 state)))
         (color (loop repeat 3 collect (random (1+ alpha) state)))
         (pixels (make-pixels columns rows)))
    (dotimes (index (length pixels))
      (setf (aref pixels index) (if (= 3 (mod index 4)) alpha (nth (mod index 4) color))))
    (loop with out = (shrunk-pixels pixels columns rows width height)
          with expected = (append (mapcar (lambda (c) (round (* 255 c) alpha)) color) (list alpha))
          for index below (length out)
          do (assert (= (nth (mod index 4) expected) (aref out index)) ()
                     "Seed ~D: ~Dx~D to ~Dx~D" seed columns rows width height))
    (dotimes (index (length pixels))
      (setf (aref pixels index) (if (= 3 (mod index 4)) 255 (random 256 state))))
    (assert (equalp pixels (shrunk-pixels pixels columns rows columns rows)) () "Seed ~D" seed)))
(format t "DISPLAY 300 GENERATED REDUCTIONS PASS~%")

;;; Property: any cluster in any rendition is drawn, inside its own cells.
(let ((fonts (loop for (file size) in '(("terminus/ter-u16n.otb" 16) ("truetype/DejaVuSansMono.ttf" 13)
                                        ("truetype/DejaVuSansMono.ttf" 27))
                   append (loop for emoji in (list *noto-font* *colour-font*)
                                collect (load-font (emoji-test-font-file file) size :emoji-font emoji))))
      (coloured 0))
  (dotimes (seed 900)
    (let* ((state (sb-ext:seed-random-state seed)) (font (nth (mod seed (length fonts)) fonts))
           (cluster (generated-emoji-cluster state)) (width (1+ (random 2 state)))
           (size (nth (random 5 state) '(:single :single :double-width :double-height-top
                                         :double-height-bottom)))
           (scale (if (eq size :single) 1 2)) (columns (* scale 4)) (d (emoji-test-display font columns 3))
           (ground (logior #xff000000 #x123456)) (left (* scale (font-width font)))
           (right (+ left (* scale width (font-width font)))) (height (font-height font)))
      (flet ((flag (&optional (one-in 2)) (zerop (random one-in state))))
        (fill (display-framebuffer d) ground)
        (let ((cell (text-cell (mapcar #'char-code cluster) :width width :line-size size
                               :bold (flag) :italic (flag) :faint (flag) :inverse (flag) :strike (flag)
                               :blink (flag) :underline (when (flag) :curly))))
          (handler-case (draw-cells d 1 1 (list cell))
            (error (condition) (error "Seed ~D: ~S gives ~A" seed cluster condition)))
          (when (cell-color-glyph font cell) (incf coloured))
          (loop for pixel across (display-framebuffer d) for index from 0
                do (multiple-value-bind (y x) (floor index (display-width d))
                     (assert (or (= pixel ground)
                                 (and (<= left x) (< x right) (<= height y) (< y (* 2 height))))
                             () "Seed ~D: ~S leaves its cells at ~D,~D" seed cluster x y)))))))
  (mapc #'close-font fonts)
  (assert (< 400 coloured 900))
  (format t "DISPLAY 900 GENERATED CLUSTERS PASS (~D in colour)~%" coloured))
