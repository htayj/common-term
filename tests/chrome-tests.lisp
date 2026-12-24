;;;; Padding and background opacity, without a display server or a GPU.
(defpackage #:lispterm.chrome.tests
  (:use #:cl) (:export #:run-tests)
  (:local-nicknames (#:wl #:lispterm.display.wayland) (#:x11 #:lispterm.display.x11)
                    (#:platform #:lispterm.platform.tests) (#:mouse #:lispterm.mouse-input.tests))
  (:import-from #:lispterm.platform.tests #:check #:for-cases #:between #:pick #:font))
(in-package #:lispterm.chrome.tests)

(defun fails-p (function)
  (handler-case (progn (funcall function) nil) (error () t)))

;;; Where the cells are

(defun layout-tests ()
  (for-cases (20000)
    (let ((length (between 1 3000)) (cell (between 1 60)) (padding (between 0 200))
          (center-p (zerop (random 2))))
      (multiple-value-bind (cells origin inset) (ltd::axis-layout length cell padding center-p)
        (let* ((case (list length cell padding center-p)) (end (+ origin (* cells cell)))
               (after (- length inset end)))
          (check (and (<= 1 cells) (<= 0 inset padding) (<= inset origin)) :sane case)
          (cond ((>= length (+ cell (* 2 padding)))
                 (check (= inset padding) :padding-as-asked case)
                 (check (< -1 (+ after (- origin inset)) cell) :less-than-a-cell-left-over case)
                 (check (if center-p (<= 0 (- after (- origin inset)) 1) (= origin inset))
                        :left-over-goes-where-asked case))
                ;; Two strips are alike, so an odd pixel may be left to the cells.
                (t (check (<= (* cells cell) (1+ cell)) :one-cell-before-padding case)
                   (when (>= length cell) (check (<= end (- length inset)) :the-cell-fits case))))))))
  ;; Without padding a grid is where it always was.
  (for-cases (2000)
    (let ((length (between 1 3000)) (cell (between 1 60)))
      (check (equal (list (max 1 (floor length cell)) 0 0)
                    (multiple-value-list (ltd::axis-layout length cell 0 nil)))
             :nothing-changes-without-padding length cell))))

(defun a-display (&rest options &key (width 200) (height 120) (backend :none) &allow-other-keys)
  (let ((display (apply #'ltd::make-display :owner sb-thread:*current-thread* :allow-other-keys t
                        :font (or (getf options :font) (font)) :backend backend options)))
    (ltd:resize-display display width height)
    display))

(defun window-size-tests ()
  "The window asked for holds the grid asked for, at every output scale."
  (let ((font (font)))
    (for-cases (3000)
      (let* ((density (/ (between 120 480) 120)) (columns (between 1 200)) (rows (between 1 80))
             (display (ltd::make-display :font font :density density
                                         :padding-x (between 0 40) :padding-y (between 0 40)
                                         :center-grid (zerop (random 2))))
             (state (wl::make-wayland-state :density density)))
        (multiple-value-bind (width height) (ltd:window-size-for display columns rows)
          (check (equal (list columns rows) (subseq (multiple-value-list
                                                     (ltd:grid-layout display width height)) 0 2))
                 :exact density columns rows)
          (let ((request (ltd::make-geometry-request :width width :height height)))
            (multiple-value-bind (across down) (wl::geometry-logical-size state request)
              (check (equal (list columns rows)
                            (subseq (multiple-value-list
                                     (ltd:grid-layout display (wl::framebuffer-length state across)
                                                      (wl::framebuffer-length state down)))
                                    0 2))
                     :in-logical-pixels density columns rows))))))))

;;; Pixels to cells and back, through a session

(defun report (session)
  "The numbers of the mouse report the application got."
  (let ((text (map 'string #'code-char (mouse:take-input session))))
    (loop for start = (position-if #'digit-char-p text) then (position-if #'digit-char-p text :start end)
          for end = (and start (or (position-if-not #'digit-char-p text :start start) (length text)))
          while start collect (parse-integer text :start start :end end))))

(defun pointer-event (display x y)
  "The event of the display's backend for the pointer at X, Y of the window's buffer."
  (ecase (ltd:display-backend display)
    (:wayland (wl::convert-event (list :mouse :action :press :button 1 :x x :y y) display))
    (:x11 (x11::queue-mouse-event display :press 1 x y 0)
     (pop (x11::x-state-events (ltd:display-backend-state display))))))

(defun mouse-tests ()
  (let ((font (font)) (seen (list 0 0)))
    (for-cases (600)
      (let* ((backend (pick '(:wayland :x11))) (repeat (if (eq backend :x11) 1 (between 1 3)))
             (density (if (or (eq backend :x11) (> repeat 1)) 1 (/ (between 120 360) 120)))
             (display (a-display :font font :backend backend :density density
                                 :padding-x (between 0 30) :padding-y (between 0 30)
                                 :center-grid (zerop (random 2))
                                 :width (between 1 900) :height (between 1 500)))
             (columns (ltd:display-columns display)) (rows (ltd:display-rows display))
             (cell-width (* repeat (ltd:font-width font))) (cell-height (* repeat (ltd:font-height font)))
             (left (* repeat (ltd:display-origin-x display))) (top (* repeat (ltd:display-origin-y display)))
             (session (mouse:mouse-session :rows rows :columns columns :cell-width cell-width
                                           :cell-height cell-height)))
        (setf (ltd:display-backend-state display)
              (if (eq backend :x11)
                  (x11::make-x-state :keyboard (x11::make-keyboard))
                  (wl::make-wayland-window
                   :protocol (wl::make-wayland-state :density density :scale (* repeat density)))))
        (flet ((at (mode x y)
                 (mouse:feed-modes session 1000 mode)
                 (lispterm::session-event session (pointer-event display x y))
                 (rest (report session))))
          ;; A pixel of a cell is reported as that cell, and as that pixel of the text.
          (loop repeat 6
                do (let* ((column (random columns)) (row (random rows))
                          (dx (random cell-width)) (dy (random cell-height))
                          (x (+ left (* column cell-width) dx)) (y (+ top (* row cell-height) dy)))
                     (check (equal (list (1+ column) (1+ row)) (at 1006 x y)) :cell backend x y)
                     (check (equal (list (+ 1 (* column cell-width) dx) (+ 1 (* row cell-height) dy))
                                   (at 1016 x y))
                            :pixel backend x y)))
          ;; Anywhere else is the nearest cell, as in xterm.
          (loop repeat 6
                do (let* ((x (- (random 1200) 100)) (y (- (random 800) 100))
                          (column (max 0 (min (1- columns) (floor (- x left) cell-width))))
                          (row (max 0 (min (1- rows) (floor (- y top) cell-height))))
                          (event (pointer-event display x y)))
                     (check (equal (list (1+ column) (1+ row)) (at 1006 x y)) :nearest-cell backend x y)
                     ;; What the view keeps for itself: selections and links.
                     (let ((view (lispterm::session-view session)) (screen (lispterm::session-screen session)))
                       (lispterm::note-pointer view screen (ltd:mouse-event-x event) (ltd:mouse-event-y event)
                                               cell-width cell-height)
                       (let ((inside (and (<= left x (+ left (* columns cell-width) -1))
                                          (<= top y (+ top (* rows cell-height) -1)))))
                         (check (equal (and inside (cons row column)) (lispterm::view-pointer view))
                                :no-link-in-the-padding x y)
                         (incf (nth (if inside 0 1) seen)))
                       (check (= (car (lispterm::view-point view screen (ltd:mouse-event-x event)
                                                            (ltd:mouse-event-y event) cell-width cell-height))
                                 (+ (lispterm.engine:top-line screen) row))
                              :selection-row x y)))))))
    (check (every (lambda (count) (> count 200)) seen) :both-inside-and-outside seen)))

;;; Frames

(defun generated-grid (columns rows colors-p)
  "Cells with and without default colours. With COLORS-P the defaults are those of a
theme and some cells ask for the very same ones."
  (let ((grid (make-array (list rows columns))) (foreground (if colors-p #xe0d0c0 nil))
        (background (if colors-p #x203040 nil)))
    (dotimes (row rows grid)
      (let ((size (if (zerop (random 5)) :double-width :single)))
        (dotimes (column columns)
          (let ((fg-default-p (zerop (random 2))) (bg-default-p (plusp (random 3))))
            (setf (aref grid row column)
                  (ltd:make-cell :char (code-char (between 33 126)) :line-size size
                                 :fg (if fg-default-p foreground (pick '(#xe0d0c0 #xff0000 #x00ff00)))
                                 :bg (if bg-default-p background (pick '(#x203040 #x0000ff #x808000)))
                                 :fg-default-p fg-default-p :bg-default-p bg-default-p
                                 :inverse (zerop (random 5)) :bold (zerop (random 3))
                                 :underline (zerop (random 5))))))))))

(defun frame (display grid margin &rest arguments)
  (ltd:paint-margins display margin)
  (apply #'ltd:draw-frame display grid arguments)
  (copy-seq (ltd:display-framebuffer display)))

(defun frame-arguments (columns rows)
  (list :cursor-row (random rows) :cursor-col (random columns) :cursor-visible (zerop (random 2))
        :cursor-shape (pick '(:block :bar :underline))
        :reverse-screen (zerop (random 3))
        :scrollbar (when (zerop (random 2)) (list (random 30) rows (+ rows 30)))))

(defun padding-tests ()
  "The padding is the background alone, and the grid what it is in a window without any."
  (let ((font (font)))
    (for-cases (300)
      (let* ((columns (between 1 9)) (rows (between 1 4)) (left (between 0 20)) (top (between 0 20))
             (across (+ (* columns (ltd:font-width font)) (* 2 left)))
             (down (+ (* rows (ltd:font-height font)) (* 2 top)))
             (padded (a-display :font font :padding-x left :padding-y top :width across :height down))
             (plain (a-display :font font :width (- across (* 2 left)) :height (- down (* 2 top))))
             (grid (generated-grid columns rows t)) (margin (random #x1000000)))
        (loop repeat 3
              do (let* ((arguments (frame-arguments columns rows))
                        (outer (apply #'frame padded grid margin arguments))
                        (inner (apply #'frame plain grid margin arguments)))
                   (check (loop for y below down
                                always (loop for x below across
                                             for pixel = (aref outer (+ x (* y across)))
                                             for in-x = (- x left) for in-y = (- y top)
                                             always (= pixel
                                                       (if (and (< -1 in-x (- across (* 2 left)))
                                                                (< -1 in-y (- down (* 2 top))))
                                                           (aref inner (+ in-x (* in-y (- across (* 2 left)))))
                                                           (logior #xff000000 margin)))))
                          :grid-in-padding columns rows left top arguments)))))))

(defun remainder-tests ()
  "No cell, cursor or scrollbar is drawn over the padding of a window of any size."
  (let ((font (font)))
    (for-cases (400)
      (let* ((width (between 1 90)) (height (between 1 70))
             (display (a-display :font font :width width :height height
                                 :padding-x (between 0 20) :padding-y (between 0 20)
                                 :center-grid (zerop (random 2))))
             (inset-x (ltd::display-inset-x display)) (inset-y (ltd::display-inset-y display))
             (columns (ltd:display-columns display)) (rows (ltd:display-rows display))
             (margin #x123456)
             (pixels (apply #'frame display (generated-grid columns rows t) margin
                            (frame-arguments columns rows))))
        (check (loop for y below height
                     always (loop for x below width
                                  always (or (and (<= inset-x x (- width inset-x 1))
                                                  (<= inset-y y (- height inset-y 1)))
                                             (= #xff123456 (aref pixels (+ x (* y width)))))))
               :padding-is-background width height inset-x inset-y)))))

(defun alpha (pixel) (ldb (byte 8 24) pixel))

(defun backdrop-p (cell reverse-p block-cursor-p)
  "The stated rule: a cell that is neither inverse nor under a block cursor and whose
background is the default one, or on a reversed screen the default foreground."
  (and (not block-cursor-p) (not (ltd:cell-inverse cell))
       (if reverse-p (ltd:cell-fg-default-p cell) (ltd:cell-bg-default-p cell))))

(defun opacity-tests ()
  (let ((font (font)) (clear 0) (opaque 0))
    (for-cases (300)
      (let* ((columns (between 1 9)) (rows (between 1 4)) (padding (between 0 9))
             (width (+ (* 2 padding) (* 8 columns) (random 8))) (height (+ (* 2 padding) (* 16 rows) (random 16)))
             (alpha (between 0 254)) (grid (generated-grid columns rows t))
             (arguments (frame-arguments columns rows)) (reverse-p (getf arguments :reverse-screen))
             (margin (if reverse-p #xe0d0c0 #x203040)))
        (flet ((drawn (alpha)
                 (apply #'frame (a-display :font font :width width :height height :alpha alpha
                                           :padding-x padding :padding-y padding)
                        grid margin arguments)))
          (let ((full (drawn 255)) (glass (drawn alpha)))
            (check (every (lambda (pixel) (= 255 (alpha pixel))) full) :opaque-at-one)
            (dotimes (index (length full))
              (multiple-value-bind (y x) (floor index width)
                (let* ((column (floor (- x padding) 8)) (row (floor (- y padding) 16))
                       (inside (and (< -1 column columns) (< -1 row rows)))
                       (scale (if (and inside (not (eq :single (ltd::cell-line-size (aref grid row 0))))) 2 1))
                       (logical (floor column scale))
                       ;; Half a doubled cell may be left over; it continues the last one.
                       (shown (min logical (1- (max 1 (floor columns scale)))))
                       (strip-p (/= shown logical))
                       (cell (and inside (aref grid row shown)))
                       (cursor-p (and cell (not strip-p) (getf arguments :cursor-visible)
                                      (eq :block (getf arguments :cursor-shape))
                                      (= row (getf arguments :cursor-row)) (= shown (getf arguments :cursor-col))))
                       (before (aref full index)) (after (aref glass index))
                       (background (if reverse-p #xffe0d0c0 #xff203040)))
                  (cond ((= after before) (incf opaque)
                         ;; Beside an odd line of double width its last background runs on
                         ;; to the padding, over what is left over beyond whole cells.
                         (check (or cell (/= before background)
                                    (and (< -1 row rows) (oddp columns) (<= columns column)
                                         (< x (- width padding))
                                         (not (eq :single (ltd::cell-line-size (aref grid row 0))))))
                                :margin-is-translucent x y))
                        (t (incf clear)
                           (check (= alpha (alpha after)) :either-opaque-or-the-setting x y)
                           (check (= before background) :only-the-default-background x y)
                           (check (or (null cell) (backdrop-p cell reverse-p cursor-p))
                                  :by-the-rule x y cell)
                           (check (loop for shift in '(16 8 0)
                                        always (= (ldb (byte 8 shift) after)
                                                  (floor (+ (* alpha (ldb (byte 8 shift) before)) 127) 255)))
                                  :premultiplied x y)))
                  ;; And the other way round: such a cell has no opaque pixel of that colour,
                  ;; but for text that was asked for in it.
                  (when (and cell (= after before) (= before background)
                             (backdrop-p cell reverse-p cursor-p))
                    (check (= (logand #xffffff background) (if reverse-p (ltd:cell-bg cell) (ltd:cell-fg cell)))
                           :background-lets-through x y cell)))))))))
    (check (and (> clear 10000) (> opaque 10000)) :both-kinds-seen clear opaque)))

(defun covered-tests ()
  "Partly covered pixels, of an antialiased glyph or a picture: laid over what is behind
the window they give what blending over an opaque background gives, but for rounding."
  (for-cases (20000)
    (let* ((alpha (between 0 255)) (color (random #x1000000)) (background (random #x1000000))
           (behind (random #x1000000)) (ink (between 0 255))
           (display (ltd::make-display :alpha alpha))
           (paper (ltd::backdrop-color display background))
           (image (ltd:make-cell-image
                   :pixels (make-array 4 :element-type '(unsigned-byte 8)
                                         :initial-contents (list (ldb (byte 8 16) color) (ldb (byte 8 8) color)
                                                                 (ldb (byte 8 0) color) ink))
                   :width 1 :height 1))
           (pixel (ltd::color-pixel (ltd::blend-ink color paper ink))))
      (check (= pixel (ltd::color-pixel (ltd::cell-image-over image 0 0 paper))) :glyphs-and-pictures-alike)
      (check (<= (abs (- (alpha pixel) (+ ink (* alpha (- 1 (/ ink 255)))))) 1) :alpha alpha ink)
      (check (<= alpha (alpha pixel)) :never-clearer)
      (when (= ink 255) (check (= pixel (logior #xff000000 color)) :ink-is-opaque))
      (when (= alpha 255)
        (check (= pixel (logior #xff000000 (ltd::blend-ink color background ink))) :opaque-as-ever))
      (loop for shift in '(16 8 0)
            for channel = (ldb (byte 8 shift) pixel)
            do (check (<= channel (alpha pixel)) :premultiplied alpha ink)
               (flet ((mix (over under share) (+ (* over share) (* under (- 1 share)))))
                 (let ((shown (+ channel (* (ldb (byte 8 shift) behind) (- 1 (/ (alpha pixel) 255)))))
                       (exact (mix (ldb (byte 8 shift) color)
                                   (mix (ldb (byte 8 shift) background) (ldb (byte 8 shift) behind) (/ alpha 255))
                                   (/ ink 255))))
                   (check (<= (abs (- shown exact)) 2) :composited alpha ink shown exact)))))))

;;; Settings

(defun settings-tests ()
  (loop for (value . expected) in '((nil 0 0) (7 7 7) ((3 9) 3 9) (0 0 0))
        do (check (equal expected (multiple-value-list (ltd::parse-padding value))) :padding value))
  (dolist (value '(-1 1001 1.5 "3" (1) (1 2 3) (1 -2) (1 . 2)))
    (check (fails-p (lambda () (ltd::parse-padding value))) :padding-refused value))
  (loop for (value expected) in '((nil 255) (1.0 255) (1 255) (0 0) (0.0 0) (1/2 128) (0.8 204))
        do (check (= expected (ltd::opacity-alpha value)) :opacity value))
  (dolist (value '(-0.1 1.01 "1" :half)) (check (fails-p (lambda () (ltd::opacity-alpha value))) :opacity-refused value))
  (flet ((option (name &rest arguments) (getf (lispterm::launcher-options arguments) name)))
    (check (null (option :padding)) :no-padding-by-default)
    (check (null (option :background-opacity)) :opaque-by-default)
    (check (equal 12 (option :padding "--padding" "12")) :one-padding)
    (check (equal '(8 4) (option :padding "--padding" "8x4")) :two-paddings)
    (check (eql 17/20 (option :background-opacity "--background-opacity" "0.85")) :decimal-opacity)
    (check (eql 1 (option :background-opacity "--background-opacity" "1")) :whole-opacity)
    (check (eq t (option :center-grid "--center-grid" "yes")) :centred)
    (check (eq nil (option :resize-increments "--resize-increments" "no")) :no-increments)
    (dolist (bad '(("--padding" "x") ("--padding" "3x") ("--padding" "wide") ("--background-opacity" "half")
                   ("--background-opacity" ".") ("--background-opacity" "1.2.3") ("--center-grid" "maybe")))
      (check (fails-p (lambda () (lispterm::launcher-options bad))) :option-refused bad))
    (let ((lispterm::*configuration* '()))
      (lispterm:configure :padding '(6 2) :background-opacity 0.5 :center-grid t :resize-increments nil)
      (check (equal '(6 2) (option :padding)) :configured-padding)
      (check (equal '(:padding (6 2) :center-grid t :opacity 0.5 :resize-increments nil)
                    (lispterm::chrome-configuration (lispterm::launcher-options '())))
             :configured)
      (check (equal 3 (option :padding "--padding" "3")) :command-line-has-the-last-word))))

(defun change-tests ()
  "Changes at run time keep the window and give the grid what is left."
  (let ((font (font)))
    (for-cases (300)
      (let* ((width (between 1 900)) (height (between 1 600))
             (display (a-display :font font :width width :height height :alpha (between 0 255)
                                 :padding-x (between 0 30) :padding-y (between 0 30)))
             (padding (list (between 0 40) (between 0 40))) (opacity (/ (between 0 100) 100))
             (event (ltd:change-chrome display :padding padding :opacity opacity)))
        (when event
          (check (and (= width (ltd:resize-event-width event)) (= height (ltd:resize-event-height event)))
                 :window-keeps-its-size))
        (let ((fresh (a-display :font font :width width :height height :padding-x (first padding)
                                :padding-y (second padding) :alpha (ltd::opacity-alpha opacity))))
          (check (equalp (ltd:display-framebuffer fresh) (ltd:display-framebuffer display)) :as-if-opened-so)
          (check (and (= (ltd:display-columns fresh) (ltd:display-columns display))
                      (= (ltd:display-origin-x fresh) (ltd:display-origin-x display))) :grid))
        (check (null (ltd:change-chrome display :padding padding :opacity opacity)) :same-again-is-nothing)
        (let ((before (copy-seq (ltd:display-framebuffer display))))
          (check (fails-p (lambda () (ltd:change-chrome display :padding -3))) :bad-padding)
          (check (fails-p (lambda () (ltd:change-chrome display :padding padding :opacity 2))) :bad-opacity)
          (check (equalp before (ltd:display-framebuffer display)) :as-it-was))))))

;;; What the window systems are told

(defun size-hints-tests ()
  (for-cases (300)
    (let* ((x (between 0 40)) (y (between 0 40)) (increments-p (zerop (random 2)))
           (display (a-display :padding-x x :padding-y y :resize-increments increments-p))
           (hints (x11::size-hints display)))
      (check (= 18 (length hints)) :eighteen-words)
      (destructuring-bind (flags min-width min-height width-step height-step base-width base-height)
          (loop for index in '(0 5 6 9 10 15 16) collect (nth index hints))
        (check (eq increments-p (logtest 64 flags)) :increments)
        (check (= (logior 16 256) (logandc2 flags 64)) :flags flags)
        (check (equal (list base-width base-height) (list (* 2 x) (* 2 y))) :base-is-the-padding)
        (check (equal (list min-width min-height) (list (+ 8 (* 2 x)) (+ 16 (* 2 y)))) :one-cell-at-least)
        (when increments-p
          (check (equal '(8 16) (list width-step height-step)) :step-is-a-cell)
          (let ((columns (between 1 200)) (rows (between 1 90)))
            (check (equal (list columns rows)
                          (subseq (multiple-value-list
                                   (ltd:grid-layout display (+ base-width (* columns width-step))
                                                    (+ base-height (* rows height-step)))) 0 2))
                   :steps-are-whole-cells)))))))

(defun opaque-region-tests ()
  (let ((opaque-p t))
    (platform::call-with-compositor
     nil
     (lambda (state)
       (let* ((surface (wl::wayland-state-surface state))
              (regions (lambda () (platform::sent surface 4))))
         (platform::configure state 400 300)
         (wl::size-surface state)
         (let ((region (first (first (funcall regions)))))
           (check (equal '((0 0 400 300)) (platform::sent region 1)) :all-of-the-surface)
           (check (platform::sent region 0) :region-released))
         (wl::size-surface state)
         (check (= 1 (length (funcall regions))) :said-once)
         (platform::configure state 500 300)
         (wl::size-surface state)
         (check (equal '((0 0 500 300)) (platform::sent (first (first (funcall regions))) 1)) :follows-the-size)
         (setf opaque-p nil)
         (wl::size-surface state)
         (check (equal '(0) (first (funcall regions))) :nothing-when-translucent)
         (wl::size-surface state)
         (check (= 3 (length (funcall regions))) :also-said-once)
         (setf opaque-p t)
         (wl::size-surface state)
         (check (equal '((0 0 500 300)) (platform::sent (first (first (funcall regions))) 1)) :opaque-again)))
     :opaque-test (lambda () opaque-p))))

(defun run-tests ()
  (setf platform::*checks* 0)
  (dolist (test '(layout-tests window-size-tests mouse-tests padding-tests remainder-tests opacity-tests
                  covered-tests settings-tests change-tests size-hints-tests))
    (funcall test)
    (format t "~&~(~A~) ok~%" test))
  (let ((platform::*requests* nil) (platform::*events* nil)) (opaque-region-tests))
  (format t "~&CHROME PASS: ~D checks~%" platform::*checks*))
