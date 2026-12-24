;;;; Padding and background opacity in real windows: on a private Xvfb, whose RENDER
;;;; extension lays them over a known backdrop, and on headless Sway, where another window
;;;; is the backdrop and grim takes the picture. Arguments choose sections of x11, pixman
;;;; and gles2, which are the renderers of Sway, and program, which runs the whole program
;;;; there; without any all run.
(defpackage #:lispterm.chrome.gate
  (:use #:cl) (:export #:run)
  (:local-nicknames (#:x11 #:lispterm.display.x11) (#:wl #:lispterm.display.wayland)
                    (#:sway #:lispterm.wayland-platform.gate))
  (:import-from #:lispterm.wayland-platform.gate #:check #:wait-until))
(in-package #:lispterm.chrome.gate)

(defparameter *default-colors* '(#xd0e0f0 . #x204060))

(defun draw (display &key (reverse-p nil))
  "Text on default backgrounds, on others, on one that asks for the default's colour, and
a picture, with a block cursor."
  (let* ((rows (ltd:display-rows display)) (columns (ltd:display-columns display))
         (grid (make-array (list rows columns)))
         (picture (let ((octets (make-array (* 4 8 16) :element-type '(unsigned-byte 8))))
                    (dotimes (index (length octets) octets)
                      (setf (aref octets index) (if (= 3 (mod index 4)) (* 2 (floor index 4)) (mod (* 7 index) 256)))))))
    (destructuring-bind (foreground . background) *default-colors*
      (dotimes (row rows)
        (dotimes (column columns)
          (let ((default-p (/= 1 (mod (+ row column) 4))))
            (setf (aref grid row column)
                  (ltd:make-cell :char (code-char (+ 33 (mod (+ row (* 5 column)) 90)))
                                 :fg foreground :fg-default-p t
                                 :bg (cond (default-p background) ((evenp row) #x803010) (t background))
                                 :bg-default-p default-p :inverse (= 7 (mod column 11))
                                 :image (when (= 5 (mod column 9))
                                          (ltd:make-cell-image :pixels picture :width 8 :height 16)))))))
      (ltd:paint-margins display (if reverse-p foreground background)))
    (ltd:draw-frame display grid :cursor-row 1 :cursor-col 2 :cursor-visible t :reverse-screen reverse-p)
    (ltd:present display)))

(defun settle (display &optional (seconds .3))
  (loop with quiet = (get-internal-real-time) with all = nil
        for events = (ltd:poll-events display :timeout .02)
        do (when events (setf all (append all events) quiet (get-internal-real-time)))
           (when (some #'ltd:resize-event-p events) (draw display))
        until (> (- (get-internal-real-time) quiet) (* seconds internal-time-units-per-second))
        finally (return all)))

(defun over (pixel behind)
  "The premultiplied PIXEL over the opaque BEHIND."
  (loop with result = 0 for shift in '(16 8 0)
        do (setf (ldb (byte 8 shift) result)
                 (min 255 (round (+ (ldb (byte 8 shift) pixel)
                                    (/ (* (ldb (byte 8 shift) behind) (- 255 (ldb (byte 8 24) pixel))) 255)))))
        finally (return result)))

(defun color-distance (a b)
  (loop for shift in '(16 8 0) maximize (abs (- (ldb (byte 8 shift) a) (ldb (byte 8 shift) b)))))

(defun alphas (display)
  (sort (remove-duplicates (map 'list (lambda (pixel) (ldb (byte 8 24) pixel)) (ltd:display-framebuffer display))) #'<))

(defun grid-size (display) (list (ltd:display-columns display) (ltd:display-rows display)))
(defun window-size (display) (list (ltd:display-width display) (ltd:display-height display)))

;;; The whole program: what it reports and where clicks land

(defun child (path)
  (list "/bin/sh" "-c" (format nil "stty raw -echo; printf '\\033[?1000h\\033[?1016h\\033[14t\\033[18t'; exec cat > \"$1\"")
        "child" (namestring path)))

(defun program-section (label backend input click repeat)
  "Open the program with padding, 20 by 6 cells. CLICK presses at a pixel of its window."
  (let ((host nil) (read 0) (width 160) (height 96))
    (labels ((session () (lispterm::host-session host))
             (display () (lispterm::host-display host))
             (text () (if (probe-file input) (uiop:read-file-string input) ""))
             (reads (what expected)
               (wait-until (lambda () (string= expected (subseq (text) (min read (length (text)))))) 3)
               (let ((all (text)))
                 (check (list label what) expected (subseq all (min read (length all))))
                 (setf read (length all))))
             (report (x y) (format nil "~c[<0;~D;~DM~:*~:*~:*~c[<0;~D;~Dm" #\Esc x y))
             (configure (&rest options)
               (with-open-file (out (merge-pathnames "init.lisp" (uiop:pathname-directory-pathname input))
                                    :direction :output :if-exists :supersede)
                 (format out "(common-term:configure ~{~S '~S~^ ~})~%" options))
               (lispterm:reload-configuration)))
      (setf width (* width repeat) height (* height repeat))
      (unwind-protect
           (progn
             (setf host (lispterm:open :backend backend :renderer :cpu :title "float-program" :rows 6 :columns 20
                                       :padding '(10 6) :argv (child input)))
             (reads :text-area-reports (format nil "~c[4;~D;~Dt~:*~:*~:*~c[8;6;20t" #\Esc height width))
             (check (list label :terminal-size-in-pixels) (list 6 20 width height)
                    (multiple-value-list (lispterm.pty:pty-window-size (lispterm::session-pty (session)) :pixels t)))
             (check (list label :window) (list (+ 20 (/ width repeat)) (+ 12 (/ height repeat))) (window-size (display)))
             (funcall click (* repeat 10) (* repeat 6))
             (reads :first-pixel-of-the-text (report 1 1))
             (funcall click (* repeat (+ 10 33)) (* repeat (+ 6 40)))
             (reads :inside (report (+ 1 (* repeat 33)) (+ 1 (* repeat 40))))
             (funcall click (* repeat 2) (* repeat 3))
             (reads :near-corner-of-the-padding (report 1 1))
             (funcall click (* repeat (+ 10 160 6)) (* repeat (+ 6 96 3)))
             (reads :far-corner-of-the-padding (report width height))
             ;; A reload keeps the window and gives the grid what is left.
             (configure :padding 0)
             (check (list label :padding-reloaded) '(22 6)
                    (progn (wait-until (lambda () (= 22 (ltd:display-columns (display))))) (grid-size (display))))
             (check (list label :terminal-follows) '(6 22)
                    (subseq (multiple-value-list (lispterm.pty:pty-window-size (lispterm::session-pty (session)) :pixels t)) 0 2))
             (configure :padding '(10 6) :background-opacity 0.5)
             (wait-until (lambda () (let ((display (display)))
                                      (and display (eq :attached (getf (lispterm:status host) :state))
                                           (= 128 (ltd:display-alpha display)) (= 20 (ltd:display-columns display))))))
             (sleep .3)
             (check (list label :opacity-reloaded) '(128 255)
                    (let ((all (alphas (display)))) (list (first all) (car (last all)))))
             (check (list label :same-child) :running (getf (lispterm:status host) :process-state))
             (funcall click (* repeat (+ 10 9)) (* repeat (+ 6 1)))
             (reads :still-serves-it (report (+ 1 (* repeat 9)) (+ 1 repeat)))
             (check (list label :host-errors) nil (lispterm:host-errors host)))
        (when host (handler-case (lispterm:close host) (lispterm:host-error () nil)))))))

(defun call-with-configuration (function)
  (uiop:with-temporary-file (:pathname marker)
    (let ((directory (uiop:ensure-directory-pathname (format nil "~A.d" (namestring marker))))
          (saved (list lispterm::*configuration* lispterm::*reload-function* lispterm::*command-line* lispterm::*settings*)))
      (ensure-directories-exist directory)
      (sb-posix:setenv "COMTERM_CONFIG_DIR" (namestring directory) 1)
      (setf lispterm::*command-line* '() lispterm::*reload-function* (lispterm::configuration-reader '()))
      (unwind-protect (funcall function (merge-pathnames "input" directory))
        (sb-posix:unsetenv "COMTERM_CONFIG_DIR")
        (setf (values lispterm::*configuration* lispterm::*reload-function* lispterm::*command-line* lispterm::*settings*)
              (values-list saved))
        (uiop:delete-directory-tree directory :validate (constantly t))))))

;;; X11

(defvar *display-name*)

(defun call-with-server (function &rest options)
  (let* ((*display-name* (uiop:run-program "tests/free-display" :output '(:string :stripped t)))
         (server (uiop:launch-program
                  (list* "Xvfb" *display-name* "-screen" "0" "800x600x24" "-noreset" "-nolisten" "tcp" options))))
    (unwind-protect
         (progn
           (wait-until (lambda () (probe-file (format nil "/tmp/.X11-unix/X~A" (subseq *display-name* 1)))))
           (funcall function))
      (uiop:terminate-process server)
      (uiop:wait-process server))))

(defun call-with-x-window (function &rest options)
  (let ((display (apply #'ltd:open-display :backend :x11 :display-name *display-name* :columns 20 :rows 5 options)))
    (unwind-protect (progn (draw display) (settle display) (draw display) (settle display .1)
                           (funcall function display))
      (ltd:close-display display))))

(defun client (display) (x11::x-state-client (ltd:display-backend-state display)))
(defun window (display) (x11::x-state-window (ltd:display-backend-state display)))
(defun x-error-p (reply) (typep reply 'xclhb:x-error))

(defun drawable-pixels (display drawable)
  "The 32-bit pixels the server has in DRAWABLE, as large as the window of DISPLAY."
  (let ((data (xclhb:get-image-reply-data
               (xclhb:get-image-sync (client display) 2 drawable 0 0 (ltd:display-width display)
                                     (ltd:display-height display) #xffffffff)))
        (pixels (make-array (reduce #'* (window-size display)))))
    (dotimes (index (length pixels) pixels)
      (setf (aref pixels index) (loop for byte below 4 sum (ash (aref data (+ byte (* 4 index))) (* 8 byte)))))))

(defun normal-hints (display)
  (let ((reply (xclhb:get-property-sync (client display) 0 (window display) xclhb:+atom--wm-normal-hints+
                                        xclhb:+atom--wm-size-hints+ 0 18)))
    (coerce (xclhb:card8-vector->card32-vector
             (coerce (xclhb:get-property-reply-value reply) '(simple-array (unsigned-byte 8) (*))))
            'list)))

(defun render (client minor octets &optional callback)
  "Send a request of the RENDER extension whose body is OCTETS."
  (let ((opcode (xclhb:extension-major-opcode client "RENDER"))
        (sequence (xclhb:client-request-sequence-number client)))
    (write-sequence (coerce (list* opcode minor (append (x11::card16-octets (/ (+ 4 (length octets)) 4)) octets))
                            '(vector (unsigned-byte 8)))
                    (xclhb:client-stream client))
    (when callback
      (push (cons sequence (xclhb::make-reply-collback :major-opcode opcode :minor-opcode minor :fn callback))
            (xclhb:client-request-reply-callback-table client)))
    (setf (xclhb:client-request-sequence-number client) (ldb (byte 16 0) (1+ sequence)))
    sequence))

(defun visual-formats (client)
  "The server's picture format of each visual, from RENDER's QueryPictFormats."
  (xclhb:init-extension client "RENDER")
  (xclhb:set-extension-reply-readers client "RENDER" (list (list 0 #'x11::read-reply-octets) (list 1 #'x11::read-reply-octets)))
  (flet ((ask (minor octets)
           (xclhb:wait-reply client (lambda (callback) (render client minor octets callback)))))
    (ask 0 (x11::card32-octets 0 11))
    (let* ((reply (ask 1 '())) (at (+ 32 (* 28 (xclhb:read-card32 reply 8)))) (formats '()))
      (loop repeat (prog1 (xclhb:read-card32 reply at) (incf at 8))
            do (loop repeat (prog1 (xclhb:read-card16 reply (+ at 2)) (incf at 8))
                     do (push (cons (xclhb:read-card32 reply at) (xclhb:read-card32 reply (+ at 4))) formats)
                        (incf at 8)))
      formats)))

(defun composited (display backdrop)
  "What the server makes of the window laid over BACKDROP, as a compositing manager has it."
  (let* ((client (client display)) (width (ltd:display-width display)) (height (ltd:display-height display))
         (screen (elt (xclhb:setup-roots (xclhb:client-server-information client)) 0))
         (formats (visual-formats client))
         (visual (xclhb:get-window-attributes-reply-visual (xclhb:get-window-attributes-sync client (window display)))))
    (flet ((id () (xclhb:allocate-resource-id client)))
      (let ((pixmap (id)) (gc (id)) (from (id)) (to (id)))
        (xclhb:create-pixmap client 24 pixmap (xclhb:screen-root screen) width height)
        (apply #'xclhb:create-gc client gc pixmap 0 (make-list 23 :initial-element 0))
        (xclhb:put-image client 2 pixmap gc width height 0 0 0 24
                         (coerce (loop for pixel across backdrop append (x11::card32-octets pixel))
                                 '(simple-array (unsigned-byte 8) (*))))
        (render client 4 (x11::card32-octets from (window display) (cdr (assoc visual formats)) 0))
        (render client 4 (x11::card32-octets to pixmap (cdr (assoc (xclhb:screen-root-visual screen) formats)) 0))
        (render client 8 (append (list 3 0 0 0) ; over
                                 (x11::card32-octets from 0 to) (x11::card16-octets 0 0 0 0 0 0 width height)))
        (drawable-pixels display pixmap)))))

(defun x11-windows ()
  (dolist (renderer '(:cpu :gpu))
    (dolist (opacity '(nil 0.6 0.0))
      (call-with-x-window
       (lambda (display)
         (flet ((is (what expected actual) (check (list :x11 renderer opacity what) expected actual)))
           (let* ((depth (if opacity 32 24)) (mask (if opacity #xffffffff #xffffff))
                  (shown (lambda () (map 'vector (lambda (pixel) (logand mask pixel)) (ltd:display-framebuffer display))))
                  (here (lambda () (map 'vector (lambda (pixel) (logand mask pixel))
                                        (drawable-pixels display (window display))))))
             (is :renderer renderer (ltd:display-renderer-kind display))
             (is :depth depth (x11::x-state-depth (ltd:display-backend-state display)))
             (is :size '(174 90) (window-size display))
             (is :grid '(20 5) (grid-size display))
             (is :hints '(336 0 0 0 0 22 26 0 0 8 16 0 0 0 0 14 10 0) (normal-hints display))
             (is :alphas (if opacity (list (floor (+ 1/2 (* 255 (rational opacity)))) 255) '(255 255))
                 (let ((all (alphas display))) (list (first all) (car (last all)))))
             (is :server-has-the-framebuffer t (equalp (funcall shown) (funcall here)))
             (let* ((state (sb-ext:seed-random-state 7))
                    (backdrop (map-into (make-array (* 174 90)) (lambda () (random #x1000000 state))))
                    (result (composited display backdrop)))
               (is :laid-over-a-backdrop t
                   (every (lambda (pixel behind shown) (<= (color-distance (over pixel behind) shown) 1))
                          (ltd:display-framebuffer display) backdrop result))
               (is :backdrop-shows (and opacity t)
                   (and (find-if (lambda (pixel) (< (ldb (byte 8 24) pixel) 255)) (ltd:display-framebuffer display)) t)))
             ;; A program asks for a grid, a user for any size.
             (ltd:request-grid-size display 30 7 1)
             (wait-until (lambda () (settle display .05) (equal '(30 7) (grid-size display))))
             (is :grid-asked-for '((30 7) (254 122)) (list (grid-size display) (window-size display)))
             (xclhb:configure-window (client display) (window display) 12 0 0 201 103 0 0 0)
             (xclhb:flush (client display))
             (wait-until (lambda () (settle display .05) (equal '(201 103) (window-size display))))
             (is :grid-in-any-size '(23 5) (grid-size display))
             (settle display)
             (is :still-has-the-framebuffer t (equalp (funcall shown) (funcall here)))
             (ltd:change-chrome display :padding 3 :opacity opacity :resize-increments nil)
             (draw display) (settle display .1)
             (is :hints-follow '(272 0 0 0 0 14 22 0 0 0 0 0 0 0 0 6 6 0) (normal-hints display))
             (is :has-the-new-padding t (equalp (funcall shown) (funcall here))))))
       :renderer renderer :padding '(7 5) :opacity opacity))))

(defun x11-click (x y)
  (uiop:run-program (list "xdotool" "mousemove" (princ-to-string x) (princ-to-string y) "click" "1")))

(defun x11-section ()
  (call-with-server
   (lambda ()
     (x11-windows)
     (sb-posix:setenv "DISPLAY" *display-name* 1)
     (call-with-configuration (lambda (input) (program-section :x11 :x11 input #'x11-click 1)))
     (sb-posix:unsetenv "DISPLAY")))
  ;; A server without a visual that has alpha gives an opaque window, in its own colours.
  (call-with-server
   (lambda ()
     (call-with-x-window
      (lambda (display)
        (check :no-alpha-to-be-had '(24 255 (255))
               (list (x11::x-state-depth (ltd:display-backend-state display)) (ltd:display-alpha display)
                     (alphas display))))
      :renderer :cpu :padding 4 :opacity 0.5))
   "-extension" "Composite"))

;;; Wayland

(defun call-with-window (title left top function &rest options)
  (let ((display (apply #'ltd:open-display :backend :wayland :title title options)))
    (unwind-protect
         (progn (draw display) (settle display)
                (sway::swaymsg (format nil "[title=~S] move position ~D ~D" title left top))
                (draw display) (settle display)
                (funcall function display))
      (ltd:close-display display))))

(defun laid-over-p (screen front back left top back-left back-top)
  "Whether the output shows FRONT over BACK, both by their framebuffers."
  (let ((width (ltd:display-width front)) (pixels (ltd:display-framebuffer front))
        (behind (ltd:display-framebuffer back)))
    (dotimes (y (ltd:display-height front) t)
      (dotimes (x width)
        (let* ((back-x (+ x (- left back-left))) (back-y (+ y (- top back-top)))
               (expected (over (aref pixels (+ x (* y width))) (aref behind (+ back-x (* back-y (ltd:display-width back))))))
               (actual (sway::pixel screen (+ left x) (+ top y))))
          (when (> (color-distance expected actual) 1)
            (format t "at ~D,~D expected ~6,'0X, not ~6,'0X~%" x y expected actual)
            (return-from laid-over-p nil)))))))

(defun wayland-windows (compositor)
  (dolist (scale '(1 3/2 2))
    (sway::set-output scale)
    (let ((outline (sway::outline-font)))
      (call-with-window
       "float-back" 40 40
       (lambda (back)
         (dolist (renderer '(:cpu :gpu))
           (dolist (opacity '(nil 0.6 0.0))
             (call-with-window
              "float-front" 60 60
              (lambda (front)
                (flet ((is (what expected actual)
                         (check (list compositor scale renderer opacity what) expected actual)))
                  (let ((shown-p (lambda () (laid-over-p (sway::screen) front back (* 60 scale) (* 60 scale)
                                                         (* 40 scale) (* 40 scale))))
                        (metrics (ltd:display-metrics front)))
                    (is :renderer renderer (ltd:display-renderer-kind front))
                    (when (eq renderer :gpu)
                      ;; Under pixman the frames are read back into shared memory.
                      (is :straight-from-the-gpu (string= compositor "gles2")
                          (plusp (or (getf (getf metrics :direct-presentation) :presents) 0))))
                    (is :grid '(20 5) (grid-size front))
                    (is :padding (list (ltd::scale-length 7 scale) (ltd::scale-length 5 scale))
                        (list (ltd:display-origin-x front) (ltd:display-origin-y front)))
                    (is :alphas (if opacity (list (floor (+ 1/2 (* 255 (rational opacity)))) 255) '(255 255))
                        (let ((all (alphas front))) (list (first all) (car (last all)))))
                    (is :laid-over-the-window-behind t (funcall shown-p))
                    (ltd:request-grid-size front 24 6 1)
                    (settle front) (draw front) (settle front)
                    (is :grid-asked-for '(24 6) (grid-size front))
                    (is :still-over-it t (funcall shown-p))
                    (ltd:change-chrome front :padding '(2 9) :opacity 0.3)
                    (draw front) (settle front)
                    (is :another-opacity t (funcall shown-p)))))
              :renderer renderer :columns 20 :rows 5 :padding '(7 5) :opacity opacity :font-path outline))))
       :renderer :cpu :columns 60 :rows 18 :font-path outline))))

(defun wayland-section (compositor)
  (sway::call-with-compositor compositor (lambda () (wayland-windows compositor))))

(defun wayland-click (scale)
  (lambda (x y)
    (let ((rectangle (sway::window-rectangle "float-program")))
      (sway::move (+ (first rectangle) (/ x scale)) (+ (second rectangle) (/ y scale)))
      (sway::button t)
      (sway::button nil))))

(defun wayland-program-section ()
  (sway::call-with-compositor
   "pixman"
   (lambda ()
     (dolist (scale '(1 2))
       (sway::set-output scale)
       (call-with-configuration
        (lambda (input)
          (program-section (list :wayland scale) :wayland input (wayland-click scale) scale)))))))

(defun run (sections)
  (flet ((chosen (name) (or (null sections) (member name sections :test #'string=))))
    (when (chosen "x11") (x11-section))
    (dolist (compositor '("pixman" "gles2"))
      (when (chosen compositor) (wayland-section compositor)))
    (when (chosen "program") (wayland-program-section)))
  (format t "~&CHROME WINDOW GATE ~:[FAIL ~D of ~D~;PASS ~*~D~]~%" (zerop sway::*failures*) sway::*failures* sway::*checks*)
  (zerop sway::*failures*))
