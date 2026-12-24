;;;; Output scale, window decorations and drops in real windows on a private headless
;;;; Sway. A virtual pointer drives them and a second client is the source of the drags.
;;;; Every picture is taken by grim from the compositor. Arguments choose sections of
;;;; scale, frame, font, drop, input-method; without any all run.
(defpackage #:lispterm.wayland-platform.gate
  (:use #:cl) (:export #:run) (:local-nicknames (#:wl #:lispterm.display.wayland)))
(in-package #:lispterm.wayland-platform.gate)

(defvar *directory*)
(defvar *checks* 0)
(defvar *failures* 0)
(defvar *pointer* nil "A virtual pointer: its protocol state and its object.")

(defun check (label expected actual)
  (incf *checks*)
  (let ((ok (equalp expected actual)) (*print-pretty* nil))
    (unless ok (incf *failures*))
    (format t "~&(~:[:FAIL~;:ok~] ~S~@[ :expected ~S~]~:[~; :actual ~S~])~%"
            ok label (unless ok expected) (not ok) actual)
    (finish-output)
    ok))

(defun wait-until (predicate &optional (seconds 5))
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        thereis (funcall predicate)
        while (< (get-internal-real-time) deadline) do (sleep .01)))

;;; The compositor

(defun path (name) (namestring (merge-pathnames name *directory*)))

(defun swaymsg (&rest arguments)
  (uiop:run-program (list* "swaymsg" arguments) :output :string :error-output :output
                                                :ignore-error-status t))

(defun tree (title query)
  "What the jq QUERY gives for the window named TITLE, as Lisp data."
  (let ((text (with-input-from-string (tree (swaymsg "-t" "get_tree" "-r"))
                (uiop:run-program
                 (list "jq" "-r" (format nil "[.. | objects | select(.pid? and .name? == ~S)][0] | ~A"
                                         title query))
                 :input tree :output '(:string :stripped t)))))
    (unless (member text '("" "null") :test #'string=) text)))

(defun window-rectangle (title)
  "X, Y, width and height in logical pixels."
  (let ((text (tree title "\"(\\(.rect.x + .window_rect.x) \\(.rect.y + .window_rect.y) \\(.window_rect.width) \\(.window_rect.height))\"")))
    (and text (read-from-string text))))

(defun call-with-compositor (renderer function)
  (uiop:with-temporary-file (:pathname marker)
    (let* ((*directory* (uiop:ensure-directory-pathname (format nil "~A.d" (namestring marker))))
           (variables '("XDG_RUNTIME_DIR" "WAYLAND_DISPLAY" "SWAYSOCK" "DISPLAY"))
           (saved (mapcar #'uiop:getenv variables)) (process nil))
      (ensure-directories-exist *directory*)
      (sb-posix:chmod (string-right-trim "/" (namestring *directory*)) #o700)
      (with-open-file (out (path "config") :direction :output)
        (format out "xwayland disable~%output HEADLESS-1 mode 800x480~%default_border none~%~
                     default_floating_border none~%seat seat0 fallback true~%focus_follows_mouse no~%~
                     for_window [title=\"^float\"] floating enable~%"))
      (unwind-protect
           (progn
             (setf process (uiop:launch-program
                            (list "env" "-u" "DISPLAY" "-u" "WAYLAND_DISPLAY" "-u" "SWAYSOCK"
                                  "-u" "DBUS_SESSION_BUS_ADDRESS"
                                  (format nil "XDG_RUNTIME_DIR=~A" (string-right-trim "/" (namestring *directory*)))
                                  "WLR_BACKENDS=headless" "WLR_HEADLESS_OUTPUTS=1" "WLR_LIBINPUT_NO_DEVICES=1"
                                  (format nil "WLR_RENDERER=~A" renderer)
                                  "sway" "--unsupported-gpu" "--config" (path "config"))
                            :output (path "sway.log") :error-output :output))
             (unless (wait-until (lambda ()
                                   (and (probe-file (path "wayland-1"))
                                        (directory (path "sway-ipc.*.sock"))))
                                 10)
               (error "Sway did not start: ~A" (uiop:read-file-string (path "sway.log"))))
             (sb-posix:setenv "XDG_RUNTIME_DIR" (string-right-trim "/" (namestring *directory*)) 1)
             (sb-posix:setenv "WAYLAND_DISPLAY" "wayland-1" 1)
             (sb-posix:setenv "SWAYSOCK" (namestring (first (directory (path "sway-ipc.*.sock")))) 1)
             (sb-posix:unsetenv "DISPLAY")
             (setf *pointer* (open-pointer))
             (funcall function))
        (when *pointer* (wl:wire-close (wl::wayland-state-wire (first *pointer*))) (setf *pointer* nil))
        (when process (uiop:terminate-process process) (uiop:wait-process process))
        (loop for name in variables for value in saved
              do (if value (sb-posix:setenv name value 1) (sb-posix:unsetenv name)))
        (uiop:delete-directory-tree *directory* :validate (constantly t))))))

(defun set-output (scale)
  "Give the output SCALE and 800 by 480 logical pixels."
  (swaymsg (format nil "output HEADLESS-1 mode ~Dx~D scale ~F" (* 800 scale) (* 480 scale) scale)))

(defun screen ()
  "The width, height and #xRRGGBB pixels of the output."
  (uiop:run-program (list "grim" "-t" "ppm" (path "screen.ppm")))
  (with-open-file (in (path "screen.ppm") :element-type '(unsigned-byte 8))
    (let* ((numbers (progn (read-byte in) (read-byte in)
                           (loop repeat 3
                                 collect (loop with number = nil
                                               for char = (code-char (read-byte in))
                                               for digit = (digit-char-p char)
                                               while (or digit (null number))
                                               do (when digit (setf number (+ (* 10 (or number 0)) digit)))
                                               finally (return number)))))
           (octets (make-array (* 3 (first numbers) (second numbers)) :element-type '(unsigned-byte 8)))
           (pixels (make-array (* (first numbers) (second numbers)) :element-type '(unsigned-byte 32))))
      (read-sequence octets in)
      (dotimes (index (length pixels))
        (setf (aref pixels index) (logior (ash (aref octets (* 3 index)) 16)
                                          (ash (aref octets (+ 1 (* 3 index))) 8)
                                          (aref octets (+ 2 (* 3 index))))))
      (list (first numbers) (second numbers) pixels))))

(defun pixel (screen x y) (aref (third screen) (+ x (* y (first screen)))))

;;; The virtual pointer (zwlr_virtual_pointer_v1)

(defun open-pointer ()
  (let* ((state (wl::make-wayland-state :wire (wl:wire-connect))) (wire (wl::wayland-state-wire state))
         (object nil))
    (setf (gethash 1 (wl::wire-handlers wire)) (constantly nil)
          (wl::wayland-state-registry state)
          (wl::wire-id wire :registry
                       (lambda (id opcode payload)
                         (declare (ignore id))
                         (when (= opcode 0)
                           (multiple-value-bind (interface) (wl::payload-string payload 4)
                             (when (string= interface "zwlr_virtual_pointer_manager_v1")
                               (let ((manager (wl::registry-bind state (wl::bytes-u32 payload 0)
                                                                 interface 1 (constantly nil))))
                                 (setf object (wl::wire-id wire :pointer (constantly nil)))
                                 (wl:wire-send wire manager 0 0 object))))))))
    (wl:wire-send wire 1 1 (wl::wayland-state-registry state))
    (wl::protocol-roundtrip state)
    (list state (or object (error "Sway has no virtual pointer")))))

(defun pointer (opcode &rest arguments)
  (destructuring-bind (state object) *pointer*
    (apply #'wl:wire-send (wl::wayland-state-wire state) object opcode 0 arguments)
    (wl:wire-send (wl::wayland-state-wire state) object 4)
    (wl::protocol-roundtrip state)))
(defun move (x y) (pointer 1 (round x) (round y) 800 480) (sleep .03))
(defun button (down-p) (pointer 2 #x110 (if down-p 1 0)) (sleep .03))

;;; Windows of the display layer, drawn and polled here

(defparameter *lines*
  '("LISPTERM scale" "The quick brown fox" "0123456789 (){}[]" "jumps over ──┼── ▒█" "漢字 wide"))

(defun draw (display)
  (let* ((rows (ltd:display-rows display)) (columns (ltd:display-columns display))
         (grid (make-array (list rows columns))))
    (dotimes (row rows)
      (let ((line (nth (mod row 6) *lines*)))
        (dotimes (column columns)
          (setf (aref grid row column)
                (ltd:make-cell :char (if (and line (< column (length line))
                                              (= 1 (ltd:char-cell-width (char line column))))
                                         (char line column) #\Space)
                               :fg #x83a598 :bg (if (evenp row) #x182838 #x301820)
                               :bold (= 1 (mod row 6)) :italic (= 2 (mod row 6))
                               :underline (= 3 (mod row 6)))))))
    (ltd:draw-frame display grid :cursor-row 1 :cursor-col 2 :cursor-visible t)
    (ltd:present display)))

(defun settle (display &optional (seconds .4))
  "Serve DISPLAY until it has been quiet for SECONDS, and return its events."
  (loop with quiet = (get-internal-real-time) with all = nil
        for events = (ltd:poll-events display :timeout .02)
        do (when events (setf all (append all events) quiet (get-internal-real-time)))
           (when (some #'ltd:resize-event-p events) (draw display))
        until (> (- (get-internal-real-time) quiet) (* seconds internal-time-units-per-second))
        finally (return all)))

(defun call-with-display (function &rest options)
  (let ((display (apply #'ltd:open-display :backend :wayland :columns 40 :rows 10 options)))
    (unwind-protect (progn (draw display) (settle display) (funcall function display))
      (ltd:close-display display))))

(defun same-picture-p (screen display left top)
  "Whether the output shows the framebuffer pixel for pixel at LEFT, TOP."
  (let ((pixels (ltd:display-framebuffer display)) (width (ltd:display-width display)))
    (loop for y from 0 below (min (ltd:display-height display) (- (second screen) top))
          always (loop for x from 0 below (min width (- (first screen) left))
                       always (= (logand #xffffff (aref pixels (+ x (* y width))))
                                 (pixel screen (+ left x) (+ top y)))))))

(defun outline-font ()
  "An outline font to test with, or NIL."
  (let ((name (or (uiop:getenv "COMTERM_TEST_FONT")
                  (first (directory "/run/current-system/sw/share/X11/fonts/DejaVuSansMono.ttf"))
                  (first (directory "/nix/store/*dejavu-fonts*/share/fonts/truetype/DejaVuSansMono.ttf")))))
    (and name (namestring name))))

(defun scale-section (compositor)
  (let ((outline (outline-font)))
    (check :an-outline-font-to-test-with t (and outline t))
    (dolist (font (list nil outline))
      (let ((logical-cell nil))
        (dolist (scale '(1 5/4 3/2 7/4 2))
          (set-output scale)
          (let ((pictures nil))
            (dolist (renderer '(:cpu :gpu))
              (call-with-display
               (lambda (display)
                 (let* ((metrics (ltd:display-metrics display)) (screen (screen))
                        (label (list compositor (if font :outline :bitmap) scale renderer))
                        (repeat (getf metrics :buffer-scale))
                        (cell (list (* repeat (getf metrics :cell-width)) (* repeat (getf metrics :cell-height)))))
                   (when (= scale 1) (setf logical-cell cell))
                   (check (list label :renderer) renderer (getf metrics :renderer))
                   (check (list label :output-scale) scale (getf metrics :output-scale))
                   (check (list label :buffer-is-the-output) (list (* 800 scale) (* 480 scale))
                          (list (getf metrics :committed-buffer-width) (getf metrics :committed-buffer-height)))
                   (check (list label :cell-is-scaled) t
                          (every (lambda (true logical) (<= (abs (- true (* scale logical))) 2)) cell logical-cell))
                   (check (list label :grid-is-inside) t
                          (and (<= (* (getf metrics :columns) (getf metrics :cell-width)) (getf metrics :width))
                               (<= (* (getf metrics :rows) (getf metrics :cell-height)) (getf metrics :height))))
                   (when (= repeat 1)
                     (check (list label :shown-pixel-for-pixel) t (same-picture-p screen display 0 0)))
                   (when (and (eq renderer :gpu) (equal compositor "gles2") (= repeat 1))
                     (check (list label :presented-directly) t
                            (plusp (or (getf (getf metrics :direct-presentation) :presents) 0))))
                   (push (third screen) pictures)))
               :title "tiled" :renderer renderer :font-path font))
            (check (list compositor (if font :outline :bitmap) scale :renderers-agree) t
                   (equalp (first pictures) (second pictures)))))))
    (set-output 1)
    (scale-change)))

(defun scale-change ()
  "A floating window keeps its grid when the scale of its output changes."
  (dolist (renderer '(:cpu :gpu))
    (call-with-display
     (lambda (display)
       (dolist (scale '(3/2 5/4 2 1))
         (set-output scale)
         (settle display)
         (check (list :scale-change renderer scale) (list scale 40 10)
                (list (getf (ltd:display-metrics display) :output-scale)
                      (ltd:display-columns display) (ltd:display-rows display)))))
     :title "float-scale" :renderer renderer)))

(defun font-change (compositor)
  "The window keeps its size when its font changes, and returns to its grid."
  (dolist (scale '(1 3/2 2))
    (set-output scale)
    (dolist (font (list nil (outline-font)))
      (let ((pictures nil))
        (dolist (renderer '(:cpu :gpu))
          (call-with-display
           (lambda (display)
             (swaymsg "[title=\"float-font\"] move position 100 60")
             (settle display)
             (let ((rectangle (window-rectangle "float-font"))
                   (first-size (ltd:font-size (ltd:base-font display))))
               (flet ((label (name) (list compositor scale (if font :outline :bitmap) renderer name))
                      (grid () (list (ltd:display-columns display) (ltd:display-rows display)))
                      (show () (draw display) (settle display)))
                 (flet ((check-window (step)
                          (let* ((metrics (ltd:display-metrics display))
                                 (repeat (getf metrics :buffer-scale))
                                 (bar (getf metrics :title-bar-height)))
                            (check (label (list step :window-keeps-its-size)) rectangle
                                   (window-rectangle "float-font"))
                            (check (label (list step :window-is-filled))
                                   (list (third rectangle) (fourth rectangle))
                                   (list (getf metrics :committed-width)
                                         (+ bar (getf metrics :committed-height))))
                            (check (label (list step :grid-fills-the-surface))
                                   (list (floor (ltd:display-width display) (getf metrics :cell-width))
                                         (floor (ltd:display-height display) (getf metrics :cell-height)))
                                   (grid))
                            (let ((screen (screen)))
                              (when (= repeat 1)
                                (check (label (list step :shown-pixel-for-pixel)) t
                                       (same-picture-p screen display (ltd::scale-length (first rectangle) scale)
                                                       (ltd::scale-length (+ bar (second rectangle)) scale))))
                              (push (third screen) pictures)))))
                   (check-window :opened)
                   (check (label :larger) t (and (ltd:change-font-size display :up) t))
                   (show)
                   (check (label :size-is-the-next) t
                          (< first-size (ltd:font-size (ltd:base-font display))))
                   (check-window :up)
                   (check (label :first-again) t (and (ltd:change-font-size display :reset) t))
                   (show)
                   (check (label :grid-again) '(40 10) (grid))
                   (check-window :reset)
                   (ltd:change-font display :font-path (if font nil (outline-font)) :font-size 20)
                   (show)
                   (check-window :other-font)))))
           :title "float-font" :decorations :client :renderer renderer :font-path font))
        (check (list compositor scale (if font :outline :bitmap) :renderers-agree) t
               (and (= 8 (length pictures))
                    (every #'equalp (subseq pictures 0 4) (subseq pictures 4))))))))

(defun frame-section (compositor)
  (dolist (scale '(1 3/2))
    (set-output scale)
    (let ((pictures nil))
      (dolist (renderer '(:cpu :gpu))
        (flet ((label (name) (list compositor scale renderer name)))
          (call-with-display
           (lambda (display)
             (swaymsg "[title=\"float-frame\"] move position 200 100")
             (settle display)
             (destructuring-bind (x y width height) (window-rectangle "float-frame")
               (let* ((bar (getf (ltd:display-metrics display) :title-bar-height)) (screen (screen)))
                 (flet ((physical (value) (round (* scale value))))
                   (check (label :grid-as-asked) '(40 10)
                          (list (ltd:display-columns display) (ltd:display-rows display)))
                   (check (label :bar-is-part-of-the-window) (+ bar (round (ltd:display-height display) scale)) height)
                   (check (label :terminal-under-the-bar) t
                          (same-picture-p screen display (physical x) (physical (+ y bar))))
                   (check (label :bar-colour) t
                          (and (member (pixel screen (physical (+ x (/ width 2))) (physical (+ y 2)))
                                       '(#x303030 #x202020))
                               t))
                   (check (label :title-is-drawn) t
                          (loop for column from (physical x) below (physical (+ x 100))
                                thereis (loop for row from (physical y) below (physical (+ y bar))
                                              thereis (not (member (pixel screen column row)
                                                                   '(#x303030 #x202020))))))
                   (check (label :margin-is-clear) (pixel screen 2 2)
                          (pixel screen (physical (- x 4)) (physical (+ y 40)))))
                 (push (third screen) pictures)
                 (move (+ x 60) (+ y 10)) (settle display .1)
                 (button t) (settle display .1)
                 (move (+ x 110) (+ y 40)) (settle display .1)
                 (button nil) (settle display)
                 (check (label :moved-by-its-bar) (list (+ x 50) (+ y 30) width height)
                        (window-rectangle "float-frame"))
                 (move (+ x 50 width 3) (+ y 30 height 3)) (settle display .1)
                 (button t) (settle display .1)
                 (move (+ x 50 width 3 80) (+ y 30 height 3 48)) (settle display .1)
                 (button nil) (settle display)
                 (check (label :resized-by-its-corner) (list (+ x 50) (+ y 30) (+ width 80) (+ height 48))
                        (window-rectangle "float-frame"))
                 (check (label :grid-followed) (list 50 13)
                        (list (ltd:display-columns display) (ltd:display-rows display)))
                 (move (+ x 50 width 80 -10) (+ y 30 10)) (settle display .1)
                 (button t) (button nil)
                 (check (label :close-button) t
                        (and (find-if #'ltd:close-event-p (settle display)) t)))))
           :title "float-frame" :decorations :client :renderer renderer)))
      (check (list compositor scale :frames-agree) t (equalp (first pictures) (second pictures)))))
  (set-output 1)
  (dolist (scale '(3/2 1))
    (set-output scale)
    (dolist (decorations '(:auto :client))
      (dolist (font (list nil (outline-font)))
        (flet ((grid (display) (list (ltd:display-columns display) (ltd:display-rows display))))
          (call-with-display
           (lambda (first)
             (call-with-display
              (lambda (second)
                (settle first)
                (check (list compositor scale decorations font :two-windows-as-asked) '((40 10) (40 10))
                       (list (grid first) (grid second))))
              :title "float-second" :decorations decorations :font-path font))
           :title "float-first" :decorations decorations :font-path font)))))
  (dolist (decorations '(:auto :none))
    (call-with-display
     (lambda (display)
       (check (list :no-bar-with decorations) 0 (getf (ltd:display-metrics display) :title-bar-height)))
     :title "float-plain" :decorations decorations)))

;;; Drops, in the whole program

(defun start-host (scale)
  (uiop:delete-file-if-exists (path "input"))
  (let ((host (lispterm:open :backend :wayland :renderer :cpu :title "float-target" :rows 8 :columns 40
                             :argv (list "/bin/sh" "-c" "stty raw -echo; printf '\\033[?2004h'; exec cat > \"$1\""
                                         "child" (path "input")))))
    (wait-until (lambda () (probe-file (path "input"))))
    (wait-until (lambda () (equal scale (getf (getf (lispterm:status host) :geometry) :output-scale))))
    (swaymsg "[title=\"float-target\"] move position 420 100")
    (sleep .3)
    host))

(defun start-drag (state offers)
  "Drag OFFERS, a list of types and texts, from the window of STATE, which has the button."
  (let* ((wire (wl::wayland-state-wire state)) (device (wl::wayland-state-clipboard-device state))
         (log (list :log))
         (source (wl::wire-id wire :data-source
                              (lambda (id opcode payload)
                                (declare (ignore id))
                                (case opcode
                                  (1 (let ((fd (wl::wire-fd-pop wire)) (type (wl::payload-string payload 0)))
                                       (push (list :send type) (rest log))
                                       (let ((octets (babel:string-to-octets
                                                      (second (assoc type offers :test #'string=))
                                                      :encoding :utf-8)))
                                         (sb-sys:with-pinned-objects (octets)
                                           (sb-unix:unix-write fd octets 0 (length octets))))
                                       (sb-posix:close fd)))
                                  (2 (push :cancelled (rest log)))
                                  (4 (push :finished (rest log))))))))
    (wl:wire-send wire (wl::selection-device-manager device) 0 source)
    (loop for (type) in offers do (wl:wire-send wire source 0 (wl::wl-string type)))
    (wl:wire-send wire source 2 1)
    (wl:wire-send wire (wl::selection-device-id device) 0 source (wl::wayland-state-surface state) 0
                  (wl::wayland-state-input-serial state))
    log))

(defun drop-section ()
  (dolist (scale '(1 3/2))
    (set-output scale)
    (let ((host (start-host scale)) (read 0))
      (unwind-protect
           (call-with-display
            (lambda (peer)
              (swaymsg "[title=\"float-source\"] move position 20 100")
              (settle peer)
              (let ((state (wl::window-protocol peer)))
                (flet ((drag (label offers target expected end)
                         (move 60 140) (settle peer .1)
                         (button t) (settle peer .1)
                         (let ((log (start-drag state offers)))
                           (settle peer .1)
                           (move 200 160) (settle peer .1)
                           (move (first target) (second target)) (settle peer .1)
                           (move (+ 3 (first target)) (second target)) (settle peer .1)
                           (button nil) (settle peer .3)
                           (check (list scale label) expected
                                  (let ((text (uiop:read-file-string (path "input"))))
                                    (prog1 (subseq text read) (setf read (length text)))))
                           (check (list scale label :source) end (reverse (rest log)))))
                       (pasted (text) (format nil "~c[200~~~A~c[201~~" #\Esc text #\Esc)))
                  (drag :files `(("text/uri-list" ,(format nil "file:///tmp/a%20b~c~cfile:///tmp/it's~c~c"
                                                           #\Return #\Newline #\Return #\Newline))
                                 ("text/plain" "wrong"))
                        '(500 150) (pasted "'/tmp/a b' '/tmp/it'\\''s'")
                        '((:send "text/uri-list") :finished :cancelled)) ; Sway cancels a finished source too
                  (drag :text '(("text/plain;charset=utf-8" "héllo wörld")) '(500 150)
                        (pasted "héllo wörld")
                        '((:send "text/plain;charset=utf-8") :finished :cancelled))
                  (drag :picture '(("image/png" "x")) '(500 150) "" '(:cancelled))
                  (drag :outside '(("text/plain" "x")) '(700 400) "" '(:cancelled)))
                (check (list scale :cell-pixels) (list (* 8 scale) (* 16 scale))
                       (let ((session (lispterm::host-session host)))
                         (list (lispterm::session-cell-width session) (lispterm::session-cell-height session))))
                (check (list scale :terminal-size-in-pixels) (list 8 40 (* 40 8 scale) (* 8 16 scale))
                       (multiple-value-list (lispterm.pty:pty-window-size
                                             (lispterm::session-pty (lispterm::host-session host)) :pixels t)))
                (check (list scale :app-id) "common-term" (tree "float-target" ".app_id"))
                (check (list scale :host-errors) nil (lispterm:host-errors host))))
            :title "float-source" :renderer :cpu :window-class "source")
        (handler-case (lispterm:close host) (lispterm:host-error () nil))))))

(defun run (sections)
  (flet ((chosen (name) (or (null sections) (member name sections :test #'string=))))
    (dolist (compositor '("pixman" "gles2"))
      (when (or (chosen "scale") (chosen "frame") (chosen "font"))
        (call-with-compositor compositor
                              (lambda ()
                                (when (chosen "scale") (scale-section compositor))
                                (when (chosen "frame") (frame-section compositor))
                                (when (chosen "font") (font-change compositor))))))
    (when (chosen "drop") (call-with-compositor "pixman" #'drop-section))
    (when (chosen "input-method") (call-with-compositor "pixman" 'input-method-section)))
  (format t "~&WAYLAND PLATFORM GATE ~:[FAIL ~D of ~D~;PASS ~*~D~]~%" (zerop *failures*) *failures* *checks*)
  (zerop *failures*))
