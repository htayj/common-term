;;;; The font of an open window: its size changed by keys, and the font itself by a
;;;; reload. The grid follows the window, and the application hears of it.
(defpackage #:lispterm.font-window.tests (:use #:cl))
(in-package #:lispterm.font-window.tests)

(defvar *checks* 0)
(defun check (name expected actual)
  (incf *checks*)
  (unless (equalp expected actual)
    (error "~S: expected ~S, got ~S" name expected actual)))

(defmethod ltd:backend-request-size ((backend (eql :font-window)) display request)
  (declare (ignore backend display request)))
(defmethod ltd::backend-poll ((backend (eql :font-window)) display timeout)
  (declare (ignore backend display timeout)))
(defmethod ltd::backend-close ((backend (eql :font-window)) display)
  (declare (ignore backend display)))

(defun esc (tail) (concatenate 'string (string #\Esc) tail))
(defun file (name) (ltd::font-test-file name))

(defvar *host*)
(defvar *pty*)
(defun session () (lispterm::host-session *host*))
(defun screen () (lispterm::session-screen (session)))
(defun display () (lispterm::host-display *host*))
(defun font () (ltd:display-font (display)))

(defun call-with-window (function &key (width 640) (height 384) x11-p profile
                                    (font (file "terminus/ter-u16n.otb")) (size 16))
  "Call FUNCTION with a window of WIDTH by HEIGHT that has no window system. With X11-P
its size decides that of the grid, as on X11."
  (let* ((*pty* (lispterm.pty:open-pty))
         (loaded (ltd::load-font font size))
         (rows (max 1 (floor height (ltd:font-height loaded))))
         (columns (max 1 (floor width (ltd:font-width loaded))))
         (*host* (lispterm::%make-host
                  :state :attached
                  :session (lispterm::make-session *pty* rows columns profile)
                  :configuration (list :backend :font-window :font-path font :font-size size)
                  :display (ltd::make-display :backend :font-window :font loaded :open-p t
                                              :owner sb-thread:*current-thread*))))
    (unwind-protect
         (progn
           (ltd:resize-display (display) width height)
           (sb-thread:with-mutex ((lispterm::session-lock (session)))
             (lispterm::window-set-cell-metrics (session) (display)))
           (lispterm::session-resize (session) rows columns :x11-configure-p x11-p)
           (funcall function))
      (ltd::close-font (font))
      (lispterm.pty:close-pty *pty*))))

(defmacro with-window ((&rest options) &body body)
  `(call-with-window (lambda () ,@body) ,@options))

(defun replies ()
  (prog1 (format nil "~{~A~}" (reverse (nerimux/terminal:screen-response-queue (screen))))
    (setf (nerimux/terminal:screen-response-queue (screen)) nil)))
(defun output (text)
  (sb-thread:with-mutex ((lispterm::session-lock (session)))
    (lispterm.engine:feed (screen) (babel:string-to-octets text :encoding :utf-8))
    (lispterm::session-observe-geometry (session))))

(defun press (chord)
  "Press the keys of CHORD, have the window act, and return what the application got."
  (destructuring-bind (key . modifiers) (lispterm::parse-chord chord)
    (dolist (action '(:press :release))
      (lispterm::session-event (session) (ltd:make-key-event :key key :modifiers modifiers
                                                             :action action)))
    (lispterm::window-change-font-sizes *host* (display))
    (let ((session (session)))
      (prog1 (map 'string #'code-char (apply #'concatenate 'vector
                                             (lispterm::session-input-head session)))
        (setf (lispterm::session-input-head session) nil
              (lispterm::session-input-tail session) nil
              (lispterm::session-input-pending session) 0)))))

(defun geometry ()
  "Everything that has a size, which has to agree."
  (multiple-value-bind (rows columns x-pixels y-pixels)
      (lispterm.pty:pty-window-size *pty* :pixels t)
    (list :font (ltd::font-measures (font))
          :display (list (ltd:display-width (display)) (ltd:display-height (display))
                         (ltd:display-rows (display)) (ltd:display-columns (display)))
          :screen (list (lispterm.engine:rows (screen)) (lispterm.engine:columns (screen))
                        (nerimux/terminal:screen-cell-pixel-width (screen))
                        (nerimux/terminal:screen-cell-pixel-height (screen)))
          :pty (list rows columns x-pixels y-pixels))))

(defun check-consistent (label)
  (let* ((font (font)) (width (ltd:font-width font)) (height (ltd:font-height font))
         (rows (max 1 (floor (ltd:display-height (display)) height)))
         (columns (max 1 (floor (ltd:display-width (display)) width)))
         (geometry (geometry)))
    (check (list label :display) (list rows columns) (cddr (getf geometry :display)))
    (check (list label :screen) (list rows columns width height) (getf geometry :screen))
    (check (list label :pty) (list rows columns (* columns width) (* rows height))
           (getf geometry :pty))))

(defun size-reports ()
  (output (concatenate 'string (esc "[14t") (esc "[16t") (esc "[18t")))
  (replies))

;;; Keys, on a grid that follows the window and on one that X11 decides.
(dolist (x11-p '(nil t))
  (with-window (:x11-p x11-p)
    (let ((first (geometry)))
      (output "KEPT")
      (check :first '(24 80 8 16) (getf first :screen))
      (output (esc "[?2048h"))
      (check :mode-2048-reports-at-once (esc "[48;24;80;384;640t") (replies))
      (check :the-key-is-kept "" (press "C-S-="))
      (check :larger "ter-u18n.otb" (ltd::font-file-name (font)))
      (check-consistent :larger)
      (check :in-band-report (esc "[48;21;64;378;640t") (replies))
      (check :window-reports (format nil "~A~A~A" (esc "[4;378;640t") (esc "[6;18;10t") (esc "[8;21;64t"))
             (size-reports))
      (press "C-S--")
      (check :and-back first (geometry))
      (check :in-band-report-back (esc "[48;24;80;384;640t") (replies))
      (press "C-S--") (press "C-S-Kp-Minus") (press "C-S-Kp-Minus")
      (check :smallest "ter-u12n.otb" (ltd::font-file-name (font)))
      (check-consistent :smallest)
      (replies)
      (press "C-S--")
      (check :no-smaller-one-says-nothing "" (replies))
      (press "C-S-Kp-Add") (press "C-S-+")
      (press "C-S-Backspace")
      (check :reset first (geometry))
      (check :text-kept "KEPT" (map 'string (lambda (column)
                                              (lispterm.engine:cell-character
                                               (lispterm.engine:cell-at (screen) 0 column)))
                                    '(0 1 2 3)))
      (check :no-errors nil (lispterm::host-errors *host*)))))

;;; Changes are asked for in the order of the keys, and held keys repeat them.
(with-window (:font (file "truetype/DejaVuSansMono.ttf") :size 16)
  (flet ((key (action)
           (lispterm::session-event (session) (ltd:make-key-event :key #\= :modifiers '(:shift :control)
                                                                  :action action))))
    (key :press) (key :repeat) (key :repeat) (key :release)
    (lispterm::window-change-font-sizes *host* (display))
    (check :held 19 (ltd:font-size (font)))
    (check :remembered-for-a-new-window 19 (lispterm::host-shown-font-size *host*))
    (check-consistent :held)
    (press "C-S-Backspace")
    (check :forgotten nil (lispterm::host-shown-font-size *host*))))

;;; The setting DEFAULT-KEYS gives these keys away like the others, and an own binding
;;; still works.
(dolist (setting '(:none :paste-only))
  (with-window (:profile (lispterm.engine:make-profile :default :default-keys setting))
    (let ((lispterm::*key-bindings* '()))
      (check :sent-to-the-application t (plusp (length (press "C-S-Backspace"))))
      (press "C-S-=")
      (check :size-kept 16 (ltd:font-size (font)))
      (lispterm:bind-key "F5" :font-size-up)
      (check :own-binding "" (press "F5"))
      (check :own-binding-works 18 (ltd:font-size (font))))))
(let ((lispterm::*key-bindings* '()))
  (check :listed '(:font-size-up :font-size-down :font-size-reset)
         (loop for chord in '("C-S-+" "C-S--" "C-S-Backspace")
               collect (second (assoc chord (lispterm:key-bindings) :test #'string=)))))

;;; A size whose cells the window could hold too many of is refused.
(with-window (:font (file "truetype/DejaVuSansMono.ttf") :size 5 :width 1500 :height 1800)
  (let ((before (geometry)))
    (press "C-S--")
    (check :too-small-is-refused before (geometry))
    (check :without-an-error nil (lispterm::host-errors *host*))))

;;; While a program's own change of the grid is on its way to the window, the grid it
;;; asked for stays and is asked for again in the new cells.
(with-window ()
  (output (esc "[?3h"))
  (lispterm::window-geometry-intent *host* (display))
  (check :asked 1056 (ltd:geometry-request-width (ltd:display-geometry-request (display))))
  (press "C-S-=")
  (check :grid-kept 132 (lispterm.engine:columns (screen)))
  (ltd:geometry-tick (display))
  (check :asked-again 1320 (ltd:geometry-request-width (ltd:display-geometry-request (display)))))

;;; Another font, as a reload of the init files brings it.
(with-window ()
  (let ((dejavu (file "truetype/DejaVuSansMono.ttf")) (terminus (file "terminus/ter-u16n.otb")))
    (press "C-S-=")
    (let ((zoomed (font)))
      (lispterm::window-change-font *host* (list :rows 30 :font terminus :font-size 16))
      (check :the-same-font-keeps-its-size t (eq zoomed (font))))
    (lispterm::window-change-font *host* (list :font dejavu :font-size 20
                                               :fallback-fonts (list terminus)))
    (check :another-font (list dejavu 20) (list (ltd::font-path (font)) (ltd:font-size (font))))
    (check :its-fallbacks 1 (length (ltd::font-fallbacks (font))))
    (check-consistent :another-font)
    (check :remembered (list dejavu 20) (list (getf (lispterm::host-configuration *host*) :font-path)
                                              (getf (lispterm::host-configuration *host*) :font-size)))
    (check :backend-kept :font-window (getf (lispterm::host-configuration *host*) :backend))
    (let ((before (geometry)) (configuration (copy-tree (lispterm::host-configuration *host*))))
      (check :a-bad-font-is-an-error :error
             (handler-case (lispterm::window-change-font *host* (list :font "/dev/null"))
               (error () :error)))
      (check :and-changes-nothing before (geometry))
      (check :nor-the-configuration configuration (lispterm::host-configuration *host*)))
    ;; What the hook of a reload does: the init files, then the command line.
    (let ((lispterm::*configuration* '()) (lispterm::*command-line* '()))
      (lispterm:configure :font terminus :font-size 16)
      (dolist (hook lispterm::*settings-hooks*) (funcall hook *host* '()))
      (check :configured terminus (ltd::font-path (font)))
      (check-consistent :configured)
      (setf lispterm::*command-line* (list "--font" dejavu "--" "--font" "other"))
      (dolist (hook lispterm::*settings-hooks*) (funcall hook *host* '()))
      (check :the-command-line-has-the-last-word dejavu (ltd::font-path (font))))))

;;; A closed window has nothing to change, but opens with the new font.
(with-window ()
  (let ((display (display)))
    (setf (lispterm::host-display *host*) nil)
    (unwind-protect
         (progn (lispterm::window-change-font *host* (list :font "/fonts/later.ttf"))
                (check :for-the-next-window "/fonts/later.ttf"
                       (getf (lispterm::host-configuration *host*) :font-path)))
      (setf (lispterm::host-display *host*) display))))

;;; Property: whatever the window and the walk through the sizes, all that has a size
;;; agrees after every step, each step is undone by its opposite, and a reset restores
;;; the first grid.
(dotimes (seed 200)
  (let* ((state (sb-ext:seed-random-state seed))
         (pick (lambda (list) (nth (random (length list) state) list))))
    (with-window (:x11-p (zerop (random 2 state))
                  :width (+ 30 (random 1500 state)) :height (+ 30 (random 900 state))
                  :font (file (funcall pick '("terminus/ter-u14n.otb" "terminus/ter-u20n.otb"
                                              "truetype/DejaVuSansMono.ttf")))
                  :size (+ 10 (random 20 state)))
      (let ((first (geometry)))
        (handler-case
            (progn
              (dotimes (step (1+ (random 5 state)))
                (let* ((up-p (zerop (random 2 state))) (before (geometry)))
                  (press (if up-p "C-S-=" "C-S--"))
                  (check-consistent step)
                  (unless (equalp before (geometry))
                    (let ((after (geometry)))
                      (press (if up-p "C-S--" "C-S-="))
                      (check :undone before (geometry))
                      (press (if up-p "C-S-=" "C-S--"))
                      (check :done-again after (geometry))))))
              (press "C-S-Backspace")
              (check :reset first (geometry))
              (check :no-errors nil (lispterm::host-errors *host*)))
          (error (condition) (error "Seed ~D: ~A" seed condition)))))))
(format t "FONT WINDOW PASS (~D checks)~%" *checks*)
