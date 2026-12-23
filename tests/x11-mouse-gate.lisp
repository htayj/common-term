;;;; Real X11 pointer input on a private Xvfb: every gesture of ttest's
;;;; xterm-mouse/events behaviours, made with XTEST through the native window.
(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(load (merge-pathnames "mouse-input-tests.lisp" *load-truename*))
(in-package #:lispterm.mouse-input.tests)

(defvar *display-name*)
(defvar *display*)
(defvar *session*)
(defvar *window*)

(defun free-display-name ()
  (loop for n from 100 below 200
        unless (or (probe-file (format nil "/tmp/.X11-unix/X~D" n))
                   (probe-file (format nil "/tmp/.X~D-lock" n)))
          return (format nil ":~D" n)
        finally (error "No free test display")))

(defun xdotool (&rest arguments)
  (uiop:run-program (list* "env" (format nil "DISPLAY=~A" *display-name*)
                           (or (uiop:getenv "XDOTOOL") "xdotool")
                           (mapcar #'princ-to-string arguments))
                    :error-output :output))

(defun settle ()
  "Deliver everything the server sent, stopping after 0.2 s of silence."
  (loop for events = (ltd:poll-events *display* :timeout 0.2)
        while events
        do (dolist (event events)
             (when (ltd:mouse-event-p event) (lispterm::session-event *session* event)))))

(defun gesture (expected &rest actions)
  (dolist (action actions)
    (destructuring-bind (kind . arguments) action
      (ecase kind
        (:cell (destructuring-bind (row column) arguments
                 (xdotool "mousemove" "--window" *window*
                          (+ (* (1- column) (lispterm::session-cell-width *session*)) 4)
                          (+ (* (1- row) (lispterm::session-cell-height *session*)) 8))))
        (:pixel (destructuring-bind (x y) arguments
                  (xdotool "mousemove" "--window" *window* x y)))
        (:down (xdotool "mousedown" (first arguments)))
        (:up (xdotool "mouseup" (first arguments)))
        (:key-down (xdotool "keydown" (first arguments)))
        (:key-up (xdotool "keyup" (first arguments)))))
    (settle))
  (let ((actual (take-input *session*)))
    (format t "~&(:x11-gesture ~S :expected ~S :actual ~S)~%" actions expected actual)
    (check actions (equal expected actual))))

(defun feed (control)
  (lispterm.engine:feed (lispterm::session-screen *session*)
                        (lispterm::utf8 (format nil "~c[~a" #\Esc control))))

(defun gestures ()
  (feed-modes *session*)
  (gesture nil '(:cell 2 4) '(:down 1) '(:cell 2 6) '(:up 1))
  (gesture nil '(:cell 2 4))
  (feed-modes *session* 1000)
  (gesture '(27 91 77 32 36 34 27 91 77 35 36 34) '(:cell 2 4) '(:down 1) '(:up 1))
  (gesture '(27 91 77 96 36 34) '(:down 4) '(:up 4))
  (gesture nil '(:key-down "Shift_L") '(:down 1) '(:up 1) '(:key-up "Shift_L"))
  (gesture '(27 91 77 48 36 34 27 91 77 51 36 34)
           '(:key-down "Control_L") '(:down 1) '(:up 1) '(:key-up "Control_L"))
  (feed-modes *session* 1001)
  (feed "2;1Habcdefghijklmnop")
  (gesture '(27 91 77 32 36 34) '(:cell 2 4) '(:down 1))
  (feed "1;4;2;1;24T")
  (gesture '(27 91 116 38 34) '(:cell 2 6) '(:up 1))
  (feed-modes *session*)
  (gesture nil '(:cell 2 4))
  (feed-modes *session* 1002)
  (gesture nil '(:cell 2 5))
  (gesture '(27 91 77 32 37 34 27 91 77 64 38 34 27 91 77 35 38 34)
           '(:down 1) '(:cell 2 6) '(:up 1))
  (feed-modes *session*)
  (gesture nil '(:cell 2 4))
  (feed-modes *session* 1003)
  (gesture '(27 91 77 67 37 34) '(:cell 2 5))
  (feed-modes *session* 1000 1005)
  (gesture '(27 91 77 32 194 132 34 27 91 77 35 194 132 34) '(:cell 2 100) '(:down 1) '(:up 1))
  (feed-modes *session* 1000 1006)
  (gesture '(27 91 60 48 59 52 59 50 77 27 91 60 48 59 52 59 50 109) '(:cell 2 4) '(:down 1) '(:up 1))
  (feed-modes *session* 1000 1015)
  (gesture '(27 91 51 50 59 52 59 50 77 27 91 51 53 59 52 59 50 77) '(:down 1) '(:up 1))
  (feed-modes *session* 1000 1016)
  (gesture '(27 91 60 48 59 50 49 59 49 51 77 27 91 60 48 59 50 49 59 49 51 109)
           '(:pixel 20 12) '(:down 1) '(:up 1)))

(let* ((*display-name* (free-display-name)) (*display* nil)
       (server (uiop:launch-program (list "Xvfb" *display-name* "-screen" "0" "1280x768x24"
                                          "-nolisten" "tcp"))))
  (unwind-protect
       (progn
         (loop repeat 250
               until (probe-file (format nil "/tmp/.X11-unix/X~A" (subseq *display-name* 1)))
               do (sleep .02))
         (setf *display* (ltd:open-display :backend :x11 :renderer :cpu
                                           :display-name *display-name* :columns 120 :rows 24))
         (let ((*session* (mouse-session :columns 120))
               (*window* (getf (ltd:display-metrics *display*) :window-id)))
           (lispterm::window-set-cell-metrics *session* *display*)
           (xdotool "windowfocus" *window*)
           (settle)
           (gestures))
         (format t "~&X11 MOUSE GESTURES PASS ~D~%" *checks*))
    (when *display* (ltd:close-display *display*))
    (uiop:terminate-process server)
    (uiop:wait-process server)))
