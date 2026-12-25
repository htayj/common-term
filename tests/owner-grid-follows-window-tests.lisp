;;;; The size of the grid and of the PTY when the window does not take the page size a
;;;; program asks for, through the owner's turn; device boundaries simulated.
(in-package #:lispterm.owner.tests)

(defvar *held-requests* nil
  "Size requests a window that does not answer was asked for, newest first.")
(defmethod ltd:backend-request-size ((backend (eql :owner-silent)) display request)
  (declare (ignore backend display))
  (push request *held-requests*))

(defun call-with-window-owner (function &key (backend :owner-without-request) (rows 24)
                                          (columns 80) configure-authoritative-p)
  "Call FUNCTION with a session of ROWS and COLUMNS in a window of that size and a
function of a keyword. :TURN gives the owner one read and one turn at a millisecond,
:CONFIGURE gives the window a size, and the rest report. A BACKEND without a method
refuses every size request; :OWNER-SILENT never answers one."
  (let* ((now 0) (read-bytes nil) (winsizes nil) (replies nil) (events nil)
         (session (lispterm::make-session nil rows columns))
         (font (ltd::load-font nil 16))
         (display (ltd::make-display :backend backend :font font :open-p t
                                     :owner sb-thread:*current-thread*))
         (host (lispterm::%make-host :session session :display display :state :attached))
         (schedule (lispterm::make-owner-schedule))
         (screen (lispterm::session-screen session))
         (*held-requests* nil)
         (ltd::*geometry-clock* (lambda () now))
         (lispterm::*owner-clock* (lambda () now)))
    (setf (lispterm::session-pty session) (lispterm.pty::%make-pty :open-p nil))
    (labels ((nothing (&rest args) (declare (ignore args)) nil)
             (size-window (columns rows)
               (ltd:resize-display display (* columns (ltd:font-width font))
                                   (* rows (ltd:font-height font))))
             (operate (operation &rest arguments)
               (ecase operation
                 (:turn
                  (destructuring-bind (milliseconds &optional text) arguments
                    (setf now (* milliseconds (/ internal-time-units-per-second 1000))
                          read-bytes (and text (lispterm::utf8 text)))
                    (lispterm::owner-iteration host schedule)))
                 (:configure
                  (destructuring-bind (columns rows) arguments
                    (size-window columns rows)
                    (push (ltd:make-resize-event :rows rows :columns columns
                                                 :width (ltd:display-width display)
                                                 :height (ltd:display-height display))
                          events)))
                 (:grant
                  (let ((request (first *held-requests*)))
                    (size-window (ltd::geometry-request-columns request)
                                 (ltd::geometry-request-rows request))
                    (ltd:geometry-result display request :settled :granted)))
                 (:grid (list (lispterm.engine:rows screen) (lispterm.engine:columns screen)))
                 (:winsizes (reverse winsizes))
                 (:replies (apply #'concatenate 'string (reverse replies)))
                 (:phase (let ((request (ltd:display-geometry-request display)))
                           (and request (ltd:geometry-request-phase request))))
                 (:requests (length *held-requests*))
                 (:cursor (list (lispterm.engine:cursor-row screen)
                                (lispterm.engine:cursor-column screen)))
                 (:margins (list (nerimux/terminal/types:screen-scroll-top screen)
                                 (nerimux/terminal/types:screen-scroll-bottom screen)
                                 (nerimux/terminal/types:screen-left-margin screen)))
                 (:text
                  (destructuring-bind (row) arguments
                    (string-right-trim
                     " " (coerce (loop for column below (lispterm.engine:columns screen)
                                       collect (nerimux/terminal/types:cell-char
                                                (nerimux/terminal/types:screen-cell
                                                 screen column row)))
                                 'string))))
                 (:paused-p (lispterm::session-geometry-paused-p session))
                 (:errors (lispterm:host-errors host)))))
      (with-functions
       (append
        (list
         (cons 'lispterm.pty:pty-read
               (lambda (&rest args) (declare (ignore args)) (shiftf read-bytes nil)))
         (cons 'lispterm.pty:pty-write
               (lambda (pty bytes &key timeout) (declare (ignore pty timeout))
                 (push (map 'string #'code-char bytes) replies)
                 (length bytes)))
         (cons 'lispterm.pty:pty-resize
               (lambda (pty rows columns &rest args) (declare (ignore pty args))
                 (push (list rows columns) winsizes)))
         (cons 'ltd:poll-events
               (lambda (&rest args) (declare (ignore args)) (reverse (shiftf events nil)))))
        (mapcar (lambda (name) (cons name #'nothing))
                '(lispterm.pty:pty-process lispterm::window-set-cell-metrics
                  lispterm::window-publish-state lispterm::render-session
                  ltd:geometry-status ltd:display-metrics ltd:close-display)))
       (lambda ()
         (size-window columns rows)
         (lispterm::session-resize session rows columns
                                   :x11-configure-p configure-authoritative-p)
         (setf winsizes nil)
         (funcall function #'operate))))))

(defun escape (&rest tails)
  (format nil "~{~C~A~}" (loop for tail in tails collect #\Escape collect tail)))

(defun column-mode-reply (set-p)
  (escape (format nil "[?3;~D$y" (if set-p 1 2))))

(let ((*checks* 0))
  ;; A window with no way to ask, as a tiled one on Wayland answers: refused at once.
  (loop for (name rows columns asked sequence set-p)
          in '((:narrower 50 160 80 "[?3l" nil) (:wider 24 80 132 "[?3h" t))
        do (call-with-window-owner
            (lambda (owner)
              (funcall owner :turn 10 (concatenate 'string (escape "[5;10r" "[8;8H") "before"
                                                   (escape sequence)))
              (check (list :refused name :the-size-asked-for-is-set-first)
                     (and (equal (list rows asked) (funcall owner :grid))
                          (equal (list (list rows asked)) (funcall owner :winsizes))))
              (funcall owner :turn 20)
              (check (list :refused name :phase) (eq :refused (funcall owner :phase)))
              (check (list :refused name :grid-is-the-window-again)
                     (equal (list rows columns) (funcall owner :grid)))
              (check (list :refused name :program-is-told-both-sizes-in-order)
                     (equal (list (list rows asked) (list rows columns))
                            (funcall owner :winsizes)))
              (check (list :refused name :screen-cleared)
                     (loop for row below rows always (string= "" (funcall owner :text row))))
              (check (list :refused name :cursor-home) (equal '(0 0) (funcall owner :cursor)))
              (check (list :refused name :margins-removed)
                     (equal (list 0 (1- rows) 0) (funcall owner :margins)))
              (funcall owner :turn 30 (escape "[?3$p"))
              (funcall owner :turn 40)
              (check (list :refused name :mode-as-the-program-set-it)
                     (search (column-mode-reply set-p) (funcall owner :replies)))
              (funcall owner :turn 3000)
              (funcall owner :turn 3010)
              (check (list :refused name :given-back-once)
                     (= 2 (length (funcall owner :winsizes))))
              (check (list :refused name :no-recorded-errors) (null (funcall owner :errors))))
            :rows rows :columns columns))
  ;; A window that never answers, as one whose window manager does not grant the size.
  (loop for (name rows columns asked sequence set-p)
          in '((:narrower 50 160 80 "[?3l" nil) (:wider 24 80 132 "[?3h" t))
        do (call-with-window-owner
            (lambda (owner)
              (funcall owner :turn 10 (concatenate 'string (escape "[?95h" "[5;10r" "[8;8H")
                                                   "kept" (escape sequence) "after"))
              (funcall owner :turn 20)
              (funcall owner :turn 1900)
              (check (list :timed-out name :asked-size-while-the-window-may-answer)
                     (and (eq :pending (funcall owner :phase))
                          (equal (list rows asked) (funcall owner :grid))
                          (equal (list (list rows asked)) (funcall owner :winsizes))))
              (funcall owner :turn 2100)
              (funcall owner :turn 2110)
              (check (list :timed-out name :phase) (eq :timed-out (funcall owner :phase)))
              (check (list :timed-out name :grid-is-the-window-again)
                     (equal (list rows columns) (funcall owner :grid)))
              (check (list :timed-out name :program-is-told-both-sizes-in-order)
                     (equal (list (list rows asked) (list rows columns))
                            (funcall owner :winsizes)))
              (check (list :timed-out name :decncsm-keeps-the-text)
                     (and (string= "after" (funcall owner :text 0))
                          (search "kept" (funcall owner :text 7))))
              (check (list :timed-out name :margins-removed)
                     (equal (list 0 (1- rows) 0) (funcall owner :margins)))
              (funcall owner :turn 2200 (escape "[?3$p"))
              (funcall owner :turn 2210)
              (check (list :timed-out name :mode-as-the-program-set-it)
                     (search (column-mode-reply set-p) (funcall owner :replies)))
              (funcall owner :turn 6000)
              (funcall owner :turn 6010)
              (check (list :timed-out name :given-back-once)
                     (= 2 (length (funcall owner :winsizes))))
              (check (list :timed-out name :no-recorded-errors) (null (funcall owner :errors))))
            :backend :owner-silent :rows rows :columns columns))
  ;; The size comes after the timeout gave the grid back: the grid follows the window.
  (call-with-window-owner
   (lambda (owner)
     (funcall owner :turn 10 (escape "[?3h"))
     (funcall owner :turn 20)
     (funcall owner :turn 2100)
     (funcall owner :turn 2110)
     (check :late-grant-first-gives-back (equal '(24 80) (funcall owner :grid)))
     (funcall owner :grant)
     (check :late-grant-does-not-settle-a-request-that-timed-out
            (eq :timed-out (funcall owner :phase)))
     (funcall owner :configure 132 24)
     (funcall owner :turn 2500)
     (check :late-grant-is-followed (equal '(24 132) (funcall owner :grid)))
     (check :late-grant-sizes-in-order
            (equal '((24 132) (24 80) (24 132)) (funcall owner :winsizes)))
     (funcall owner :turn 9000)
     (funcall owner :turn 9010)
     (check :late-grant-stays (equal '(24 132) (funcall owner :grid)))
     (check :late-grant-no-recorded-errors (null (funcall owner :errors))))
   :backend :owner-silent)
  ;; A window that follows keeps the size asked for, and is told it once.
  (call-with-window-owner
   (lambda (owner)
     (funcall owner :turn 10 (escape "[?3h"))
     (funcall owner :turn 20)
     (funcall owner :grant)
     (funcall owner :turn 30)
     (funcall owner :turn 5000)
     (funcall owner :turn 5010)
     (check :granted-phase (eq :settled (funcall owner :phase)))
     (check :granted-keeps-the-size (equal '(24 132) (funcall owner :grid)))
     (check :granted-is-told-once (equal '((24 132)) (funcall owner :winsizes))))
   :backend :owner-silent)
  ;; Two requests in one read are one request to the window, for the last size.
  (call-with-window-owner
   (lambda (owner)
     (funcall owner :turn 10 (escape "[?3h" "[?3l"))
     (check :two-in-one-read-ends-at-the-last (equal '(50 80) (funcall owner :grid)))
     (funcall owner :turn 20)
     (check :two-in-one-read-given-back (equal '(50 160) (funcall owner :grid)))
     (check :two-in-one-read-sizes (equal '((50 80) (50 160)) (funcall owner :winsizes))))
   :rows 50 :columns 160)
  ;; A second request after the first was refused is refused and given back as well.
  (call-with-window-owner
   (lambda (owner)
     (funcall owner :turn 10 (escape "[?3h"))
     (funcall owner :turn 20)
     (funcall owner :turn 30 (escape "[?3l"))
     (funcall owner :turn 40)
     (check :two-refused-given-back (equal '(50 160) (funcall owner :grid)))
     (check :two-refused-sizes
            (equal '((50 132) (50 160) (50 80) (50 160)) (funcall owner :winsizes))))
   :rows 50 :columns 160)
  ;; A second request while the first waits replaces it; only the second times out.
  (call-with-window-owner
   (lambda (owner)
     (funcall owner :turn 10 (escape "[?3h"))
     (funcall owner :turn 20)
     (funcall owner :turn 1500 (escape "[?3l"))
     (funcall owner :turn 1510)
     (check :two-waiting-asks-the-window-twice (= 2 (funcall owner :requests)))
     (funcall owner :turn 2100)
     (funcall owner :turn 2110)
     (check :two-waiting-first-deadline-gives-nothing-back
            (and (eq :pending (funcall owner :phase))
                 (equal '(50 80) (funcall owner :grid))))
     (funcall owner :turn 3600)
     (funcall owner :turn 3610)
     (check :two-waiting-given-back (equal '(50 160) (funcall owner :grid)))
     (check :two-waiting-sizes
            (equal '((50 132) (50 80) (50 160)) (funcall owner :winsizes))))
   :backend :owner-silent :rows 50 :columns 160)
  ;; DECSCPP and DECSLPP ask through the same request.
  (call-with-window-owner
   (lambda (owner)
     (funcall owner :turn 10 (concatenate 'string "page" (escape "[132$|")))
     (funcall owner :turn 20)
     (check :decscpp-given-back (equal '(24 80) (funcall owner :grid)))
     (check :decscpp-keeps-the-text (string= "page" (funcall owner :text 0)))
     (funcall owner :turn 30 (escape "[36t"))
     (check :decslpp-asked-size-first (equal '(36 80) (funcall owner :grid)))
     (funcall owner :turn 40)
     (check :decslpp-given-back (equal '(24 80) (funcall owner :grid)))
     (check :page-sizes-in-order
            (equal '((24 132) (24 80) (36 80) (24 80)) (funcall owner :winsizes))))
   )
  ;; Where the window's own size decides, as on X11, the grid never leaves it: the feed
  ;; waits, and what was read after the request is fed at the window's width.
  (loop for (name columns asked sequence set-p)
          in '((:narrower 132 80 "[?3l" nil) (:wider 80 132 "[?3h" t))
        do (call-with-window-owner
            (lambda (owner)
              (funcall owner :turn 10 (concatenate 'string "before" (escape sequence "[1;200H")
                                                   "X"))
              (funcall owner :turn 20)
              (check (list :waiting name :feed-waits)
                     (and (funcall owner :paused-p) (eq :pending (funcall owner :phase))
                          (equal (list 24 columns) (funcall owner :grid))))
              (funcall owner :turn 2100)
              (funcall owner :turn 2110)
              (check (list :waiting name :feed-goes-on) (not (funcall owner :paused-p)))
              (check (list :waiting name :grid-never-left-the-window)
                     (and (equal (list 24 columns) (funcall owner :grid))
                          (null (funcall owner :winsizes))))
              (check (list :waiting name :rest-is-fed-at-the-window-width)
                     (let ((text (funcall owner :text 0)))
                       (and (= columns (length text))
                            (char= #\X (char text (1- columns)))
                            (not (search "before" text)))))
              (funcall owner :turn 2200 (escape "[?3$p"))
              (funcall owner :turn 2210)
              (check (list :waiting name :mode-as-the-program-set-it)
                     (search (column-mode-reply set-p) (funcall owner :replies)))
              (funcall owner :configure asked 24)
              (funcall owner :turn 2500)
              (check (list :waiting name :late-grant-is-followed)
                     (and (equal (list 24 asked) (funcall owner :grid))
                          (equal (list (list 24 asked)) (funcall owner :winsizes))))
              (check (list :waiting name :no-recorded-errors) (null (funcall owner :errors))))
            :backend :owner-silent :columns columns :configure-authoritative-p t))
  (format t "~D grid follows window controls passed.~%" *checks*))
