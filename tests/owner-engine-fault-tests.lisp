;;;; What the window owner does with output the engine once signalled on, and with a
;;;; fault of the engine in the middle of a control sequence; device boundaries simulated.
(in-package #:lispterm.owner.tests)

(defun call-with-fed-owner (function &key (rows 4) (columns 40))
  "Call FUNCTION with a session of ROWS and COLUMNS, its host, a function that
gives the owner one read and one turn at a given millisecond, and one that returns
the rows of the screen."
  (let* ((now 0) (read-bytes nil) (read-count 0)
         (session (lispterm::make-session nil rows columns))
         (display (ltd::make-display :owner sb-thread:*current-thread*))
         (host (lispterm::%make-host :session session :display display :state :attached))
         (schedule (lispterm::make-owner-schedule))
         (real-render (symbol-function 'lispterm::render-session))
         (lispterm::*owner-clock* (lambda () now)))
    (setf (lispterm::session-pty session) (lispterm.pty::%make-pty :open-p nil))
    (flet ((nothing (&rest args) (declare (ignore args)) nil))
      (with-functions
       (append
        (list
         (cons 'lispterm.pty:pty-read
               (lambda (&rest args) (declare (ignore args)) (incf read-count)
                 (prog1 read-bytes (setf read-bytes nil))))
         (cons 'lispterm.pty:pty-write
               (lambda (pty bytes &key timeout) (declare (ignore pty timeout)) (length bytes)))
         (cons 'lispterm::render-session
               (lambda (s d &rest args) (declare (ignore args))
                 (funcall real-render s d :now (/ now internal-time-units-per-second)))))
        (mapcar (lambda (name) (cons name #'nothing))
                '(lispterm.pty:pty-process lispterm.pty:pty-resize
                  lispterm::window-geometry-intent lispterm::window-set-cell-metrics
                  lispterm::window-publish-state ltd:poll-events ltd:geometry-tick
                  ltd:geometry-status ltd:display-metrics ltd:set-title ltd:set-icon-name
                  ltd:paint-margins ltd:place-input-method ltd:draw-frame ltd:set-cursor
                  ltd:present ltd:close-display)))
       (lambda ()
         (lispterm::owner-iteration host schedule)
         (funcall function session host
                  (lambda (milliseconds text)
                    (setf now (* milliseconds (/ internal-time-units-per-second 1000))
                          read-bytes (and text (lispterm::utf8 text))
                          read-count 0)
                    (lispterm::owner-iteration host schedule)
                    read-count)
                  (lambda ()
                    (let ((screen (lispterm::session-screen session)))
                      (loop for row below 4
                            collect (string-right-trim
                                     " "
                                     (coerce (loop for column below 40
                                                   collect (nerimux/terminal/types:cell-char
                                                            (nerimux/terminal/types:screen-cell
                                                             screen column row)))
                                             'string)))))))))))

(defun parser-in-ground-p (session)
  (eq (nerimux/terminal/types:screen-parser (lispterm::session-screen session))
      #'nerimux/terminal/parser:ground-state))

(let ((*checks* 0))
  ;; A colon group where SGR expects a colour index, and a parameter past a fixnum.
  ;; Each used to signal a type error out of the feed, with what the second half of
  ;; this file checks as the consequence, and a parser left inside the sequence that
  ;; took the start of the next output for its end.
  (dolist (parameters '("38;5;38:5:77" "12345678901234567890" "1;99999999999999999999;4"))
    (call-with-fed-owner
     (lambda (session host turn rows)
       (let ((reads (funcall turn 100 (format nil "before ~C[~Am after~C~Cline two~C~C"
                                              #\Escape parameters #\Return #\Newline
                                              #\Return #\Newline))))
         (check :hostile-parameters-read-once (= reads 1))
         (check :hostile-parameters-no-error (null (lispterm:host-errors host)))
         (check :hostile-parameters-output-kept
                (equal (funcall rows) '("before  after" "line two" "" "")))
         (check :hostile-parameters-parser-ground (parser-in-ground-p session))
         (check :hostile-parameters-next-read-not-delayed (= 1 (funcall turn 200 "half")))
         (check :hostile-parameters-next-output-whole
                (equal (funcall rows) '("before  after" "line two" "half" "")))))))
  ;; A fault of the engine while it is inside a control sequence.
  (call-with-fed-owner
   (lambda (session host turn rows)
     (let ((screen (lispterm::session-screen session)))
       (funcall turn 100 (format nil "before ~C[3" #\Escape))
       (check :fault-starts-inside-a-sequence (not (parser-in-ground-p session)))
       (setf (nerimux/terminal/types:screen-parser screen)
             (lambda (screen octet) (declare (ignore screen octet))
               (error "A fault of the engine in the middle of a sequence.")))
       (funcall turn 200 (format nil "1m lost~C~C" #\Return #\Newline))
       (check :fault-session-stays (eq (lispterm::host-state-value host) :attached))
       (check :fault-recorded-once
              (equal '(:pty) (mapcar (lambda (entry) (getf entry :operation))
                                     (lispterm:host-errors host))))
       (check :fault-loses-the-rest-of-that-read (equal (funcall rows) '("before" "" "" "")))
       (check :fault-leaves-parser-in-ground (parser-in-ground-p session))
       (check :fault-pauses-reading (= 0 (funcall turn 700 nil)))
       (check :fault-reads-again-after-a-second (= 1 (funcall turn 1300 "half a second later")))
       (check :fault-next-output-whole
              (equal (funcall rows) '("before half a second later" "" "" "")))
       (check :fault-no-further-error (= 1 (length (lispterm:host-errors host)))))))
  (format t "~D engine fault controls passed.~%" *checks*))
