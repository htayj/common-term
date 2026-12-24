;;;; The width of the session's screen over a full reset, through the owner's turn;
;;;; device boundaries simulated.
(in-package #:lispterm.owner.tests)

(let ((*checks* 0))
  (call-with-fed-owner
   (lambda (session host turn rows)
     (declare (ignore rows))
     (flet ((columns () (lispterm.engine:columns (lispterm::session-screen session)))
            (generation () (lispterm::session-geometry-generation session)))
       (let ((before (generation)))
         (funcall turn 100 (format nil "prompt$ ~Cc" #\Escape))
         (check :reset-keeps-160-columns (= 160 (columns)))
         (check :reset-keeps-50-rows
                (= 50 (lispterm.engine:rows (lispterm::session-screen session))))
         (check :reset-asks-the-window-for-nothing (= before (generation))))
       (funcall turn 200 (format nil "~C[?3h" #\Escape))
       (check :column-mode-gives-132 (= 132 (columns)))
       (funcall turn 300 (format nil "~Cc" #\Escape))
       (check :reset-from-column-mode-gives-80 (= 80 (columns)))
       (check :no-recorded-errors (null (lispterm:host-errors host)))))
   :rows 50 :columns 160)
  (format t "~D reset width controls passed.~%" *checks*))
