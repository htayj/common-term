(in-package #:nerimux/test/terminal)

(defun reported-pen (screen)
  "The SGR sequence DECRQSS gives for the pen of SCREEN."
  (setf (nerimux/terminal/types:screen-response-queue screen) nil)
  (feed screen (esc "P$qm~C\\" #\Escape))
  (let ((reply (first (nerimux/terminal/types:screen-response-queue screen))))
    (esc "[~A" (subseq reply 5 (- (length reply) 2)))))

(defun pen-state (screen)
  "The colours, the attributes and how the underline is drawn."
  (list (nerimux/terminal/types:screen-cur-fg screen) (nerimux/terminal/types:screen-cur-bg screen)
        (nerimux/terminal/types:screen-cur-attrs screen)
        (logand nerimux/terminal/types:+attr2-overline+ (nerimux/terminal/types:screen-cur-attrs2 screen))
        (lispterm.engine:cell-underline-style
         (nerimux/terminal/types:make-cell :attrs (nerimux/terminal/types:screen-cur-attrs screen)
                                           :attrs2 (nerimux/terminal/types:screen-cur-attrs2 screen)))
        (nerimux/terminal/types:screen-cur-ul-color screen)))

(describe "terminal-suite/underline-colour"

  (it "palette colour 0 is a colour of its own"
    (dolist (codes '("58:5:0" "58;5;0"))
      (with-screen (s 10 2)
        (feed s (esc "[4mX"))
        (feed s (esc "[~AmY" codes))
        (feed s (esc "[59mZ"))
        (expect (null (lispterm.engine:cell-underline-color (cell-at s 0 0) s)))
        (expect (eql (nerimux/terminal/types:screen-palette-color s 0)
                     (lispterm.engine:cell-underline-color (cell-at s 1 0) s)))
        (expect (null (lispterm.engine:cell-underline-color (cell-at s 2 0) s))))))

  (it "DECRQSS reports the style and the colour of the underline"
    (loop for (codes expected) in '(("4;58:5:0" "0;4;58:5:0") ("4;58;5;196" "0;4;58:5:196")
                                    ("4:3;58:2::1:2:3" "0;4;4:3;58:2::1:2:3")
                                    ("4:2;58;2;1;2;3" "0;21;58:2::1:2:3")
                                    ("4:4" "0;4;4:4") ("4:5" "0;4;4:5")
                                    ("31;58:5:7" "0;31;58:5:7") ("4;58:5:7;59" "0;4") ("58:5:7;0" "0"))
          do (with-screen (s 10 2)
               (feed s (esc "[~Am" codes))
               (expect (equal (esc "[~Am" expected) (reported-pen s))))))

  (it "sending back what DECRQSS reports gives the same pen"
    (for-each-seed (seed 1000)
      (with-screen (s 10 2)
        (loop repeat (1+ (random 8))
              do (feed s (esc "[~Am"
                              (one-of "0" "1" "2" "3" "4" "5" "7" "8" "9" "21" "24" "53" "55" "59"
                                      (format nil "4:~D" (random 6))
                                      (format nil "~D" (+ (one-of 30 40 90 100) (random 8)))
                                      (format nil "~D:5:~D" (one-of 38 48 58) (random 256))
                                      (format nil "~D;5;~D" (one-of 38 48 58) (random 256))
                                      (format nil "~D:2::~D:~D:~D" (one-of 38 48 58) (random 256)
                                              (random 256) (random 256))))))
        (let ((copy (make-screen 10 2)))
          (feed copy (reported-pen s))
          (expect (equal (pen-state s) (pen-state copy))))))))
