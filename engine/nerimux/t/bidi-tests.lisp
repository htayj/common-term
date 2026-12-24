(in-package #:nerimux/test/terminal)

;;; Bidirectional modes.  The marks of the first cell of a paragraph say how the
;;; paragraph is shown: 256 explicit, 512 right to left, 1024 direction from the text.

(defun bidi-marks (screen row)
  (logand nerimux/terminal/types:+mark-bidi+ (cell-marks (cell-at screen 0 row))))

(defun bidi-mode-replies (screen)
  (reply-to screen (esc "[8$p~c[?2501$p~c[?1243$p" #\Esc #\Esc)))

(describe "terminal-suite/bidi"

  (it "starts implicit, without autodetection, with arrow key swapping"
    (with-screen (s 20 5)
      (expect (equal (list (esc "[8;1$y") (esc "[?2501;2$y") (esc "[?1243;1$y"))
                     (bidi-mode-replies s)))))

  (it "DECRQM reports BDSM and the modes 2501 and 1243 as they are set and reset"
    (with-screen (s 20 5)
      (feed s (esc "[8l~c[?2501h~c[?1243l" #\Esc #\Esc))
      (expect (equal (list (esc "[8;2$y") (esc "[?2501;1$y") (esc "[?1243;2$y"))
                     (bidi-mode-replies s)))
      (feed s (esc "[8h~c[?2501l~c[?1243h" #\Esc #\Esc))
      (expect (equal (list (esc "[8;1$y") (esc "[?2501;2$y") (esc "[?1243;1$y"))
                     (bidi-mode-replies s)))))

  (it "RIS and DECSTR restore the defaults"
    (dolist (reset (list (esc "c") (esc "[!p")))
      (with-screen (s 20 5)
        (feed s (esc "[8l~c[?2501h~c[?1243l~c[2 k" #\Esc #\Esc #\Esc))
        (feed s reset)
        (expect (equal (list (esc "[8;1$y") (esc "[?2501;2$y") (esc "[?1243;1$y"))
                       (bidi-mode-replies s)))
        (expect (zerop (nerimux/terminal/types:screen-bidi-marks s))))))

  (it "a profile without bidi knows none of it"
    (dolist (profile '(:xterm :vt100 :vt220 :vt420 :vt525))
      (let ((s (profile-screen profile)))
        (feed s (esc "[8l~c[?2501h~c[2 kx" #\Esc #\Esc))
        (expect (zerop (nerimux/terminal/types:screen-bidi-marks s)))
        (expect (zerop (bidi-marks s 0)))
        (expect (equal '(0 0 0)
                       (list (nerimux/terminal:mode-report-code s :ansi 8)
                             (nerimux/terminal:mode-report-code s :dec 2501)
                             (nerimux/terminal:mode-report-code s :dec 1243))))))
    (let ((s (profile-screen :xterm :bidi t)))
      (expect (= 1 (nerimux/terminal:mode-report-code s :ansi 8))))
    (expect (nerimux/terminal:profile-setting (nerimux/terminal:make-profile :kitty) :bidi)))

  (it "the bidirectional marks share a cell with every other mark"
    (expect (zerop (logand nerimux/terminal/types:+mark-bidi+
                           (logior nerimux/terminal/types:+mark-occupied+
                                   nerimux/terminal/types:+mark-protected+
                                   nerimux/terminal/types:+mark-guarded+
                                   nerimux/terminal/types:+mark-wrap-padding+
                                   nerimux/terminal/types:+mark-prompt+
                                   nerimux/terminal/types:+mark-command+
                                   nerimux/terminal/types:+mark-output+
                                   nerimux/terminal/types:+mark-zone-start+))))
    ;; A prompt, the command typed at it and its output, each protected and written
    ;; right to left, explicit and autodetected: every mark is there, none lost.
    (dolist (zone (list (list "A" nerimux/terminal/types:+mark-prompt+)
                        (list "B" nerimux/terminal/types:+mark-command+)
                        (list "C" nerimux/terminal/types:+mark-output+)))
      (with-screen (s 20 5)
        (feed s (esc "[8l~c[2 k~c[?2501h~c[1\"q~c]133;~A~c\\xy" #\Esc #\Esc #\Esc #\Esc
                     (first zone) #\Esc))
        (dolist (column '(0 1))
          (let ((marks (cell-marks (cell-at s column 0))))
            (expect (= nerimux/terminal/types:+mark-bidi+
                       (logand nerimux/terminal/types:+mark-bidi+ marks)))
            (expect (= (second zone) (logand nerimux/terminal/types:+mark-output+ marks)))
            (expect (logtest nerimux/terminal/types:+mark-protected+ marks))
            (expect (logtest nerimux/terminal/types:+mark-occupied+ marks))))
        ;; An erase keeps the paragraph's marks and leaves no zone behind.
        (feed s (esc "[2J"))
        (expect (= nerimux/terminal/types:+mark-bidi+ (cell-marks (cell-at s 0 0)))))))

  (it "SCP at the beginning of a paragraph changes it at once"
    (with-screen (s 20 5)
      (feed s (esc "[2 k"))
      (expect (= 512 (bidi-marks s 0)))
      (feed s (esc "[1 k"))
      (expect (= 0 (bidi-marks s 0)))
      (feed s (esc "[2 k~c[ k" #\Esc))
      (expect (= 0 (bidi-marks s 0)))
      (feed s (esc "[2;1 k"))
      (expect (= 512 (bidi-marks s 0)))
      (feed s (esc "[3 k"))
      (expect (= 512 (bidi-marks s 0)))))

  (it "a sequence elsewhere in a paragraph leaves it, and the next paragraph takes it"
    (with-screen (s 20 5)
      (feed s (format nil "ab~a~a" (esc "[2 k") (esc "[8l")))
      (expect (= 0 (bidi-marks s 0)))
      (feed s (format nil "~c~c" #\Return #\Newline))
      (expect (= 768 (bidi-marks s 1)))
      (expect (= 0 (bidi-marks s 0)))))

  (it "one property changes and the others stay"
    (with-screen (s 20 5)
      (feed s (format nil "x~a~c~a" (esc "[2 k") #\Return (esc "[?2501h")))
      (expect (= 1024 (bidi-marks s 0)))))

  (it "a line that a paragraph wraps onto keeps the paragraph's marks"
    (with-screen (s 10 5)
      (feed s "0123456789ab")
      (feed s (format nil "~c~a" #\Return (esc "[2 k")))
      (expect (= 0 (bidi-marks s 0)))
      (expect (= 0 (bidi-marks s 1)))
      (expect (= 512 (nerimux/terminal/types:screen-bidi-marks s)))))

  (it "ED gives the lines it erases the marks in force"
    (with-screen (s 10 4)
      (feed s (format nil "a~c~cb~c~cc" #\Return #\Newline #\Return #\Newline))
      (feed s (esc "[8l~c[2J" #\Esc))
      (dotimes (row 4)
        (expect (= 256 (bidi-marks s row))))))

  (it "lines that scroll in take the marks in force, and those that move keep theirs"
    (with-screen (s 10 3)
      (feed s (format nil "a~c~c~ab~c~cc~c~cd" #\Return #\Newline (esc "[2 k")
                      #\Return #\Newline #\Return #\Newline))
      (expect (equal '(512 512 512) (loop for row below 3 collect (bidi-marks s row))))
      (expect (= 0 (logand nerimux/terminal/types:+mark-bidi+
                           (cell-marks (aref (first (nerimux/terminal/types:screen-scrollback s))
                                             0)))))))

  (it "the marks of every paragraph are those of a model, over generated output"
    (let ((seed (random 1000000 (make-random-state t))))
      (dotimes (trial 400)
        (let* ((state (sb-ext:seed-random-state (+ seed trial)))
               (rows 6) (columns 12)
               (model (make-list rows :initial-element 0))
               (current 0) (row 0) (column 0) (log '()))
          (with-screen (s columns rows)
            (flet ((send (text) (push text log) (feed s text))
                   (change (mask set-p)
                     (setf current (if set-p (logior current mask) (logandc2 current mask)))
                     (when (zerop column)
                       (setf (nth row model)
                             (logior (logandc2 (nth row model) mask) (logand current mask))))))
              (dotimes (step 40)
                (case (random 8 state)
                  (0 (let ((direction (random 3 state)))
                       (send (esc "[~D k" direction))
                       (change 512 (= direction 2))))
                  (1 (let ((set-p (zerop (random 2 state))))
                       (send (esc "[8~A" (if set-p "h" "l")))
                       (change 256 (not set-p))))
                  (2 (let ((set-p (zerop (random 2 state))))
                       (send (esc "[?2501~A" (if set-p "h" "l")))
                       (change 1024 set-p)))
                  (3 (send (string #\Return)) (setf column 0))
                  (4 (send (string #\Newline))
                     (if (= row (1- rows))
                         (setf model (append (rest model) (list current)))
                         (incf row))
                     (setf (nth row model) current))
                  (5 (let ((to-row (random rows state)) (to-column (random columns state)))
                       (send (esc "[~D;~DH" (1+ to-row) (1+ to-column)))
                       (setf row to-row column to-column)))
                  (t (when (< column (- columns 2))
                       (send "x")
                       (when (zerop column) (setf (nth row model) current))
                       (incf column))))))
            (let ((actual (loop for at below rows collect (bidi-marks s at))))
              (unless (equal model actual)
                (format t "~&bidi marks: seed ~D trial ~D~%  sent ~S~%" seed trial (reverse log)))
              (expect (equal model actual)))))))))
