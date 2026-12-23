(in-package #:nerimux/test/terminal)

(defun mouse-screen (&rest modes)
  (let ((screen (make-screen 80 24)))
    (dolist (mode modes screen)
      (feed screen (esc "[?~Dh" mode)))))

(defun pointer (screen action button column row &rest options
                &key (pixel-x 0) (pixel-y 0) &allow-other-keys)
  "Report an event at one-based COLUMN and ROW; the octets as a list."
  (let ((modifiers (loop for (key value) on options by #'cddr
                         unless (member key '(:pixel-x :pixel-y))
                           append (list key value))))
    (coerce (apply #'nerimux/terminal:report-mouse-event screen action button
                   (1- column) (1- row) pixel-x pixel-y modifiers)
            'list)))

(defun click (screen button column row &rest options)
  (append (apply #'pointer screen :press button column row options)
          (apply #'pointer screen :release button column row options)))

(defun codes (fmt &rest args)
  (map 'list #'char-code (apply #'esc fmt args)))

(defun mode-codes (screen &rest numbers)
  (loop for number in numbers
        collect (nerimux/terminal:mode-report-code screen :dec number)))

(describe "terminal-suite/mouse-modes"

  (it "setting a tracking mode replaces the one in force"
    (let ((s (mouse-screen)))
      (loop for (number . expected) in '((1000 1 2 2 2) (1001 2 1 2 2)
                                         (1002 2 2 1 2) (1003 2 2 2 1))
            do (feed s (esc "[?~Dh" number))
               (expect (equal expected (mode-codes s 1000 1001 1002 1003))))))

  (it "resetting any tracking mode turns tracking off"
    (let ((s (mouse-screen 1003)))
      (feed s (esc "[?1000l"))
      (expect (equal '(2 2 2 2) (mode-codes s 1000 1001 1002 1003)))))

  (it "setting an encoding replaces the one in force and resetting another keeps it"
    (let ((s (mouse-screen)))
      (loop for (number . expected) in '((1005 1 2 2 2) (1006 2 1 2 2)
                                         (1015 2 2 1 2) (1016 2 2 2 1))
            do (feed s (esc "[?~Dh" number))
               (expect (equal expected (mode-codes s 1005 1006 1015 1016))))
      (feed s (esc "[?1006l"))
      (expect (equal '(2 2 2 1) (mode-codes s 1005 1006 1015 1016)))
      (feed s (esc "[?1016l"))
      (expect (equal '(2 2 2 2) (mode-codes s 1005 1006 1015 1016)))))

  (it "RIS turns tracking and the encoding off"
    (let ((s (mouse-screen 1003 1006)))
      (feed s (esc "c"))
      (expect (equal '(2 2) (mode-codes s 1003 1006)))
      (expect (null (click s 1 4 2))))))

(describe "terminal-suite/mouse-ttest-events"

  (it "normal-reports-press-release"
    (expect (equal '(27 91 77 32 36 34 27 91 77 35 36 34)
                   (click (mouse-screen 1000) 1 4 2))))

  (it "highlight-handshake-completes"
    (let ((s (mouse-screen)))
      (feed s (esc "[2;1Habcdefghijklmnop"))
      (feed s (esc "[?1001h"))
      (expect (equal '(27 91 77 32 36 34) (pointer s :press 1 4 2)))
      (feed s (esc "[1;4;2;1;24T"))
      (expect (null (pointer s :motion nil 6 2)))
      (expect (equal '(27 91 116 38 34) (pointer s :release 1 6 2)))))

  (it "button-motion-requires-button"
    (let ((s (mouse-screen)))
      (expect (null (pointer s :motion nil 4 2)))
      (feed s (esc "[?1002h"))
      (expect (null (pointer s :motion nil 5 2)))
      (expect (equal '(27 91 77 32 37 34 27 91 77 64 38 34 27 91 77 35 38 34)
                     (append (pointer s :press 1 5 2)
                             (pointer s :motion nil 6 2)
                             (pointer s :release 1 6 2))))))

  (it "any-motion-reports-movement"
    (let ((s (mouse-screen)))
      (expect (null (pointer s :motion nil 4 2)))
      (feed s (esc "[?1003h"))
      (expect (equal '(27 91 77 67 37 34) (pointer s :motion nil 5 2)))))

  (it "utf8-encodes-coordinates"
    (let ((s (make-screen 120 24)))
      (feed s (esc "[?1000h"))
      (feed s (esc "[?1005h"))
      (expect (equal '(27 91 77 32 194 132 34 27 91 77 35 194 132 34) (click s 1 100 2)))))

  (it "sgr-encodes-press-release"
    (expect (equal '(27 91 60 48 59 52 59 50 77 27 91 60 48 59 52 59 50 109)
                   (click (mouse-screen 1000 1006) 1 4 2))))

  (it "urxvt-encodes-coordinates"
    (expect (equal '(27 91 51 50 59 52 59 50 77 27 91 51 53 59 52 59 50 77)
                   (click (mouse-screen 1000 1015) 1 4 2))))

  (it "sgr-pixel-uses-text-pixels"
    (expect (equal '(27 91 60 48 59 50 49 59 49 51 77 27 91 60 48 59 50 49 59 49 51 109)
                   (click (mouse-screen 1000 1016) 1 3 1 :pixel-x 20 :pixel-y 12)))))

(describe "terminal-suite/mouse-reports"

  (it "buttons, wheel and extra buttons have their xterm codes"
    (let ((s (mouse-screen 1000 1006)))
      (loop for (button code) in '((1 0) (2 1) (3 2) (4 64) (5 65) (6 66) (7 67)
                                   (8 128) (9 129) (10 130) (11 131) (12 192))
            do (expect (equal (codes "[<~D;4;2M" code) (pointer s :press button 4 2))))))

  (it "the wheel has no release"
    (let ((s (mouse-screen 1000)))
      (expect (equal '(27 91 77 96 36 34) (click s 4 4 2)))))

  (it "modifiers add to the button code in every encoding"
    (dolist (row '((nil "[M8$\"" "[M;$\"") (1006 "[<24;4;2M" "[<24;4;2m")
                   (1015 "[56;4;2M" "[59;4;2M")))
      (destructuring-bind (encoding press release) row
        (let ((s (if encoding (mouse-screen 1000 encoding) (mouse-screen 1000))))
          (expect (equal (append (codes press) (codes release))
                         (click s 1 4 2 :alt t :control t)))))))

  (it "motion is reported once per cell, or per pixel in the pixel encoding"
    (let ((s (mouse-screen 1003 1006)))
      (expect (equal (codes "[<35;4;2M") (pointer s :motion nil 4 2 :pixel-x 25)))
      (expect (null (pointer s :motion nil 4 2 :pixel-x 26)))
      (feed s (esc "[?1016h"))
      (expect (equal (codes "[<35;27;1M") (pointer s :motion nil 4 2 :pixel-x 26)))
      (expect (equal (codes "[<35;28;1M") (pointer s :motion nil 4 2 :pixel-x 27)))
      (expect (null (pointer s :motion nil 4 2 :pixel-x 27)))))

  (it "motion names the lowest held button"
    (let ((s (mouse-screen 1002 1006)))
      (pointer s :press 3 4 2)
      (expect (equal (codes "[<34;5;2M") (pointer s :motion nil 5 2)))
      (pointer s :press 1 5 2)
      (expect (equal (codes "[<32;6;2M") (pointer s :motion nil 6 2)))
      (pointer s :release 1 6 2)
      (expect (equal (codes "[<34;7;2M") (pointer s :motion nil 7 2)))))

  (it "button tracking reports no motion"
    (let ((s (mouse-screen 1000)))
      (pointer s :press 1 4 2)
      (expect (null (pointer s :motion nil 5 2)))))

  (it "positions outside the screen move to its edge"
    (let ((s (mouse-screen 1000 1006)))
      (expect (equal (codes "[<0;1;1M") (pointer s :press 1 -3 -1)))
      (expect (equal (codes "[<0;80;24m") (pointer s :release 1 200 90)))))

  (it "a coordinate the character encodings cannot hold is NUL"
    (let ((s (make-screen 300 5)))
      (feed s (esc "[?1000h"))
      (expect (equal '(27 91 77 32 255 33) (pointer s :press 1 223 1)))
      (expect (equal '(27 91 77 35 0 33) (pointer s :release 1 224 1)))
      (feed s (esc "[?1005h"))
      (expect (equal '(27 91 77 32 127 33) (pointer s :press 1 95 1)))
      (expect (equal '(27 91 77 35 194 128 33) (pointer s :release 1 96 1)))))

  (it "8-bit transmission sends CSI as one octet"
    (let ((s (profile-screen :default :c1-transmission :8bit)))
      (feed s (esc "[?1000h"))
      (expect (equal '(#x9B 77 32 36 34) (pointer s :press 1 4 2))))))

(defun mouse-claimed-p (screen action button &rest options)
  (nth-value 1 (apply #'nerimux/terminal:report-mouse-event
                      screen action button 3 1 0 0 options)))

(describe "terminal-suite/mouse-ownership"

  (it "events belong to the terminal while tracking is off"
    (let ((s (mouse-screen 1006)))
      (expect (not (mouse-claimed-p s :press 1)))
      (expect (not (mouse-claimed-p s :motion nil)))
      (expect (not (mouse-claimed-p s :release 1)))))

  (it "Shift keeps a press, its drag and its release for the terminal"
    (let ((s (mouse-screen 1003)))
      (expect (not (mouse-claimed-p s :press 1 :shift t)))
      (expect (not (mouse-claimed-p s :motion nil :shift t)))
      (expect (not (mouse-claimed-p s :release 1)))
      (expect (mouse-claimed-p s :press 1))))

  (it "Shift pressed during a reported drag does not lose its release"
    (let ((s (mouse-screen 1002 1006)))
      (pointer s :press 1 4 2)
      (expect (equal (codes "[<36;5;2M") (pointer s :motion nil 5 2 :shift t)))
      (expect (equal (codes "[<4;5;2m") (pointer s :release 1 5 2 :shift t)))))

  (it "a release after tracking was turned off is not reported later"
    (let ((s (mouse-screen 1000)))
      (pointer s :press 1 4 2)
      (feed s (esc "[?1000l"))
      (expect (null (pointer s :release 1 4 2)))
      (feed s (esc "[?1000h"))
      (expect (null (pointer s :release 1 4 2))))))

(defun highlight-screen (&rest encodings)
  (let ((s (make-screen 80 24)))
    (feed s (esc "[2;1Habcdefghijklmnop"))
    (feed s (esc "[4;1Habcdefghijklmnop"))
    (feed s (esc "[?1001h"))
    (dolist (encoding encodings s)
      (feed s (esc "[?~Dh" encoding)))))

(defun mouse-replies (screen)
  (loop for reply in (replies screen) append (coerce reply 'list)))

(describe "terminal-suite/mouse-highlight"

  (it "a release before the answer is reported when the answer comes"
    (let ((s (highlight-screen)))
      (pointer s :press 1 4 2)
      (expect (null (pointer s :release 1 6 2)))
      (feed s (esc "[1;4;2;1;24T"))
      (expect (equal (codes "[t&\"") (mouse-replies s)))))

  (it "a declined selection reports a plain release"
    (let ((s (highlight-screen)))
      (pointer s :press 1 4 2)
      (feed s (esc "[0;4;2;1;24T"))
      (expect (equal (codes "[M#&\"") (pointer s :release 1 6 2)))
      (pointer s :press 1 4 2)
      (pointer s :release 1 6 2)
      (feed s (esc "[0;4;2;1;24T"))
      (expect (equal (codes "[M#&\"") (mouse-replies s)))))

  (it "a backwards drag uses the long form: start, end, then the pointer"
    (let ((s (highlight-screen)))
      (pointer s :press 1 6 2)
      (feed s (esc "[1;6;2;1;24T"))
      (expect (equal (codes "[T$\"&\"$\"") (pointer s :release 1 4 2)))))

  (it "a position beyond the text moves to the next row in the long form"
    (let ((s (highlight-screen)))
      (pointer s :press 1 4 2)
      (feed s (esc "[1;4;2;1;24T"))
      (expect (equal (codes "[T$\"!#>\"") (pointer s :release 1 30 2)))))

  (it "the selection stays above the application's last row"
    (let ((s (highlight-screen)))
      (pointer s :press 1 4 2)
      (feed s (esc "[1;4;2;1;5T"))
      (expect (equal (codes "[t&$") (pointer s :release 1 6 20)))))

  (it "decimal encodings carry the final byte last"
    (dolist (row '((1006 "[<6;2t") (1015 "[6;2t")))
      (let ((s (highlight-screen (first row))))
        (pointer s :press 1 4 2)
        (feed s (esc "[1;4;2;1;24T"))
        (expect (equal (codes (second row)) (pointer s :release 1 6 2))))))

  (it "a click without a drag ends with no report"
    (let ((s (highlight-screen)))
      (pointer s :press 1 4 2)
      (feed s (esc "[1;4;2;1;24T"))
      (expect (null (pointer s :release 1 4 2)))
      (pointer s :press 1 4 2)
      (pointer s :release 1 4 2)
      (feed s (esc "[1;4;2;1;24T"))
      (expect (null (mouse-replies s)))))

  (it "CSI 0 T declines a pending selection instead of scrolling"
    (let ((s (highlight-screen)))
      (pointer s :press 1 4 2)
      (feed s (esc "[0T"))
      (expect (equal (codes "[M#&\"") (pointer s :release 1 6 2)))
      (expect (string= "abc" (row-string s 1 :end 3)))))

  (it "the answer outside a handshake does nothing and one parameter still scrolls"
    (let ((s (highlight-screen)))
      (feed s (esc "[1;4;2;1;24T"))
      (expect (string= "abc" (row-string s 1 :end 3)))
      (feed s (esc "[1T"))
      (expect (string= "abc" (row-string s 2 :end 3))))))
