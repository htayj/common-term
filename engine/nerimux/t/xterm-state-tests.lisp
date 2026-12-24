(in-package #:nerimux/test/terminal)

(defun decrqm (screen mode)
  "The value DECRQM reports for DEC private MODE."
  (let ((reply (first (reply-to screen (esc "[?~D$p" mode)))))
    (parse-integer reply :start (1+ (position #\; reply)) :junk-allowed t)))

(defun pen-report (screen)
  (first (reply-to screen (esc "P$qm~C\\" #\Escape))))

(defun pen (parameters)
  (esc "P1$r~Am~C\\" parameters #\Escape))

(defun osc (control &rest arguments)
  (format nil "~C]~?~C\\" #\Escape control arguments #\Escape))

(defun title-report-screen (&rest overrides)
  (apply #'profile-screen :default :disallowed-window-ops nil overrides))

(describe "terminal-suite/xtsave-xtrestore"

  (it "restores a saved set mode and a saved reset mode"
    (with-screen (s 20 5)
      (feed s (esc "[?7h~C[?7s~C[?7l" #\Escape #\Escape))
      (expect (= 2 (decrqm s 7)))
      (feed s (esc "[?7r"))
      (expect (= 1 (decrqm s 7)))
      (feed s (esc "[?2004l~C[?2004s~C[?2004h~C[?2004r" #\Escape #\Escape #\Escape))
      (expect (= 2 (decrqm s 2004)))))

  (it "handles several modes in one sequence"
    (with-screen (s 20 5)
      (feed s (esc "[?1;7;2004s~C[?1;2004h~C[?7l~C[?1;7;2004r" #\Escape #\Escape #\Escape))
      (expect (equal '(2 1 2) (mapcar (lambda (mode) (decrqm s mode)) '(1 7 2004))))))

  (it "leaves a mode alone that was never saved or is unknown"
    (with-screen (s 20 5)
      (feed s (esc "[?2004h~C[?2004r~C[?9999s~C[?9999r" #\Escape #\Escape #\Escape))
      (expect (= 1 (decrqm s 2004)))))

  (it "does not repeat the side effects of a mode already at its saved value"
    (with-screen (s 80 5)
      (feed s (esc "[?3sKEPT~C[?3r" #\Escape))
      (expect (string= "KEPT" (row-string s 0 :end 4)))))

  (it "saves and restores the cursor for mode 1048"
    (with-screen (s 20 5)
      (feed s (esc "[2;3H~C[?1048s~C[H~C[?1048r" #\Escape #\Escape #\Escape))
      (check-cursor s 2 1)))

  (it "is not mistaken for DECSTBM or SCOSC"
    (with-screen (s 20 5)
      (feed s (esc "[2;3H~C[?1;3r~C[?7s" #\Escape #\Escape))
      (expect (= 0 (nerimux/terminal/types:screen-scroll-top s)))
      (expect (= 4 (nerimux/terminal/types:screen-scroll-bottom s)))
      (expect (null (nerimux/terminal/types:screen-saved-cursor s)))))

  (it "forgets saved modes on a hard reset"
    (with-screen (s 80 5)
      (feed s (esc "[?2004h~C[?2004s~Cc~C[?2004l~C[?2004r"
                   #\Escape #\Escape #\Escape #\Escape))
      (expect (= 2 (decrqm s 2004))))))

(describe "terminal-suite/sgr-stack"

  (it "restores every attribute after a plain push"
    (with-screen (s 20 5)
      (feed s (esc "[0m~C[1m~C[#{~C[4;7m" #\Escape #\Escape #\Escape))
      (expect (string= (pen "0;1;4;7") (pen-report s)))
      (feed s (esc "[#}"))
      (expect (string= (pen "0;1") (pen-report s)))))

  (it "restores only the attributes a push named"
    (with-screen (s 20 5)
      (feed s (esc "[0m~C[1;4m~C[4#{~C[0m~C[#}" #\Escape #\Escape #\Escape #\Escape))
      (expect (string= (pen "0;4") (pen-report s)))
      (feed s (esc "[0;31;42m~C[30#{~C[33;44m~C[#}" #\Escape #\Escape #\Escape))
      (expect (string= (pen "0;31;44") (pen-report s)))))

  (it "saves the absence of a named attribute too"
    (with-screen (s 20 5)
      (feed s (esc "[0m~C[4#{~C[1;4m~C[#}" #\Escape #\Escape #\Escape))
      (expect (string= (pen "0;1") (pen-report s)))))

  (it "keeps nesting balanced past its ten entries"
    (with-screen (s 20 5)
      (feed s (esc "[1m"))
      (dotimes (i 12)
        (feed s (esc "[#{"))
        (feed s (esc "[0;3m")))
      (feed s (esc "[0;4m~C[#}~C[#}" #\Escape #\Escape))
      (expect (string= (pen "0;4") (pen-report s)))
      (dotimes (i 10) (feed s (esc "[#}")))
      (expect (string= (pen "0;1") (pen-report s)))
      (feed s (esc "[4m~C[#}" #\Escape))
      (expect (string= (pen "0;1;4") (pen-report s)))))

  (it "accepts the p and q aliases"
    (with-screen (s 20 5)
      (feed s (esc "[1m~C[#p~C[0;4m~C[#q" #\Escape #\Escape #\Escape))
      (expect (string= (pen "0;1") (pen-report s))))))

(describe "terminal-suite/kitty-intensity-resets"

  (it "221 resets only bold and 222 only faint"
    (with-screen (s 20 5)
      (feed s (esc "[0;1;2m~C[221m" #\Escape))
      (expect (string= (pen "0;2") (pen-report s)))
      (feed s (esc "[0;1;2m~C[222m" #\Escape))
      (expect (string= (pen "0;1") (pen-report s)))
      (feed s (esc "[0;1;2m~C[22m" #\Escape))
      (expect (string= (pen "0") (pen-report s))))))

(describe "terminal-suite/reverse-wrap"

  (it "backspaces across a line that wrapped"
    (with-screen (s 10 5)
      (feed s (esc "[?45h~C[2;1H.........|x" #\Escape))
      (check-cursor s 1 2)
      (feed s (format nil "~C~C#" #\Backspace #\Backspace))
      (expect (string= ".........#" (row-string s 1)))
      (expect (char= #\x (char-at s 0 2)))))

  (it "stops at a line that did not wrap, unless extended"
    (with-screen (s 10 5)
      (feed s (esc "[?45h~C[3;1H~C" #\Escape #\Backspace))
      (check-cursor s 0 2)
      (feed s (esc "[?45l~C[?1045h~C" #\Escape #\Backspace))
      (check-cursor s 9 1)))

  (it "stays on the line without the mode or without autowrap"
    (dolist (modes (list "" (esc "[?45h~C[?7l" #\Escape) (esc "[?1045h~C[?7l" #\Escape)))
      (with-screen (s 10 5)
        (feed s "0123456789x")
        (feed s modes)
        (feed s (format nil "~C~C" #\Backspace #\Backspace))
        (check-cursor s 0 1))))

  (it "goes from the top margin to the bottom one only when extended"
    (with-screen (s 10 5)
      (feed s (esc "[2;4r~C[2;1H~C[?45h~C" #\Escape #\Escape #\Backspace))
      (check-cursor s 0 1)
      (feed s (esc "[?1045h~C" #\Backspace))
      (check-cursor s 9 3)))

  (it "spends one column on a pending wrap"
    (with-screen (s 10 5)
      (feed s (esc "[?45h0123456789~C" #\Backspace))
      (check-cursor s 9 0)
      (feed s "#")
      (expect (string= "012345678#" (row-string s 0)))))

  (it "applies to CUB"
    (with-screen (s 10 5)
      (feed s (esc "[?45h0123456789abc~C[5D" #\Escape))
      (check-cursor s 8 0)
      (feed s (esc "[?1045h~C[99999999999D" #\Escape))
      (expect (<= 0 (nerimux/terminal:screen-cursor-y s) 4))))

  (it "is reported by DECRQM and ended by a soft reset"
    (with-screen (s 10 5)
      (dolist (mode '(45 1045))
        (expect (= 2 (decrqm s mode)))
        (feed s (esc "[?~Dh" mode))
        (expect (= 1 (decrqm s mode))))
      (feed s (esc "[!p"))
      (expect (equal '(2 2) (list (decrqm s 45) (decrqm s 1045)))))))

(describe "terminal-suite/erase-saved-lines"

  (it "ED 3 clears the scrollback, leaves the screen, and lets new lines be saved"
    (with-screen (s 10 5)
      (feed s (esc "[1;1HOLD~C[2;1HLIVE~C[3;1HGUARD~C[5;1H~C"
                   #\Escape #\Escape #\Escape #\Linefeed))
      (expect (= 1 (length (nerimux/terminal:screen-scrollback s))))
      (let ((position (list (nerimux/terminal:screen-cursor-x s)
                            (nerimux/terminal:screen-cursor-y s))))
        (feed s (esc "[3J"))
        (expect (null (nerimux/terminal:screen-scrollback s)))
        (expect (null (nerimux/terminal:screen-scrollback-wrapped s)))
        (expect (equal position (list (nerimux/terminal:screen-cursor-x s)
                                      (nerimux/terminal:screen-cursor-y s)))))
      (expect (string= "LIVE" (row-string s 0 :end 4)))
      (expect (string= "GUARD" (row-string s 1 :end 5)))
      (feed s (esc "[5;1H~C" #\Linefeed))
      (expect (= 1 (length (nerimux/terminal:screen-scrollback s))))))

  (it "RIS clears the scrollback and lets new lines be saved"
    (with-screen (s 10 5)
      (feed s (esc "[1;1HOLD~C[5;1H~C" #\Escape #\Linefeed))
      (expect (= 1 (length (nerimux/terminal:screen-scrollback s))))
      (feed s (esc "c"))
      (expect (null (nerimux/terminal:screen-scrollback s)))
      (expect (null (nerimux/terminal:screen-scrollback-wrapped s)))
      (feed s (esc "[1;1HAFTER~C[5;1H~C" #\Escape #\Linefeed))
      (expect (= 1 (length (nerimux/terminal:screen-scrollback s)))))))

(describe "terminal-suite/private-scroll-sequences"

  (it "CSI > Ps T and CSI ? Ps S do not scroll"
    (with-screen (s 10 5)
      (feed s (esc "[1;1HTOP~C[>1T~C[?1;1;0S" #\Escape #\Escape))
      (expect (string= "TOP" (row-string s 0 :end 3))))))

(describe "terminal-suite/titles"

  (it "reports the window title and icon label when the profile allows it"
    (let ((s (title-report-screen)))
      (feed s (osc "2;ttest window title"))
      (expect (equal (list (osc "lttest window title")) (reply-to s (esc "[21t"))))
      (feed s (osc "0;ttest both names"))
      (expect (equal (list (osc "Lttest both names")) (reply-to s (esc "[20t"))))
      (expect (equal (list (osc "lttest both names")) (reply-to s (esc "[21t"))))))

  (it "refuses title reports by default, as xterm does"
    (with-screen (s 20 5)
      (feed s (osc "0;secret"))
      (expect (null (reply-to s (esc "[20t"))))
      (expect (null (reply-to s (esc "[21t"))))))

  (it "pushes and pops both names or one of them"
    (let ((s (title-report-screen)))
      (feed s (osc "2;ttest first"))
      (feed s (esc "[22;0t"))
      (feed s (osc "2;ttest second"))
      (expect (equal (list (osc "lttest second")) (reply-to s (esc "[21t"))))
      (feed s (esc "[23;0t"))
      (expect (equal (list (osc "lttest first")) (reply-to s (esc "[21t"))))
      (feed s (osc "0;old"))
      (feed s (esc "[22;1t"))
      (feed s (osc "0;new"))
      (feed s (esc "[23;0t"))
      (expect (string= "old" (nerimux/terminal:screen-icon-label s)))
      (expect (string= "new" (nerimux/terminal:screen-title s)))))

  (it "reports titles in hexadecimal while XTSMTITLE 1 is set"
    (let ((s (title-report-screen)))
      (flet ((status () (reply-to s (esc "P$q>1t~C\\" #\Escape))))
        (feed s (osc "2;abc"))
        (feed s (esc "[>1t"))
        (expect (equal (list (osc "l616263")) (reply-to s (esc "[21t"))))
        (expect (equal (list (esc "P1$r>1t~C\\" #\Escape)) (status)))
        (feed s (esc "[>1T"))
        (expect (equal (list (osc "labc")) (reply-to s (esc "[21t"))))
        (expect (equal (list (esc "P1$r>0t~C\\" #\Escape)) (status))))))

  (it "reads titles in hexadecimal while XTSMTITLE 0 is set"
    (with-screen (s 20 5)
      (feed s (esc "[>0t"))
      (feed s (osc "2;c3a9"))
      (expect (string= (string (code-char #xE9)) (nerimux/terminal:screen-title s)))
      (feed s (osc "2;not hex"))
      (expect (string= (string (code-char #xE9)) (nerimux/terminal:screen-title s)))
      (feed s (esc "[>T"))
      (feed s (osc "2;c3a9"))
      (expect (string= "c3a9" (nerimux/terminal:screen-title s)))))

  (it "keeps control characters out of titles"
    (with-screen (s 20 5)
      (nerimux/terminal:set-screen-title s (format nil "a~Cb~Cc" #\Newline #\Escape))
      (expect (string= "a?b?c" (nerimux/terminal:screen-title s)))))

  (it "obeys allow-title-ops, allow-window-ops and disallowed-window-ops"
    (let ((no-titles (title-report-screen :allow-title-ops nil))
          (no-window-ops (title-report-screen :allow-window-ops nil))
          (no-stack (profile-screen :default :disallowed-window-ops '(22 23))))
      (dolist (s (list no-titles no-window-ops no-stack))
        (feed s (osc "0;first"))
        (feed s (esc "[22;0t"))
        (feed s (osc "0;second"))
        (feed s (esc "[23;0t")))
      (expect (string= "" (nerimux/terminal:screen-title no-titles)))
      (expect (string= "second" (nerimux/terminal:screen-title no-window-ops)))
      (expect (string= "second" (nerimux/terminal:screen-title no-stack)))
      (expect (null (reply-to no-window-ops (esc "[21t")))))))

(describe "terminal-suite/window-reports"

  (it "reports pixel sizes only once the cell size is known"
    (with-screen (s 80 24)
      (expect (null (reply-to s (esc "[14t"))))
      (expect (null (reply-to s (esc "[16t"))))
      (setf (nerimux/terminal:screen-cell-pixel-width s) 8
            (nerimux/terminal:screen-cell-pixel-height s) 16)
      (expect (equal (list (esc "[4;384;640t")) (reply-to s (esc "[14t"))))
      (expect (equal (list (esc "[6;16;8t")) (reply-to s (esc "[16t"))))
      (expect (null (reply-to s (esc "[14;2t"))))))

  (it "reports the window state only while there is a window"
    (with-screen (s 80 24)
      (expect (null (reply-to s (esc "[11t"))))
      (setf (nerimux/terminal:screen-window-state s) :open)
      (expect (equal (list (esc "[1t")) (reply-to s (esc "[11t"))))
      (setf (nerimux/terminal:screen-window-state s) :iconified)
      (expect (equal (list (esc "[2t")) (reply-to s (esc "[11t"))))))

  (it "refuses each report the profile disallows"
    (let ((s (profile-screen :default :disallowed-window-ops '(11 14 16))))
      (setf (nerimux/terminal:screen-window-state s) :open
            (nerimux/terminal:screen-cell-pixel-width s) 8
            (nerimux/terminal:screen-cell-pixel-height s) 16)
      (dolist (op '(11 14 16))
        (expect (null (reply-to s (esc "[~Dt" op))))))))
