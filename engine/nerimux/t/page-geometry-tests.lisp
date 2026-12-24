(in-package #:nerimux/test/terminal)

(describe "terminal-suite/page-geometry"

  (it "DECSCPP selects 80 or 132 columns and keeps the screen"
    (with-screen (s 80 24)
      (feed s (esc "[3;1HKEEP"))
      (feed s (esc "[132$|"))
      (expect (= 132 (screen-width s)))
      (expect (= 24 (screen-height s)))
      (check-cursor s 4 2)
      (expect (equal (list (esc "[1;132R")) (reply-to s (esc "[1;999H~C[6n" #\Escape))))
      (expect (equal (list (esc "[?3;1$y")) (reply-to s (esc "[?3$p"))))
      (expect (string= "KEEP" (row-string s 2 :end 4)))
      (dolist (narrow '("[$|" "[0$|" "[80$|"))
        (feed s (esc "[132$|"))
        (feed s (esc narrow))
        (expect (= 80 (screen-width s)))
        (expect (string= "KEEP" (row-string s 2 :end 4))))
      (expect (equal (list (esc "[?3;2$y")) (reply-to s (esc "[?3$p"))))))

  (it "DECSCPP ignores other widths"
    (with-screen (s 80 24)
      (feed s (esc "[100$|"))
      (expect (= 80 (screen-width s)))
      (expect (= 0 (nerimux/terminal/types:screen-geometry-generation s)))))

  (it "DECSLPP sets the page length and keeps the screen"
    (with-screen (s 80 24)
      (feed s (esc "[3;1HKEEP"))
      (expect (equal (list (esc "[36;1R")) (reply-to s (esc "[36t~C[999;1H~C[6n" #\Escape #\Escape))))
      (expect (= 80 (screen-width s)))
      (feed s (esc "[24t"))
      (expect (= 24 (screen-height s)))
      (expect (string= "KEEP" (row-string s 2 :end 4)))))

  (it "DECSLPP stops at the tallest grid the host accepts and starts at 24"
    (with-screen (s 80 24)
      (feed s (esc "[9999t"))
      (expect (= 300 (screen-height s)))
      (feed s (esc "[23t"))
      (expect (= 300 (screen-height s)))))

  (it "DECSNLS sets the lines DECRQDE reports"
    (with-screen (s 80 24)
      (expect (equal (list (esc "[24;80;1;1;1\"w")) (reply-to s (esc "[\"v"))))
      (expect (equal (list (esc "[24;80;1;1;1\"w"))
                     (reply-to s (esc "[36t~C[24*|~C[\"v" #\Escape #\Escape))))
      (expect (equal (list (esc "[36;80;1;1;1\"w"))
                     (reply-to s (esc "[36*|~C[\"v" #\Escape))))
      (dolist (ignored '("[*|" "[0*|" "[256*|"))
        (feed s (esc ignored))
        (expect (= 36 (screen-height s))))))

  (it "line counts need the SetWinLines permission and the width does not"
    (dolist (s (list (profile-screen :default :allow-window-ops nil)
                     (profile-screen :default :disallowed-window-ops '(24))))
      (feed s (esc "[36t"))
      (feed s (esc "[36*|"))
      (expect (= 5 (screen-height s)))
      (feed s (esc "[132$|"))
      (expect (= 132 (screen-width s)))))

  (it "lower operating levels ignore the sequences they lack"
    (let ((s (profile-screen :vt220)))
      (feed s (esc "[132$|"))
      (feed s (esc "[36*|"))
      (expect (null (reply-to s (esc "[\"v"))))
      (expect (equal (list (esc "[?95;0$y")) (reply-to s (esc "[?95$p"))))
      (expect (equal (list (esc "[?64;0$y")) (reply-to s (esc "[?64$p"))))
      (feed s (esc "[3g~C[?5W" #\Escape))
      (expect (null (nerimux/terminal/types:screen-tab-stops s)))
      (expect (= 20 (screen-width s)))
      (expect (= 5 (screen-height s)))))

  (it "a host-managed feed stops after each request without resizing"
    (with-screen (s 80 24)
      (loop for (sequence rows columns) in '(("[36t" 36 80) ("[132$|" 24 132) ("[48*|" 48 80))
            for bytes = (octets (esc "~AX" sequence))
            do (multiple-value-bind (next stopped-p)
                   (screen-process-bytes s bytes :defer-geometry t)
                 (expect stopped-p)
                 (expect (= (1- (length bytes)) next)))
               (expect (= 80 (screen-width s)))
               (expect (= 24 (screen-height s)))
               (expect (= rows (nerimux/terminal/types:screen-geometry-rows s)))
               (expect (= columns (nerimux/terminal/types:screen-geometry-columns s))))))

  (it "DECNCSM makes DECCOLM keep the screen in both directions"
    (with-screen (s 80 24)
      (feed s (esc "[3;1HKEEP~C[5;9r~C[?95h~C[?3h" #\Escape #\Escape #\Escape))
      (expect (= 132 (screen-width s)))
      (expect (string= "KEEP" (row-string s 2 :end 4)))
      (check-cursor s 0 0)
      (expect (= 0 (nerimux/terminal/types:screen-scroll-top s)))
      (expect (= 23 (nerimux/terminal/types:screen-scroll-bottom s)))
      (feed s (esc "[?3l"))
      (expect (string= "KEEP" (row-string s 2 :end 4)))
      (feed s (esc "[?95l~C[?3h" #\Escape))
      (expect (row-blank-p s 2))))

  (it "a hard reset clears the screen and DECNCSM"
    (with-screen (s 80 24)
      (feed s (esc "[?95hTEXT~Cc" #\Escape))
      (expect (row-blank-p s 0))
      (expect (equal (list (esc "[?95;2$y")) (reply-to s (esc "[?95$p"))))))

  (it "page cursor coupling is permanently reset on a single page"
    (with-screen (s 80 24)
      (expect (equal (list (esc "[?64;4$y")) (reply-to s (esc "[?64h~C[?64$p" #\Escape))))))

  (it "DECST8C replaces every tab stop with one each eight columns"
    (with-screen (s 80 24)
      (feed s (esc "[3g~C[1;5H~CH~C[1;30H~CH~C[?5W~C[1;1H"
                   #\Escape #\Escape #\Escape #\Escape #\Escape #\Escape))
      (loop for column from 8 to 72 by 8
            do (feed s (string #\Tab))
               (check-cursor s column 0))
      (feed s (string #\Tab))
      (check-cursor s 79 0))))

(describe "terminal-suite/reset-and-width"

  (it "RIS keeps the width of a screen that is not in 132-column mode, and asks the host for nothing"
    (with-screen (s 160 50)
      (feed s (format nil "text~C[10;100Hfar" #\Escape))
      (let ((generation (nerimux/terminal/types:screen-geometry-generation s)))
        (multiple-value-bind (next paused-p)
            (screen-process-bytes s (lispterm.engine.compat:string-to-octets (format nil "~Cc" #\Escape))
                                  :defer-geometry t)
          (expect (= 2 next))
          (expect (null paused-p)))
        (expect (= generation (nerimux/terminal/types:screen-geometry-generation s))))
      (expect (= 160 (nerimux/terminal/types:screen-width s)))
      (expect (= 50 (nerimux/terminal/types:screen-height s)))
      (check-cursor s 0 0)
      (expect (char= #\Space (cell-char (screen-cell s 0 0))))
      (expect (char= #\Space (cell-char (screen-cell s 99 9))))
      (feed s (format nil "~C[1;999H" #\Escape))
      (check-cursor s 159 0)))

  (it "RIS brings a screen in 132-column mode back to 80 columns"
    (with-screen (s 160 50)
      (feed s (format nil "~C[?3h" #\Escape))
      (expect (= 132 (nerimux/terminal/types:screen-width s)))
      (feed s (format nil "~Cc" #\Escape))
      (expect (= 80 (nerimux/terminal/types:screen-width s)))
      (expect (not (nerimux/terminal/types:screen-column-mode s)))))

  (it "RIS keeps a width given after 132-column mode was left"
    (with-screen (s 160 50)
      (feed s (format nil "~C[?3h~C[?3l" #\Escape #\Escape))
      (expect (= 80 (nerimux/terminal/types:screen-width s)))
      (screen-resize s 120 40)
      (feed s (format nil "~Cc" #\Escape))
      (expect (= 120 (nerimux/terminal/types:screen-width s)))
      (expect (= 40 (nerimux/terminal/types:screen-height s))))))
