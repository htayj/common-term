(in-package #:nerimux/test/terminal)

(defun osc-string (body &optional (terminator (esc "\\")))
  (format nil "~C]~A~A" #\Escape body terminator))

(defparameter *bell* (string (code-char 7)))

(describe "terminal-suite/state-reports"

  (it "ANSI modes the VT420 does not implement are permanently reset from level 3"
    (let ((s (page-screen)))
      (dolist (mode '(1 5 7 10 11 13 14 15 16 17 18 19))
        (let ((expected (list (csi (format nil "~D;4" mode) "$y"))))
          (expect (equal expected (reply-to s (csi (princ-to-string mode) "$p"))))
          (feed s (csi (princ-to-string mode) "h"))
          (expect (equal expected (reply-to s (csi (princ-to-string mode) "$p"))))))
      (feed s (csi "62;1" "\"p"))
      (expect (equal (list (csi "10;0" "$y")) (reply-to s (csi "10" "$p"))))))

  (it "level 1 answers none of the later reports"
    (let ((s (page-screen)))
      (feed s (csi "61" "\"p"))
      (dolist (request (list (csi "1" "$w") (csi "2" "$w") (csi "?7" "$p") (csi "4" "$p")
                             (csi "" "&u") (csi "?6" "n") (dcs-string "$qm")))
        (expect (null (reply-to s request))))
      (expect (equal (list (csi "1;1" "R")) (reply-to s (csi "6" "n"))))))

  (it "DECXCPR adds the page and counts from the margins in origin mode, as CPR does"
    (let ((s (page-screen)))
      (feed s (csi "5;10" "H"))
      (expect (equal (list (csi "?5;10;1" "R")) (reply-to s (csi "?6" "n"))))
      (expect (equal (list (csi "5;10" "R")) (reply-to s (csi "6" "n"))))
      (feed s (csi "?69" "h"))
      (feed s (csi "10;20" "s"))
      (feed s (csi "5;12" "r"))
      (feed s (csi "?6" "h"))
      (feed s (csi "2;3" "H"))
      (expect (equal (list (csi "?2;3;1" "R")) (reply-to s (csi "?6" "n"))))))

  (it "the printer status says there is none"
    (expect (equal (list (csi "?13" "n")) (reply-to (page-screen) (csi "?15" "n")))))

  (it "DECRQSS reports the side margins, page size and attribute extent"
    (let ((s (page-screen)))
      (flet ((expect-status (request reply)
               (expect (equal (list (dcs-string reply)) (reply-to s (dcs-string "$q~A" request))))))
        (expect-status "s" "1$r1;80s")
        (feed s (csi "?69" "h"))
        (feed s (csi "10;20" "s"))
        (expect-status "s" "1$r10;20s")
        (feed s (csi "30;25" "s"))
        (expect-status "s" "1$r10;20s")
        (expect-status "t" "1$r24t")
        (expect-status "$|" "1$r80$|")
        (expect-status "*|" "1$r24*|")
        (expect-status "*x" "1$r0*x")
        (feed s (csi "2" "*x"))
        (expect-status "*x" "1$r2*x")
        (feed s (csi "63;1" "\"p"))
        (dolist (request '("s" "*|" "*x"))
          (expect-status request "0$r")))))

  (it "XTGETTCAP gives the colours and name of the terminal description"
    (let ((s (page-screen)))
      (loop for (name value) in '(("436f" "323536") ("636f6c6f7273" "323536")
                                  ("544e" "787465726d2d323536636f6c6f72")
                                  ("6e616d65" "787465726d2d323536636f6c6f72"))
            do (expect (equal (list (dcs-string "1+r~A=~A" name value))
                              (reply-to s (dcs-string "+q~A" name)))))
      (expect (equal "xterm-256color" (lispterm.engine:terminal-name)))
      (expect (equal (list (dcs-string "0+r7a7a")) (reply-to s (dcs-string "+q7a7a"))))))

  (it "XTREPORTSGR reports what the cells of a rectangle share"
    (let ((s (page-screen)))
      (feed s (csi "5;1" "H"))
      (feed s (csi "1;4;31;42" "m"))
      (feed s "A")
      (feed s (csi "34" "m"))
      (feed s "B")
      (feed s (csi "0" "m"))
      (feed s "C")
      (loop for (rectangle sgr) in '(("5;1;5;1" "0;1;4;31;42") ("5;1;5;2" "0;1;4;42")
                                     ("5;1;5;3" "0") ("5;3;5;1" "0") ("" "0"))
            do (expect (equal (list (csi sgr "m")) (reply-to s (csi rectangle "#|")))))))

  (it "XTSMGRAPHICS says there are no graphics where the profile has none"
    (let ((s (profile-screen :default :sixel-graphics nil)))
      (loop for (request reply) in '(("?1;1;0" "?1;3") ("?2;1;0" "?2;3") ("?3;4;0" "?3;3")
                                     ("?2;3;800;600" "?2;3") ("?4;1;0" "?4;1") ("?1;5;0" "?1;2"))
            do (expect (equal (list (csi reply "S")) (reply-to s (csi request "S")))))
      (expect (row-blank-p s 0))))

  (it "colour reports end as their query ended"
    (let ((s (page-screen)))
      (dolist (query '("4;1;?" "4;200;?" "10;?" "11;?"))
        (let ((with-st (first (reply-to s (osc-string query))))
              (with-bell (first (reply-to s (osc-string query *bell*)))))
          (expect (string= (esc "\\") (subseq with-st (- (length with-st) 2))))
          (expect (equal with-bell
                         (concatenate 'string (subseq with-st 0 (- (length with-st) 2))
                                      *bell*)))))))

  (it "XTQALLOWED and XTQDISALLOWED follow the profile"
    (loop for (overrides allowed refused)
            in '((() "allowColorOps,allowMouseOps,allowTcapOps,allowTitleOps"
                  "GetIconTitle,GetWinTitle,GetSelection")
                 ((:disallowed-window-ops () :allow-osc52-read t)
                  "allowColorOps,allowMouseOps,allowTcapOps,allowTitleOps,allowWindowOps" "")
                 ((:disallowed-window-ops (14) :allow-title-ops nil :allow-checksum-report nil
                   :allow-osc52-write nil)
                  "allowColorOps,allowMouseOps,allowTcapOps"
                  "GetWinSizePixels,GetChecksum,SetChecksum,GetSelection,SetSelection"))
          for s = (apply #'profile-screen :default overrides)
          do (expect (equal (list (osc-string (format nil "60;~A" allowed))) (reply-to s (osc-string "60"))))
             (expect (equal (list (osc-string (format nil "61;~A" refused)))
                            (reply-to s (osc-string "61;allowWindowOps"))))
             (expect (equal (list (osc-string "61;" *bell*))
                            (reply-to s (osc-string "61;allowColorOps" *bell*)))))
    (let ((s (profile-screen :default :allow-window-ops nil)))
      (expect (search "61;RestoreWin,MinimizeWin," (first (reply-to s (osc-string "61;allowWindowOps")))))))

  (it "DA1 lists an extension from the level that has it"
    (loop for (parameter da1) in '(("5" "?62;1;4;6;7;8;9;22") ("7" "?63;1;4;6;7;8;9;22")
                                   ("9" "?64;1;4;6;7;8;9;21;22;28"))
          for s = (page-screen)
          do (feed s (csi parameter ",q"))
             (expect (equal (list (csi da1 "c")) (reply-to s (csi "" "c")))))))
