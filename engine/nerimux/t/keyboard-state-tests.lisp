(in-package #:nerimux/test/terminal)

(defun keyboard-replies (screen fmt &rest args)
  (reply-to screen (apply #'esc fmt args)))

(describe "terminal-suite/kitty-keyboard-flags"

  (it "answers the flags query before device attributes"
    (let ((s (make-screen 80 24)))
      (expect (equal (list (esc "[?0u") (esc "[?64;1;4;6;7;8;9;21;22;28c"))
                     (reply-to s (concatenate 'string (esc "[?u") (esc "[c")))))))

  (it "replaces, adds and removes flags"
    (let ((s (make-screen 80 24)))
      (loop for (request expected) in '(("[=31u" 31) ("[=1;1u" 1) ("[=2u" 2) ("[=4u" 4)
                                        ("[=24u" 24) ("[=0u" 0) ("[=8u" 8)
                                        ("[=1;2u" 9) ("[=31u" 31) ("[=3;3u" 28))
            do (feed s (esc request))
               (expect (equal (list (esc "[?~Du" expected)) (keyboard-replies s "[?u"))))))

  (it "pushes with a default of zero and pops one entry by default"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[=9u"))
      (feed s (esc "[>u"))
      (expect (equal (list (esc "[?0u")) (keyboard-replies s "[?u")))
      (feed s (esc "[<u"))
      (expect (equal (list (esc "[?9u")) (keyboard-replies s "[?u")))))

  (it "restores nested entries in order and several at once"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[=1u"))
      (feed s (esc "[>3u"))
      (feed s (esc "[>5u"))
      (feed s (esc "[<u"))
      (expect (equal (list (esc "[?3u")) (keyboard-replies s "[?u")))
      (feed s (esc "[>5u"))
      (feed s (esc "[>7u"))
      (feed s (esc "[<3u"))
      (expect (equal (list (esc "[?1u")) (keyboard-replies s "[?u")))))

  (it "resets the flags when a pop runs past the saved entries"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[=1u"))
      (feed s (esc "[>9u"))
      (feed s (esc "[<2u"))
      (expect (equal (list (esc "[?0u")) (keyboard-replies s "[?u")))
      (feed s (esc "[<u"))
      (expect (equal (list (esc "[?0u")) (keyboard-replies s "[?u")))))

  (it "drops the oldest entry when the stack is full"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[=1u"))
      (dotimes (i 9) (feed s (esc "[>~Du" (+ 2 i))))
      (feed s (esc "[<8u"))
      (expect (equal (list (esc "[?2u")) (keyboard-replies s "[?u")))
      (feed s (esc "[<u"))
      (expect (equal (list (esc "[?0u")) (keyboard-replies s "[?u")))))

  (it "keeps a stack for the main screen and another for the alternate screen"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[=1u"))
      (feed s (esc "[>9u"))
      (feed s (esc "[?1049h"))
      (feed s (esc "[=2u"))
      (expect (equal (list (esc "[?2u")) (keyboard-replies s "[?u")))
      (feed s (esc "[>10u"))
      (expect (equal (list (esc "[?10u")) (keyboard-replies s "[?u")))
      (feed s (esc "[<u"))
      (expect (equal (list (esc "[?2u")) (keyboard-replies s "[?u")))
      (feed s (esc "[?1049l"))
      (expect (equal (list (esc "[?9u")) (keyboard-replies s "[?u")))
      (feed s (esc "[<u"))
      (expect (equal (list (esc "[?1u")) (keyboard-replies s "[?u")))))

  (it "does not move the cursor or change the pen"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[5;7H"))
      (feed s (esc "[s"))
      (feed s (esc "[9;9H"))
      (dolist (request '("[?u" "[=1u" "[>1u" "[<u" "[>4;2m" "[?4m" "[>4;1f" "[>4n"))
        (feed s (esc request)))
      (expect (= 8 (nerimux/terminal:screen-cursor-x s)))
      (expect (= 8 (nerimux/terminal:screen-cursor-y s)))
      (setf (nerimux/terminal:screen-response-queue s) nil)
      (expect (equal (list (format nil "~CP1$r0m~C\\" #\Escape #\Escape))
                     (reply-to s (format nil "~CP$qm~C\\" #\Escape #\Escape))))))

  (it "starts from the profile and returns to it on a hard reset"
    (let ((s (profile-screen :default :keyboard-encoding :kitty :kitty-keyboard-flags 5)))
      (expect (equal (list (esc "[?5u")) (keyboard-replies s "[?u")))
      (feed s (esc "[?1049h"))
      (expect (equal (list (esc "[?5u")) (keyboard-replies s "[?u")))
      (feed s (esc "[=0u"))
      (feed s (esc "c"))
      (expect (equal (list (esc "[?5u")) (keyboard-replies s "[?u"))))
    (let ((s (profile-screen :default :kitty-keyboard-flags 5)))
      (expect (equal (list (esc "[?0u")) (keyboard-replies s "[?u"))))))

(describe "terminal-suite/xterm-key-modifier-options"

  (it "sets, reports and resets modifyOtherKeys"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[>4;2m"))
      (expect (equal (list (esc "[>4;2m")) (keyboard-replies s "[?4m")))
      (feed s (esc "[>4m"))
      (expect (equal (list (esc "[>4;0m")) (keyboard-replies s "[?4m")))
      (feed s (esc "[>4;1m"))
      (feed s (esc "[>4n"))
      (expect (equal (list (esc "[>4;0m")) (keyboard-replies s "[?4m")))))

  (it "answers XTQMODKEYS through DECRQSS"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[>4;2m"))
      (expect (equal (list (format nil "~CP1$r>4;2m~C\\" #\Escape #\Escape))
                     (reply-to s (format nil "~CP$q>4m~C\\" #\Escape #\Escape))))
      (expect (equal (list (format nil "~CP0$r~C\\" #\Escape #\Escape))
                     (reply-to s (format nil "~CP$q>1m~C\\" #\Escape #\Escape))))))

  (it "keeps formatOtherKeys apart from modifyOtherKeys"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[>4;1f"))
      (expect (= 1 (nerimux/terminal:screen-format-other-keys s)))
      (expect (= 0 (nerimux/terminal:screen-modify-other-keys s)))
      (feed s (esc "[>4f"))
      (expect (= 0 (nerimux/terminal:screen-format-other-keys s)))))

  (it "returns to the profile's start values"
    (let ((s (profile-screen :default :keyboard-encoding :xterm :modify-other-keys 1
                                      :format-other-keys 1)))
      (expect (equal (list (esc "[>4;1m")) (keyboard-replies s "[?4m")))
      (feed s (esc "[>4;2m"))
      (feed s (esc "[>4;0f"))
      (feed s (esc "[>4m"))
      (feed s (esc "[>4f"))
      (expect (equal (list (esc "[>4;1m")) (keyboard-replies s "[?4m")))
      (expect (= 1 (nerimux/terminal:screen-format-other-keys s))))
    (let ((s (profile-screen :default :modify-other-keys 2)))
      (expect (equal (list (esc "[>4;0m")) (keyboard-replies s "[?4m")))))

  (it "keeps the kitty flags and modifyOtherKeys independent"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[>4;2m"))
      (feed s (esc "[=5u"))
      (expect (equal (list (esc "[>4;2m")) (keyboard-replies s "[?4m")))
      (expect (equal (list (esc "[?5u")) (keyboard-replies s "[?u")))
      (feed s (esc "[>4m"))
      (expect (equal (list (esc "[?5u")) (keyboard-replies s "[?u"))))))

(describe "terminal-suite/dec-keyboard-modes"

  (it "DECNKM and the keypad escapes select the same state"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[?66h"))
      (expect (nerimux/terminal:screen-app-keypad s))
      (expect (= 1 (nerimux/terminal:mode-report-code s :dec 66)))
      (feed s (esc ">"))
      (expect (= 2 (nerimux/terminal:mode-report-code s :dec 66)))
      (feed s (esc "="))
      (expect (= 1 (nerimux/terminal:mode-report-code s :dec 66)))
      (feed s (esc "[?66l"))
      (expect (not (nerimux/terminal:screen-app-keypad s)))))

  (it "DECBKM starts from the profile"
    (let ((s (make-screen 80 24)))
      (expect (= 2 (nerimux/terminal:mode-report-code s :dec 67)))
      (feed s (esc "[?67h"))
      (expect (nerimux/terminal:screen-backarrow-sends-backspace s))
      (feed s (esc "c"))
      (expect (not (nerimux/terminal:screen-backarrow-sends-backspace s))))
    (let ((s (profile-screen :default :backarrow-sends-backspace t)))
      (expect (= 1 (nerimux/terminal:mode-report-code s :dec 67)))
      (feed s (esc "[?67l"))
      (feed s (esc "c"))
      (expect (nerimux/terminal:screen-backarrow-sends-backspace s)))))

(describe "terminal-suite/user-defined-keys"

  (it "loads the string ttest gives Shift-F6 and clears it again"
    (let ((s (make-screen 80 24)))
      (feed s (format nil "~CP0;1|17/55444B~C\\" #\Escape #\Escape))
      (expect (equal "UDK" (nerimux/terminal:user-defined-key-string s :f6)))
      (expect (null (nerimux/terminal:user-defined-key-string s :f7)))
      (expect (equal (list (esc "[?20n")) (keyboard-replies s "[?25n")))
      (feed s (format nil "~CP0;1|~C\\" #\Escape #\Escape))
      (expect (null (nerimux/terminal:user-defined-key-string s :f6)))))

  (it "clears only the keys defined when Pc is 1"
    (let ((s (make-screen 80 24)))
      (feed s (format nil "~CP0;1|17/41;18/42~C\\" #\Escape #\Escape))
      (feed s (format nil "~CP1;1|18/43;34/44~C\\" #\Escape #\Escape))
      (expect (equal "A" (nerimux/terminal:user-defined-key-string s :f6)))
      (expect (equal "C" (nerimux/terminal:user-defined-key-string s :f7)))
      (expect (equal "D" (nerimux/terminal:user-defined-key-string s :f20)))))

  (it "locks by default, reports the lock and refuses later loads"
    (let ((s (make-screen 80 24)))
      (feed s (format nil "~CP|17/41~C\\" #\Escape #\Escape))
      (expect (equal (list (esc "[?21n")) (keyboard-replies s "[?25n")))
      (feed s (format nil "~CP0;1|17/42~C\\" #\Escape #\Escape))
      (expect (equal "A" (nerimux/terminal:user-defined-key-string s :f6)))
      (feed s (esc "c"))
      (expect (equal (list (esc "[?20n")) (keyboard-replies s "[?25n")))
      (expect (null (nerimux/terminal:user-defined-key-string s :f6)))))

  (it "answers the keyboard language request"
    (let ((s (make-screen 80 24)))
      (expect (equal (list (esc "[?27;1;0;0n")) (keyboard-replies s "[?26n"))))))
