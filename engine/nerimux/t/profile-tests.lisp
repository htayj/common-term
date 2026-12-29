(in-package #:nerimux/test/terminal)

(describe "terminal-suite/profile"

  (it "default profile carries the documented defaults"
    (let ((profile (nerimux/terminal:make-profile)))
      (dolist (row '((:terminal-id 420) (:operating-level nil) (:c1-transmission :7bit)
                     (:keyboard-encoding :legacy) (:modify-other-keys 0)
                     (:format-other-keys 0) (:kitty-keyboard-flags 0)
                     (:backarrow-sends-backspace nil) (:width-policy :wcwidth)
                     (:allow-osc52-read nil) (:allow-osc52-write t)
                     (:allow-title-ops t) (:allow-window-ops t)
                     (:disallowed-window-ops (20 21)) (:decscusr-default-report 1)
                     (:erase-display-saves-screen nil) (:scrollback-keys t)
                     (:scroll-on-key t) (:scroll-on-output t)
                     (:reflow-on-resize t) (:bidi t) (:bold-is-bright t)
                     (:cursor-blink t) (:decrqss-valid-flag 1) (:advertise-color t)))
        (destructuring-bind (setting expected) row
          (expect (equal expected (nerimux/terminal:profile-setting profile setting)))))
      (expect (eq :default (nerimux/terminal:profile-name profile)))
      (expect (= 420 (nerimux/terminal/profile:profile-terminal-id profile)))))

  (it "every setting has a reader, a default and documentation"
    (let ((profile (nerimux/terminal:make-profile)))
      (dolist (setting (nerimux/terminal:profile-setting-names))
        (expect (equal (nerimux/terminal/profile:profile-setting-default setting)
                       (nerimux/terminal:profile-setting profile setting)))
        (expect (plusp (length (nerimux/terminal/profile:profile-setting-documentation
                                setting))))
        (expect (fboundp (find-symbol (format nil "PROFILE-~A" setting)
                                      '#:nerimux/terminal/profile))))))

  (it "named profiles and overrides apply in order"
    (let ((profile (nerimux/terminal:make-profile "vt220" :c1-transmission :8bit)))
      (expect (= 220 (nerimux/terminal:profile-setting profile :terminal-id)))
      (expect (eq :8bit (nerimux/terminal:profile-setting profile :c1-transmission)))
      (expect (eq :vt220 (nerimux/terminal:profile-name profile))))
    (expect (subsetp '(:default :xterm :kitty :vt100 :vt102 :vt220 :vt320 :vt420 :vt520 :vt525)
                     (nerimux/terminal:terminal-profile-names))))

  (it "rejects unknown profiles, unknown settings and bad values"
    (signals nerimux/terminal:invalid-profile-setting
      (nerimux/terminal:make-profile :vt999))
    (signals nerimux/terminal:invalid-profile-setting
      (nerimux/terminal:make-profile :default :no-such-setting 1))
    (signals nerimux/terminal:invalid-profile-setting
      (nerimux/terminal:make-profile :default :terminal-id 421))
    (signals nerimux/terminal:invalid-profile-setting
      (nerimux/terminal:make-profile :default :modify-other-keys 3))
    (signals nerimux/terminal:invalid-profile-setting
      (nerimux/terminal:make-profile :default :cursor-blink 1)))

  (it "caps the operating level by terminal-id"
    (dolist (row '((100 1) (102 1) (220 2) (320 3) (420 4) (520 5) (525 5)))
      (destructuring-bind (terminal-id level) row
        (expect (= level (nerimux/terminal/profile:terminal-id-level terminal-id)))))
    (signals nerimux/terminal:invalid-profile-setting
      (nerimux/terminal:make-profile :default :terminal-id 220 :operating-level 63))
    (expect (= 2 (nerimux/terminal/profile:profile-initial-level
                  (nerimux/terminal:make-profile :vt420 :operating-level 62)))))

  (it "reads launcher text for each kind of setting"
    (dolist (row '(("terminal-id" "520" :terminal-id 520)
                   ("C1-Transmission" "8bit" :c1-transmission :8bit)
                   ("cursor-blink" "off" :cursor-blink nil)
                   ("allow-osc52-read" "yes" :allow-osc52-read t)
                   ("operating-level" "62" :operating-level 62)
                   ("operating-level" "none" :operating-level nil)
                   ("disallowed-window-ops" "20,21,18" :disallowed-window-ops (20 21 18))
                   ("disallowed-window-ops" "none" :disallowed-window-ops nil)))
      (destructuring-bind (name text setting value) row
        (expect (equal (list setting value)
                       (multiple-value-list
                        (nerimux/terminal:parse-profile-setting name text))))))
    (dolist (row '(("terminal-id" "vt220") ("cursor-blink" "maybe") ("width-policy" "wide")
                   ("no-such" "1") ("disallowed-window-ops" "20,x")))
      (signals nerimux/terminal:invalid-profile-setting
        (nerimux/terminal:parse-profile-setting (first row) (second row)))))

  (it "describes every profile and setting"
    (let ((text (with-output-to-string (out)
                  (nerimux/terminal:describe-profile-settings out))))
      (dolist (name (append (nerimux/terminal:terminal-profile-names)
                            (nerimux/terminal:profile-setting-names)))
        (expect (search (string-downcase name) text)))))

  (it "a screen keeps its own copy of the profile"
    (let* ((profile (nerimux/terminal:make-profile :vt320))
           (screen (nerimux/terminal/types:make-screen 20 5 :profile profile)))
      (setf (nerimux/terminal:profile-setting profile :terminal-id) 100)
      (expect (= 320 (nerimux/terminal:screen-setting screen :terminal-id)))
      (expect (= 420 (nerimux/terminal:screen-setting
                      (nerimux/terminal/types:make-screen 20 5) :terminal-id))))))

(describe "terminal-suite/operating-level"

  (it "starts at the highest level of the terminal-id unless configured lower"
    (expect (= 4 (nerimux/terminal:screen-operating-level (profile-screen :default))))
    (expect (= 1 (nerimux/terminal:screen-operating-level (profile-screen :vt100))))
    (expect (= 5 (nerimux/terminal:screen-operating-level (profile-screen :vt525))))
    (expect (= 2 (nerimux/terminal:screen-operating-level
                  (profile-screen :vt420 :operating-level 62)))))

  (it "set-operating-level refuses levels above the terminal-id"
    (let ((screen (profile-screen :vt320)))
      (expect (nerimux/terminal:set-operating-level screen 1))
      (expect (= 1 (nerimux/terminal:screen-operating-level screen)))
      (expect (not (nerimux/terminal:set-operating-level screen 4)))
      (expect (not (nerimux/terminal:set-operating-level screen 0)))
      (expect (not (nerimux/terminal:set-operating-level screen nil)))
      (expect (= 1 (nerimux/terminal:screen-operating-level screen)))
      (expect (nerimux/terminal:set-operating-level
               screen (nerimux/terminal/profile:decscl-parameter-level 63)))
      (expect (= 3 (nerimux/terminal:screen-operating-level screen)))))

  (it "gates sequences by the current level"
    (let ((screen (profile-screen :vt420)))
      (expect (nerimux/terminal:sequence-honoured-p screen :rectangles))
      (expect (nerimux/terminal:sequence-honoured-p screen :decst8c))
      (nerimux/terminal:set-operating-level screen 3)
      (expect (not (nerimux/terminal:sequence-honoured-p screen :decst8c)))
      (nerimux/terminal:set-operating-level screen 1)
      (expect (not (nerimux/terminal:sequence-honoured-p screen :decstr)))
      (expect (not (nerimux/terminal:sequence-honoured-p screen :decrqm)))
      (expect (nerimux/terminal:level-at-least-p screen 1))
      (expect (not (nerimux/terminal:level-at-least-p screen 2)))
      (signals error (nerimux/terminal:sequence-honoured-p screen :no-such-sequence))))

  (it "a hard reset restores the configured level and C1 transmission"
    (let ((screen (profile-screen :vt420)))
      (nerimux/terminal:set-operating-level screen 1)
      (setf (nerimux/terminal:screen-c1-transmission screen) :8bit)
      (feed screen (esc "c"))
      (expect (= 4 (nerimux/terminal:screen-operating-level screen)))
      (expect (eq :7bit (nerimux/terminal:screen-c1-transmission screen))))))

(describe "terminal-suite/mode-registry"

  (it "every registered mode answers DECRQM and unknown modes answer 0"
    (with-screen (s 20 5)
      (dolist (mode (nerimux/terminal:list-terminal-modes))
        (let ((space (nerimux/terminal/actions:terminal-mode-space mode))
              (number (nerimux/terminal/actions:terminal-mode-number mode)))
          (expect (member (nerimux/terminal:mode-report-code s space number) '(1 2 3 4)))
          (expect (plusp (length (nerimux/terminal/actions:terminal-mode-documentation mode))))))
      (dolist (number '(0 8 12 9999))
        (expect (= 0 (nerimux/terminal:mode-report-code s :dec number))))
      (dolist (number '(0 2 6 12 9999))
        (expect (= 0 (nerimux/terminal:mode-report-code s :ansi number))))))

  (it "the registry holds exactly the modes the engine implements"
    (expect (equal '(1 4 5 7 8 10 11 13 14 15 16 17 18 19 20)
                   (mapcar #'nerimux/terminal/actions:terminal-mode-number
                           (nerimux/terminal:list-terminal-modes :ansi))))
    (expect (equal '(1 2 3 5 6 7 25 42 45 47 64 66 67 69 80 95 1000 1001 1002 1003 1004 1005 1006 1007 1015 1016
                     1045 1047 1048 1049 1243 2004 2026 2027 2048 2501 8452)
                   (mapcar #'nerimux/terminal/actions:terminal-mode-number
                           (nerimux/terminal:list-terminal-modes :dec)))))

  (it "DECRQM reports each settable mode as it is set and reset"
    (dolist (number '(1 5 6 7 25 42 45 47 66 67 69 80 95 1000 1001 1002 1003 1004 1005 1006 1007 1015 1016
                      1045 1047 1049 2004 2026 2048 8452))
      (with-screen (s 20 5)
        (feed s (esc "[?~Dh" number))
        (replies s)
        (expect (equal (list (esc "[?~D;1$y" number)) (reply-to s (esc "[?~D$p" number))))
        (feed s (esc "[?~Dl" number))
        (expect (equal (list (esc "[?~D;2$y" number)) (reply-to s (esc "[?~D$p" number))))))
    (dolist (number '(4 20))
      (with-screen (s 20 5)
        (feed s (esc "[~Dh" number))
        (expect (equal (list (esc "[~D;1$y" number)) (reply-to s (esc "[~D$p" number))))
        (feed s (esc "[~Dl" number))
        (expect (equal (list (esc "[~D;2$y" number)) (reply-to s (esc "[~D$p" number)))))))

  (it "DECRQM recognises DECANM, DECCOLM and the saved-cursor mode"
    (with-screen (s 80 24)
      (expect (equal (list (esc "[?2;1$y")) (reply-to s (esc "[?2$p"))))
      (expect (equal (list (esc "[?3;2$y")) (reply-to s (esc "[?3$p"))))
      (feed s (esc "[?3h"))
      (expect (equal (list (esc "[?3;1$y")) (reply-to s (esc "[?3$p"))))
      (expect (equal (list (esc "[?1048;2$y")) (reply-to s (esc "[?1048$p"))))
      (feed s (esc "[?1048h"))
      (expect (equal (list (esc "[?1048;1$y")) (reply-to s (esc "[?1048$p"))))))

  (it "unknown modes read as 0"
    (with-screen (s 20 5)
      (expect (equal (list (esc "[?12;0$y")) (reply-to s (esc "[?12$p"))))
      (expect (equal (list (esc "[99;0$y")) (reply-to s (esc "[99$p"))))))

  (it "resetting DECANM drops the parameters after it"
    (with-screen (s 20 5)
      (feed s (esc "[?6;2;25l"))
      (expect (nerimux/terminal:screen-vt52-mode s))
      (expect (nerimux/terminal:screen-cursor-visible s))
      (expect (not (nerimux/terminal:screen-origin-mode s)))))

  (it "fixed modes report permanently set or reset and ignore SM and RM"
    (unwind-protect
         (with-screen (s 20 5)
           (nerimux/terminal/actions:define-fixed-terminal-mode test-fixed-reset (:ansi 9001)
             :permanently-reset "Test mode that cannot be set.")
           (nerimux/terminal/actions:define-fixed-terminal-mode test-fixed-set (:dec 9002)
             :permanently-set "Test mode that cannot be reset.")
           (feed s (esc "[9001h"))
           (feed s (esc "[?9002l"))
           (expect (equal (list (esc "[9001;4$y")) (reply-to s (esc "[9001$p"))))
           (expect (equal (list (esc "[?9002;3$y")) (reply-to s (esc "[?9002$p"))))
           (expect (not (nerimux/terminal:mode-set-p s :ansi 9001)))
           (expect (nerimux/terminal:mode-set-p s :dec 9002)))
      (remhash 9001 nerimux/terminal/actions::*ansi-modes*)
      (remhash 9002 nerimux/terminal/actions::*dec-private-modes*)))

  (it "a mode with a level exists only at that level and above"
    (unwind-protect
         (let ((screen (profile-screen :vt420)))
           (nerimux/terminal/actions:define-terminal-mode test-level-three (:dec 9003)
             "Test mode that exists from level 3."
             :level 3
             :flag nerimux/terminal:screen-insert-mode)
           (feed screen (esc "[?9003h"))
           (expect (equal (list (esc "[?9003;1$y")) (reply-to screen (esc "[?9003$p"))))
           (feed screen (esc "[?9003l"))
           (nerimux/terminal:set-operating-level screen 2)
           (feed screen (esc "[?9003h"))
           (expect (not (nerimux/terminal:screen-insert-mode screen)))
           (expect (equal (list (esc "[?9003;0$y")) (reply-to screen (esc "[?9003$p")))))
      (remhash 9003 nerimux/terminal/actions::*dec-private-modes*)))

  (it "change-mode sets and resets one mode from Lisp"
    (with-screen (s 20 5)
      (nerimux/terminal:change-mode s :dec 2004 t)
      (expect (nerimux/terminal:mode-set-p s :dec 2004))
      (nerimux/terminal:change-mode s :dec 2004 nil)
      (expect (not (nerimux/terminal:mode-set-p s :dec 2004))))))

(describe "terminal-suite/profile-replies"

  (it "device attributes identify the terminal-id"
    (dolist (row '((:default "[?64;1;4;6;7;8;9;21;22;28c" "[>41;10;0c")
                   (:xterm "[?64;1;6;7;8;9;21;22;28c" "[>41;10;0c")
                   (:vt100 "[?1;2c" "[>0;10;0c")
                   (:vt102 "[?6c" "[>0;10;0c")
                   (:vt220 "[?62;1;6;7;8;9c" "[>1;10;0c")
                   (:vt320 "[?63;1;6;7;8;9c" "[>24;10;0c")
                   (:vt420 "[?64;1;6;7;8;9;21;28c" "[>41;10;0c")
                   (:vt520 "[?65;1;6;7;8;9;21;28c" "[>64;10;0c")
                   (:vt525 "[?65;1;6;7;8;9;21;22;28c" "[>65;10;0c")))
      (destructuring-bind (profile da1 da2) row
        (let ((screen (profile-screen profile)))
          (expect (equal (list (esc da1)) (reply-to screen (esc "[c"))))
          (expect (equal (list (esc da2)) (reply-to screen (esc "[>c")))))))
    (dolist (profile (nerimux/terminal:terminal-profile-names))
      (let ((screen (profile-screen profile)))
        (expect (equal (list (esc "P!|00000000~C\\" #\Escape))
                       (reply-to screen (esc "[=c")))))))

  (it "8-bit C1 transmission replaces the introducer and the string terminator"
    (let ((screen (profile-screen :default :c1-transmission :8bit)))
      (expect (equal (list (format nil "~C?64;1;4;6;7;8;9;21;22;28c" (code-char #x9B)))
                     (reply-to screen (esc "[c"))))
      (expect (equal (list (format nil "~C1$r1;5r~C" (code-char #x90) (code-char #x9C)))
                     (reply-to screen (esc "P$qr~C\\" #\Escape))))
      (let ((reply (first (reply-to screen (esc "]10;?~C\\" #\Escape)))))
        (expect (char= (code-char #x9D) (char reply 0)))
        (expect (string= "10;rgb:" (subseq reply 1 8)))
        (expect (char= (code-char #x9C) (char reply (1- (length reply)))))
        (expect (not (find #\Escape reply))))
      (setf (nerimux/terminal:screen-c1-transmission screen) :7bit)
      (expect (equal (list (esc "[0n")) (reply-to screen (esc "[5n"))))))

  (it "the VT52 identify reply has no C1 form"
    (let ((screen (profile-screen :default :c1-transmission :8bit)))
      (feed screen (esc "[?2l"))
      (expect (equal (list (esc "/Z")) (reply-to screen (esc "Z"))))))

  (it "DECRQSS marks validity in the profile's convention"
    (let ((dec (profile-screen :default))
          (inverted (profile-screen :default :decrqss-valid-flag 0)))
      (expect (equal (list (esc "P1$r1;5r~C\\" #\Escape)) (reply-to dec (esc "P$qr~C\\" #\Escape))))
      (expect (equal (list (esc "P0$r~C\\" #\Escape)) (reply-to dec (esc "P$qx~C\\" #\Escape))))
      (expect (equal (list (esc "P0$r1;5r~C\\" #\Escape))
                     (reply-to inverted (esc "P$qr~C\\" #\Escape))))
      (expect (equal (list (esc "P1$r~C\\" #\Escape))
                     (reply-to inverted (esc "P$qx~C\\" #\Escape))))
      (expect (equal (list (esc "P1+r5463~C\\" #\Escape))
                     (reply-to inverted (esc "P+q5463~C\\" #\Escape))))))

  (it "DECSCUSR 0 is reported as the profile says"
    (let ((as-sent (profile-screen :default :decscusr-default-report 0))
          (dec (profile-screen :default :decscusr-default-report 1)))
      (dolist (screen (list as-sent dec))
        (feed screen (esc "[0 q")))
      (expect (equal (list (esc "P1$r0 q~C\\" #\Escape))
                     (reply-to as-sent (esc "P$q q~C\\" #\Escape))))
      (expect (equal (list (esc "P1$r1 q~C\\" #\Escape))
                     (reply-to dec (esc "P$q q~C\\" #\Escape))))
      (feed dec (esc "[4 q"))
      (expect (equal (list (esc "P1$r4 q~C\\" #\Escape))
                     (reply-to dec (esc "P$q q~C\\" #\Escape))))))

  (it "window ops answer only when allowed"
    (let ((default (profile-screen :default))
          (none (profile-screen :default :allow-window-ops nil))
          (no-18 (profile-screen :default :disallowed-window-ops '(18))))
      (expect (equal (list (esc "[8;5;20t")) (reply-to default (esc "[18t"))))
      (expect (equal (list (esc "[9;5;20t")) (reply-to default (esc "[19t"))))
      (expect (null (reply-to none (esc "[18t"))))
      (expect (null (reply-to no-18 (esc "[18t"))))
      (expect (equal (list (esc "[9;5;20t")) (reply-to no-18 (esc "[19t"))))
      (expect (not (nerimux/terminal:window-op-allowed-p default 21)))
      (expect (nerimux/terminal:window-op-allowed-p no-18 21))))

  (it "an OSC 52 write reaches the clipboard queue only when allowed"
    (let ((allowed (profile-screen :default))
          (refused (profile-screen :default :allow-osc52-write nil)))
      (dolist (screen (list allowed refused))
        (finishes (feed screen (esc "]52;c;aGk=~C\\" #\Escape)))
        (feed screen "x")
        (expect (char= #\x (char-at screen 0 0))))
      (expect (equal (list (nerimux/terminal/parser:osc52-clipboard-sequence "hi"))
                     (nerimux/terminal:screen-clipboard-queue allowed)))
      (expect (null (nerimux/terminal:screen-clipboard-queue refused))))))

(defun decrqss-level (screen)
  (reply-to screen (esc "P$q\"p~C\\" #\Escape)))

(defun level-reply (setting)
  (list (esc "P1$r~A\"p~C\\" setting #\Escape)))

(describe "terminal-suite/conformance-level"

  (it "DECSCL soft-resets origin mode and margins without clearing or homing"
    (with-screen (s 80 24)
      (feed s "kept")
      (feed s (esc "[5;10r"))
      (feed s (esc "[?6h"))
      (feed s (esc "[64;1\"p"))
      (expect (string= "kept" (row-string s 0 :end 4)))
      (feed s (esc "[24;1H"))
      (expect (equal (list (esc "[24;1R")) (reply-to s (esc "[6n"))))
      (feed s (esc "[10;1H~C" #\Linefeed))
      (expect (equal (list (esc "[11;1R")) (reply-to s (esc "[6n"))))))

  (it "DECSCL performs a hard reset when the profile says so"
    (let ((s (profile-screen :default :decscl-reset :hard)))
      (feed s "gone")
      (feed s (esc "[62;1\"p"))
      (expect (row-blank-p s 0))
      (expect (equal (level-reply "62;1") (decrqss-level s)))))

  (it "DECSCL with an unsupported level changes nothing"
    (dolist (parameter '("69" "65" "60" "0" ""))
      (with-screen (s 80 24)
        (feed s (esc "[5;10r"))
        (feed s (esc "[?6h"))
        (feed s (esc "[~A;1\"p" parameter))
        (feed s (esc "[24;1H"))
        (expect (equal (list (esc "[6;1R")) (reply-to s (esc "[6n"))))
        (expect (equal (level-reply "64;1") (decrqss-level s))))))

  (it "a VT100 does not know DECSCL"
    (let ((s (profile-screen :vt100)))
      (feed s (esc "[4h"))
      (feed s (esc "[61\"p"))
      (expect (nerimux/terminal:screen-insert-mode s))))

  (it "DECRQSS reports the level and C1 transmission in force"
    (let ((s (profile-screen :vt520)))
      (expect (equal (level-reply "65;1") (decrqss-level s)))
      (dolist (level '("62;1" "63;1" "64;1" "65;1"))
        (feed s (esc "[~A\"p" level))
        (expect (equal (level-reply level) (decrqss-level s))))
      (feed s (esc "[61\"p"))
      (expect (null (decrqss-level s)))
      (feed s (esc "[63;0\"p"))
      (expect (equal (list (format nil "~C1$r63;0\"p~C" (code-char #x90) (code-char #x9C)))
                     (decrqss-level s)))))

  (it "DECSCL Pc selects the reply form"
    (dolist (row '(("62;1" nil) ("62;0" t) ("62;2" t) ("62" t) ("61;0" nil) ("61" nil)))
      (destructuring-bind (parameters eight-bit) row
        (with-screen (s 80 24)
          (feed s (esc "[~A\"p" parameters))
          (feed s (esc "[5;17H"))
          (expect (equal (list (if eight-bit
                                   (format nil "~C5;17R" (code-char #x9B))
                                   (esc "[5;17R")))
                         (reply-to s (esc "[6n"))))))))

  (it "S7C1T and S8C1T select the reply form from level 2"
    (with-screen (s 80 24)
      (feed s (esc " G"))
      (expect (equal (list (format nil "~C0n" (code-char #x9B))) (reply-to s (esc "[5n"))))
      (feed s (esc " F"))
      (expect (equal (list (esc "[0n")) (reply-to s (esc "[5n"))))
      (feed s (esc "[61\"p"))
      (feed s (esc " G"))
      (expect (equal (list (esc "[0n")) (reply-to s (esc "[5n"))))))

  (it "level 1 ignores DECSTR and DECRQM, and DA1 keeps the terminal-id"
    (with-screen (s 80 24)
      (feed s (esc "[61\"p"))
      (feed s (esc "[5;10r"))
      (feed s (esc "[?6h"))
      (feed s (esc "[!p"))
      (feed s (esc "[24;1H"))
      (expect (equal (list (esc "[6;1R")) (reply-to s (esc "[6n"))))
      (expect (null (reply-to s (esc "[?7$p"))))
      (expect (null (reply-to s (esc "[4$p"))))
      (expect (equal (list (esc "[?64;1;4;6;7;8;9;21;22;28c")) (reply-to s (esc "[c"))))
      (feed s (esc "[63;1\"p"))
      (expect (equal (list (esc "[?64;1;4;6;7;8;9;21;22;28c")) (reply-to s (esc "[c"))))
      (expect (equal (list (esc "[4;2$y")) (reply-to s (esc "[4$p"))))))

  (it "DECSTR turns autowrap off, or leaves it on as xterm does"
    (dolist (row '((:default "b" " ") (:xterm "a" "b")))
      (destructuring-bind (profile last-column next-row) row
        (let ((s (profile-screen profile)))
          (feed s (esc "[?7h"))
          (feed s (esc "[!p"))
          (feed s (esc "[2;999Hab"))
          (expect (string= last-column (string (char-at s 19 1))))
          (expect (string= next-row (string (char-at s 0 2))))))))

  (it "DECSTR keeps the tab stops, line sizes, LNM and reverse screen"
    (with-screen (s 80 24)
      (feed s (esc "[3g"))
      (feed s (esc "[1;5H"))
      (feed s (esc "H"))
      (feed s (esc "#6"))
      (feed s (esc "[20h"))
      (feed s (esc "[?5h"))
      (feed s (esc "[!p"))
      (feed s (format nil "~C~C" #\Return #\Tab))
      (expect (= 4 (screen-cursor-x s)))
      (expect (plusp (hash-table-count (nerimux/terminal/types:screen-line-sizes s))))
      (expect (nerimux/terminal/types:screen-newline-mode s))
      (expect (nerimux/terminal/types:screen-reverse-screen s))))

  (it "DECTID changes only what DA1 identifies"
    (let ((s (profile-screen :vt520)))
      (dolist (row '(("0" "[?1;2c") ("1" "[?1;0c") ("2" "[?6c") ("5" "[?62;1;6;7;8;9c")
                     ("7" "[?63;1;6;7;8;9c") ("9" "[?64;1;6;7;8;9;21;28c") ("10" "[?65;1;6;7;8;9;21;28c") ("99" "[?65;1;6;7;8;9;21;28c")))
        (destructuring-bind (parameter da1) row
          (feed s (esc "[~A,q" parameter))
          (expect (equal (list (esc da1)) (reply-to s (esc "[c"))))
          (expect (equal (list (esc "[>64;10;0c")) (reply-to s (esc "[>c"))))))
      (feed s (esc "[2,q"))
      (expect (= 5 (nerimux/terminal:screen-operating-level s)))
      (feed s (esc "c"))
      (expect (equal (list (esc "[?65;1;6;7;8;9;21;28c")) (reply-to s (esc "[c"))))))

  (it "DECTID 10 returns to the terminal's own ID, so DA1 and DECSCL agree"
    (let ((s (profile-screen :default)))
      (feed s (esc "[2,q"))
      (feed s (esc "[10,q"))
      (expect (equal (list (esc "[?64;1;4;6;7;8;9;21;22;28c")) (reply-to s (esc "[c"))))
      (feed s (esc "[64;1\"p"))
      (expect (= 4 (nerimux/terminal:screen-operating-level s)))))

  (it "DECTID is ignored below level 4"
    (let ((s (profile-screen :vt320)))
      (feed s (esc "[2,q"))
      (expect (equal (list (esc "[?63;1;6;7;8;9c")) (reply-to s (esc "[c")))))))
