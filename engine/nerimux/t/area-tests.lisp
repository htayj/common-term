(in-package #:nerimux/test/terminal)

(defun protected-at-p (screen x y)
  (logtest nerimux/terminal/types:+mark-protected+ (cell-marks (cell-at screen x y))))

(defun checksum-reply (id value)
  (format nil "~CP~D!~~~A~C\\" #\Escape id value #\Escape))

(defun form-screen (&rest profile)
  "Three rows: zz, then ab, the protected CD and ef, then gh."
  (let ((screen (apply #'profile-screen (or profile '(:default)))))
    (feed screen (esc "[1;1Hzz"))
    (feed screen (esc "[2;1Hab"))
    (feed screen (csi "1" "\"qCD"))
    (feed screen (csi "0" "\"qef"))
    (feed screen (esc "[3;1Hgh"))))

(defun rows-text (screen)
  (loop for row below 3 collect (string-right-trim " " (row-string screen row))))

(describe "terminal-suite/protection"

  (it "DECSED erases around protected characters in each direction"
    (loop for (position parameter expected)
            in '(("2;2" "?" ("zz" "a CD" ""))
                 ("2;5" "?1" ("" "  CD f" "gh"))
                 ("1;1" "?2" ("" "  CD" ""))
                 ("1;1" "?3" ("zz" "abCDef" "gh")))
          for screen = (form-screen)
          do (feed screen (csi position "H"))
             (feed screen (csi parameter "J"))
             (expect (equal expected (rows-text screen)))
             (expect (protected-at-p screen 2 1))))

  (it "DECSEL erases around protected characters of the cursor row only"
    (loop for (position parameter expected)
            in '(("2;2" "?" ("zz" "a CD" "gh"))
                 ("2;5" "?1" ("zz" "  CD f" "gh"))
                 ("2;4" "?2" ("zz" "  CD" "gh")))
          for screen = (form-screen)
          do (feed screen (csi position "H"))
             (feed screen (csi parameter "K"))
             (expect (equal expected (rows-text screen)))))

  (it "ED, EL, ECH and DECERA ignore DECSCA"
    (loop for sequence in (list (csi "2" "J") (csi "2" "K") (csi "9" "X") (csi "2;1;2;9" "$z"))
          for screen = (form-screen)
          do (feed screen (csi "2;1" "H"))
             (feed screen sequence)
             (expect (row-blank-p screen 1))))

  (it "a selective ED adds nothing to the scrollback"
    (let ((screen (form-screen)))
      (setf (nerimux/terminal/profile:profile-setting (nerimux/terminal:screen-profile screen)
                                                      :erase-display-saves-screen) t)
      (feed screen (csi "?2" "J"))
      (expect (null (nerimux/terminal/types:screen-scrollback screen)))))

  (it "a protected wide character keeps both halves, an unprotected one loses both"
    (let ((screen (profile-screen :default)))
      (feed screen (csi "1" "\"q"))
      (utf8-feed screen "中")
      (feed screen (csi "0" "\"q"))
      (utf8-feed screen "中")
      (feed screen (csi "?2" "K"))
      (expect (equal '(2 0 1 1) (loop for x below 4 collect (cell-width (cell-at screen x 0)))))
      (feed screen (csi "1;2" "H"))
      (feed screen (csi "?" "K"))
      (expect (char= #\中 (char-at screen 0 0)))))

  (it "DECSC saves the protection state and DECRC restores it"
    (let ((screen (profile-screen :default)))
      (loop for (saved current) in '(("1" "0") ("0" "1"))
            do (feed screen (csi saved "\"q"))
               (feed screen (esc "7"))
               (feed screen (csi current "\"q"))
               (feed screen (esc "8"))
               (feed screen "a")
               (expect (eq (string= saved "1") (protected-at-p screen 0 0)))
               (feed screen (csi "1" "H")))))

  (it "DECSTR and RIS stop protecting but DECSTR leaves protected cells so"
    (let ((screen (form-screen)))
      (dolist (reset (list (csi "" "!p") (esc "c")))
        (feed screen (csi "1" "\"q"))
        (expect (nerimux/terminal:screen-protected-p screen))
        (feed screen reset)
        (expect (not (nerimux/terminal:screen-protected-p screen)))
        (when (search "!p" reset)
          (expect (protected-at-p screen 2 1))))))

  (it "SGR 0 does not end protection"
    (let ((screen (profile-screen :default)))
      (feed screen (csi "1" "\"q"))
      (feed screen (csi "0" "mA"))
      (expect (protected-at-p screen 0 0))))

  (it "DECRQSS reports DECSCA"
    (let ((screen (profile-screen :default)) (request (esc "P$q\"q~C\\" #\Escape)))
      (expect (equal (list (esc "P1$r0\"q~C\\" #\Escape)) (reply-to screen request)))
      (feed screen (csi "1" "\"q"))
      (expect (equal (list (esc "P1$r1\"q~C\\" #\Escape)) (reply-to screen request)))
      (feed screen (csi "2" "\"q"))
      (expect (equal (list (esc "P1$r0\"q~C\\" #\Escape)) (reply-to screen request)))))

  (it "level 1 ignores DECSCA and the selective erases"
    (let ((screen (profile-screen :vt100)))
      (feed screen (csi "1" "\"qAB"))
      (feed screen (csi "?2" "J"))
      (expect (not (protected-at-p screen 0 0)))
      (expect (char= #\A (char-at screen 0 0)))))

  (it "SPA guards text from the ordinary erases unless the profile is a DEC terminal"
    (loop for (profile kept) in '((:default t) (:vt420 nil))
          for screen = (profile-screen profile)
          do (feed screen (esc "VAB~CWCD" #\Escape))
             (feed screen (csi "2" "K"))
             (expect (char= (if kept #\A #\Space) (char-at screen 0 0)))
             (expect (char= #\Space (char-at screen 2 0)))))

  (it "the profile decides whether DECSED keeps the rendition"
    (loop for (profile attributes) in `((:default 0)
                                        (:vt420 ,nerimux/terminal/types:+attr-underline+))
          for screen = (profile-screen profile)
          do (feed screen (csi "4" "mA"))
             (feed screen (csi "?2" "J"))
             (expect (char= #\Space (char-at screen 0 0)))
             (expect (= attributes (attrs-at screen 0 0))))))

(defun attribute-row (screen y attribute)
  "Row Y as a string with # where ATTRIBUTE is set."
  (string-right-trim
   "." (coerce (loop for x below (screen-width screen)
                     collect (if (logtest attribute (attrs-at screen x y)) #\# #\.))
               'string)))

(describe "terminal-suite/areas"

  (it "DECSERA spares protected cells, keeps renditions and ignores SPA"
    (let ((screen (profile-screen :default)))
      (feed screen (csi "4" "mAA"))
      (feed screen (csi "1" "\"qPP"))
      (feed screen (csi "0" "\"q"))
      (feed screen (esc "VGG~CWBB" #\Escape))
      (feed screen (csi "1;1;1;20" "${"))
      (expect (string= "  PP" (string-right-trim " " (row-string screen 0))))
      (expect (string= "########"
                       (attribute-row screen 0 nerimux/terminal/types:+attr-underline+)))))

  (it "DECCARA applies its parameters in order and leaves the pen and text alone"
    (let ((screen (profile-screen :default)))
      (feed screen (csi "1;4" "mABCDE"))
      (feed screen (csi "0" "m"))
      (feed screen (csi "1;2;1;4;0;7" "$r"))
      (expect (string= "ABCDE" (string-right-trim " " (row-string screen 0))))
      (expect (string= ".###" (attribute-row screen 0 nerimux/terminal/types:+attr-reverse+)))
      (expect (string= "#...#" (attribute-row screen 0 nerimux/terminal/types:+attr-bold+)))
      (expect (= 0 (nerimux/terminal/types:screen-cur-attrs screen)))
      (feed screen (csi "1;1;1;5;24" "$r"))
      (expect (string= "" (attribute-row screen 0 nerimux/terminal/types:+attr-underline+)))
      (feed screen (csi "1;1;1;5" "$r"))
      (expect (string= "" (attribute-row screen 0 nerimux/terminal/types:+attr-bold+)))))

  (it "DECRARA reverses the named attributes, a double underline included"
    (let ((screen (profile-screen :default)))
      (feed screen (csi "1" "mAB"))
      (feed screen (csi "0;21" "mCD"))
      (feed screen (csi "1;1;1;4;1;4" "$t"))
      (expect (string= "..##" (attribute-row screen 0 nerimux/terminal/types:+attr-bold+)))
      (expect (string= "##" (attribute-row screen 0 nerimux/terminal/types:+attr-underline+)))
      (expect (= 0 (cell-attrs2 (cell-at screen 2 0))))))

  (it "DECSACE chooses between a stream, which skips unoccupied cells, and a rectangle"
    (loop for (extent . expected) in '(("0" "...#######" "" "######")
                                       ("1" "...#######" "" "######")
                                       ("2" "...###" "...###" "...###"))
          for screen = (profile-screen :default)
          do (feed screen (csi "1;1" "HABCDEFGHIJ"))
             (feed screen (csi "3;1" "HABCDEFGHIJ"))
             (feed screen (csi extent "*x"))
             (feed screen (csi "1;4;3;6;1" "$r"))
             (expect (equal expected
                            (loop for row below 3
                                  collect (attribute-row screen row
                                                         nerimux/terminal/types:+attr-bold+))))))

  (it "an attribute change treats a wide character as a unit"
    (let ((screen (profile-screen :default)))
      (utf8-feed screen "中")
      (feed screen (csi "1;2;1;2;7" "$r"))
      (expect (string= "##" (attribute-row screen 0 nerimux/terminal/types:+attr-reverse+)))
      (expect (= 2 (cell-width (cell-at screen 0 0))))))

  (it "rectangles count lines from the top margin in origin mode"
    (let ((screen (profile-screen :default)))
      (feed screen (csi "2;4" "r"))
      (feed screen (csi "?6" "h"))
      (feed screen (csi "42;1;1;1;3" "$x"))
      (expect (row-blank-p screen 0))
      (expect (string= "***" (row-string screen 1 :end 3)))
      (feed screen (csi "1;1;1;3;1;3;1;1" "$v"))
      (expect (string= "***" (row-string screen 3 :end 3)))
      (feed screen (csi "1;1;1;3;7" "$r"))
      (expect (string= "###" (attribute-row screen 1 nerimux/terminal/types:+attr-reverse+)))
      (feed screen (csi "1;1;1;2" "$z"))
      (expect (string= "  *" (row-string screen 1 :end 3)))))

  (it "DECFRA maps its character through the character set and ignores controls"
    (let ((screen (profile-screen :default)))
      (feed screen (csi "127;1;1;1;3" "$x"))
      (feed screen (csi "7;1;1;1;3" "$x"))
      (expect (row-blank-p screen 0))
      (feed screen (esc "(0"))
      (feed screen (csi "113;1;1;1;3" "$x"))
      (expect (string= "───" (row-string screen 0 :end 3)))))

  (it "DECCRA blanks the half of a wide character its source cuts off"
    (let ((screen (profile-screen :default)))
      (utf8-feed screen "中中")
      (feed screen (csi "1;2;1;3;1;2;1;1" "$v"))
      (expect (equal '(1 1) (loop for x below 2 collect (cell-width (cell-at screen x 1)))))))

  (it "level 3 ignores the rectangle operations and DECRQCRA"
    (let ((screen (profile-screen :vt320)))
      (feed screen "AB")
      (dolist (sequence (list (csi "1;1;1;2" "$z") (csi "1;1;1;2" "${") (csi "42;1;1;1;2" "$x")
                              (csi "1;1;1;2;1" "$r") (csi "1;1;1;2;1" "$t")))
        (feed screen sequence))
      (expect (string= "AB" (row-string screen 0 :end 2)))
      (expect (string= "" (attribute-row screen 0 nerimux/terminal/types:+attr-bold+)))
      (expect (null (reply-to screen (csi "1;1;1;1;1;1" "*y")))))))

(describe "terminal-suite/checksum"

  (it "DECRQCRA sums characters and attributes and negates the total"
    (loop for (text value) in `(("A" "FFBF")
                                (,(csi "0" "\"q") "0000")
                                (" " "FFE0")
                                (,(csi "7" "mA") "FF9F")
                                (,(csi "4" "mA") "FFAF")
                                (,(csi "1" "mA") "FF3F")
                                (,(csi "5" "mA") "FF7F")
                                (,(csi "8" "mA") "FFB7")
                                (,(csi "1" "\"qA") "FFBB")
                                (,(esc "(0q") "FF8F"))
          for screen = (profile-screen :default)
          do (feed screen text)
             (expect (equal (list (checksum-reply 7 value))
                            (reply-to screen (csi "7;1;1;1;1;1" "*y"))))))

  (it "DECRQCRA without a rectangle covers the page"
    (let ((screen (profile-screen :default)))
      (feed screen (csi "5;20" "HA"))
      (expect (equal (list (checksum-reply 3 "FFBF")) (reply-to screen (csi "3" "*y"))))))

  (it "XTCHECKSUM selects each variant of the recipe"
    (loop for (extension value) in '((0 "FF3E") (1 "00C2") (3 "00B2") (5 "00E2")
                                     (7 "00D2") (9 "00C2") (17 "2551") (19 "2541"))
          for screen = (profile-screen :default)
          do (feed screen (csi "4" "mA"))
             (feed screen (csi "0" "m"))
             (feed screen (csi "1;3" "H"))
             (feed screen (esc "(0q"))
             (feed screen (csi (princ-to-string extension) "#y"))
             (expect (equal (list (checksum-reply 1 value))
                            (reply-to screen (csi "1;1;1;1;1;3" "*y"))))))

  (it "combining characters count only with whole characters"
    (let ((screen (profile-screen :default)))
      (utf8-feed screen (coerce '(#\e #\COMBINING_ACUTE_ACCENT) 'string))
      (feed screen (csi "1" "#y"))
      (expect (equal (list (checksum-reply 1 "0065")) (reply-to screen (csi "1;1;1;1;1;1" "*y"))))
      (feed screen (csi "17" "#y"))
      (expect (equal (list (checksum-reply 1 "0366")) (reply-to screen (csi "1;1;1;1;1;1" "*y"))))))

  (it "DECSTR and RIS restore the profile's recipe"
    (let ((screen (profile-screen :default :checksum-extension 1)))
      (dolist (reset (list (csi "" "!p") (esc "c")))
        (feed screen (csi "0" "#y"))
        (feed screen reset)
        (feed screen (csi "1;1" "HA"))
        (expect (equal (list (checksum-reply 1 "0041"))
                       (reply-to screen (csi "1;1;1;1;1;1" "*y")))))))

  (it "the profile can refuse checksums"
    (let ((screen (profile-screen :default :allow-checksum-report nil)))
      (expect (null (reply-to screen (csi "1;1;1;1;1;1" "*y"))))))

  (it "xterm and DEC read the page and an impossible rectangle differently"
    (loop for (profile page-zero impossible) in '((:default "FFBF" ("0000")) (:vt420 "FF7D" ()))
          for screen = (profile-screen profile)
          do (feed screen "AB")
             (expect (equal (list (checksum-reply 1 page-zero))
                            (reply-to screen (csi "1;0;1;1;1;1" "*y"))))
             (expect (equal (mapcar (lambda (value) (checksum-reply 2 value)) impossible)
                            (reply-to screen (csi "2;1;3;1;2;1" "*y")))))))

(defun reported-cell (screen row column)
  "The value DECRQCRA reports for the cell at the 1-based ROW and COLUMN, made
   positive: its code, plus 4 when it is protected."
  (let ((reply (first (reply-to screen (csi (format nil "1;1;~D;~D;~D;~D" row column row column)
                                            "*y")))))
    (ldb (byte 16 0) (- (parse-integer reply :start 5 :end 9 :radix 16)))))

(defun expected-cell-value (text)
  (if (consp text) (+ 4 (char-code (first text))) (char-code text)))

(defun replay (sequences expected)
  "Feed SEQUENCES to an 80 by 24 screen and check each (ROW COLUMN TEXT) of
   EXPECTED, where TEXT is a character, a list of one protected character, or NIL
   for a position left empty."
  (let ((screen (make-screen 80 24)))
    (dolist (sequence sequences)
      (feed screen (substitute #\Escape #\^ sequence)))
    (loop for (row column text) in expected
          do (expect (= (if text (expected-cell-value text) 0)
                        (reported-cell screen row column))))
    screen))

(describe "terminal-suite/protection-conformance"

  (it "replays dec-vt220/erase/decsed-skips-protected-cells"
    (let ((form '("^[2;1Hzz" "^[3;1Hab" "^[1\"q" "CD" "^[0\"q" "ef" "^[4;1Hgh")))
      (replay (append form '("^[3;2H" "^[?J"))
              '((2 1 #\z) (2 2 #\z) (3 1 #\a) (3 2 nil) (3 3 (#\C)) (3 4 (#\D))
                (3 5 nil) (3 6 nil) (4 1 nil) (4 2 nil)))
      (replay (append form '("^[3;5H" "^[?1J"))
              '((2 1 nil) (2 2 nil) (3 1 nil) (3 2 nil) (3 3 (#\C)) (3 4 (#\D))
                (3 5 nil) (3 6 #\f) (4 1 #\g) (4 2 #\h)))
      (replay '("^[2;1Hzz" "^[3;1Hab" "^[2\"q" "cd" "^[1\"q" "EF" "^[0\"q" "^[4;1Hgh" "^[?2J")
              '((2 1 nil) (3 1 nil) (3 4 nil) (3 5 (#\E)) (3 6 (#\F)) (4 1 nil)))))

  (it "replays dec-vt220/erase/decsel-skips-protected-cells"
    (replay '("^[3;1Hab" "^[1\"q" "CD" "^[0\"q" "ef" "^[4;1Hgh" "^[3;2H" "^[?K")
            '((3 1 #\a) (3 2 nil) (3 3 (#\C)) (3 4 (#\D)) (3 5 nil) (3 6 nil)
              (4 1 #\g) (4 2 #\h)))
    (replay '("^[3;1Hab" "^[1\"q" "CD" "^[0\"q" "ef" "^[3;5H" "^[?1K")
            '((3 1 nil) (3 2 nil) (3 3 (#\C)) (3 4 (#\D)) (3 5 nil) (3 6 #\f)))
    (replay '("^[2;1Hzz" "^[3;1Hab" "^[1\"q" "CD" "^[2\"q" "ef" "^[3;4H" "^[?2K")
            '((2 1 #\z) (2 2 #\z) (3 1 nil) (3 2 nil) (3 3 (#\C)) (3 4 (#\D))
              (3 5 nil) (3 6 nil))))

  (it "replays dec-vt220/erase/decsc-saves-protection-state"
    (replay '("^[3;1H" "^[1\"q" "^7" "^[0\"q" "^[10;1H" "^8" "abc" "^[0\"q" "^[3;1H" "^[?2K")
            '((3 1 (#\a)) (3 3 (#\c)) (3 4 nil)))
    (replay '("^[3;1H" "^[0\"q" "^7" "^[1\"q" "^[10;1H" "^8" "abc" "^[0\"q" "^[3;1H" "^[?2K")
            '((3 1 nil) (3 2 nil) (3 3 nil))))

  (it "replays dec-vt420/rectangles/decsera-skips-protected-cells"
    (let ((screen (replay '("^[0\"q" "^[5;10H" "AAAAA" "^[1\"q" "PPPPP" "^[0\"q" "AAAAA"
                            "^[20;1H" "^[5;10;5;24${")
                          (loop for column from 10 to 24
                                collect (list 5 column (if (<= 15 column 19)
                                                           '(#\P)
                                                           #\Space))))))
      (check-cursor screen 0 19))))
