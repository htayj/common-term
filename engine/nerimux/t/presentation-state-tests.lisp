(in-package #:nerimux/test/terminal)

(defun dcs-string (fmt &rest args)
  (format nil "~CP~?~C\\" #\Escape fmt args #\Escape))

(defun page-screen (&optional (profile :default))
  (nerimux/terminal/types:make-screen 80 24 :profile (nerimux/terminal:make-profile profile)))

(defun cursor-state (screen)
  "The fields of the DECCIR SCREEN sends."
  (let* ((reply (first (reply-to screen (csi "1" "$w"))))
         (data (subseq reply (length (esc "P1$u")) (- (length reply) 2))))
    (expect (equal (dcs-string "1$u~A" data) reply))
    (lispterm.engine.compat:split-string data :separator #\;)))

(defun cursor-state-field (screen name)
  (nth (position name '(:row :column :page :rendition :protection :flags :gl :gr :sizes :sets))
       (cursor-state screen)))

(defun tab-stops-reply (stops)
  (list (dcs-string "2$u~A" stops)))

(describe "terminal-suite/deccir"

  (it "reports the reset state"
    (expect (equal (list (dcs-string "1$u1;1;1;@;@;@;0;2;@;BBBB"))
                   (reply-to (page-screen) (csi "1" "$w")))))

  (it "reports the position, whatever the origin mode and margins"
    (let ((s (page-screen)))
      (feed s (csi "5;10" "H"))
      (expect (equal '("5" "10" "1") (subseq (cursor-state s) 0 3)))
      (feed s (csi "999;999" "H"))
      (expect (equal '("24" "80" "1") (subseq (cursor-state s) 0 3)))
      (feed s (csi "?69" "h"))
      (feed s (csi "10;20" "s"))
      (feed s (csi "5;12" "r"))
      (feed s (csi "?6" "h"))
      (feed s (csi "2;3" "H"))
      (expect (equal (list (csi "2;3" "R")) (reply-to s (csi "6" "n"))))
      (expect (equal '("6" "12" "1") (subseq (cursor-state s) 0 3)))
      (expect (equal "A" (cursor-state-field s :flags)))))

  (it "reports the rendition"
    (let ((s (page-screen)))
      (loop for (sgr expected) in '(("1;4" "C") ("0;5;7" "L") ("0;21" "B") ("0;3;8;31" "@") ("0" "@"))
            do (feed s (csi sgr "m"))
               (expect (equal expected (cursor-state-field s :rendition))))))

  (it "reports the protection attribute in force"
    (let ((s (page-screen)))
      (loop for (parameter expected) in '(("1" "A") ("0" "@") ("1" "A") ("2" "@"))
            do (feed s (csi parameter "\"q"))
               (expect (equal expected (cursor-state-field s :protection))))))

  (it "reports a pending wrap at the edge of the page and at the right margin"
    (let ((s (page-screen)))
      (feed s (csi "3;999" "H"))
      (expect (equal "@" (cursor-state-field s :flags)))
      (feed s "x")
      (expect (equal '("3" "80") (subseq (cursor-state s) 0 2)))
      (expect (equal "H" (cursor-state-field s :flags)))
      (feed s (csi "3;1" "H"))
      (expect (equal "@" (cursor-state-field s :flags)))
      (feed s (csi "?69" "h"))
      (feed s (csi "10;20" "s"))
      (feed s (csi "3;20" "H"))
      (feed s "x")
      (expect (equal '("3" "20") (subseq (cursor-state s) 0 2)))
      (expect (equal "H" (cursor-state-field s :flags)))))

  (it "reports a single shift until a character uses it"
    (let ((s (page-screen)))
      (loop for (shift expected) in '(("N" "B") ("O" "D"))
            do (feed s (esc shift))
               (expect (equal expected (cursor-state-field s :flags)))
               (feed s "A")
               (expect (equal "@" (cursor-state-field s :flags))))))

  (it "reports the character sets designated and invoked"
    (let ((s (page-screen)))
      (feed s (esc ")0"))
      (feed s (string (code-char 14)))
      (expect (equal '("1" "2" "@" "B0BB") (subseq (cursor-state s) 6)))
      (feed s (string (code-char 15)))
      (expect (equal "0" (cursor-state-field s :gl)))
      (feed s (esc "(A"))
      (feed s (csi "?42" "h"))
      (feed s (esc "*K"))
      (feed s (esc "+%6"))
      (feed s (esc "o"))
      (expect (equal '("3" "2" "@" "A0K%6") (subseq (cursor-state s) 6)))))

  (it "reports the size and designator of a downloaded set"
    (let ((s (page-screen)))
      (feed s (dcs-string "0;0;1;8;0;0;10;1{ @~~"))
      (feed s (esc "- @"))
      (expect (equal '("B" "B @BB") (subseq (cursor-state s) 8)))))

  (it "every national set reports a designator that selects it again"
    (loop for (name) in nerimux/terminal/actions::*national-charsets*
          for s = (page-screen)
          do (setf (nerimux/terminal/types:screen-national-charsets s) t
                   (nerimux/terminal/types:screen-g1-charset s) name)
             (let ((before (cursor-state s)))
               (feed s (dcs-string "1$t~{~A~^;~}" before))
               (expect (equal before (cursor-state s)))))))

(describe "terminal-suite/dectabsr"

  (it "lists the stops, the default ones and none"
    (let ((s (page-screen)))
      (expect (equal (tab-stops-reply "9/17/25/33/41/49/57/65/73") (reply-to s (csi "2" "$w"))))
      (feed s (csi "3" "g"))
      (expect (equal (tab-stops-reply "") (reply-to s (csi "2" "$w"))))
      (dolist (column '(12 5 30))
        (feed s (csi (format nil "1;~D" column) "H"))
        (feed s (esc "H")))
      (expect (equal (tab-stops-reply "5/12/30") (reply-to s (csi "2" "$w"))))))

  (it "a request for no known report is not answered, nor any below level 3"
    (let ((s (page-screen)))
      (dolist (parameter '("" "0" "3"))
        (expect (null (reply-to s (csi parameter "$w")))))
      (dolist (level '("61" "62;1"))
        (feed s (csi level "\"p"))
        (dolist (parameter '("1" "2"))
          (expect (null (reply-to s (csi parameter "$w")))))))))

(describe "terminal-suite/decrsps"

  (it "restores the tab stops"
    (let ((s (page-screen)))
      (feed s (csi "3" "g"))
      (feed s (dcs-string "2$t5/12/30"))
      (feed s (csi "3;1" "H"))
      (dolist (column '(5 12 30 80))
        (feed s (string #\Tab))
        (check-cursor s (1- column) 2))
      (expect (equal (tab-stops-reply "5/12/30") (reply-to s (csi "2" "$w"))))))

  (it "keeps the tab stops before an invalid one and leaves out columns off the page"
    (loop for (data expected) in '(("30/5/5" "5/30") ("5/0/81/999/12" "5/12") ("5/x/12" "5")
                                   ("5//12" "5") ("" ""))
          for s = (page-screen)
          do (feed s (dcs-string "2$t~A" data))
             (expect (equal (tab-stops-reply expected) (reply-to s (csi "2" "$w"))))))

  (it "restores a whole cursor report after everything it holds has changed"
    (let ((s (page-screen)))
      (feed s (csi "?69" "h"))
      (feed s (csi "10;20" "s"))
      (feed s (csi "5;12" "r"))
      (feed s (csi "?6" "h"))
      (feed s (csi "1;5;7" "m"))
      (feed s (csi "1" "\"q"))
      (feed s (esc ")0"))
      (feed s (string (code-char 14)))
      (feed s (csi "2;999" "H"))
      (feed s "x")
      (let ((before (cursor-state s)))
        (expect (equal '("6" "20" "1" "M" "A" "I" "1" "2" "@" "B0BB") before))
        (feed s (csi "?6" "l"))
        (feed s (csi "0" "m"))
        (feed s (csi "0" "\"q"))
        (feed s (esc ")B"))
        (feed s (string (code-char 15)))
        (feed s (dcs-string "1$t~{~A~^;~}" before))
        (expect (equal before (cursor-state s)))
        (feed s "q")
        (check-cursor s 10 6)
        (expect (char= (code-char #x2500) (char-at s 9 6))))))

  (it "leaves colour and the renditions DECCIR has no bit for alone"
    (let ((s (page-screen)))
      (feed s (csi "3;4;31" "m"))
      (feed s (dcs-string "1$t2;2;1;A;@;@;0;2;@;BBBB"))
      (expect (equal (list (dcs-string "1$r0;1;3;31m")) (reply-to s (dcs-string "$qm"))))))

  (it "stops at the first invalid field"
    (loop for (data expected) in '(("25;7;1;A;@;@;0;2;@;BBBB" ("4" "4" "1" "@"))
                                   ("7;81;1;A;@;@;0;2;@;BBBB" ("7" "4" "1" "@"))
                                   ("7;8;2;A;@;@;0;2;@;BBBB" ("7" "8" "1" "@"))
                                   ("7;8;1;Z;A;@;0;2;@;BBBB" ("7" "8" "1" "@" "@"))
                                   ("7;8;1;A;B;A;0;2;@;BBBB" ("7" "8" "1" "A" "@" "@"))
                                   ("7;8;1;A;A;A;4;2;@;0BBB" ("7" "8" "1" "A" "A" "A" "0" "2" "@" "BBBB"))
                                   ("7;8" ("7" "8" "1" "@"))
                                   ("" ("4" "4" "1" "@")))
          for s = (page-screen)
          do (feed s (csi "4;4" "H"))
             (feed s (dcs-string "1$t~A" data))
             (expect (equal expected (subseq (cursor-state s) 0 (length expected))))))

  (it "is ignored for an unknown format and below level 3"
    (let ((s (page-screen)))
      (feed s (dcs-string "0$t5"))
      (feed s (dcs-string "3$t5"))
      (feed s (csi "62;1" "\"p"))
      (feed s (dcs-string "2$t5"))
      (feed s (csi "64;1" "\"p"))
      (expect (equal (tab-stops-reply "9/17/25/33/41/49/57/65/73") (reply-to s (csi "2" "$w")))))))

(describe "terminal-suite/decrqupss"

  (it "names DEC Supplemental until DECAUPSS assigns Latin-1, and again after RIS"
    (let ((s (page-screen)))
      (flet ((expect-set (reply)
               (expect (equal (list (dcs-string reply)) (reply-to s (csi "" "&u"))))))
        (expect-set "0!u%5")
        (feed s (dcs-string "1!uA"))
        (expect-set "1!uA")
        (dolist (invalid '("0!uA" "1!u%5" "0!uB" "0!u"))
          (feed s (dcs-string invalid)))
        (expect-set "1!uA")
        (feed s (dcs-string "0!u%5"))
        (expect-set "0!u%5")
        (feed s (dcs-string "1!uA"))
        (feed s (esc "c"))
        (expect-set "0!u%5"))))

  (it "is not answered below level 3"
    (let ((s (page-screen)))
      (feed s (csi "62;1" "\"p"))
      (expect (null (reply-to s (csi "" "&u")))))))
