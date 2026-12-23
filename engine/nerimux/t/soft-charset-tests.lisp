(in-package #:nerimux/test/terminal)

(defparameter *hollow-box* "0;1;0;4;1;1{ @~@@@@@~/NGGGGGN"
  "The DECDLD string of ttest's dec-vt220/rendering/decdld-loads-custom-glyph.")

(defun dcs (body)
  (format nil "~CP~A~C\\" #\Escape body #\Escape))

(defun glyph-at (screen x y)
  (nerimux/terminal/types:cell-glyph (screen-cell screen x y)))

(defun glyph-picture (glyph)
  "The rows of the dot matrix GLYPH as strings, or NIL without one."
  (when glyph
    (loop for row below (array-dimension glyph 0)
          collect (coerce (loop for column below (array-dimension glyph 1)
                                collect (if (= 1 (aref glyph row column)) #\# #\.))
                          'string))))

(defparameter *hollow-box-picture*
  '("#######." "#.....#." "#.....#." "#.....#." "#.....#."
    "#.....#." "#.....#." "#.....#." "#.....#." "#######."))

(describe "terminal-suite/decdld"
  (it "loads the character ttest downloads and shows it only through its own set"
    (with-screen (s 20 3)
      (feed s (dcs *hollow-box*))
      (feed s (format nil "!~A!!~A!" (esc "( @") (esc "(B")))
      (expect (string= "!!!!" (row-string s 0 :end 4)))
      (expect (null (glyph-at s 0 0)))
      (expect (equal *hollow-box-picture* (glyph-picture (glyph-at s 1 0))))
      (expect (eq (glyph-at s 1 0) (glyph-at s 2 0)))
      (expect (null (glyph-at s 3 0)))
      (check-cursor s 4 0)))

  (it "prints nothing of the string or of the two-character designator"
    (with-screen (s 20 3)
      (feed s (dcs *hollow-box*))
      (feed s (esc "( @"))
      (expect (row-blank-p s 0))
      (check-cursor s 0 0)))

  (it "designates the set as G1 to G3 as well"
    (with-screen (s 20 3)
      (feed s (dcs *hollow-box*))
      (feed s (format nil "~A~C!~C!" (esc ") @") (code-char 14) (code-char 15)))
      (feed s (format nil "~A~A!!" (esc "* @") (esc "N")))
      (feed s (format nil "~A~A!" (esc "+ @") (esc "o")))
      (expect (equal '(t nil t nil t)
                     (loop for x below 5 collect (and (glyph-at s x 0) t))))))

  (it "keeps sets with different designators apart"
    (with-screen (s 20 3)
      (feed s (dcs "0;1;0;4{ @~"))
      (feed s (dcs "0;1;0;4{ A?~"))
      (feed s (format nil "~A!~A!" (esc "( @") (esc "( A")))
      (expect (string= "#......." (first (glyph-picture (glyph-at s 0 0)))))
      (expect (string= ".#......" (first (glyph-picture (glyph-at s 1 0)))))))

  (it "erases the whole set or only what it loads as Pe says"
    (dolist (row '((0 nil) (1 t) (2 nil)))
      (destructuring-bind (erase kept) row
        (with-screen (s 20 3)
          (feed s (dcs "0;1;0;4{ @~;~~"))
          (feed s (esc "( @"))
          (feed s (dcs (format nil "0;1;~D;4{ @?~~" erase)))
          (feed s "!\"")
          (expect (string= ".#......" (first (glyph-picture (glyph-at s 0 0)))))
          (expect (eq kept (and (glyph-at s 1 0) t)))))))

  (it "does not change characters already on the screen"
    (with-screen (s 20 3)
      (feed s (dcs *hollow-box*))
      (feed s (format nil "~A!" (esc "( @")))
      (feed s (dcs "0;1;0;4{ @~"))
      (expect (equal *hollow-box-picture* (glyph-picture (glyph-at s 0 0))))))

  (it "shows a character missing from the set as an error and a Space as itself"
    (with-screen (s 20 3)
      (feed s (dcs *hollow-box*))
      (feed s (format nil "~AA !" (esc "( @")))
      (expect (char= nerimux/terminal/types:+error-character+ (char-at s 0 0)))
      (expect (char= #\Space (char-at s 1 0)))
      (expect (glyph-at s 2 0))))

  (it "reads the matrix size, the full-cell usage and a 96-character set"
    (labels ((dimensions (string select)
               (with-screen (s 20 3)
                 (feed s (dcs string))
                 (feed s (format nil "~A!" (esc select)))
                 (let ((glyph (glyph-at s 0 0))) (and glyph (array-dimensions glyph))))))
      (expect (equal '(10 6) (dimensions "0;1;0;2{ @~" "( @")))
      (expect (equal '(12 11) (dimensions "0;1;0;10;0;1;12{ @~" "( @")))
      (expect (equal '(16 10) (dimensions "0;1;0;10;0;2;16{ @~" "( @")))
      (expect (null (dimensions "{ @;~" "( @")))
      (expect (equal '(10 8) (dimensions "{ @~" "( @")))
      (with-screen (s 20 3)
        (feed s (dcs "0;1;0;4;0;1;10;1{ @~"))
        (feed s (format nil "~A~C!" (esc "- @") (code-char 14)))
        (expect (glyph-at s 0 0)))))

  (it "ignores a malformed string"
    (dolist (body '("0;1;0;1{ @~" "0;1;0;16{ @~" "0;1;0;4;0;0;17{ @~" "0;96{ @~"
                    "0;1;0;4{" "0;1;0;4{ " "0;1;0;4{    @~" "0;1 x{ @~"))
      (with-screen (s 20 3)
        (feed s (dcs body))
        (expect (zerop (hash-table-count (nerimux/terminal/types:screen-soft-charsets s))))
        (feed s "ok")
        (expect (string= "ok" (row-string s 0 :end 2))))))

  (it "is not honoured at level 1, survives DECSTR and is forgotten by RIS"
    (let ((s (profile-screen :vt100)))
      (feed s (dcs *hollow-box*))
      (expect (zerop (hash-table-count (nerimux/terminal/types:screen-soft-charsets s)))))
    (with-screen (s 20 3)
      (feed s (dcs *hollow-box*))
      (feed s (format nil "~A~A!" (esc "[!p") (esc "( @")))
      (expect (glyph-at s 0 0))
      (feed s (format nil "~A~A!" (esc "c") (esc "( @")))
      (expect (null (glyph-at s 0 0)))
      (expect (char= #\! (char-at s 0 0)))))

  (it "is drawn by DECFRA and removed by erasing and overwriting"
    (with-screen (s 20 3)
      (feed s (dcs *hollow-box*))
      (feed s (format nil "~A~A" (esc "( @") (esc "[33;1;1;1;3$x")))
      (expect (loop for x below 3 always (glyph-at s x 0)))
      (feed s (format nil "~A~AX~A" (esc "(B") (esc "[1;1H") (esc "[1;2;1;2${")))
      (expect (null (glyph-at s 0 0)))
      (expect (null (glyph-at s 1 0)))
      (expect (glyph-at s 2 0)))))

(describe "terminal-suite/decnrcm"
  (it "is reported as reset, set and reset again"
    (with-screen (s 20 3)
      (expect (equal (list (esc "[?42;2$y")) (reply-to s (esc "[?42$p"))))
      (expect (equal (list (esc "[?42;1$y"))
                     (reply-to s (format nil "~A~A" (esc "[?42h") (esc "[?42$p")))))
      (expect (equal (list (esc "[?42;2$y"))
                     (reply-to s (format nil "~A~A" (esc "[?42l") (esc "[?42$p")))))))

  (it "is reset by RIS and DECSTR and unknown below level 2"
    (dolist (reset '("c" "[!p"))
      (with-screen (s 20 3)
        (feed s (esc "[?42h"))
        (feed s (esc reset))
        (expect (not (nerimux/terminal/types:screen-national-charsets s)))))
    (let ((s (profile-screen :vt100)))
      (expect (equal (list (esc "[?42;0$y")) (reply-to s (esc "[?42$p"))))))

  (it "selects each national set while set"
    (dolist (row '(("4" "£¾ĳ½|^_`¨ƒ¼´") ("5" "#@ÄÖÅÜ_éäöåü") ("C" "#@ÄÖÅÜ_éäöåü")
                   ("R" "£à°ç§^_`éùè¨") ("Q" "#àâçêî_ôéùèû") ("K" "#§ÄÖÜ^_`äöüß")
                   ("Y" "£§°çé^_ùàòèì") ("E" "#ÄÆØÅÜ_äæøåü") ("%6" "#@ÃÇÕ^_`ãçõ~")
                   ("Z" "£§¡Ñ¿^_`°ñç~") ("H" "#ÉÄÖÅÜ_éäöåü") ("=" "ùàéçêîèôäöüû")
                   ("A" "£@[\\]^_`{|}~")))
      (destructuring-bind (designator expected) row
        (with-screen (s 20 3)
          (feed s (format nil "~A~A#@[\\]^_`{|}~~" (esc "[?42h") (esc "(~A" designator)))
          (expect (string= expected (row-string s 0 :end 12)))))))

  (it "makes SCS ignore the national sets, but not the British one, while reset"
    (with-screen (s 20 3)
      (feed s (format nil "~A[" (esc "(K")))
      (feed s (format nil "~Aq~Aq" (esc "(0") (esc "(K")))
      (feed s (format nil "~A#" (esc "(A")))
      (expect (string= "[──£" (row-string s 0 :end 4)))))

  (it "leaves text ASCII through a national set selected before it was reset"
    (with-screen (s 20 3)
      (feed s (format nil "~A~A[~A[~A[" (esc "[?42h") (esc "(K") (esc "[?42l") (esc "[?42h")))
      (expect (string= "Ä[Ä" (row-string s 0 :end 3))))))

(describe "terminal-suite/decscusr-report"
  (it "reports the blinking block after DECSCUSR 0 or no parameter, as ttest asks"
    (dolist (parameter '("0" ""))
      (with-screen (s 20 3)
        (feed s (esc "[4 q"))
        (expect (equal (list (dcs "1$r1 q"))
                       (reply-to s (format nil "~A~A" (esc "[~A q" parameter) (dcs "$q q"))))))))

  (it "returns to the blinking block on RIS"
    (with-screen (s 20 3)
      (feed s (esc "[4 q"))
      (expect (equal (list (dcs "1$r1 q"))
                     (reply-to s (format nil "~A~A" (esc "c") (dcs "$q q"))))))))
