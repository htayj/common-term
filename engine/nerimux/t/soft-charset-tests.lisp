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

;;; The expected values are transcribed from the sources each row names, not from
;;; *NATIONAL-CHARSETS*: xterm 411, charsets.h, and the DEC manual that agrees with it.
;;; For Dutch the DEC manuals differ: 7/12 to 7/14 are f £ ¼ in the VT220 manual and
;;; f ¼ ' in the VT320 one, which also has ÿ at 5/11.  Those four follow xterm.
(defparameter *national-replacements*
  '(("map_NRCS_Dutch; VT220 manual table 2-6 except 7/12 to 7/14" ("4") 2
     ((#x23 #x00A3) (#x40 #x00BE) (#x5B #x0133) (#x5C #x00BD) (#x5D #x007C)
      (#x7B #x00A8) (#x7C #x0192) (#x7D #x00BC) (#x7E #x00B4)))
    ("map_NRCS_Finnish; VT220 manual table 2-7" ("5" "C") 2
     ((#x5B #x00C4) (#x5C #x00D6) (#x5D #x00C5) (#x5E #x00DC) (#x60 #x00E9)
      (#x7B #x00E4) (#x7C #x00F6) (#x7D #x00E5) (#x7E #x00FC)))
    ("map_NRCS_French; VT220 manual table 2-8" ("R" "f") 2
     ((#x23 #x00A3) (#x40 #x00E0) (#x5B #x00B0) (#x5C #x00E7) (#x5D #x00A7)
      (#x7B #x00E9) (#x7C #x00F9) (#x7D #x00E8) (#x7E #x00A8)))
    ("map_NRCS_French_Canadian; VT220 manual table 2-9" ("Q") 2
     ((#x40 #x00E0) (#x5B #x00E2) (#x5C #x00E7) (#x5D #x00EA) (#x5E #x00EE)
      (#x60 #x00F4) (#x7B #x00E9) (#x7C #x00F9) (#x7D #x00E8) (#x7E #x00FB)))
    ("map_NRCS_German; VT220 manual table 2-10" ("K") 2
     ((#x40 #x00A7) (#x5B #x00C4) (#x5C #x00D6) (#x5D #x00DC) (#x7B #x00E4)
      (#x7C #x00F6) (#x7D #x00FC) (#x7E #x00DF)))
    ("map_NRCS_Italian; VT220 manual table 2-11" ("Y") 2
     ((#x23 #x00A3) (#x40 #x00A7) (#x5B #x00B0) (#x5C #x00E7) (#x5D #x00E9)
      (#x60 #x00F9) (#x7B #x00E0) (#x7C #x00F2) (#x7D #x00E8) (#x7E #x00EC)))
    ("map_NRCS_Norwegian_Danish; VT220 manual table 2-12" ("E" "6") 2
     ((#x40 #x00C4) (#x5B #x00C6) (#x5C #x00D8) (#x5D #x00C5) (#x5E #x00DC)
      (#x60 #x00E4) (#x7B #x00E6) (#x7C #x00F8) (#x7D #x00E5) (#x7E #x00FC)))
    ("map_NRCS_Portuguese; VT320 manual appendix E" ("%6") 3
     ((#x5B #x00C3) (#x5C #x00C7) (#x5D #x00D5) (#x7B #x00E3) (#x7C #x00E7)
      (#x7D #x00F5)))
    ("map_NRCS_Spanish; VT220 manual table 2-13" ("Z") 2
     ((#x23 #x00A3) (#x40 #x00A7) (#x5B #x00A1) (#x5C #x00D1) (#x5D #x00BF)
      (#x7B #x00B0) (#x7C #x00F1) (#x7D #x00E7)))
    ("map_NRCS_Swedish; VT220 manual table 2-14" ("7" "H") 2
     ((#x40 #x00C9) (#x5B #x00C4) (#x5C #x00D6) (#x5D #x00C5) (#x5E #x00DC)
      (#x60 #x00E9) (#x7B #x00E4) (#x7C #x00F6) (#x7D #x00E5) (#x7E #x00FC)))
    ("map_NRCS_Swiss; VT220 manual table 2-15" ("=") 2
     ((#x23 #x00F9) (#x40 #x00E0) (#x5B #x00E9) (#x5C #x00E7) (#x5D #x00EA)
      (#x5E #x00EE) (#x5F #x00E8) (#x60 #x00F4) (#x7B #x00E4) (#x7C #x00F6)
      (#x7D #x00FC) (#x7E #x00FB))))
  "Rows of (SOURCE DESIGNATORS LEVEL ((CODE CHARACTER)...)); every other code is ASCII.
   LEVEL is min_level in scs_table of xterm's charproc.c.")

(defparameter *vt420-norwegian-danish*
  '((#x5B #x00C6) (#x5C #x00D8) (#x5D #x00C5) (#x7B #x00E6) (#x7C #x00F8) (#x7D #x00E5))
  "VT320 manual, appendix E, and VT420 manual, table 2-1.")

(defun graphic-codes ()
  (loop for code from #x21 to #x7E collect code))

(defun shown-codes (screen &rest sequences)
  "The characters SCREEN shows for every code from 2/1 to 7/14 after SEQUENCES."
  (dolist (sequence sequences) (feed screen sequence))
  (loop for code in (graphic-codes)
        do (feed screen (format nil "~A~C" (esc "[H") (code-char code)))
        collect (char-code (char-at screen 0 0))))

(defun replaced-codes (replacements)
  (loop for code in (graphic-codes)
        collect (or (second (assoc code replacements)) code)))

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
      (feed s (esc "[?42h"))
      (expect (not (nerimux/terminal/types:screen-national-charsets s)))
      (expect (null (reply-to s (esc "[?42$p"))))))

  (it "shows every code of each national set as xterm and DEC do"
    (loop for (nil designators nil replacements) in *national-replacements*
          do (dolist (designator designators)
               (with-screen (s 20 3)
                 (expect (equal (replaced-codes replacements)
                                (shown-codes s (esc "[?42h") (esc "(~A" designator))))))))

  (it "selects ASCII for a national set while the mode is reset"
    (loop for (nil designators) in *national-replacements*
          do (dolist (designator designators)
               (with-screen (s 20 3)
                 (expect (equal (graphic-codes)
                                (shown-codes s (esc "(0") (esc "(~A" designator))))))))

  (it "selects ASCII for a set the operating level does not have"
    (flet ((shown (terminal-level designator)
             (shown-codes (profile-screen :default :operating-level terminal-level)
                          (esc "[?42h") (esc "(~A" designator))))
      (loop for (nil (designator) level replacements) in *national-replacements*
            do (expect (equal (if (= level 2) (replaced-codes replacements) (graphic-codes))
                              (shown 62 designator)))
               (expect (equal (replaced-codes replacements) (shown 63 designator))))
      ;; nrc_French_Canadian2 and nrc_Norwegian_Danish, both from level 3.
      (loop for (designator same-as) in '(("9" "Q") ("`" "E"))
            do (expect (equal (graphic-codes) (shown 62 designator)))
               (expect (equal (shown 63 same-as) (shown 63 designator))))))

  ;; charsets.c, xtermCharSetOut: a set stays selected when the mode is reset.
  ;; DEC STD 070, p. 5-126, note 1: changing the mode re-initializes the sets.
  (it "keeps a selected set on reset as xterm does, or drops it as DEC does"
    (loop for (profile expected) in '((:default #x00C4) (:xterm #x00C4) (:vt220 #x5B) (:vt420 #x5B))
          do (let ((s (profile-screen profile)))
               (feed s (format nil "~A~A~A[" (esc "[?42h") (esc "(K") (esc "[?42l")))
               (expect (= expected (char-code (char-at s 0 0)))))))

  (it "leaves the sets alone when the mode does not change"
    (let ((s (profile-screen :vt420)))
      (feed s (format nil "~A~A~A[" (esc "[?42h") (esc "(K") (esc "[?42h")))
      (expect (= #x00C4 (char-code (char-at s 0 0))))))

  ;; VT100 User Guide 3.3.3: the British set replaces only # and needs no mode, which
  ;; ttest's dec-vt100/charset/scs-uk-set-shows-pound requires.  charsets.c, case
  ;; nrc_British: above level 1 xterm replaces # only while DECNRCM is set.
  (it "shows the British set as the profile says while the mode is reset"
    (let ((british (replaced-codes '((#x23 #x00A3)))))
      (loop for (profile level shown-p) in '((:default nil t) (:vt100 nil t) (:xterm nil nil)
                                             (:xterm 61 t) (:vt220 nil nil) (:vt420 nil nil))
            do (expect (equal (if shown-p british (graphic-codes))
                              (shown-codes (profile-screen profile :operating-level level)
                                           (esc "(A")))))
      (dolist (profile '(:default :xterm :vt220 :vt420))
        (expect (equal british (shown-codes (profile-screen profile)
                                            (esc "[?42h") (esc "(A")))))))

  (it "uses the Norwegian/Danish set of the profile's terminal"
    (loop for (profile replacements)
            in `((:vt220 ,(fourth (seventh *national-replacements*)))
                 (:vt320 ,*vt420-norwegian-danish*) (:vt420 ,*vt420-norwegian-danish*))
          do (expect (equal (replaced-codes replacements)
                            (shown-codes (profile-screen profile) (esc "[?42h") (esc "(E")))))))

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
