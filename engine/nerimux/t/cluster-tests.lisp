(in-package #:nerimux/test/terminal)

(defun cluster-text (&rest codes)
  (map 'string #'code-char codes))

(defun cluster-screen (graphemes-p &key (columns 20) (rows 5))
  (let ((screen (make-screen columns rows)))
    (feed screen (csi "?2027" (if graphemes-p #\h #\l)))
    screen))

(defun cell-text (screen x y)
  (let ((cell (screen-cell screen x y)))
    (coerce (cons (cell-char cell) (nerimux/terminal/types:cell-combining cell)) 'string)))

(defun row-widths (screen y end)
  (loop for x below end collect (cell-width (screen-cell screen x y))))

(defun measured-advance (graphemes-p codes)
  "The advance ttest measures: from column 10 after a move, on an erased row."
  (let ((screen (cluster-screen graphemes-p :columns 80 :rows 24)))
    (feed screen (csi "10;10" #\H))
    (utf8-feed screen (apply #'cluster-text codes))
    (- (screen-cursor-x screen) 9)))

(describe "terminal-suite/cluster-advance"
  (it-each ((1 1 (#x61 #x301 #x308) "stacked accents")
            (0 0 (#x301) "a mark alone")
            (0 0 (#x93B) "a spacing mark alone")
            (2 1 (#x915 #x93E) "a consonant and a spacing vowel sign")
            (2 1 (#x915 #x93C #x93E) "a spacing vowel sign after a nukta")
            (2 1 (#x915 #x94D #x937) "a virama conjunct")
            (2 1 (#x915 #x93C #x94D #x200D #x937) "an explicit half form")
            (2 2 (#x915 #x94D #x200C #x937) "a virama and a non-joiner")
            (2 2 (#xB95 #xBCD #xB95) "a Tamil virama, which UAX 29 does not link")
            (2 2 (#x1100 #x1161 #x11A8) "Hangul jamo")
            (4 2 (#x1100 #x1100 #x1161) "repeated leading jamo")
            (2 2 (#xAC00 #x11A8) "a Hangul syllable and a trailing jamo")
            (1 2 (#x231A #xFE0E) "VS15 on a wide emoji")
            (1 1 (#x2764 #xFE0E) "VS15 on a narrow symbol")
            (2 2 (#x1F600 #xFE0E) "VS15 without a variation sequence")
            (2 2 (#x2764 #xFE0F) "VS16 on a narrow symbol")
            (2 2 (#x231A #xFE0F) "VS16 on a wide emoji")
            (1 1 (#x41 #xFE0F) "VS16 without a variation sequence")
            (2 2 (#x31 #xFE0F #x20E3) "a keycap")
            (2 2 (#x1F1E6) "one regional indicator")
            (2 2 (#x1F1E6 #x1F1E7) "a flag")
            (4 4 (#x1F1E6 #x1F1E7 #x1F1E8) "a flag and a regional indicator")
            (4 4 (#x1F1E6 #x1F1E7 #x1F1E8 #x1F1E9) "two flags")
            (2 2 (#x1F44D #x1F3FB) "a modifier after its base")
            (1 2 (#x261D #x1F3FB) "a modifier after a narrow base")
            (3 1 (#x41 #x1F3FB) "a modifier after a letter")
            (2 2 (#x1F469 #x200D #x1F4BB) "a joined emoji")
            (2 2 (#x1F469 #x1F3FD #x200D #x2764 #xFE0F #x200D #x1F468) "a longer joined emoji")
            (2 2 (#x61 #x200D #x62) "a joiner between letters")
            (2 2 (#x1FA8B) "an emoji new in Unicode 18")
            (1 1 (#xAD) "a soft hyphen"))
      "advances ~A columns under wcwidth and ~A under grapheme clusters: ~*~A"
      (wcwidth graphemes codes description)
    (declare (ignore description))
    (expect (= wcwidth (measured-advance nil codes)))
    (expect (= graphemes (measured-advance t codes)))))

(describe "terminal-suite/cluster-storage"
  (it-each ((nil) (t)) "keeps a joined emoji in one two-column cell, graphemes ~A" (graphemes-p)
    (let ((screen (cluster-screen graphemes-p))
          (text (cluster-text #x1F469 #x200D #x1F4BB)))
      (utf8-feed screen (concatenate 'string "a" text "b"))
      (expect (string= text (cell-text screen 1 0)))
      (expect (equal '(1 2 0 1 1) (row-widths screen 0 5)))
      (expect (char= #\b (char-at screen 3 0)))))

  (it "replaces a cluster after moving back instead of extending it"
    (let ((screen (cluster-screen t)))
      (feed screen (csi "1;10" #\H))
      (utf8-feed screen (cluster-text #x61 #x301))
      (feed screen (csi "1;10" #\H))
      (feed screen "B")
      (expect (string= "B" (cell-text screen 9 0)))
      (check-cursor screen 10 0)))

  (it "does not join across a cursor movement that ends in the same place"
    (let ((screen (cluster-screen t)))
      (utf8-feed screen (cluster-text #x1F1E6))
      (feed screen (csi "1;3" #\H))
      (utf8-feed screen (cluster-text #x1F1E7))
      (check-cursor screen 4 0)))

  (it "joins across an SGR change and keeps the cluster's own colours"
    (let ((screen (cluster-screen t)))
      (feed screen (csi "31" #\m))
      (utf8-feed screen (cluster-text #x2764))
      (feed screen (csi "32" #\m))
      (utf8-feed screen (cluster-text #xFE0F))
      (check-cursor screen 2 0)
      (expect (= 1 (fg-at screen 0 0) (fg-at screen 1 0)))))

  (it "blanks the freed column when VS15 narrows a wide emoji"
    (let ((screen (cluster-screen nil)))
      (utf8-feed screen (cluster-text #x231A #xFE0E #x78))
      (expect (equal '(1 1 1) (row-widths screen 0 3)))
      (expect (char= #\x (char-at screen 1 0))))))

(describe "terminal-suite/wide-cell-halves"
  (it-each ((0 "B   ") (1 " B  "))
      "overwriting column ~A of a wide character removes the other half" (column expected)
    (let ((screen (cluster-screen nil)))
      (utf8-feed screen "中")
      (feed screen (csi (format nil "1;~D" (1+ column)) #\H))
      (feed screen "B")
      (expect (string= expected (row-string screen 0 :end 4)))
      (expect (equal '(1 1 1) (row-widths screen 0 3)))))

  (it-each (("erase in line" "1;3" "K") ("erase character" "1;3" "X")
            ("delete character" "1;3" "P") ("insert character" "1;3" "@"))
      "~A at the second half blanks the first" (name position final)
    (declare (ignore name))
    (let ((screen (cluster-screen nil)))
      (utf8-feed screen "a中b")
      (feed screen (csi position #\H))
      (feed screen (csi "" final))
      (expect (char= #\Space (char-at screen 1 0)))
      (expect (every (lambda (width) (= width 1)) (row-widths screen 0 6)))))

  (it "a resize that cuts a wide character blanks it"
    (let ((screen (cluster-screen nil)))
      (utf8-feed screen "a中")
      (nerimux/terminal/types:screen-resize screen 2 5)
      (expect (string= "a " (row-string screen 0)))
      (expect (equal '(1 1) (row-widths screen 0 2))))))

(describe "terminal-suite/clusters-at-the-right-margin"
  (it-each ((nil) (t)) "VS16 carries the last column to the next line, graphemes ~A" (graphemes-p)
    (let ((screen (cluster-screen graphemes-p :columns 4)))
      (utf8-feed screen (concatenate 'string "abc" (cluster-text #x2764 #xFE0F)))
      (expect (string= "abc " (row-string screen 0)))
      (expect (equal '(2 0 1 1) (row-widths screen 1 4)))
      (check-cursor screen 2 1)))

  (it "VS16 leaves the last column narrow without autowrap"
    (let ((screen (cluster-screen t :columns 4)))
      (feed screen (csi "?7" #\l))
      (utf8-feed screen (concatenate 'string "abc" (cluster-text #x2764 #xFE0F)))
      (expect (equal '(1 1 1 1) (row-widths screen 0 4)))
      (check-cursor screen 3 0)))

  (it "a wide character stays on the line without autowrap"
    (let ((screen (cluster-screen nil :columns 4)))
      (feed screen (csi "?7" #\l))
      (utf8-feed screen "abcd中")
      (expect (equal '(1 1 2 0) (row-widths screen 0 4)))
      (expect (row-blank-p screen 1))
      (check-cursor screen 3 0)))

  (it "a flag completed at the margin stays there"
    (let ((screen (cluster-screen t :columns 4)))
      (utf8-feed screen (concatenate 'string "ab" (cluster-text #x1F1E6 #x1F1E7) "c"))
      (expect (string= (cluster-text #x1F1E6 #x1F1E7) (cell-text screen 2 0)))
      (expect (char= #\c (char-at screen 0 1))))))

(describe "terminal-suite/clusters-in-insert-mode"
  (it "opens and closes the column a width change needs"
    (let ((screen (cluster-screen nil)))
      (feed screen "xyz")
      (feed screen (csi "1;1" #\H))
      (feed screen (csi "4" #\h))
      (utf8-feed screen (cluster-text #x2764 #xFE0F))
      (expect (string= " xyz" (row-string screen 0 :start 1 :end 5)))
      (feed screen (csi "1;1" #\H))
      (utf8-feed screen (cluster-text #x231A #xFE0E))
      (expect (equal '(1 2 0 1 1 1) (row-widths screen 0 6))))))

(describe "terminal-suite/mode-2027"
  (it "reports the state DECRQM asks for"
    (let ((screen (make-screen 20 5)))
      (expect (equal (list (esc "[?2027;2$y")) (reply-to screen (esc "[?2027$p"))))
      (expect (equal (list (esc "[?2027;1$y")) (reply-to screen (esc "[?2027h~C[?2027$p" #\Esc))))
      (expect (equal (list (esc "[?2027;2$y"))
                     (reply-to screen (esc "[?2027l~C[?2027$p" #\Esc))))))

  (it-each (("c") ("[!p")) "starts from the width policy and returns to it on ESC ~A" (reset)
    (let ((screen (profile-screen :default :width-policy :grapheme)))
      (expect (equal (list (esc "[?2027;1$y")) (reply-to screen (esc "[?2027$p"))))
      (feed screen (csi "?2027" #\l))
      (feed screen (esc reset))
      (expect (equal (list (esc "[?2027;1$y")) (reply-to screen (esc "[?2027$p")))))))
