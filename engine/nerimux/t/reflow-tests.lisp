(in-package #:nerimux/test/terminal)

;;; Re-wrapping on a new window size. A saved line below is one of the scrollback,
;;; the grid or the rows hidden below it, as (SIZE WRAPPED-P . CELLS).

(defun window-size (screen width height)
  (nerimux/terminal:resize-screen-window screen width height))

(defun text-cell-p (cell)
  (or (logtest nerimux/terminal/types:+mark-occupied+ (cell-marks cell))
      (zerop (cell-width cell))
      (nerimux/terminal:cell-image cell)))

(defun shown-cells (line)
  (let* ((columns (nerimux/terminal/actions::%line-columns line))
         (cells (subseq (nerimux/terminal/actions::text-line-cells line) 0 columns)))
    (nerimux/terminal/types::repair-wide-cells cells 0 columns)
    cells))

(defun primary-lines (screen)
  "The text of every line of the primary screen, without empty lines at the end.  A
wide character that doubling its line has half hidden is no text."
  (let ((lines (loop for line across (nerimux/terminal/actions::%primary-lines screen)
                     for cells = (shown-cells line)
                     for last = (position-if #'text-cell-p cells :from-end t)
                     collect (list* (nerimux/terminal:text-line-size line)
                                    (nerimux/terminal:text-line-wrapped-p line)
                                    (coerce (subseq cells 0 (if last (1+ last) 0)) 'list)))))
    (loop while (and lines (equal '(nil nil) (car (last lines))))
          do (setf lines (butlast lines)))
    lines))

(defun same-cell-p (left right)
  "Whether both are the same cell with text, marks, link and picture, or both are gaps."
  (or (eq left right) (not (or (text-cell-p left) (text-cell-p right)))))

(defun same-lines-p (left right)
  (and (= (length left) (length right))
       (every (lambda (one other)
                (and (eql (first one) (first other)) (eq (second one) (second other))
                     (= (length one) (length other))
                     (every #'same-cell-p (cddr one) (cddr other))))
              left right)))

(defun text-cells (screen)
  "The cells with text in reading order, each once."
  (loop for (nil nil . cells) in (primary-lines screen)
        nconc (remove-if-not #'text-cell-p cells)))

(defun same-cells-in-any-order-p (left right)
  (let ((counts (make-hash-table :test 'eq)))
    (dolist (cell left) (incf (gethash cell counts 0)))
    (dolist (cell right) (decf (gethash cell counts 0)))
    (loop for count being the hash-values of counts always (zerop count))))

(defun grid-lines (screen)
  (loop for y below (screen-height screen)
        collect (string-right-trim " " (row-string screen y))))

(defun wrap-flags (screen)
  (loop for y below (screen-height screen)
        collect (nerimux/terminal/types:%line-wrapped-p screen y)))

(defun lines-of (screen)
  "The characters of the scrollback and the grid."
  (loop for number from (nerimux/terminal:screen-first-line screen)
          below (+ (nerimux/terminal:screen-top-line screen) (screen-height screen))
        for line = (nerimux/terminal:screen-text-line screen number)
        collect (coerce (loop for column to (nerimux/terminal:text-line-last-column line)
                              collect (cell-char (nerimux/terminal:text-line-cell line column)))
                        'string)))

(describe "terminal-suite/reflow"

  (it "wraps at the new width and joins again"
    (with-screen (s 10 5)
      (feed-lines s "abcdefghijKLMNO" "xy")
      (window-size s 6 5)
      (expect (equal '("abcdef" "ghijKL" "MNO" "xy" "") (grid-lines s)))
      (expect (equal '(t t nil nil nil) (wrap-flags s)))
      (check-cursor s 2 3)
      (window-size s 20 5)
      (expect (equal '("abcdefghijKLMNO" "xy" "" "" "") (grid-lines s)))
      (expect (equal '(nil nil nil nil nil) (wrap-flags s)))
      (check-cursor s 2 1)
      (window-size s 10 5)
      (expect (equal '("abcdefghij" "KLMNO" "xy" "" "") (grid-lines s)))
      (expect (equal '(t nil nil nil nil) (wrap-flags s)))))

  (it "goes through the scrollback and fills the window from it again"
    (with-screen (s 10 3)
      (feed-lines s "1234567890abc" "two" "three" "four")
      (let ((before (grid-lines s)))
        (window-size s 5 3)
        (expect (equal '("12345" "67890" "abc" "two" "three" "four") (lines-of s)))
        (expect (equal '("two" "three" "four") (grid-lines s)))
        (window-size s 13 3)
        (expect (equal '("1234567890abc" "two" "three" "four") (lines-of s)))
        (window-size s 10 3)
        (expect (equal before (grid-lines s))))))

  (it "does not pull the scrollback into a window that has empty lines"
    (with-screen (s 10 4)
      (feed-lines s "1" "2" "3" "4" "5")
      (feed s (esc "[H~C[2J$ " #\Escape))
      (window-size s 20 4)
      (expect (equal '("$" "" "" "") (grid-lines s)))
      (check-cursor s 2 0)))

  (it "a line cleared off the window does not continue the scrollback"
    (with-screen (s 5 3)
      (feed-lines s "abcdefghijkl" "x")
      (expect (equal '(t) (nerimux/terminal:screen-scrollback-wrapped s)))
      (feed s (esc "[H~C[2J$" #\Escape))
      (window-size s 20 3)
      (expect (equal "abcde" (first (lines-of s))))
      (expect (equal "$" (first (grid-lines s))))))

  (it "a lower window moves lines into the scrollback and a higher one takes them back"
    (with-screen (s 10 5)
      (feed-lines s "1" "2" "3" "4" "5")
      (window-size s 10 2)
      (expect (equal '("4" "5") (grid-lines s)))
      (check-cursor s 1 1)
      (window-size s 10 5)
      (expect (equal '("1" "2" "3" "4" "5") (grid-lines s)))
      (check-cursor s 1 4)))

  (it "never parts the halves of a wide character"
    (with-screen (s 8 4)
      (utf8-feed s "ab漢字かな")
      (window-size s 5 4)
      (expect (equal '(1 1 2 0 1) (loop for x below 5 collect (cell-width (cell-at s x 0)))))
      (expect (equal '(2 0 2 0 1) (loop for x below 5 collect (cell-width (cell-at s x 1)))))
      (window-size s 8 4)
      (expect (equal '(1 1 2 0 2 0 2 0) (loop for x below 8 collect (cell-width (cell-at s x 0)))))))

  (it "keeps a gap that lands before a wide character"
    (with-screen (s 12 4)
      (feed s (esc "[1;1Habc~C[1;5H" #\Escape))
      (utf8-feed s "漢")
      (window-size s 4 4)
      (window-size s 12 4)
      (expect (= 2 (cell-width (cell-at s 4 0))))))

  (it "waits to wrap after text that ends in the last column, and types on after it"
    (with-screen (s 10 3)
      (feed s "abcdef")
      (window-size s 6 3)
      (check-cursor s 5 0)
      (expect (nerimux/terminal/types:screen-pending-wrap s))
      (window-size s 10 3)
      (check-cursor s 6 0)
      (expect (not (nerimux/terminal/types:screen-pending-wrap s)))
      (window-size s 6 3)
      (feed s "g")
      (expect (equal '("abcdef" "g" "") (grid-lines s)))))

  (it "wraps double-width lines at half the columns"
    (with-screen (s 20 5)
      (feed s (esc "#6abcdefgh"))
      (window-size s 10 5)
      (expect (string= "abcde" (row-string s 0 :end 5)))
      (expect (string= "fgh  " (row-string s 1 :end 5)))
      (dotimes (y 2) (expect (eql #\6 (gethash y (nerimux/terminal:screen-line-sizes s)))))
      (check-cursor s 3 1)
      (window-size s 20 5)
      (expect (string= "abcdefgh" (row-string s 0 :end 8)))
      (expect (null (gethash 1 (nerimux/terminal:screen-line-sizes s))))))

  (it "keeps the halves of double-height text together"
    (with-screen (s 20 6)
      (feed s (esc "#3abcdefgh~C~C~C#4abcdefgh" #\Return #\Linefeed #\Escape))
      (window-size s 10 6)
      (flet ((sizes () (loop for y below 6
                             collect (gethash y (nerimux/terminal:screen-line-sizes s)))))
        (expect (equal '(#\3 #\4 #\3 #\4 nil nil) (sizes)))
        (expect (equal '("abcde" "abcde" "fgh" "fgh" "" "") (grid-lines s)))
        (window-size s 20 6)
        (expect (equal '(#\3 #\4 nil nil nil nil) (sizes)))
        (expect (equal '("abcdefgh" "abcdefgh" "" "" "" "") (grid-lines s))))))

  (it "keeps the colour a line was erased with, to the new edge"
    (with-screen (s 10 3)
      (feed s (esc "[44mab~C[K" #\Escape))
      (dolist (width '(6 14 10))
        (window-size s width 3)
        (expect (loop for x below width always (= 4 (bg-at s x 0))))
        (expect (row-blank-p s 1)))))

  (it "keeps protection, links and pictures with their cells"
    (with-screen (s 10 4)
      (feed s (esc "[1\"qabcdefgh~C[0\"q" #\Escape))
      (feed s (esc "]8;;http://example.org/~C\\link~C]8;;~C\\" #\Escape #\Escape #\Escape))
      (feed s (format nil "~C~C" #\Return #\Linefeed))
      (feed s (esc "_Ga=T,f=24,s=1,v=1,c=8,r=1;AAAA~C\\" #\Escape))
      (let ((before (text-cells s)))
        (expect (= 8 (count-if #'nerimux/terminal:cell-image before)))
        (window-size s 5 4)
        (expect (every #'eq before (text-cells s)))
        (window-size s 10 4)
        (expect (every #'eq before (text-cells s))))
      (feed s (esc "[1;1H~C[?2K" #\Escape))
      (expect (string= "abcdefgh  " (row-string s 0)))))

  (it "keeps rows below the cursor that do not fit until the application writes"
    (with-screen (s 10 3)
      (feed-lines s "0123456789" "abcdefghij" "ABCDEFGHIJ")
      (feed s (esc "[1;3H"))
      (window-size s 5 3)
      (check-cursor s 2 0)
      (expect (equal '("01234" "56789" "abcde") (grid-lines s)))
      (window-size s 10 3)
      (expect (equal '("0123456789" "abcdefghij" "ABCDEFGHIJ") (grid-lines s)))
      (window-size s 5 3)
      (feed s "x")
      (window-size s 10 3)
      (expect (equal '("01x3456789" "abcde" "") (grid-lines s)))))

  (it "moves the saved cursor and the prompt marks with the text"
    (with-screen (s 10 6)
      (feed s (format nil "abcdefghijklm~C~C" #\Return #\Linefeed))
      (feed s (esc "]133;A~C$ x~C7" #\Bel #\Escape))
      (expect (equal '(2) (nerimux/terminal:screen-prompt-marks s)))
      (window-size s 5 6)
      (expect (equal '(3) (nerimux/terminal:screen-prompt-marks s)))
      (feed s (esc "[H~C8" #\Escape))
      (check-cursor s 3 3)))

  (it "wraps the primary screen behind the alternate one, which it does not"
    (dolist (mode '(47 1047 1049))
      (with-screen (s 10 5)
        (feed s "abcdefghijklm")
        (feed s (esc "[?~Dh~C[H0123456789end" mode #\Escape))
        (window-size s 6 5)
        (expect (equal '("012345" "end" "" "" "") (grid-lines s)))
        (feed s (esc "[?~Dl" mode))
        (expect (equal '("abcdef" "ghijkl" "m" "" "") (grid-lines s)))
        (check-cursor s 1 2)
        (window-size s 13 5)
        (expect (equal "abcdefghijklm" (first (grid-lines s)))))))

  (it "tells where a place in the text went"
    (with-screen (s 10 3)
      (feed-lines s "1234567890abc" "two" "three" "four")
      (let ((move (window-size s 5 3)))
        (expect (equal '(2 1) (multiple-value-list (funcall move 1 1))))
        (expect (equal '(5 0) (multiple-value-list (funcall move 4 0)))))))

  (it "caps the scrollback"
    (with-screen (s 20 2)
      (let ((limit nerimux/terminal:+max-scrollback-lines+))
        (dotimes (i (+ limit 5)) (feed s (format nil "0123456789~C~C" #\Return #\Linefeed)))
        (window-size s 5 2)
        (expect (= limit (length (screen-scrollback s))))
        (expect (= limit (- (nerimux/terminal:screen-top-line s)
                            (nerimux/terminal:screen-first-line s))))))))

(describe "terminal-suite/no-reflow"

  (it "cuts the lines when the profile says so"
    (dolist (profile (list (nerimux/terminal:make-profile :default :reflow-on-resize nil)
                           :xterm :vt100 :vt420 :vt525))
      (let ((s (make-screen 10 3 :profile profile)))
        (feed s "abcdefghijklm")
        (expect (null (window-size s 5 3)))
        (expect (equal '("abcde" "klm" "") (grid-lines s))))))

  (it "leaves page sizes the application asks for alone"
    (with-screen (s 132 24)
      (feed s (make-string 100 :initial-element #\a))
      (feed s (esc "[80$|"))
      (expect (= 80 (screen-width s)))
      (expect (row-blank-p s 1))
      (feed s (esc "[132$|"))
      (expect (= 80 (length (first (grid-lines s)))))
      (feed s (esc "[?95h~C[?3l" #\Escape))
      (expect (row-blank-p s 1)))))

(describe "terminal-suite/wrap-flags"

  (it "stay when the cursor only moves"
    (with-screen (s 5 4)
      (feed s (esc "[Habcdefg~C~C[1;2H~C" #\Return #\Escape #\Return))
      (expect (equal '(t nil nil nil) (wrap-flags s)))))

  (it "go when the last column is written over"
    (with-screen (s 5 4)
      (feed s (esc "[Habcdefg~C[1;1H12345" #\Escape))
      (expect (equal '(nil nil nil nil) (wrap-flags s)))))

  (it "follow the lines that IL, DL, RI and SD move"
    (loop for (sequence flags) in '(("[2;1H~C[L" (nil nil nil t nil nil))
                                    ("[1;1H~C[M" (nil t nil nil nil nil))
                                    ("[1;1H~CM" (nil nil nil t nil nil))
                                    ("[1;1H~C[T" (nil nil nil t nil nil))
                                    ("[4;1H~C[L" (nil nil nil nil nil nil)))
          do (with-screen (s 5 6)
               (feed-lines s "x" "y" "abcdefg")
               (feed s (esc sequence #\Escape))
               (expect (equal flags (wrap-flags s)))))))

;;; Properties, over screens filled by random output.

(defun random-element (elements state)
  (elt elements (random (length elements) state)))

(defun random-output (state)
  "One piece of terminal output, as a string."
  (flet ((number (limit) (1+ (random limit state))))
    (ecase (random 18 state)
      ((0 1 2 3) (map-into (make-string (number 40))
                           (lambda () (random-element "abcdefghij KLMNO.123" state))))
      ((4 5) (map-into (make-string (number 12))
                       (lambda () (random-element "漢字かなa한 b" state))))
      (6 (coerce (list #\e (code-char #x301) (code-char #x1F469) (code-char #x200D)
                       (code-char #x1F4BB))
                 'string))
      ((7 8 9 10) (format nil "~C~C" #\Return #\Linefeed))
      (11 (esc "[~D;~DH" (number 12) (number 30)))
      (12 (esc "[~Dm" (random-element '(0 1 7 31 44) state)))
      (13 (esc (random-element '("[K" "[1K" "[J" "[2;1H~C[J") state) #\Escape))
      (14 (esc (random-element '("[L" "[M" "M" "[@" "[P" "7" "8" "[3X") state)))
      (15 (esc (random-element '("[1\"q" "[0\"q" "]8;;x:y~C\\" "]8;;~C\\") state) #\Escape))
      (16 (esc "_Ga=T,f=24,s=1,v=1,c=~D,r=~D;AAAA~C\\" (number 12) (number 3) #\Escape))
      (17 (if (zerop (random 2 state))
              (format nil "~C~C~C#6Wide 漢字 title" #\Return #\Linefeed #\Escape)
              (format nil "~@{~C~C~C#~DTall title~}" #\Return #\Linefeed #\Escape 3
                      #\Return #\Linefeed #\Escape 4))))))

(defun random-screen (state)
  (let ((screen (make-screen (+ 8 (random 30 state)) (+ 2 (random 10 state)))))
    (loop repeat (random 60 state) do (utf8-feed screen (random-output state)))
    screen))

(defun cursor-cell (screen)
  "The text the cursor is on or, waiting to wrap, was just written."
  (let ((cell (cell-at screen (screen-cursor-x screen) (screen-cursor-y screen))))
    (when (and (text-cell-p cell)
               (< (screen-cursor-x screen)
                  (nerimux/terminal/actions::row-columns screen)))
      cell)))

(defun random-width (state) (+ 4 (random 50 state)))

(defun check-random-screens (property &key (count 500) (first-seed (first-seed)))
  "Call PROPERTY with COUNT screens and random states.  It returns what went wrong."
  (loop for seed from first-seed repeat count
        for state = (sb-ext:seed-random-state seed)
        for failure = (handler-case (funcall property (random-screen state) state)
                        (error (condition) (princ-to-string condition)))
        when failure
          do (format t "~&~(~A~) failed, REFLOW_SEED=~D: ~A~%" property seed failure)
             (return nil)
        finally (return t)))

(defun first-seed ()
  (let ((text (uiop:getenv "REFLOW_SEED")))
    (if text (parse-integer text) 1)))

(defun cursor-after-cell-p (screen cell)
  "Whether the cursor, which waited to wrap after CELL, is now right after it."
  (let ((x (screen-cursor-x screen)) (y (screen-cursor-y screen)))
    (and (plusp x) (eq cell (cell-at screen (1- x) y)))))

(defun whole-wide-cells-p (screen)
  (loop for (nil nil . cells) in (primary-lines screen)
        always (loop for (cell next) on cells
                     always (or (/= 2 (cell-width cell))
                                (and next (zerop (cell-width next)))))))

(defun halves-apart-p (lines)
  "Whether some double-height halves do not match, or wrapped onto rows of their own
before a resize could keep them in pairs."
  (loop for ((size wrapped-p . cells) (next-size nil . next-cells)) on lines
        thereis (and (eql size #\3)
                     (or wrapped-p
                         (and (eql next-size #\4)
                              (not (equal (mapcar #'cell-width cells)
                                          (mapcar #'cell-width next-cells))))))))

(defun first-width-restores-lines (screen state)
  (let ((width (screen-width screen)) (height (screen-height screen))
        (before (primary-lines screen)))
    (loop repeat (1+ (random 5 state))
          do (window-size screen (random-width state)
                          (if (zerop (random 2 state)) height (1+ (random 14 state)))))
    (window-size screen width height)
    (unless (or (halves-apart-p before) (same-lines-p before (primary-lines screen)))
      "the lines differ")))

(defun text-is-preserved (screen state)
  (loop with before = (text-cells screen)
        repeat 5
        do (window-size screen (random-width state) (1+ (random 14 state)))
        unless (same-cells-in-any-order-p before (text-cells screen))
          return "the text differs"
        unless (whole-wide-cells-p screen)
          return "a wide character was parted"))

(defun order-is-preserved (screen state)
  (unless (find #\3 (primary-lines screen) :key #'first)
    (let ((before (text-cells screen)))
      (window-size screen (random-width state) (screen-height screen))
      (let ((after (text-cells screen)))
        (unless (and (= (length before) (length after)) (every #'eq before after))
          "the order differs")))))

(defun cursor-stays-on-text (screen state)
  (loop with cell = (cursor-cell screen)
        repeat 5
        do (window-size screen (random-width state) (1+ (random 14 state)))
        unless (and (< -1 (screen-cursor-y screen) (screen-height screen))
                    (< -1 (screen-cursor-x screen)
                       (nerimux/terminal/actions::row-columns screen)))
          return "the cursor left the window"
        when (and cell (not (eq cell (cursor-cell screen)))
                  (not (cursor-after-cell-p screen cell)))
          return "the cursor left its character"))

(defun tiny-windows-are-sound (screen state)
  (loop repeat 8
        do (window-size screen (1+ (random 6 state)) (1+ (random 4 state)))
           (utf8-feed screen (random-output state))
           (when (zerop (random 6 state))
             (feed screen (esc (random-element '("[?1049h" "[?1049l") state))))
        unless (= (length (nerimux/terminal/types:screen-cells screen))
                  (* (screen-width screen) (screen-height screen)))
          return "the grid has the wrong size"))

(describe "terminal-suite/reflow-properties"
  (it "any widths and then the first one restore the text, the wrapping and the sizes"
    (expect (check-random-screens 'first-width-restores-lines)))
  (it "no width loses, repeats or parts any text"
    (expect (check-random-screens 'text-is-preserved)))
  (it "the text keeps its order without double-height lines"
    (expect (check-random-screens 'order-is-preserved)))
  (it "the cursor stays on its character, inside the window"
    (expect (check-random-screens 'cursor-stays-on-text)))
  (it "tiny windows and output after a resize signal nothing and keep a sound grid"
    (expect (check-random-screens 'tiny-windows-are-sound))))
