;;;; Right-to-left text in the window: the order lines are drawn in, and everything
;;;; that turns a place in the window into a place in the text. No display server.
(defpackage #:lispterm.bidi.tests
  (:use #:cl) (:export #:run-tests #:mixed-text #:*seed*)
  (:local-nicknames (#:engine #:lispterm.engine)))
(in-package #:lispterm.bidi.tests)

(defvar *checks* 0)
(defvar *failures* 0)
(defvar *session*)
(defvar *now* 0)
(defvar *seed* (let ((given (sb-ext:posix-getenv "BIDI_SEED")))
                 (if given (parse-integer given) (random 1000000 (make-random-state t)))))

(defun check (label expected actual)
  (incf *checks*)
  (unless (equalp expected actual)
    (incf *failures*)
    (when (<= *failures* 25)
      (format t "~&Bidi check failed: ~S~%expected ~S~%  actual ~S~%" label expected actual))))

(defun esc (control &rest arguments) (format nil "~c~?" #\Esc control arguments))
(defun newline () (format nil "~c~c" #\Return #\Newline))
(defun screen () (lispterm::session-screen *session*))
(defun view () (lispterm::session-view *session*))

(defun output (&rest texts)
  (lispterm::call-with-view-kept (view) (screen)
    (lambda () (dolist (text texts) (engine:feed (screen) (lispterm::utf8 text))))))

(defun input ()
  (prog1 (babel:octets-to-string
          (apply #'concatenate '(vector (unsigned-byte 8)) (lispterm::session-input-head *session*))
          :encoding :utf-8)
    (setf (lispterm::session-input-head *session*) nil
          (lispterm::session-input-tail *session*) nil
          (lispterm::session-input-pending *session*) 0)))

(defun key (key &optional modifiers)
  (lispterm::session-event *session*
    (ltd:make-key-event :key key :modifiers modifiers :action :press
                        :text (when (characterp key) (string key))))
  (lispterm::session-event *session*
    (ltd:make-key-event :key key :modifiers modifiers :action :release))
  (input))

(defun mouse (action button row column &rest modifiers)
  "ROW and COLUMN count the cells of the window from zero."
  (lispterm::session-event *session*
    (ltd:make-mouse-event :action action :button button :modifiers modifiers
                          :x (+ 3 (* 8 column)) :y (+ 8 (* 16 row))))
  (input))

(defun drag (row column end-row end-column &rest modifiers)
  (incf *now* 1)
  (apply #'mouse :press 1 row column modifiers)
  (apply #'mouse :motion nil end-row end-column modifiers)
  (apply #'mouse :release 1 end-row end-column modifiers))

(defun primary () (engine:owned-selection (screen) :primary))
(defun grid () (lispterm::view-grid *session*))

(defun row-text (row &optional (grid (grid)))
  (string-right-trim
   " " (coerce (loop for column below (array-dimension grid 1)
                     for cell = (aref grid row column)
                     unless (zerop (ltd:cell-width cell)) collect (ltd:cell-char cell))
               'string)))

(defun inverted (row &optional (grid (grid)))
  "The columns of the window whose cells are highlighted in ROW."
  (loop for column below (array-dimension grid 1)
        when (ltd:cell-inverse (aref grid row column)) collect column))

(defmacro with-session ((&key (rows 6) (columns 20) profile) &body body)
  `(let ((*session* (lispterm::make-session nil ,rows ,columns
                                            (engine:make-profile :default ,@profile)))
         (*now* 100)
         (lispterm::*pointer-clock* (lambda () (* *now* internal-time-units-per-second))))
     (setf (lispterm::session-cell-width *session*) 8
           (lispterm::session-cell-height *session*) 16)
     ,@body))

(defun order (row) (engine:line-order (screen) (+ (engine:top-line (screen)) row)))

;;; Known lines

(defparameter *shalom* (coerce '(#\U+05E9 #\U+05DC #\U+05D5 #\U+05DD) 'string))
(defparameter *reversed-shalom* (reverse *shalom*))
(defparameter *salam* (coerce '(#\U+0633 #\U+0644 #\U+0627 #\U+0645) 'string))

(defun implicit-lines ()
  (with-session ()
    (output "abc " *shalom* " (x) 123")
    (check :word-in-latin (format nil "abc ~a (x) 123" *reversed-shalom*) (row-text 0))
    (check :order '(0 1 2 3 7 6 5 4 8 9)
           (coerce (subseq (engine:line-order-to-visual (order 0)) 0 10) 'list))
    (check :cursor-after-text '(0 16 t :block) (lispterm::view-cursor-state *session*))
    (output (esc "[1;6H"))
    (check :cursor-on-second-letter '(0 6 t :block) (lispterm::view-cursor-state *session*))
    (output (esc "[1;5H"))
    (check :cursor-on-first-letter '(0 7 t :block) (lispterm::view-cursor-state *session*)))
  (with-session ()
    (output *shalom* " (abc) 12")
    (check :brackets-stay-with-latin (format nil "~a (abc) 12" *reversed-shalom*) (row-text 0)))
  (with-session ()
    (output (esc "[2 k") *shalom* " (abc)")
    (check :right-to-left-paragraph
           (format nil "~10@a(abc) ~a" "" *reversed-shalom*) (row-text 0))
    (check :paragraph-direction t (engine:line-order-rtl-p (order 0)))
    (check :cursor-left-of-text '(0 9 t :block) (lispterm::view-cursor-state *session*)))
  (with-session ()
    (output (esc "[2 k") "(" *shalom* ")")
    (check :mirrored-brackets (format nil "~14@a(~a)" "" *reversed-shalom*) (row-text 0)))
  (with-session ()
    (output *salam*)
    (check :arabic-in-isolated-forms (reverse *salam*) (row-text 0)))
  (with-session ()
    (output "plain text" (newline) "more")
    (check :no-order nil (engine:line-orders (screen) 0 6))))

(defun autodetection ()
  (with-session ()
    (output (esc "[?2501h") *shalom* " abc" (newline) "abc " *shalom* (newline) "123" (newline)
            (esc "[2 k") "456" (newline) "x")
    (check :first-strong-right (format nil "~12@aabc ~a" "" *reversed-shalom*) (row-text 0))
    (check :first-strong-left (format nil "abc ~a" *reversed-shalom*) (row-text 1))
    (check :no-strong-falls-back-left "123" (row-text 2))
    (check :no-strong-falls-back-right (format nil "~17@a456" "") (row-text 3))
    (check :latin-in-fallback-right "x" (row-text 4))))

(defun explicit-mode ()
  (with-session ()
    (output (esc "[8l") *shalom* " (ab)" (newline) (esc "[2 k") "ab (x) " *shalom* (newline)
            (esc "[8h") (esc "[ k") "abc")
    (check :explicit-left-as-sent (format nil "~a (ab)" *shalom*) (row-text 0))
    (check :explicit-left-has-no-order nil (order 0))
    (check :explicit-right-reversed (format nil "~9@a~a (x) ba" "" *reversed-shalom*) (row-text 1))
    (check :implicit-again "abc" (row-text 2))))

(defun wrapped-paragraphs ()
  (with-session (:columns 8)
    ;; The digits at the start of the second row follow a right-to-left letter of
    ;; the first, so the row is not as sent though it has no such letter itself.
    (output "abcdef" (subseq *shalom* 0 2) " 12 xy" (newline) " 12 xy")
    (check :first-row (format nil "abcdef~a" (reverse (subseq *shalom* 0 2))) (row-text 0))
    (check :second-row-takes-part "12  xy" (row-text 1))
    (check :same-text-alone " 12 xy" (row-text 2))
    (check :alone-has-no-order nil (order 2)))
  (with-session (:columns 8 :rows 4)
    (let ((engine:*bidi-paragraph-limit* 3))
      (output (make-string 30 :initial-element (char *shalom* 0)))
      (check :too-long-as-sent nil (engine:line-orders (screen) (engine:first-line (screen)) 4)))))

(defun wide-and-combining ()
  (with-session ()
    (output (subseq *shalom* 0 2) (string #\U+6F22) (string #\U+05B4) (subseq *shalom* 2) " a"
            (string #\U+0301))
    (let ((grid (grid)))
      (check :wide-kept-whole '(2 0) (list (ltd:cell-width (aref grid 0 2))
                                           (ltd:cell-width (aref grid 0 3))))
      (check :wide-character #\U+6F22 (ltd:cell-char (aref grid 0 2)))
      (check :mark-stays-on-its-letter '(#\U+0301) (ltd:cell-combining (aref grid 0 7)))
      (check :order '(1 0 2 3 5 4 6 7)
             (coerce (subseq (engine:line-order-to-visual (order 0)) 0 8) 'list)))))

(defun double-width-lines ()
  (with-session ()
    (output (esc "#6") "ab " *shalom*)
    (check :half-the-columns 10 (length (engine:line-order-to-visual (order 0))))
    (check :reordered (format nil "ab ~a" *reversed-shalom*) (row-text 0))))

(defun profile-off ()
  (with-session (:profile (:bidi nil))
    (output (esc "[2 k") "abc " *shalom*)
    (check :as-sent (format nil "abc ~a" *shalom*) (row-text 0))
    (check :no-orders nil (engine:line-orders (screen) 0 6))
    (check :arrow-not-swapped (esc "[D") (key :left))))

;;; Pointer, keys and search

(defun mouse-reports ()
  (with-session ()
    (output "ab " *shalom* " cd" (esc "[?1000h") (esc "[?1006h"))
    (check :latin-cell (format nil "~a~a" (esc "[<0;2;1M") (esc "[<0;2;1m"))
           (concatenate 'string (mouse :press 1 0 1) (mouse :release 1 0 1)))
    (check :leftmost-letter-is-the-last (esc "[<0;7;1M") (mouse :press 1 0 3))
    (check :rightmost-letter-is-the-first (esc "[<0;4;1M") (mouse :press 1 0 6))
    (mouse :release 1 0 6)
    (output (esc "[?1016h"))
    (check :pixels-follow-the-cell (esc "[<0;~D;9M" (+ 1 3 (* 8 6))) (mouse :press 1 0 3))))

(defun arrow-keys ()
  (with-session ()
    (output *shalom*)
    (check :left-to-right-paragraph (list (esc "[D") (esc "[C")) (list (key :left) (key :right)))
    (output (newline) (esc "[2 k") "abc")
    (check :right-to-left-paragraph (list (esc "[C") (esc "[D")) (list (key :left) (key :right)))
    (check :up-and-home-as-ever (list (esc "[A") (esc "[H")) (list (key :up) (key :home)))
    (check :with-control (esc "[1;5C") (key :left '(:control)))
    (output (esc "[?1h"))
    (check :application-cursor-keys (esc "OC") (key :left))
    (output (esc "[?1l") (esc "[?1243l"))
    (check :swapping-off (list (esc "[D") (esc "[C")) (list (key :left) (key :right)))
    (output (esc "[?1243h") (newline) (esc "[ k") (esc "[?2501h") *shalom*)
    (check :detected-direction (esc "[C") (key :left))
    (output (newline) (esc "[8l") (esc "[2 k") "x")
    (check :explicit-right-to-left (esc "[C") (key :left))))

(defun selecting ()
  (with-session ()
    (output "ab " *shalom* " cd")
    (drag 0 3 0 7)
    (check :word-dragged-across *shalom* (primary))
    (check :word-highlighted '(3 4 5 6) (inverted 0))
    (drag 0 7 0 3)
    (check :dragged-back *shalom* (primary))
    (drag 0 0 0 2)
    (check :latin-as-ever "ab" (primary))
    (drag 0 4 0 6)
    (check :inside-the-word (subseq *shalom* 1 3) (primary))
    (check :inside-highlighted '(4 5) (inverted 0))
    (incf *now* 1)
    (mouse :press 1 0 4) (mouse :release 1 0 4)
    (incf *now* 1/10)
    (mouse :press 1 0 4) (mouse :release 1 0 4)
    (check :double-click-takes-the-word *shalom* (primary))
    (drag 0 4 0 6 :control)
    (check :rectangle-highlights-what-is-drawn '(4 5) (inverted 0))
    (check :rectangle-text (subseq *shalom* 1 3) (primary))))

(defun keyboard-selection ()
  (with-session ()
    (output "ab " *shalom* (esc "[1;1H"))
    (lispterm::session-toggle-selection-mode *session*)
    (check :starts-at-the-cursor '(0) (inverted 0))
    (let ((visited (loop repeat 8
                         do (lispterm::session-move-keyboard-cursor *session* :right)
                         collect (first (inverted 0)))))
      (check :right-goes-right-on-the-window '(1 2 3 4 5 6 7 8) visited))
    (check :cell-of-the-text '(0 . 8)
           (let ((point (lispterm::keyboard-point (view) (screen))))
             (cons (- (car point) (engine:top-line (screen))) (cdr point))))
    (lispterm::session-move-keyboard-cursor *session* :left)
    (lispterm::session-move-keyboard-cursor *session* :left)
    (check :left-into-the-word '(6) (inverted 0))
    (lispterm::session-toggle-keyboard-selection *session* :block)
    (lispterm::session-move-keyboard-cursor *session* :left)
    (check :rectangle-from-the-keyboard '(5 6) (inverted 0))))

(defun searching ()
  (with-session ()
    (output "ab " *shalom* " cd")
    (lispterm::session-search *session*)
    (lispterm::session-search-takes-text *session* (subseq *shalom* 0 2))
    (let ((grid (grid)))
      (check :match-where-it-is-drawn '(5 6)
             (loop for column below 20
                   when (eql (cdr lispterm::*current-match-colors*)
                             (ltd:cell-bg (aref grid 0 column)))
                     collect column))
      (check :prompt-as-typed t
             (and (search (subseq *shalom* 0 2)
                          (row-text (lispterm::search-prompt-row (view) (screen)) grid))
                  t)))))

(defun shaper-hook ()
  (with-session ()
    (output "ab " *shalom* (newline) "plain")
    (let* ((calls '())
           (lispterm.engine.bidi:*shaper*
             (lambda (cells levels)
               (push (list (map 'string #'ltd:cell-char (subseq cells 0 7))
                           (coerce (subseq levels 0 7) 'list))
                     calls))))
      (grid)
      (check :called-for-reordered-rows-only
             (list (list (format nil "ab ~a" *reversed-shalom*) '(0 0 0 1 1 1 1)))
             calls))))

(defun osc (control &rest arguments) (format nil "~C]~?~C\\" #\Esc control arguments #\Esc))

(defun opened ()
  "The links the session wants opened since this was last asked."
  (loop for (argv) in (shiftf (lispterm::session-programs *session*) nil)
        collect (car (last argv))))

(defun control-click (row column)
  (incf *now* 1)
  (mouse :press 1 row column :control)
  (mouse :release 1 row column :control)
  (opened))

(defun underlined (row)
  (let ((grid (grid)))
    (loop for column below (array-dimension grid 1)
          when (ltd:cell-underline (aref grid row column)) collect column)))

(defun links ()
  "The link under the pointer is that of the character drawn there."
  (with-session ()
    (output "ab " (osc "8;;https://b.example/") *shalom* (osc "8;;") " cd")
    (check :leftmost-letter '("https://b.example/") (control-click 0 3))
    (check :rightmost-letter '("https://b.example/") (control-click 0 6))
    (check :space-before nil (control-click 0 2))
    (check :space-after nil (control-click 0 7))
    (mouse :motion nil 0 4 :control)
    (check :underlined-where-drawn '(3 4 5 6) (underlined 0)))
  (with-session ()
    ;; A link over the last two letters and the Latin after them: two places on the window.
    (output (subseq *shalom* 0 2) (osc "8;;https://c.example/") (subseq *shalom* 2) "xy" (osc "8;;")
            " z")
    (check :drawn (format nil "~axy z" *reversed-shalom*) (row-text 0))
    (check :first-part '("https://c.example/") (control-click 0 0))
    (check :second-part '("https://c.example/") (control-click 0 5))
    (check :between-them nil (control-click 0 2))
    (mouse :motion nil 0 0 :control)
    (check :both-parts-underlined '(0 1 4 5) (underlined 0)))
  (with-session (:columns 24)
    (output (esc "[2 k") "http://a.example/x")
    (check :flush-right (format nil "~6@ahttp://a.example/x" "") (row-text 0))
    (check :text-link-in-a-right-to-left-paragraph '("http://a.example/x") (control-click 0 6))
    (check :its-end '("http://a.example/x") (control-click 0 23))
    (check :left-of-it nil (control-click 0 5))
    (mouse :motion nil 0 10 :control)
    (check :underlined (loop for column from 6 to 23 collect column) (underlined 0))))

(defun link-properties ()
  "On generated lines of both directions with an OSC 8 link over part of the text, a
click with Control on any column of the window opens the link exactly when the
character drawn there was written under it, and those columns are underlined."
  (dotimes (trial 300)
    (let* ((state (sb-ext:seed-random-state (+ *seed* trial)))
           (columns (+ 12 (random 20 state)))
           (text (mixed-text state (- columns 2)))
           (from (random (length text) state))
           (to (+ from 1 (random (- (length text) from) state)))
           (label (list :seed *seed* :trial trial)))
      (with-session (:rows 3 :columns columns)
        (output (random-element (list "" (esc "[2 k") (esc "[?2501h")) state)
                (subseq text 0 from) (osc "8;;https://l.example/") (subseq text from to)
                (osc "8;;") (subseq text to))
        (let* ((order (order 0))
               (line (engine:text-line (screen) (engine:top-line (screen))))
               (linked (loop for shown below columns
                             when (engine:cell-hyperlink
                                   (engine:text-line-cell line (engine:logical-column order shown)))
                               collect shown)))
          (dotimes (probe 6)
            (let ((shown (random columns state)))
              (check (list label :click shown)
                     (and (member shown linked) '("https://l.example/"))
                     (control-click 0 shown))))
          (when linked
            (mouse :motion nil 0 (first linked) :control)
            (check (list label :underlined) linked (underlined 0))))))))

;;; Generated screens

(defparameter *alphabets*
  (list "abcxyz" "abcxyz"
        (coerce (loop for code from #x5D0 to #x5EA collect (code-char code)) 'string)
        (coerce (loop for code from #x627 to #x64A collect (code-char code)) 'string)
        "0123456789" (coerce (loop for code from #x660 to #x669 collect (code-char code)) 'string)
        "   " "   " ".,:-+/%$#" "()[]{}<>" (coerce '(#\U+6F22 #\U+5B57 #\U+FF21) 'string)))

(defparameter *left-alphabets* (list "abcxyz" "0123456789" "   " ".,:-+/%$#" "()[]{}<>"
                                     (coerce '(#\U+6F22 #\U+5B57 #\U+FF21) 'string)))

(defun random-element (sequence state) (elt sequence (random (length sequence) state)))

(defun mixed-text (state length &optional (alphabets *alphabets*))
  "LENGTH characters of both directions, with wide ones and combining marks."
  (with-output-to-string (out)
    (loop with alphabet = (random-element alphabets state)
          repeat length
          do (when (zerop (random 4 state)) (setf alphabet (random-element alphabets state)))
             (write-char (random-element alphabet state) out)
             (when (zerop (random 12 state))
               (write-char (random-element '(#\U+0301 #\U+05B4 #\U+064E) state) out)))))

(defun generated-output (state columns &key (alphabets *alphabets*) (modes-p t))
  "Paragraphs, some of which wrap, each perhaps after a change of the modes."
  (with-output-to-string (out)
    (dotimes (paragraph (+ 2 (random 6 state)))
      (when (and modes-p (zerop (random 2 state)))
        (write-string (random-element (list (esc "[ k") (esc "[1 k") (esc "[2 k") (esc "[2 k")
                                            (esc "[?2501h") (esc "[?2501l") (esc "[8l")
                                            (esc "[8h") (esc "[8h"))
                                      state)
                      out))
      (write-string (mixed-text state (random (* 2 columns) state) alphabets) out)
      (write-string (newline) out))
    (write-string (mixed-text state (random columns state) alphabets) out)))

(defun line-cells (line)
  (loop for column below (engine:text-line-columns (screen) line)
        collect (engine:text-line-cell line column)))

(defun check-order (label line order)
  "The two maps of ORDER are each other's inverse, and no character is parted."
  (let* ((to-visual (engine:line-order-to-visual order))
         (to-logical (engine:line-order-to-logical order))
         (count (engine:text-line-columns (screen) line)))
    (check (list label :lengths) (list count count) (list (length to-visual) (length to-logical)))
    (check (list label :visual-of-logical) t
           (loop for column below count
                 always (eql column (aref to-logical (aref to-visual column)))))
    (check (list label :logical-of-visual) t
           (loop for column below count
                 always (eql column (aref to-visual (aref to-logical column)))))
    (check (list label :characters-whole) t
           (loop for column from 1 below count
                 always (or (plusp (engine:cell-width (engine:text-line-cell line column)))
                            (= (aref to-visual column) (1+ (aref to-visual (1- column)))))))))

(defun plain-grid (output rows columns)
  "The grid of a window that shows the same OUTPUT as it was sent."
  (with-session (:rows rows :columns columns :profile (:bidi nil))
    (output output)
    (grid)))

(defun check-grid (label plain rows columns)
  "Each row of the window is the row as sent, with its cells where the order puts
them and with nothing changed but the characters that have a mirror image and the
mark of the cells that read right to left."
  (let ((grid (grid)))
    (dotimes (row rows)
      (let ((order (order row)))
        (dotimes (column columns)
          (let* ((shown (aref grid row column))
                 (sent (aref plain row (engine:logical-column order column)))
                 (mirror (and (engine:column-rtl-p order (engine:logical-column order column))
                              (lispterm.engine.bidi:mirrored-character (ltd:cell-char sent)))))
            (when mirror (setf (ltd:cell-char sent) mirror))
            (setf (ltd:cell-rtl sent)
                  (and (engine:column-rtl-p order (engine:logical-column order column)) t))
            (unless (equalp shown sent)
              (check (list label :row row :column column) sent shown))))
        (check (list label :wide-pairs row) t
               (loop for column below columns
                     for cell = (aref grid row column)
                     always (or (/= 2 (ltd:cell-width cell))
                                (= column (1- (length (or (and order (engine:line-order-to-visual
                                                                      order))
                                                          (make-array columns)))))
                                (>= (1+ column) columns)
                                (zerop (ltd:cell-width (aref grid row (1+ column)))))))))
    (incf *checks*)))

(defun order-properties ()
  (dotimes (trial 500)
    (let* ((state (sb-ext:seed-random-state (+ *seed* trial)))
           (rows (+ 3 (random 8 state))) (columns (+ 6 (random 30 state)))
           (output (generated-output state columns))
           (label (list :seed *seed* :trial trial)))
      (with-session (:rows rows :columns columns)
        (output output)
        (loop for number from (engine:first-line (screen))
                below (+ (engine:top-line (screen)) rows)
              for order = (engine:line-order (screen) number)
              do (when order
                   (check-order label (engine:text-line (screen) number) order)))
        (check-grid label (plain-grid output rows columns) rows columns)
        (check (list label :cursor)
               (engine:visual-column (order (engine:cursor-row (screen)))
                                     (engine:cursor-column (screen)))
               (second (lispterm::view-cursor-state *session*)))
        ;; Scrolled back, the rows are those of the scrollback, in the same way.
        (when (plusp (engine:top-line (screen)))
          (lispterm::scroll-view (view) (screen) (1+ (random (engine:top-line (screen)) state)))
          (let ((grid (grid)) (first (lispterm::view-first-line (view) (screen))))
            (dotimes (row rows)
              (let ((order (engine:line-order (screen) (+ first row)))
                    (line (engine:text-line (screen) (+ first row))))
                (check (list label :scrolled row) t
                       (loop for column below (engine:text-line-columns (screen) line)
                             for cell = (engine:text-line-cell line column)
                             for shown = (aref grid row (engine:visual-column order column))
                             always (and (eql (engine:cell-width cell) (ltd:cell-width shown))
                                         (or (eql (engine:cell-character cell)
                                                  (ltd:cell-char shown))
                                             (eql (lispterm.engine.bidi:mirrored-character
                                                   (engine:cell-character cell))
                                                  (ltd:cell-char shown))))))))))))))

(defun left-to-right-properties ()
  "Without a right-to-left character or direction nothing is reordered, whatever
the other modes are, and the window shows exactly what it showed before."
  (dotimes (trial 400)
    (let* ((state (sb-ext:seed-random-state (+ *seed* trial)))
           (rows (+ 3 (random 8 state))) (columns (+ 6 (random 30 state)))
           (output (concatenate
                    'string
                    (random-element (list "" (esc "[1 k") (esc "[?2501h") (esc "[ k")) state)
                    (generated-output state columns :alphabets *left-alphabets* :modes-p nil)
                    (esc "[7m") "x" (esc "[m")))
           (label (list :seed *seed* :trial trial)))
      (with-session (:rows rows :columns columns)
        (output output)
        (check (list label :no-orders) nil
               (engine:line-orders (screen) (engine:first-line (screen))
                                   (+ rows (- (engine:top-line (screen))
                                              (engine:first-line (screen))))))
        (check (list label :same-grid) t (equalp (plain-grid output rows columns) (grid)))
        (check (list label :same-cursor)
               (list (engine:cursor-row (screen)) (engine:cursor-column (screen)))
               (subseq (lispterm::view-cursor-state *session*) 0 2))))))

(defun text-cells (row)
  "The cells of ROW that hold text: (COLUMN . WIDTH) for each character."
  (let ((line (engine:text-line (screen) (+ (engine:top-line (screen)) row))))
    (loop for column to (engine:text-line-last-column (screen) line)
          for width = (engine:cell-width (engine:text-line-cell line column))
          when (plusp width) collect (cons column width))))

(defun pointer-properties ()
  "Mouse reports name the cell of the text under the pointer; a drag along a line
selects the text between the first and the last cell it went over; a rectangle
highlights the columns of the window; the keyboard's cursor steps along the window."
  (dotimes (trial 400)
    (let* ((state (sb-ext:seed-random-state (+ *seed* trial)))
           (rows 4) (columns (+ 10 (random 20 state)))
           (label (list :seed *seed* :trial trial)))
      (with-session (:rows rows :columns columns)
        (output (random-element (list "" (esc "[2 k") (esc "[?2501h")) state)
                (mixed-text state (1- (floor columns 2))) (newline)
                (mixed-text state (1- (floor columns 2))))
        (let* ((row (random 2 state)) (order (order row)) (cells (text-cells row)))
          (when (rest cells)
            ;; Mouse reports
            (output (esc "[?1000h") (esc "[?1006h"))
            (let ((shown (random columns state)))
              (check (list label :report shown)
                     (esc "[<0;~D;~DM" (1+ (engine:logical-column order shown)) (1+ row))
                     (mouse :press 1 row shown))
              (mouse :release 1 row shown))
            (output (esc "[?1000l") (esc "[?1006l"))
            ;; A drag between two characters of the text
            (let* ((from (engine:visual-column order (car (random-element cells state))))
                   (to (engine:visual-column order (car (random-element cells state))))
                   (first (engine:logical-column order (min from to)))
                   (last (engine:logical-column order (max (min from to) (1- (max from to)))))
                   (line (engine:text-line (screen) (+ (engine:top-line (screen)) row)))
                   (expected
                     (unless (= from to)
                       (loop for (column . width) in cells
                             when (and (<= (lispterm::whole-cell-column
                                            (screen) line (min first last) :start)
                                           column)
                                       (<= column (max first last)))
                               append (loop for part below width
                                            collect (engine:visual-column order (+ column part)))))))
              (drag row from row to)
              (check (list label :drag from to) (sort (copy-list expected) #'<) (inverted row)))
            ;; A rectangle
            (let* ((from (random columns state)) (to (random columns state))
                   (low (min from to)) (high (max from to)))
              (drag 0 from 1 to :control)
              (dotimes (at 2)
                (let ((marked (inverted at)) (grid (grid)))
                  ;; A rectangle over no text at all selects nothing.
                  (check (list label :rectangle at from to) t
                         (and (or (not (lispterm::view-selection (view)))
                                  (subsetp (loop for column from low below high collect column)
                                           marked))
                              (every (lambda (column) (<= (1- low) column high)) marked)
                              (loop for column in marked
                                    for cell = (aref grid at column)
                                    always (or (/= 2 (ltd:cell-width cell))
                                               (>= (1+ column) columns)
                                               (member (1+ column) marked))))))))
            (incf *now* 1)
            (mouse :press 1 3 0) (mouse :release 1 3 0)
            ;; Steps of the keyboard's cursor
            (output (esc "[~D;1H" (1+ row)))
            (lispterm::session-toggle-selection-mode *session*)
            (dotimes (step 12)
              (let* ((before (first (inverted row)))
                     (motion (if (zerop (random 2 state)) :left :right))
                     (width (length (inverted row))))
                (lispterm::session-move-keyboard-cursor *session* motion)
                (let ((after (inverted row)))
                  (check (list label :step step motion) t
                         (and after
                              (if (eq motion :right)
                                  (or (= (first after) (+ before width))
                                      (and (= (first after) before) (>= (+ before width) columns)))
                                  (or (= (+ (first after) (length after)) before)
                                      (and (= (first after) before) (zerop before)))))))))
            (lispterm::session-toggle-selection-mode *session*)))))))

(defun robustness-properties ()
  "Any output, any size and any pointer or key event: nothing signals."
  (dotimes (trial 300)
    (let* ((state (sb-ext:seed-random-state (+ *seed* trial)))
           (rows (+ 1 (random 6 state))) (columns (+ 1 (random 12 state))))
      (with-session (:rows rows :columns columns)
        (handler-case
            (dotimes (step 12)
              (output (generated-output state columns))
              (case (random 6 state)
                (0 (output (esc "#~D" (random-element '(3 4 5 6) state))))
                (1 (lispterm::session-resize *session* (+ 1 (random 6 state))
                                             (+ 1 (random 12 state))))
                (2 (output (esc "[?1049~A" (random-element '("h" "l") state))))
                (3 (drag (random rows state) (random 14 state) (random rows state)
                         (random 14 state)))
                (4 (lispterm::session-toggle-selection-mode *session*)
                   (lispterm::session-move-keyboard-cursor
                    *session* (random-element '(:left :right :up :down) state)))
                (t (key (random-element '(:left :right) state))))
              (grid)
              (lispterm::view-cursor-state *session*))
          (error (condition)
            (check (list :seed *seed* :trial trial :robust) nil condition)))
        (incf *checks*)))))

(defun run-tests ()
  (setf *checks* 0 *failures* 0)
  (implicit-lines)
  (autodetection)
  (explicit-mode)
  (wrapped-paragraphs)
  (wide-and-combining)
  (double-width-lines)
  (profile-off)
  (mouse-reports)
  (arrow-keys)
  (selecting)
  (keyboard-selection)
  (searching)
  (shaper-hook)
  (links)
  (link-properties)
  (order-properties)
  (left-to-right-properties)
  (pointer-properties)
  (robustness-properties)
  (unless (zerop *failures*)
    (error "~D of ~D bidi checks failed (seed ~D)" *failures* *checks* *seed*))
  (format t "~&(:bidi-checks ~D :seed ~D :passed T)~%" *checks* *seed*))
