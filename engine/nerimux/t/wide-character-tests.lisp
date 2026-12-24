(in-package #:nerimux/test/terminal)

;;; The two halves of a wide character live and die together.

(defun lone-halves (cells width)
  "The indices in CELLS, rows of WIDTH cells, of halves of wide characters without the other."
  (loop for index below (length cells)
        for cell = (aref cells index)
        for column = (mod index width)
        for tail-p = (nerimux/terminal/types:wide-tail-p cell)
        when (or (and tail-p
                      (or (zerop column) (/= 2 (cell-width (aref cells (1- index))))))
                 (and (= 2 (cell-width cell))
                      (or (= column (1- width))
                          (not (nerimux/terminal/types:wide-tail-p (aref cells (1+ index)))))))
          collect index))

(defun check-no-lone-halves (screen what)
  (flet ((check-cells (cells width where)
           (let ((halves (lone-halves cells width)))
             (when halves (error "~A: lone halves at ~A of ~A" what halves where)))))
    (check-cells (nerimux/terminal/types:screen-cells screen) (screen-width screen) :grid)
    (let ((other (nerimux/terminal/types:screen-alt-cells screen)))
      (when other (check-cells other (screen-width screen) :other-screen)))
    (dolist (line (nerimux/terminal/types:screen-scrollback screen))
      (check-cells line (length line) :scrollback))))

(defun random-wide-edit (width height)
  "Text or a control that writes, moves, erases or changes the size of a line."
  (flet ((column () (1+ (random width)))
         (row () (1+ (random height))))
    (ecase (random 16)
      ((0 1 2) (string (one-of #\漢 #\字 #\か #\😀)))
      (3 (one-of "a" "bc" "漢字漢" (format nil "e~C" (code-char #x301))
                 (format nil "☁~C" (code-char #xFE0F)) (format nil "😀~C" (code-char #xFE0E))))
      ((4 5) (esc "[~D;~DH" (row) (column)))
      ((6 7) (esc (one-of "#3" "#4" "#5" "#6")))
      (8 (esc "[~D~A" (random 4) (one-of "J" "K" "?J" "?K")))
      (9 (esc "[~D~A" (random 5) (one-of "@" "P" "X" "L" "M" "S" "T" "b" "'}" "'~")))
      (10 (esc (one-of "[4h" "[4l" "[?7l" "[?7h" "[?69h" "[?69l" "[?2027h" "[?2027l")))
      (11 (esc (one-of "[?1049h" "[?1049l" "[1\"q" "[0\"q" "D" "M" "7" "8")))
      (12 (let ((left (column))) (esc "[~D;~Ds" left (+ left (random width)))))
      (13 (esc "[~D;~D;~D;~D;1;~D;~D;1$v" (row) (column) (row) (column) (row) (column)))
      (14 (esc "[~A~D;~D;~D;~D~A" (one-of "" "65;") (row) (column) (row) (column)
               (one-of "$z" "$x" "${")))
      (15 (one-of (format nil "~C~C" #\Return #\Newline) (string #\Backspace) (string #\Tab)
                  (esc "]66;s=2;漢~C" (code-char 7)))))))

(describe "terminal-suite/wide-character-halves"

  (it "overwriting the half before the middle of a double width line takes the hidden half too"
    (dolist (text '("a" "漢"))
      (with-screen (s 14 2)
        (utf8-feed s (format nil "~A漢~A~A~A~A" (esc "[1;7H") (esc "#6") (esc "[1;7H") text (esc "#5")))
        (check-no-lone-halves s text)
        (expect (= 1 (cell-width (cell-at s 7 0))))
        (expect (char= #\Space (char-at s 7 0))))))

  (it "a wide character that doubling its line hides in part comes back whole"
    (with-screen (s 14 2)
      (utf8-feed s (format nil "~A漢~A~A" (esc "[1;7H") (esc "#6") (esc "#5")))
      (expect (= 2 (cell-width (cell-at s 6 0))))
      (expect (= 0 (cell-width (cell-at s 7 0))))))

  (it "a line of one column holds a wide character as a narrow one"
    (dolist (width '(1 2 3))
      (with-screen (s width 2)
        (utf8-feed s (format nil "~A漢~A" (esc "#6") (esc "#5")))
        (check-no-lone-halves s width))))

  (it "no half is ever left alone after any writes, edits, line sizes and window sizes"
    (for-each-seed (seed 1500)
      (let* ((width (one-of 1 2 3 7 14 15)) (height (one-of 2 5)) (s (make-screen width height)))
        (loop repeat 40
              do (if (zerop (random 25))
                     (funcall (one-of #'nerimux/terminal:screen-resize
                                      #'nerimux/terminal:resize-screen-window)
                              s (setf width (1+ (random 16))) (setf height (1+ (random 5))))
                     (let ((edit (random-wide-edit width height)))
                       (utf8-feed s edit)
                       (check-no-lone-halves s edit))))
        (check-no-lone-halves s :end)))))
