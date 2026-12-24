(in-package #:nerimux/test/terminal)

;;; What the window does with links, shell integration and notifications starts from the
;;; state checked here.  A failing property names its seed.

(defmacro for-each-seed ((seed count) &body body)
  `(loop for ,seed from 1 to ,count
         do (let ((*random-state* (sb-ext:seed-random-state ,seed)))
              (handler-case (progn ,@body)
                (error (condition) (error "seed ~D: ~A" ,seed condition))))))

(defun link-at (screen x y) (nerimux/terminal:cell-hyperlink (cell-at screen x y)))
(defun notifications (screen) (nerimux/terminal:take-desktop-notifications screen))
(defun one-of (&rest choices) (elt choices (random (length choices))))

(describe "terminal-suite/hyperlinks"

  (it "cells written under one OSC 8 hold the same string, and another OSC 8 another"
    (with-screen (s 20 3)
      (feed s (osc "8;;http://a/"))
      (feed s "ab")
      (feed s (osc "8;;http://a/"))
      (feed s "c")
      (feed s (osc "8;;"))
      (feed s "d")
      (expect (equal "http://a/" (link-at s 0 0)))
      (expect (eq (link-at s 0 0) (link-at s 1 0)))
      (expect (not (eq (link-at s 1 0) (link-at s 2 0))))
      (expect (null (link-at s 3 0)))
      (expect (equal "http://a/" (lispterm.engine:cell-hyperlink (cell-at s 2 0))))))

  (it "an id joins the parts of a link, for the same URI only"
    (with-screen (s 20 3)
      (loop for (id uri) in '(("x" "http://a/") ("x" "http://a/") ("y" "http://a/") ("x" "http://b/"))
            do (feed s (osc "8;foo=1:id=~A;~A" id uri))
               (feed s "a"))
      (expect (eq (link-at s 0 0) (link-at s 1 0)))
      (expect (not (eq (link-at s 1 0) (link-at s 2 0))))
      (expect (equal "http://b/" (link-at s 3 0)))))

  (it "RIS ends a link"
    (with-screen (s 20 3)
      (feed s (osc "8;;http://a/"))
      (feed s (esc "c"))
      (feed s "a")
      (expect (null (link-at s 0 0))))))

(describe "terminal-suite/working-directory-host"
  (it "OSC 7 keeps the host its URL names"
    (loop for (body path host) in '(("file://box/home/u%20x" "/home/u x" "box")
                                    ("file:///tmp" "/tmp" nil) ("/tmp" "/tmp" nil)
                                    ("file://box" "/" "box"))
          do (with-screen (s 20 3)
               (feed s (osc "7;~A" body))
               (expect (equal (list path host)
                              (multiple-value-list (lispterm.engine:working-directory s))))))))

(describe "terminal-suite/alternate-scroll"
  (it "mode 1007 is off at start, is reported, saved and restored, and RIS resets it"
    (with-screen (s 20 3)
      (flet ((report () (feed s (csi "?1007$" #\p)) (first (replies s))))
        (expect (equal (csi "?1007;2$" #\y) (report)))
        (feed s (csi "?1007" #\h))
        (expect (equal (csi "?1007;1$" #\y) (report)))
        (feed s (csi "?1007" #\s))
        (feed s (csi "?1007" #\l))
        (feed s (csi "?1007" #\r))
        (expect (equal (csi "?1007;1$" #\y) (report)))
        (feed s (esc "c"))
        (expect (equal (csi "?1007;2$" #\y) (report))))))

  (it "the wheel sends keys on the alternate screen without mouse tracking"
    (let ((s (make-screen 20 3 :profile (nerimux/terminal:make-profile :default :alternate-scroll t))))
      (expect (not (lispterm.engine:wheel-sends-keys-p s)))
      (feed s (csi "?1049" #\h))
      (expect (lispterm.engine:wheel-sends-keys-p s))
      (feed s (csi "?1000" #\h))
      (expect (not (lispterm.engine:wheel-sends-keys-p s))))))

;;; OSC 133

(defun newline-text () (format nil "~C~C" #\Return #\Newline))

(describe "terminal-suite/semantic-zones"

  (it "finds the prompts and the last output that has text"
    (with-screen (s 20 4)
      (dolist (text (list (osc "133;A") "$ " (osc "133;B") "ls" (newline-text)
                          (osc "133;C") "one" (newline-text) "two" (newline-text) (osc "133;D;0")
                          (osc "133;A;aid=1") "$ " (osc "133;B") "true" (newline-text)
                          (osc "133;C") (osc "133;D")
                          (osc "133;A") "$ " (osc "133;B")))
        (feed s text))
      (expect (equal '(0 3 4) (nerimux/terminal:screen-prompt-lines s)))
      (expect (equal '((1 . 0) (2 . 3))
                     (multiple-value-list (nerimux/terminal:screen-last-output s))))))

  (it "continuation prompts start no prompt"
    (with-screen (s 20 4)
      (feed s (osc "133;A"))
      (feed s "$ ")
      (feed s (newline-text))
      (feed s (osc "133;A;k=s"))
      (feed s "> ")
      (expect (equal '(0) (nerimux/terminal:screen-prompt-lines s)))))

  (it "a scrolled session keeps every prompt and the bounds of the last output"
    (for-each-seed (seed 400)
      (with-screen (s 24 (+ 2 (random 6)))
        (let ((line 0) (prompts '()) (output nil))
          (flet ((new-line () (feed s (newline-text)) (incf line))
                 (noise () (feed s (one-of "" "" (csi "1;31" #\m) (osc "2;title") (osc "133;Z")
                                           (osc "133") (csi "" #\K)))))
            (loop repeat (random 14)
                  do (feed s (osc "133;A~A" (one-of "" ";aid=7;cl=m")))
                     (push line prompts)
                     (feed s "~/src")
                     (when (zerop (random 3)) (new-line) (noise))
                     (feed s "$ ")
                     (feed s (osc "133;B"))
                     (noise)
                     (feed s (one-of "" "ls" "make all"))
                     (new-line)
                     (feed s (osc "133;C"))
                     (let ((lines (random 5)))
                       (loop for number from 1 to lines
                             for text = (one-of "x" "a b" "out put")
                             do (noise)
                                (feed s text)
                                (when (= number 1) (setf output (list (cons line 0) nil)))
                                (setf (second output) (cons line (length text)))
                                (new-line)))
                     (feed s (osc "133;D;0"))))
          (when (zerop (random 4)) (feed s (csi "3" #\J)))
          (let ((first (nerimux/terminal:screen-first-line s)))
            (expect (equal (remove-if (lambda (number) (< number first)) (reverse prompts))
                           (nerimux/terminal:screen-prompt-lines s)))
            (when (and output (>= (car (first output)) first))
              (expect (equal output
                             (multiple-value-list (nerimux/terminal:screen-last-output s))))))))))

  (it "wrapping lines again for a new width keeps each prompt and the last output"
    (for-each-seed (seed 200)
      (with-screen (s 40 (+ 3 (random 8)))
        (let ((commands (1+ (random 6))) (text ""))
          (loop for command below commands
                do (feed s (osc "133;A"))
                   (feed s (format nil "prompt~D> " command))
                   (feed s (osc "133;B"))
                   (feed s "a command")
                   (feed s (newline-text))
                   (feed s (osc "133;C"))
                   (setf text (format nil "output ~D that is long enough to wrap" command))
                   (feed s text)
                   (feed s (osc "133;D"))
                   (feed s (newline-text)))
          (loop repeat 3 do (lispterm.engine:resize s (+ 3 (random 8)) (+ 8 (random 40)) :window-p t))
          (flet ((text-from (point count)
                   (let ((out '()))
                     (loop for number from (car point) while (< (length out) count)
                           for line = (nerimux/terminal:screen-text-line s number)
                           do (loop for column from (if (= number (car point)) (cdr point) 0)
                                      to (nerimux/terminal:text-line-last-column line)
                                    do (push (cell-char (nerimux/terminal:text-line-cell line column)) out)))
                     (subseq (coerce (reverse out) 'string) 0 count))))
            (expect (equal (loop for command below commands collect (format nil "prompt~D" command))
                           (loop for number in (nerimux/terminal:screen-prompt-lines s)
                                 collect (text-from (cons number 0) 7))))
            (let ((start (nerimux/terminal:screen-last-output s)))
              (expect (equal text (text-from start (length text))))))))))

  (it "random output leaves zones that lie on their marks"
    (for-each-seed (seed 400)
      (with-screen (s (+ 1 (random 20)) (+ 1 (random 6)))
        (loop repeat 60
              do (feed s (case (random 12)
                           ((0 1 2) (osc "133;~A" (one-of "A" "B" "C" "D" "A;k=s" "P;k=i" "I")))
                           (3 (newline-text))
                           (4 (csi (one-of "" "1" "2" "3") #\J))
                           (5 (csi (format nil "~D;~D" (random 8) (random 24)) #\H))
                           (6 (csi (random 4) (one-of #\L #\M #\S #\T #\@ #\P)))
                           (7 (one-of (csi "?1049" #\h) (csi "?1049" #\l) (esc "c") (esc "#8")
                                      (csi "?69" #\h) (csi "2;5" #\s) (csi "2;3" #\r)))
                           (t (one-of "word" "a" " " "long text that wraps around"))))
                 (when (zerop (random 15))
                   (screen-resize s (+ 1 (random 24)) (+ 1 (random 8)))))
        (let ((prompts (nerimux/terminal:screen-prompt-lines s))
              (first (nerimux/terminal:screen-first-line s))
              (last (+ (nerimux/terminal:screen-top-line s) (screen-height s) -1)))
          (expect (equal prompts (sort (remove-duplicates prompts) #'<)))
          (expect (every (lambda (number) (<= first number last)) prompts))
          (multiple-value-bind (start end) (nerimux/terminal:screen-last-output s)
            (expect (eq (null start) (null end)))
            (when start
              (expect (or (< (car start) (car end))
                          (and (= (car start) (car end)) (< (cdr start) (cdr end)))))
              (expect (nerimux/terminal:screen-text-line s (car start)))
              (expect (nerimux/terminal:screen-text-line s (car end))))))))))

;;; Notifications

(defun shown (screen)
  "(ID TITLE BODY URGENCY WHEN) of each notification to show."
  (loop for entry in (notifications screen)
        collect (list (getf entry :show) (getf entry :title) (getf entry :body)
                      (getf entry :urgency) (getf entry :when))))

(describe "terminal-suite/notifications"

  (it "OSC 9 and OSC 777 give a title and a body"
    (loop for (text . expected) in '(("9;Done; really" "Done; really" "")
                                     ("777;notify;Title;Body; more" "Title" "Body; more")
                                     ("777;notify;Title" "Title" "") ("777;notify;;Body" "Body" ""))
          do (with-screen (s 20 3)
               (feed s (osc "~A" text))
               (let ((entry (first (notifications s))))
                 (expect (equal expected (list (getf entry :title) (getf entry :body))))
                 (expect (null (getf entry :show)))))))

  (it "ConEmu commands, other OSC 777 commands and empty texts show nothing"
    (with-screen (s 20 3)
      (dolist (text '("9;4;1;50" "9;9;/tmp" "9;" "9" "777;precmd" "777;notify" "777;notify;;" "99;" "99;;"
                      "99;i=1:p=icon;x"))
        (feed s (osc "~A" text)))
      (expect (null (notifications s)))))

  (it "OSC 99 joins its parts, whichever character they divide"
    (with-screen (s 20 3)
      (feed s (osc "99;i=1:d=0;Hello "))
      (feed s (osc "99;i=2:u=2:o=unfocused;Other"))
      (feed s (osc "99;i=1:d=0:p=body:e=1;w6k="))
      (feed s (osc "99;i=1:d=0;world"))
      (feed s (osc "99;i=1:d=0:p=body:e=1;4g=="))
      (feed s (osc "99;i=1:d=1:p=body:e=1:u=0;gqw"))
      (expect (equal (list (list "2" "Other" "" 2 :unfocused)
                           (list "1" "Hello world" (format nil "é~C" (code-char #x20ac)) 0 :always))
                     (shown s)))))

  (it "the last part may be one of a kind that is not shown"
    (with-screen (s 20 3)
      (feed s (osc "99;i=1:d=0;Text"))
      (feed s (osc "99;i=1:p=buttons;Yes"))
      (expect (equal '(("1" "Text" "" 1 :always)) (shown s)))))

  (it "asks for reports, a time to expire and closing are passed on"
    (with-screen (s 20 3)
      (feed s (osc "99;i=a!b:a=focus,report:c=1:w=5000;T"))
      (feed s (osc "99;i=ab:p=close;"))
      (let ((entries (notifications s)))
        (expect (equal '("ab" t t 5000)
                       (mapcar (lambda (key) (getf (first entries) key))
                               '(:show :report-p :close-report-p :expire))))
        (expect (equal '(:close "ab") (second entries))))))

  (it "a query is answered in the order of other replies, and with ST even after BEL"
    (with-screen (s 20 3)
      (feed s (osc "99;i=q1:p=?;"))
      (feed s (csi "5" #\n))
      (feed s (format nil "~C]99;p=?;~C" #\Escape (code-char 7)))
      (expect (equal (list (osc "99;i=q1:p=?;o=always,unfocused,invisible:p=title,body,?:u=0,1,2:w=1")
                           (csi "0" #\n)
                           (osc "99;i=0:p=?;o=always,unfocused,invisible:p=title,body,?:u=0,1,2:w=1"))
                     (replies s)))
      (setf (lispterm.engine:notification-reports-p s) t)
      (feed s (osc "99;i=q1:p=?;"))
      (expect (equal (list (osc "99;i=q1:p=?;a=report:c=1:o=always,unfocused,invisible:p=title,body,?,close,alive:u=0,1,2:w=1"))
                     (replies s)))))

  (it "p=alive lists what the window shows, and the window reports what became of it"
    (with-screen (s 20 3)
      (feed s (osc "99;i=q:p=alive;"))
      (setf (lispterm.engine:live-notifications s) '("a" "b"))
      (feed s (osc "99;i=q:p=alive;"))
      (lispterm.engine:report-notification-activated s "a")
      (lispterm.engine:report-notification-closed s "a")
      (expect (equal (list (osc "99;i=q:p=alive;") (osc "99;i=q:p=alive;a,b")
                           (osc "99;i=a;") (osc "99;i=a:p=close;"))
                     (replies s)))))

  (it "p=alive without a usable identifier is not answered"
    (with-screen (s 20 3)
      (dolist (text '("99;p=alive;" "99;i=:p=alive;" "99;i=!:p=alive;"))
        (feed s (osc "~A" text)))
      (expect (null (replies s)))
      (feed s (format nil "~C]99;i=q:p=alive;~C" #\Escape (code-char 7)))
      (expect (equal (list (osc "99;i=q:p=alive;")) (replies s)))))

  (it "every OSC 99 reply ends with ST and names the identifier asked with"
    (for-each-seed (seed 500)
      (with-screen (s 20 3)
        (setf (lispterm.engine:notification-reports-p s) (zerop (random 2)))
        (let ((id (one-of nil "" "a" "x-1" "!")) (kind (one-of "?" "alive")))
          (feed s (format nil "~C]99;~@[i=~A:~]p=~A;~A" #\Escape id kind
                          (one-of (string (code-char 7)) (esc "\\"))))
          (let* ((known-p (member id '("a" "x-1") :test #'equal))
                 (replies (replies s))
                 (start (esc "]99;i=~A:p=~A;" (if known-p id "0") kind)))
            (if (or known-p (string= kind "?"))
                (let ((reply (first replies)))
                  (expect (= 1 (length replies)))
                  (expect (eql 0 (search start reply)))
                  (expect (= (- (length reply) 2) (search (esc "\\") reply)))
                  (expect (null (find (code-char 7) reply))))
                (expect (null replies))))))))

  (it "allow-notifications off shows and answers nothing"
    (let ((s (make-screen 20 3 :profile (nerimux/terminal:make-profile :default :allow-notifications nil))))
      (dolist (text '("9;a" "777;notify;a;b" "99;;a" "99;i=1:p=?;" "99;i=1:p=alive;"))
        (feed s (osc "~A" text)))
      (expect (null (notifications s)))
      (expect (null (replies s)))))

  (it "a flood leaves a bounded queue"
    (with-screen (s 20 3)
      (dotimes (i 500)
        (feed s (osc "9;~D" i))
        (feed s (osc "99;i=~D:d=0;~D" i i)))
      (expect (= 32 (length (notifications s))))
      (expect (= 32 (length (nerimux/terminal/types:screen-partial-notifications s))))))

  (it "any payload gives clean, bounded texts and never an error"
    (for-each-seed (seed 1500)
      (with-screen (s 20 3)
        (loop repeat 6
              do (screen-process-bytes
                  s
                  (concatenate
                   '(simple-array (unsigned-byte 8) (*))
                   (octets (format nil "~C]~A" #\Escape
                                   (one-of "9;" "777;notify;" "777;" "99;" "99;i=1:d=0;" "99;i=1:p=body:e=1;"
                                           "99;i=1:p=" "99;:=:;" "99;e=1:u=9:w=-1:o=;")))
                   (loop repeat (random (one-of 4 40 3000))
                         ;; Not what ends an OSC.
                         collect (let ((octet (if (zerop (random 3)) (random 256)
                                                  (char-code (one-of #\; #\: #\= #\a #\A #\1 #\?)))))
                                   (if (member octet '(7 24 26 27)) 32 octet)))
                   (octets (format nil "~C\\" #\Escape)))))
        (dolist (entry (notifications s))
          (when (getf entry :title)
            (expect (<= 1 (length (getf entry :title)) 256))
            (expect (<= (length (getf entry :body)) 2048))
            (expect (notany #'nerimux/terminal/actions:%control-char-p (getf entry :title)))
            (expect (notany (lambda (char)
                              (and (char/= char #\Newline) (nerimux/terminal/actions:%control-char-p char)))
                            (getf entry :body)))))))))
