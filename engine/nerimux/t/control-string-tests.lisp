(in-package #:nerimux/test/terminal)

(defparameter *unfinished-strings*
  (list (cons "DCS" (format nil "~CP$q" #\Escape))
        (cons "DCS tmux passthrough" (format nil "~CPtmux;x" #\Escape))
        (cons "OSC" (format nil "~C]2;lost" #\Escape))
        (cons "empty OSC" (format nil "~C]" #\Escape))
        (cons "APC" (format nil "~C_Ga=q,i=1" #\Escape))
        (cons "PM" (format nil "~C^lost" #\Escape))
        (cons "SOS" (format nil "~CXlost" #\Escape)))
  "An unterminated control string of each type.")

(defmacro each-unfinished-string ((name string) &body body)
  `(loop for (,name . ,string) in *unfinished-strings*
         do ,@body))

(defun row-text (screen count)
  (coerce (loop for column below count collect (char-at screen column 0)) 'string))

(describe "terminal-suite/unfinished-control-strings"

  (it "RIS takes effect"
    (each-unfinished-string (name string)
      (let ((s (page-screen)))
        (feed s "old")
        (feed s string)
        (feed s (esc "c"))
        (feed s "new")
        (expect (equal (list name "new  ") (list name (row-text s 5)))))))

  (it "the ESC that ends the string begins a control sequence"
    (each-unfinished-string (name string)
      (let ((s (page-screen)))
        (feed s string)
        (feed s (csi "3;4" "H"))
        (expect (equal (list name (csi "3;4" "R"))
                       (list* name (reply-to s (csi "6" "n"))))))))

  (it "the ESC that ends the string begins another string"
    (each-unfinished-string (name string)
      (let ((s (page-screen)))
        (feed s string)
        (expect (equal (list name (format nil "~CP1$r0m~C\\" #\Escape #\Escape))
                       (list* name (reply-to s (dcs-string "$qm"))))))))

  (it "CAN and SUB return to text"
    (each-unfinished-string (name string)
      (dolist (cancel '(#x18 #x1A))
        (let ((s (page-screen)))
          (feed s string)
          (feed s (string (code-char cancel)))
          (feed s "text")
          (expect (equal (list name cancel "text ") (list name cancel (row-text s 5))))))))

  (it "an abandoned string has no effect"
    (dolist (ending (list (esc "7") (string (code-char #x18)) (string (code-char #x1A))))
      (let ((s (page-screen)))
        (feed s (format nil "~C]2;kept~C\\" #\Escape #\Escape))
        (feed s (format nil "~C]2;lost~A" #\Escape ending))
        (expect (string= "kept" (nerimux/terminal/types:screen-title s)))
        (expect (null (reply-to s (format nil "~CP$qm~A" #\Escape ending))))
        (expect (null (reply-to s (format nil "~C_Ga=q,i=1,s=1,v=1,f=24;AAAA~A" #\Escape ending)))))))

  (it "a repeated ESC still begins one escape sequence"
    (dolist (prefix (list "" (format nil "~CP$q" #\Escape) (format nil "~C]2;x" #\Escape)))
      (let ((s (page-screen)))
        (feed s "old")
        (feed s prefix)
        (feed s (format nil "~C~Cc" #\Escape #\Escape))
        (feed s "new")
        (expect (string= "new  " (row-text s 5)))))))
