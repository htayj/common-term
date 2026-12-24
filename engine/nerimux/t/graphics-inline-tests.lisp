(in-package #:nerimux/test/terminal)

(defun inline-file (arguments data &optional (terminator (string (code-char 7))))
  (format nil "~C]1337;File=~A:~A~A" #\Escape arguments (to-base64 data) terminator))

(defun shown-size (screen x y)
  (picture-size screen x y))

(describe "terminal-suite/inline-images"
  (it "shows a PNG file and leaves the cursor right of it on its last line"
    (dolist (terminator (list (string (code-char 7)) (esc "\\")))
      (with-screen (s 20 5)
        (feed s (csi "2;3" "H"))
        (feed s (inline-file "name=cGljLnBuZw==;size=99;inline=1" (solid-png 16 32 1 2 3) terminator))
        (check-cursor s 4 2)
        (expect (equal '((2 1) (3 1) (2 2) (3 2)) (picture-cells s)))
        (expect (equal '(16 32) (shown-size s 2 1)))
        (expect (null (replies s))))))

  (it "sizes the picture in cells, pixels and percents, keeping its proportions or not"
    (loop for (arguments size cells)
            in '(("width=4" (32 32) 8) ("height=4" (64 64) 32) ("width=20px" (20 20) 6)
                 ("width=50%" (80 80) 50) ("height=20%" (16 16) 2) ("width=auto;height=auto" (16 16) 2)
                 ("width=4;height=1" (16 16) 4) ("width=4;height=1;preserveAspectRatio=0" (32 16) 4)
                 ("width=4;preserveAspectRatio=0" (32 16) 4) ("width=x;height=0" (16 16) 2)
                 ("width=1px" (1 1) 1))
          do (with-screen (s 20 5)
               (feed s (inline-file (format nil "inline=1;~A" arguments) (solid-png 16 16 1 2 3)))
               (expect (equal size (loop for x below 20 thereis (shown-size s x 0))))
               (expect (= cells (length (picture-cells s)))))))

  (it "makes a picture wider than the screen fit"
    (with-screen (s 20 5)
      (feed s (inline-file "inline=1" (solid-png 320 20 1 2 3)))
      (expect (equal '(160 10) (shown-size s 0 0)))
      (check-cursor s 19 0)))

  (it "leaves the cursor alone when asked to"
    (with-screen (s 20 3)
      (feed s (csi "3;5" "H"))
      (feed s (inline-file "inline=1;doNotMoveCursor=1" (solid-png 8 64 1 2 3)))
      (check-cursor s 4 2)
      (expect (null (screen-scrollback s)))
      (expect (equal '((4 2)) (picture-cells s)))))

  (it "accepts line breaks in the data"
    (with-screen (s 20 5)
      (let ((text (inline-file "inline=1" (solid-png 8 16 1 2 3))))
        (feed s (format nil "~A~C~C~A" (subseq text 0 40) #\Return #\Newline (subseq text 40)))
        (expect (equal '((0 0)) (picture-cells s))))))

  (it "ignores what is not to be shown, not PNG or not allowed"
    (let ((picture (solid-png 8 16 1 2 3)))
      (dolist (string (list (inline-file "" picture) (inline-file "inline=0" picture)
                            (inline-file "inline=1" (octets "GIF89a")) (inline-file "inline=1" (octet-vector 0))
                            (format nil "~C]1337;File=inline=1~C" #\Escape (code-char 7))
                            (format nil "~C]1337;File=inline=1:!!!!~C" #\Escape (code-char 7))
                            (format nil "~C]1337;SetMark~C" #\Escape (code-char 7))
                            (format nil "~C]1337;File=inline=1:AAAA~C" #\Escape (code-char #x18))))
        (with-screen (s 20 5)
          (feed s (format nil "a~Ab" string))
          (expect (null (picture-cells s)))
          (expect (string= "ab " (row-string s 0 :end 3)))
          (expect (null (replies s)))))
      (dolist (screen (list (profile-screen :xterm) (profile-screen :default :inline-images nil)))
        (feed screen (inline-file "inline=1" picture))
        (expect (null (picture-cells screen))))))

  (it "stays inside the screen, and sound, for any arguments and any data"
    (with-seeds (state 400)
      (with-screen (s 20 5)
        (loop repeat 3
              do (feed s (csi (format nil "~D;~D" (1+ (random 5 state)) (1+ (random 20 state))) "H"))
                 (let ((arguments
                         (format nil "inline=1;~{~A=~A~A;~}"
                                 (loop repeat (random 4 state)
                                       append (list (nth (random 4 state) '("width" "height" "preserveAspectRatio"
                                                                           "doNotMoveCursor"))
                                                    (if (zerop (random 100 state))
                                                        99999
                                                        (nth (random 6 state) '(0 1 3 40 700 "auto")))
                                                    (nth (random 4 state) '("" "px" "%" "?"))))))
                       (data (random-png state)))
                   (when (zerop (random 4 state))
                     (setf (aref data (random (length data) state)) (random 256 state)))
                   (feed s (inline-file arguments data)))
                 (check-seeded (and (<= 0 (nerimux/terminal:screen-cursor-x s) 19)
                                    (<= 0 (nerimux/terminal:screen-cursor-y s) 4))
                               :cursor-on-screen)
                 (check-seeded (placement-sound-p s) :slices-agree))))))
