(in-package #:nerimux/test/terminal)

(defun slice-at (screen x y)
  "The pixel of a picture at the top left of the cell at X,Y, as (X Y), or NIL."
  (multiple-value-bind (pixels width height left top)
      (lispterm.engine:cell-image (screen-cell screen x y))
    (declare (ignore width height))
    (when pixels (list left top))))

(defun picture-cells (screen)
  "The (X Y) positions that show a picture."
  (loop for y below (screen-height screen)
        append (loop for x below (screen-width screen)
                     when (slice-at screen x y) collect (list x y))))

(defun picture-size (screen x y)
  (multiple-value-bind (pixels width height)
      (lispterm.engine:cell-image (screen-cell screen x y))
    (when pixels
      (expect (= (length pixels) (* 4 width height)))
      (list width height))))

(defun picture-reds (screen x y)
  "The red octets of the picture shown at X,Y."
  (let ((pixels (lispterm.engine:cell-image (screen-cell screen x y))))
    (loop for index from 0 below (length pixels) by 4 collect (aref pixels index))))

(defun show-picture (screen x y keys &optional (width 8) (height 16))
  "Move the cursor to X,Y and show a new red picture there without moving it."
  (feed screen (csi (format nil "~D;~D" (1+ y) (1+ x)) "H"))
  (feed screen (solid-command (format nil "a=T,C=1,q=2,~A" keys) "/wAA" width height)))

(defparameter *red-ramp* "CgAAFAAAHgAAKAAA"
  "The Base64 RGB data of a picture 4 pixels wide with the reds 10, 20, 30 and 40.")

(describe "terminal-suite/kitty-graphics-placement"
  (it "covers whole cells and keeps their characters and colours"
    (with-screen (s 20 5)
      (feed s (format nil "~Aabc" (csi "31" "m")))
      (show-picture s 0 0 "i=1" 12 20)
      (expect (equal '((0 0) (1 0) (0 1) (1 1)) (picture-cells s)))
      (expect (equal '((0 0) (8 0) (0 16) (8 16))
                     (loop for (x y) in (picture-cells s) collect (slice-at s x y))))
      (expect (string= "abc" (row-string s 0 :end 3)))
      (expect (= 1 (fg-at s 0 0)))
      (check-cursor s 0 0)))

  (it "uses the size the window reports for a cell"
    (with-screen (s 20 5)
      (setf (nerimux/terminal:screen-cell-pixel-width s) 10
            (nerimux/terminal:screen-cell-pixel-height s) 20)
      (show-picture s 0 0 "i=1" 11 20)
      (expect (equal '((0 0) (1 0)) (picture-cells s)))
      (expect (equal '(10 0) (slice-at s 1 0)))))

  (it "starts X and Y pixels into the first cell"
    (with-screen (s 20 5)
      (show-picture s 2 1 "i=1,X=3,Y=4")
      (expect (equal '((2 1) (3 1) (2 2) (3 2)) (picture-cells s)))
      (expect (equal '(-3 -4) (slice-at s 2 1)))
      (expect (equal '(5 12) (slice-at s 3 2)))))

  (it "shows the source rectangle alone"
    (with-screen (s 20 5)
      (feed s (apc (format nil "Ga=T,C=1,i=1,q=2,f=24,s=4,v=1,x=1,w=2;~A" *red-ramp*)))
      (expect (equal '(20 30) (picture-reds s 0 0)))
      (feed s (apc "Ga=p,i=1,C=1,x=2,w=9,q=2"))
      (expect (equal '(30 40) (picture-reds s 0 0)))
      (check-replies s '("Ga=p,i=1,x=4") '("Gi=1;EINVAL:*"))))

  (it "scales to a box of cells, keeping proportions"
    (with-screen (s 20 10)
      (feed s (apc (format nil "Ga=T,C=1,i=1,q=2,f=24,s=4,v=1,c=1;~A" *red-ramp*)))
      (expect (equal '(8 2) (picture-size s 0 0)))
      (expect (equal '(10 10 20 20 30 30 40 40) (subseq (picture-reds s 0 0) 0 8)))
      (show-picture s 0 2 "i=2,c=2")
      (expect (equal '(16 32) (picture-size s 0 2)))
      (show-picture s 4 2 "i=3,r=1" 16 32)
      (expect (equal '(8 16) (picture-size s 4 2)))
      (expect (null (slice-at s 5 2)))
      (show-picture s 8 2 "i=4,c=4,r=1")
      (expect (equal '(8 16) (picture-size s 8 2)))
      (expect (equal '((-12 0) (-4 0) (4 0) (12 0))
                     (loop for x from 8 to 11 collect (slice-at s x 2))))
      (expect (null (slice-at s 12 2)))
      (check-replies s '("Ga=p,i=1,c=4000") '("Gi=1;EINVAL:*"))))

  (it "is below the text for a negative z only"
    (with-screen (s 20 5)
      (loop for (z below) in '((-1 t) (0 nil) (1 nil))
            do (show-picture s 0 0 (format nil "i=1,z=~D" z))
               (expect (eq below (nth-value 5 (lispterm.engine:cell-image (cell-at s 0 0))))))))

  (it "is cut off at the right edge, and at the bottom when the cursor stays"
    (with-screen (s 4 3)
      (show-picture s 3 2 "i=1" 16 32)
      (expect (equal '((3 2)) (picture-cells s)))
      (check-cursor s 3 2)
      (expect (null (screen-scrollback s)))))

  (it "moves the cursor right of and below the picture"
    (with-screen (s 20 5)
      (feed s (csi "2;3" "H"))
      (feed s (solid-command "a=T,i=1,q=2" "/wAA" 16 32))
      (check-cursor s 4 3)
      (expect (equal '((2 1) (3 1) (2 2) (3 2)) (picture-cells s)))))

  (it "scrolls a picture that does not fit above the bottom margin"
    (with-screen (s 20 4)
      (feed s (csi "3;1" "H"))
      (feed s (solid-command "a=T,i=1,q=2" "/wAA" 8 48))
      (check-cursor s 1 3)
      (expect (equal '((0 0) (0 1) (0 2)) (picture-cells s)))
      (expect (= 2 (length (screen-scrollback s)))))
    (with-screen (s 20 5)
      (feed s (format nil "~A~A" (csi "2;3" "r") (csi "3;1" "H")))
      (feed s (solid-command "a=T,i=1,q=2" "/wAA" 8 16))
      (check-cursor s 1 2)
      (expect (equal '((0 1)) (picture-cells s)))
      (expect (null (screen-scrollback s)))))

  (it "stays between the left and right margins"
    (with-screen (s 20 4)
      (feed s (format nil "~A~A~A" (csi "?69" "h") (csi "3;4" "s") (csi "4;3" "H")))
      (feed s (solid-command "a=T,i=1,q=2" "/wAA" 24 32))
      (check-cursor s 3 3)
      (expect (equal '((2 1) (3 1) (2 2) (3 2)) (picture-cells s)))
      (feed s (csi "4;10" "H"))
      (feed s (solid-command "a=T,i=2,q=2" "/wAA" 8 32))
      (expect (equal '(0 0) (slice-at s 9 3)))
      (expect (null (slice-at s 9 2)))))

  (it "marks the screen for drawing when a picture appears and when it goes"
    (with-screen (s 20 5)
      (flet ((dirtied-p (body)
               (screen-clear-dirty s)
               (feed s (apc body))
               (screen-dirty-p s)))
        (expect (not (dirtied-p "Ga=t,i=1,f=24,s=1,v=1;/wAA")))
        (expect (dirtied-p "Ga=p,i=1,C=1"))
        (expect (dirtied-p "Ga=d,d=i,i=1"))
        (expect (not (dirtied-p "Ga=d,d=i,i=1")))))))

(describe "terminal-suite/kitty-graphics-replacement"
  (it "moves a placement that is placed again under its id"
    (with-screen (s 20 5)
      (show-picture s 0 0 "i=1,p=7")
      (feed s (format nil "~A~A" (csi "3;5" "H") (apc "Ga=p,i=1,p=7,C=1,q=2")))
      (expect (equal '((4 2)) (picture-cells s)))))

  (it "adds a placement when no placement id is given"
    (with-screen (s 20 5)
      (show-picture s 0 0 "i=1")
      (feed s (format nil "~A~A" (csi "3;5" "H") (apc "Ga=p,i=1,C=1,q=2")))
      (expect (equal '((0 0) (4 2)) (picture-cells s)))))

  (it "removes the placements of an image that is sent again"
    (with-screen (s 20 5)
      (show-picture s 0 0 "i=1")
      (show-picture s 2 0 "i=2")
      (feed s (solid-command "a=t,i=1,q=2" "AP8A" 8 16))
      (expect (equal '((2 0)) (picture-cells s)))
      (feed s (apc "Ga=p,i=1,C=1,q=2"))
      (expect (= 0 (first (picture-reds s 2 0))))
      (expect (equal '(1 2) (sort (stored-ids s) #'<)))))

  (it "keeps the image when what is sent in its place is invalid"
    (with-screen (s 20 5)
      (show-picture s 0 0 "i=1")
      (check-replies s '("Ga=t,i=1,f=24,s=2,v=1;/wAA") '("Gi=1;EINVAL:*"))
      (expect (equal '((0 0)) (picture-cells s))))))

(describe "terminal-suite/kitty-graphics-deletion"
  (it "deletes what each selector names"
    (loop for (selector . left) in '(("" ) ("d=a") ("d=i,i=1" 2 3 4) ("d=i,i=1,p=9" 1 2 3 4)
                                     ("d=i,i=1,p=1" 2 3 4) ("d=n,I=4" 1 2 3) ("d=c" 1 2 4)
                                     ("d=p,x=3,y=1" 1 3 4) ("d=p,x=2,y=1" 1 2 3 4)
                                     ("d=p" 1 2 3 4) ("d=q,x=3,y=1,z=5" 1 3 4)
                                     ("d=q,x=3,y=1,z=6" 1 2 3 4) ("d=r,x=2,y=3" 1 4)
                                     ("d=x,x=1" 2 4) ("d=y,y=1" 3 4) ("d=z,z=5" 1 3))
          do (with-screen (s 20 5)
               (show-picture s 0 0 "i=1,p=1")
               (show-picture s 2 0 "i=2,z=5")
               (show-picture s 4 2 "I=4,z=5")
               (show-picture s 0 2 "i=3")
               (feed s (apc (format nil "Ga=d,~A" selector)))
               (expect (null (replies s)))
               (expect (equal left
                              (sort (loop for (x y) in (picture-cells s)
                                          collect (ecase (+ x (* 10 y))
                                                    (0 1) (2 2) (20 3) (24 4)))
                                    #'<)))
               (expect (= 4 (length (stored-ids s)))))))

  (it "frees image data with an upper-case selector once nothing shows it"
    (with-screen (s 20 5)
      (show-picture s 0 0 "i=1")
      (feed s (format nil "~A~A" (csi "3;1" "H") (apc "Ga=p,i=1,C=1,q=2")))
      (show-picture s 4 0 "i=2")
      (feed s (apc "Ga=d,d=P,x=1,y=1"))
      (expect (equal '(2 1) (stored-ids s)))
      (feed s (apc "Ga=d,d=P,x=1,y=3"))
      (expect (equal '(2) (stored-ids s)))
      (feed s (apc "Ga=d,d=A"))
      (expect (null (stored-ids s)))))

  (it "does not count a placement that has been written over"
    (with-screen (s 20 5)
      (show-picture s 0 0 "i=1")
      (show-picture s 4 0 "i=1,p=2")
      (feed s (solid-command "a=t,i=1,q=2" "/wAA" 8 16))
      (feed s (format nil "~A~A" (csi "1;1" "H") (apc "Ga=p,i=1,q=2,C=1")))
      (feed s (format nil "x~A~A" (csi "3;1" "H") (apc "Ga=p,i=1,q=2,C=1")))
      (feed s (apc "Ga=d,d=C"))
      (expect (null (stored-ids s)))))

  (it "removes a picture from the scrollback and the other screen as well"
    (with-screen (s 20 3)
      (show-picture s 0 0 "i=1")
      (feed s (format nil "~A~%" (csi "3;1" "H")))
      (show-picture s 0 0 "i=2")
      (feed s (csi "?1049" "h"))
      (feed s (apc "Ga=d,d=I,i=1"))
      (feed s (apc "Ga=d,d=I,i=2"))
      (feed s (csi "?1049" "l"))
      (expect (null (picture-cells s)))
      (expect (null (lispterm.engine:cell-image (aref (first (screen-scrollback s)) 0)))))))

(describe "terminal-suite/kitty-graphics-cells"
  (it "scrolls with its line and into the scrollback"
    (with-screen (s 20 3)
      (show-picture s 1 1 "i=1")
      (feed s (format nil "~A~%" (csi "3;1" "H")))
      (expect (equal '((1 0)) (picture-cells s)))
      (feed s (format nil "~%"))
      (expect (null (picture-cells s)))
      (expect (lispterm.engine:cell-image (aref (first (screen-scrollback s)) 1)))))

  (it "moves with inserted and deleted lines and characters"
    (loop for (params final x y) in '(("" "L" 0 2) ("" "@" 1 1))
          do (with-screen (s 20 4)
               (show-picture s 0 1 "i=1")
               (feed s (csi params final))
               (expect (equal (list (list x y)) (picture-cells s)))
               (feed s (csi "" (if (string= final "L") "M" "P")))
               (expect (equal '((0 1)) (picture-cells s))))))

  (it "is erased with the text of its cells"
    (dolist (erase (list (csi "" "K") (csi "2" "K") (csi "" "J") (csi "2" "J") (csi "" "X")
                         (csi "?" "K") (csi "?" "J") (csi "1;1;5;20" "$z") (csi "1;1;5;20" "${")
                         (esc "#8")))
      (with-screen (s 20 5)
        (show-picture s 0 0 "i=1")
        (feed s erase)
        (expect (null (picture-cells s))))))

  (it "is erased by a selective erase that keeps renditions"
    (let ((s (profile-screen :default :selective-erase-rendition :keep)))
      (show-picture s 0 0 "i=1")
      (feed s (csi "?" "K"))
      (expect (null (picture-cells s)))))

  (it "loses only the cells that text is written over"
    (with-screen (s 20 5)
      (show-picture s 0 0 "i=1" 24 16)
      (feed s (format nil "~Ax" (csi "1;2" "H")))
      (expect (equal '((0 0) (2 0)) (picture-cells s))))))

(describe "terminal-suite/kitty-graphics-storage"
  (it "gives up the oldest images first, sparing those on show"
    (let ((nerimux/terminal/actions::*graphics-storage-quota* (* 3 4 8 16)))
      (with-screen (s 20 5)
        (show-picture s 0 0 "i=1")
        (feed s (solid-command "a=t,i=2,q=2" "/wAA" 8 16))
        (feed s (solid-command "a=t,i=3,q=2" "/wAA" 8 16))
        (feed s (solid-command "a=t,i=4,q=2" "/wAA" 8 16))
        (expect (equal '(4 3 1) (stored-ids s)))
        (feed s (solid-command "a=t,i=5,q=2" "/wAA" 8 32))
        (expect (equal '(5 1) (stored-ids s)))
        (feed s (solid-command "a=t,i=6,q=2" "/wAA" 8 48))
        (expect (equal '(6) (stored-ids s)))
        (expect (null (picture-cells s)))
        (check-replies s '("Ga=t,i=7,f=24,s=8,v=49;/wAA") '("Gi=7;ENOSPC:*"))
        (check-replies s '("Ga=p,i=6,c=2") '("Gi=6;ENOSPC:*"))
        (expect (equal '(6) (stored-ids s))))))

  (it "does not accumulate placements that have been written over"
    (with-screen (s 20 5)
      (loop repeat 1000 do (show-picture s 0 0 ""))
      (let ((store (nerimux/terminal/types:screen-graphics s)))
        (expect (< (length (nerimux/terminal/types:graphics-store-placements store)) 300))
        (expect (< (length (nerimux/terminal/types:graphics-store-images store)) 300)))
      (expect (equal '((0 0)) (picture-cells s))))))
