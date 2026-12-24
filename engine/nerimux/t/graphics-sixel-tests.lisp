(in-package #:nerimux/test/terminal)

(defun sixel (data &optional (parameters "0;1;0"))
  (format nil "~CP~Aq~A~C\\" #\Escape parameters data #\Escape))

(defun picture-at (screen x y)
  "The width, the height and the pixels of the picture shown at X,Y, as lists of RGBA."
  (multiple-value-bind (pixels width height)
      (lispterm.engine:cell-image (screen-cell screen x y))
    (when pixels
      (list width height
            (loop for index from 0 below (length pixels) by 4
                  collect (coerce (subseq pixels index (+ index 4)) 'list))))))

(defun sixel-picture (data &optional (parameters "0;1;0") (profile (profile-screen :default)))
  (feed profile (sixel data parameters))
  (picture-at profile 0 0))

(defparameter *clear* '(0 0 0 0))
(defparameter *red* '(255 0 0 255))
(defparameter *green* '(0 255 0 255))
(defparameter *black* '(0 0 0 255))

(defun encode-sixels (state colors width height)
  "Sixel data for a picture whose COLORS are registers by row and column, or NIL."
  (with-output-to-string (out)
    (loop for top from 0 below height by 6
          do (loop for register in (remove nil (remove-duplicates
                                                (loop for y from top below (min height (+ top 6))
                                                      append (loop for x below width
                                                                   collect (aref colors y x)))))
                   do (format out "#~D" register)
                      (loop with x = 0
                            while (< x width)
                            do (flet ((bits (x)
                                        (loop for bit below 6
                                              for y = (+ top bit)
                                              when (and (< y height) (eql register (aref colors y x)))
                                                sum (ash 1 bit))))
                                 (let* ((bits (bits x))
                                        (run (loop for end from x below width
                                                   while (= bits (bits end)) count t))
                                        (char (code-char (+ 63 bits))))
                                   (if (or (> run 3) (zerop (random 3 state)))
                                       (format out "!~D~A" run char)
                                       (loop repeat run do (write-char char out)))
                                   (incf x run))))
                      (write-char #\$ out))
             (write-char #\- out))))

(describe "terminal-suite/sixel-data"
  (it "draws six pixels a character from the top, in the colour selected"
    (expect (equal (list 2 5 (list *red* *clear* *clear* *red* *red* *clear*
                                   *clear* *red* *red* *clear*))
                   (sixel-picture "#1;2;100;0;0TI"))))

  (it "repeats, returns and moves down"
    (expect (equal (list 3 7 (append (list *green* *red* *red*)
                                     (loop repeat 15 collect *clear*)
                                     (list *red* *clear* *clear*)))
                   (sixel-picture "#1;2;100;0;0!3@$#2;2;0;100;0@-#1@"))))

  (it "treats a repeat count of 0 or none as 1, and skips spaces and line breaks"
    (expect (equal (sixel-picture "#1@@@")
                   (sixel-picture (format nil "#~C1 !0@ !@~C~C@" #\Newline #\Return #\Tab)))))

  (it "fills the declared size with register 0 unless P2 is 1"
    (expect (equal (list 2 2 (list *red* *black* *black* *black*))
                   (sixel-picture "\"1;1;2;2#1;2;100;0;0@" "0;0;0")))
    (expect (equal (list 2 2 (list *red* *black* *black* *black*))
                   (sixel-picture "\"1;1;2;2#1;2;100;0;0@" "")))
    (expect (equal (list 2 2 (list *red* *clear* *clear* *clear*))
                   (sixel-picture "\"1;1;2;2#1;2;100;0;0@" "0;1;0"))))

  (it "lets the data exceed the declared size"
    (expect (equal '(3 6) (subseq (sixel-picture "\"1;1;1;1#1!3~") 0 2))))

  (it "starts with the VT340's colours in register 3"
    (expect (equal (list 1 1 '((51 204 51 255))) (sixel-picture "@")))
    (expect (equal (list 1 1 '((135 135 135 255))) (sixel-picture "#7@")))
    (expect (equal (list 1 1 (list *black*)) (sixel-picture "#200@"))))

  (it "reads hue, lightness and saturation with blue at 0 degrees"
    (loop for (color expected) in '(("0;50;100" (0 0 255 255)) ("120;50;100" (255 0 0 255))
                                    ("240;50;100" (0 255 0 255)) ("360;50;100" (0 0 255 255))
                                    ("180;50;100" (255 255 0 255)) ("77;40;0" (102 102 102 255))
                                    ("120;100;100" (255 255 255 255)) ("0;25;50" (33 33 97 255)))
          do (expect (equal (list 1 1 (list expected))
                            (sixel-picture (format nil "#1;1;~A@" color))))))

  (it "ignores a colour that is out of range or incomplete but selects its register"
    (dolist (color '("2;101;0;0" "1;361;0;0" "3;1;1;1" "2;1;1" "2" "2;;;"))
      (expect (equal (sixel-picture "#1@") (sixel-picture (format nil "#1;~A@" color))))))

  (it "recolours what is drawn when a register changes, or not, as the profile says"
    (let ((data "#1;2;100;0;0@#1;2;0;100;0@"))
      (expect (equal (list 2 1 (list *green* *green*)) (sixel-picture data)))
      (expect (equal (list 2 1 (list *red* *green*))
                     (sixel-picture data "0;1;0"
                                    (profile-screen :default :sixel-color-binding :early))))))

  (it "starts every picture with fresh colours"
    (with-screen (s 20 5)
      (feed s (sixel "#1;2;100;0;0@"))
      (feed s (csi "1;1" "H"))
      (feed s (sixel "#1@"))
      (expect (equal (list 1 1 '((51 51 204 255))) (picture-at s 0 0)))))

  (it "draws square pixels unless the profile honours the shape asked for"
    (dolist (row '(("0;1" "@" (1 1) (1 2)) ("2;1" "@" (1 1) (1 5)) ("9;1" "@" (1 1) (1 1))
                   ("7;1" "\"3;1@" (1 1) (1 3)) ("7;1" "\"1;2@" (1 1) (2 1))
                   ("7;1" "\"900;1@" (1 1) (1 10))))
      (destructuring-bind (parameters data square shaped) row
        (expect (equal square (subseq (sixel-picture data parameters) 0 2)))
        (expect (equal shaped (subseq (sixel-picture data parameters
                                                     (profile-screen :default :sixel-aspect-ratio t))
                                      0 2))))))

  (it "cuts off what is beyond the largest size"
    (let ((s (profile-screen :default :sixel-maximum-size 16)))
      (feed s (sixel "\"1;1;500;500#1!99999~$-----!9~-~"))
      (expect (equal '(16 16) (subseq (picture-at s 0 0) 0 2)))))

  (it "gives back the picture that was encoded"
    (with-seeds (state 300)
      (let* ((width (1+ (random 30 state))) (height (1+ (random 30 state)))
             (palette (coerce (loop repeat (1+ (random 40 state))
                                    collect (loop repeat 3 collect (random 101 state)))
                              'vector))
             (colors (make-array (list height width) :initial-element nil))
             (binding (if (zerop (random 2 state)) :early :late)))
        (dotimes (index (array-total-size colors))
          (unless (zerop (random 5 state))
            (setf (row-major-aref colors index) (random (length palette) state))))
        (let* ((data (format nil "\"1;1;~D;~D~{#~D;2;~{~D~^;~}~}~A" width height
                             (loop for color across palette for register from 0
                                   collect register collect color)
                             (encode-sixels state colors width height)))
               (expected (loop for index below (array-total-size colors)
                               for register = (row-major-aref colors index)
                               collect (if register
                                           (append (mapcar (lambda (percent) (round (* 255 percent) 100))
                                                           (aref palette register))
                                                   '(255))
                                           *clear*))))
          (check-seeded (equal (list width height expected)
                               (sixel-picture data "0;1;0"
                                              (profile-screen :default :sixel-color-binding binding)))
                        :round-trip))))))

(defun random-sixel-data (state size)
  (let ((likely "0123456789;;;;!!##$$--\"\"?@~~~~zZ"))
    (map 'string (lambda (n)
                   (if (zerop (random 12 state))
                       (code-char n)
                       (char likely (mod n (length likely)))))
         (random-octets state size))))

(defun placement-sound-p (screen)
  "True when every slice shown lies at the place its neighbours imply."
  (let ((width 8) (height 16))
    (loop for y below (screen-height screen)
          always (loop for x below (screen-width screen)
                       for cell = (screen-cell screen x y)
                       for slice = (nerimux/terminal:cell-image cell)
                       always (or (null slice)
                                  (let ((placement (nerimux/terminal/types:image-slice-placement slice)))
                                    (flet ((agrees-p (other dx dy)
                                             (or (null other)
                                                 (not (eq placement
                                                          (nerimux/terminal/types:image-slice-placement other)))
                                                 (and (= (nerimux/terminal/types:image-slice-x other)
                                                         (+ dx (nerimux/terminal/types:image-slice-x slice)))
                                                      (= (nerimux/terminal/types:image-slice-y other)
                                                         (+ dy (nerimux/terminal/types:image-slice-y slice)))))))
                                      (and (or (= x (1- (screen-width screen)))
                                               (agrees-p (nerimux/terminal:cell-image
                                                          (screen-cell screen (1+ x) y))
                                                         width 0))
                                           (or (= y (1- (screen-height screen)))
                                               (agrees-p (nerimux/terminal:cell-image
                                                          (screen-cell screen x (1+ y)))
                                                         0 height))))))))))

(describe "terminal-suite/sixel-placement"
  (it "leaves the cursor on the last line of the picture, below its first column"
    (with-screen (s 20 5)
      (feed s (csi "2;3" "H"))
      (feed s (sixel "#1!16~-!16~-!16~"))
      (check-cursor s 2 2)
      (expect (equal '((2 1) (3 1) (2 2) (3 2)) (picture-cells s)))
      (feed s (csi "1;1" "H"))
      (feed s (sixel "#1~-~-J"))
      (check-cursor s 0 0)))

  (it "leaves the cursor right of the picture with mode 8452"
    (with-screen (s 20 5)
      (feed s (csi "?8452" "h"))
      (feed s (csi "2;3" "H"))
      (feed s (sixel "#1!16~-!16~-!16~"))
      (check-cursor s 4 2)
      (feed s (csi "2;19" "H"))
      (feed s (sixel "#1!16~"))
      (check-cursor s 0 2)
      (feed s (csi "5;19" "H"))
      (feed s (sixel "#1!16~"))
      (check-cursor s 0 4)
      (expect (equal '(0 0) (slice-at s 18 3)))))

  (it "scrolls until the last line of the picture fits, and no further"
    (with-screen (s 20 4)
      (feed s (csi "4;1" "H"))
      (feed s (sixel "#1~"))
      (expect (null (screen-scrollback s)))
      (feed s (sixel "#1~-~-~-"))
      (check-cursor s 0 3)
      (expect (= 1 (length (screen-scrollback s))))
      (expect (equal '((0 2) (0 3)) (picture-cells s)))
      (expect (equal '(0 16) (slice-at s 0 3)))))

  (it "keeps a picture taller than the screen in the scrollback"
    (with-screen (s 20 3)
      (feed s (sixel (format nil "#1~A" (repeated "~-" 16))))
      (check-cursor s 0 2)
      (expect (= 3 (length (screen-scrollback s))))
      (expect (equal '(0 80) (slice-at s 0 2)))))

  (it "goes to the top left without scrolling in display mode"
    (with-screen (s 20 3)
      (feed s (csi "?80" "h"))
      (feed s (csi "3;5" "H"))
      (feed s (sixel (format nil "#1~A" (repeated "~-" 16))))
      (check-cursor s 4 2)
      (expect (equal '((0 0) (0 1) (0 2)) (picture-cells s)))
      (expect (null (screen-scrollback s)))))

  (it "keeps the text of its cells and is written over by later text"
    (with-screen (s 20 5)
      (feed s (format nil "abc~A" (csi "1;1" "H")))
      (feed s (sixel "#1!24~"))
      (expect (string= "abc" (row-string s 0 :end 3)))
      (feed s (format nil "~Ax" (csi "1;2" "H")))
      (expect (equal '((0 0) (2 0)) (picture-cells s)))))

  (it "does nothing without a pixel, when it is cancelled or where it is not wanted"
    (dolist (string (list (sixel "") (sixel "#1???-") (format nil "~CPq#1~~~C" #\Escape (code-char #x18))
                          (format nil "~CPq#1~~~C[m" #\Escape #\Escape)))
      (with-screen (s 20 5)
        (feed s (format nil "a~Ab" string))
        (expect (null (picture-cells s)))
        (expect (string= "ab " (row-string s 0 :end 3)))))
    (dolist (screen (list (profile-screen :xterm) (profile-screen :default :sixel-graphics nil)))
      (feed screen (format nil "a~Ab" (sixel "#1~")))
      (expect (null (picture-cells screen)))
      (expect (string= "ab " (row-string screen 0 :end 3)))))

  (it "resets its modes and registers with RIS"
    (let ((s (profile-screen :default :sixel-scrolls-right t :sixel-color-registers 16)))
      (feed s (format nil "~A~A~A" (csi "?80" "h") (csi "?8452" "l") (csi "?1;3;200" "S")))
      (replies s)
      (feed s (esc "c"))
      (expect (equal (list (esc "[?80;2$y") (esc "[?8452;1$y") (esc "[?1;0;16S"))
                     (reply-to s (format nil "~A~A~A" (csi "?80$" "p") (csi "?8452$" "p")
                                         (csi "?1;1;0" "S")))))))

  (it "stays inside the screen, and sound, for any data anywhere"
    (with-seeds (state 600)
      (with-screen (s 20 5)
        (loop with region-p = nil
              repeat 4
              do (feed s (csi (format nil "~D;~D" (1+ (random 5 state)) (1+ (random 20 state))) "H"))
                 (when (zerop (random 3 state))
                   (feed s (csi (format nil "?~D" (if (zerop (random 2 state)) 80 8452))
                                (if (zerop (random 2 state)) "h" "l"))))
                 ;; A scrolling region tears a picture that reaches out of it.
                 (when (zerop (random 8 state))
                   (setf region-p t)
                   (feed s (csi (format nil "~D;~D" (1+ (random 2 state)) (+ 3 (random 3 state))) "r")))
                 (feed s (sixel (random-sixel-data state (random 200 state))
                                (random-sixel-data state (random 4 state))))
                 (feed s (format nil "~A~A" (string (code-char #x18)) "ok"))
                 (check-seeded (and (<= 0 (nerimux/terminal:screen-cursor-x s) 19)
                                    (<= 0 (nerimux/terminal:screen-cursor-y s) 4))
                               :cursor-on-screen)
                 (check-seeded (or region-p (placement-sound-p s)) :slices-agree)))))

  (it "ends where the picture's size says, scrolling as many lines as are missing"
    (with-seeds (state 300)
      (with-screen (s 20 6)
        (let* ((x (random 20 state)) (y (random 6 state))
               (width (1+ (random 200 state))) (height (1+ (random 150 state)))
               (rows (ceiling height 16)) (columns (ceiling width 8))
               (right-p (zerop (random 2 state))))
          (feed s (csi "?8452" (if right-p "h" "l")))
          (feed s (csi (format nil "~D;~D" (1+ y) (1+ x)) "H"))
          (feed s (sixel (format nil "\"1;1;~D;~D@" width height)))
          (let* ((wrap-p (and right-p (> (+ x columns) 19)))
                 (last (+ y rows -1 (if wrap-p 1 0)))
                 (top (- y (max 0 (- last 5)))))
            (check-seeded (= (min 5 last) (nerimux/terminal:screen-cursor-y s)) :line)
            (check-seeded (= (cond (wrap-p 0) (right-p (+ x columns)) (t x))
                             (nerimux/terminal:screen-cursor-x s))
                          :column)
            (check-seeded (= (max 0 (- last 5)) (length (screen-scrollback s))) :scrolled)
            (check-seeded (= (* (min columns (- 20 x))
                                (- (+ top rows) (max 0 top)))
                             (length (picture-cells s)))
                          :cells)))))))

(describe "terminal-suite/sixel-reports"
  (it "answers XTSMGRAPHICS as xterm does"
    (with-screen (s 20 5)
      (loop for (request . reply) in '(("?1;1;0" . "?1;0;1024") ("?1;3;256" . "?1;0;256")
                                       ("?1;1;0" . "?1;0;256") ("?1;3;1" . "?1;3") ("?1;3;1025" . "?1;3")
                                       ("?1;1;0" . "?1;0;256") ("?1;4;0" . "?1;0;1024")
                                       ("?1;2;0" . "?1;0;1024") ("?1;5;0" . "?1;2")
                                       ("?2;1;0" . "?2;0;160;80") ("?2;4;0" . "?2;0;4096;4096")
                                       ("?2;2;0" . "?2;3") ("?2;3;100;100" . "?2;3") ("?2;9;0" . "?2;2")
                                       ("?3;1;0" . "?3;3") ("?4;1;0" . "?4;1"))
            do (expect (equal (list (csi reply "S")) (reply-to s (csi request "S")))))))

  (it "wraps register numbers at the count that is set"
    (with-screen (s 20 5)
      (feed s (csi "?1;3;4" "S"))
      (feed s (sixel "#5@"))
      (expect (equal (list 1 1 '((51 51 204 255))) (picture-at s 0 0)))))

  (it "lists feature 4 in DA1 only while Sixel is on"
    (expect (equal (list (esc "[?64;1;4;6;7;8;9;21;22;28c"))
                   (reply-to (profile-screen :default) (esc "[c"))))
    (expect (equal (list (esc "[?64;1;6;7;8;9;21;22;28c"))
                   (reply-to (profile-screen :default :sixel-graphics nil) (esc "[c"))))))
