;;;; Kitty graphics from the bytes a program sends to the pixels of the CPU
;;;; framebuffer: the steps of ttest's
;;;; kitty-graphics-protocol/graphics/opaque-rgb-placement.
(defpackage #:lispterm.graphics-placement.tests
  (:use #:cl) (:export #:run-tests))
(in-package #:lispterm.graphics-placement.tests)

(defvar *checks* 0)
(defun check (value label)
  (incf *checks*)
  (assert value () "Graphics placement check failed: ~s" label))

(defparameter *font* (ltd::load-font nil 16))
(defparameter *background* #xff000000)

(defun make-display (columns rows)
  (let ((display (ltd::make-display :font *font* :owner sb-thread:*current-thread*)))
    (ltd:resize-display display (* columns (ltd:font-width *font*)) (* rows (ltd:font-height *font*)))
    display))

(defun feed (screen text)
  (lispterm.engine:feed screen (babel:string-to-octets text :encoding :utf-8)))

(defun esc (tail) (concatenate 'string (string #\Escape) tail))
(defun apc (payload) (concatenate 'string (esc "_") payload (esc "\\")))

(defun draw (display screen)
  (destructuring-bind (row column visible shape) (lispterm::screen-cursor-state screen)
    (ltd:draw-frame display (lispterm::screen-grid screen) :cursor-row row :cursor-col column
                                                           :cursor-visible visible :cursor-shape shape))
  display)

(defun base64 (octets)
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (with-output-to-string (out)
      (loop for i from 0 below (length octets) by 3
            for n = (- (length octets) i)
            for word = (logior (ash (aref octets i) 16)
                               (ash (if (> n 1) (aref octets (+ i 1)) 0) 8)
                               (if (> n 2) (aref octets (+ i 2)) 0))
            do (write-char (char alphabet (ldb (byte 6 18) word)) out)
               (write-char (char alphabet (ldb (byte 6 12) word)) out)
               (write-char (if (> n 1) (char alphabet (ldb (byte 6 6) word)) #\=) out)
               (write-char (if (> n 2) (char alphabet (ldb (byte 6 0) word)) #\=) out)))))

(defun block-payload (red green blue)
  "A 16 by 16 picture of one colour as f=24 data."
  (let ((octets (make-array (* 16 16 3) :element-type '(unsigned-byte 8))))
    (dotimes (pixel (* 16 16) (base64 octets))
      (setf (aref octets (* pixel 3)) red
            (aref octets (+ 1 (* pixel 3))) green
            (aref octets (+ 2 (* pixel 3))) blue))))

(defparameter *strip* (make-string 66 :initial-element #\Space))

(defun send-scored-steps (screen)
  (feed screen (concatenate 'string
                            (apc "Ga=d,d=I,i=41200,q=2") (apc "Ga=d,d=I,i=41201,q=2")
                            (apc "Ga=d,d=I,i=41202,q=2")))
  (feed screen (esc "[2J"))
  (feed screen (esc "[?25l"))
  (feed screen (concatenate 'string (esc "[18;1H") (esc "[0m") *strip* (esc "[20;1H")))
  (feed screen (concatenate 'string (esc "[12;10H")
                            (apc (format nil "Ga=T,t=d,f=24,s=16,v=16,i=41200,q=2,p=43200,C=1;~a"
                                         (block-payload 255 0 0)))))
  (feed screen (apc (format nil "Ga=t,t=d,f=24,s=16,v=16,i=41201,q=2;~a" (block-payload 0 255 0))))
  (feed screen (concatenate 'string (esc "[12;20H") (apc "Ga=p,i=41201,p=43201,C=1,q=2")))
  (feed screen (apc (format nil "Ga=t,t=d,f=24,s=16,v=16,i=41202,q=2;~a" (block-payload 0 0 255))))
  (feed screen (concatenate 'string (esc "[12;30H") (apc "Ga=p,i=41202,p=43202,C=1,q=2")))
  (feed screen (concatenate 'string (esc "[18;1H") (esc "[0m") *strip* (esc "[20;1H"))))

(defun expected-pixel (x y)
  "What the scored frame shows at X, Y of an 8 by 16 cell grid."
  (flet ((in-block-p (column) (and (<= (* 11 16) y (1- (* 12 16)))
                                   (<= (* (1- column) 8) x (+ 15 (* (1- column) 8))))))
    (cond ((in-block-p 10) #xffff0000)
          ((in-block-p 20) #xff00ff00)
          ((in-block-p 30) #xff0000ff)
          (t *background*))))

(defun frame-matches-p (display)
  (let ((width (ltd:display-width display)) (frame (ltd:display-framebuffer display)))
    (dotimes (y (ltd:display-height display) t)
      (dotimes (x width)
        (unless (= (aref frame (+ x (* y width))) (expected-pixel x y))
          (return-from frame-matches-p (values nil x y (aref frame (+ x (* y width))))))))))

(defun rgb-placement-tests ()
  (check (and (= 8 (ltd:font-width *font*)) (= 16 (ltd:font-height *font*))) :default-font-is-8-by-16)
  (let ((screen (lispterm.engine:make-screen :columns 80 :rows 24))
        (display (make-display 80 24)))
    (send-scored-steps screen)
    (check (null (nerimux/terminal:screen-response-queue screen)) :q=2-sends-no-reply)
    (check (equal '(19 0) (list (lispterm.engine:cursor-row screen) (lispterm.engine:cursor-column screen)))
           :cursor-where-the-steps-left-it)
    (check (loop for row below 24
                 always (loop for column below 80
                              always (eql #\Space (lispterm.engine:cell-character
                                                   (lispterm.engine:cell-at screen row column)))))
           :no-command-printed)
    (draw display screen)
    (check (frame-matches-p display) :three-exact-blocks-on-a-blank-screen)
    ;; The restore steps delete the pictures; the screen is blank again.
    (feed screen (concatenate 'string (esc "[?25h") (apc "Ga=d,d=I,i=41200,q=2")
                              (apc "Ga=d,d=I,i=41201,q=2") (apc "Ga=d,d=I,i=41202,q=2")
                              (esc "[?25l")))
    (draw display screen)
    (check (every (lambda (pixel) (= pixel *background*)) (ltd:display-framebuffer display))
           :deleted-pictures-leave-the-frame)))

(defun scrolling-tests ()
  "A picture moves up with the row it stands on and leaves with an erase."
  (let ((screen (lispterm.engine:make-screen :columns 80 :rows 24))
        (display (make-display 80 24)))
    (feed screen (concatenate 'string (esc "[?25l") (esc "[12;10H")
                              (apc (format nil "Ga=T,t=d,f=24,s=16,v=16,i=7,q=2,C=1;~a"
                                           (block-payload 255 0 0)))
                              (esc "[24;1H") (string #\Newline)))
    (draw display screen)
    (let ((width (ltd:display-width display)) (frame (ltd:display-framebuffer display)))
      (check (= #xffff0000 (aref frame (+ 72 (* (* 10 16) width)))) :picture-scrolled-up-one-row)
      (check (= *background* (aref frame (+ 72 (* (* 11 16) width)))) :old-row-is-blank))
    (feed screen (concatenate 'string (esc "[11;1H") (esc "[2K")))
    (draw display screen)
    (check (every (lambda (pixel) (= pixel *background*)) (ltd:display-framebuffer display))
           :erasing-the-line-erases-the-picture)))

(defun red-block (position)
  (concatenate 'string (esc "[?25l") (esc position)
               (apc (format nil "Ga=T,t=d,f=24,s=16,v=16,i=7,q=2,C=1;~a" (block-payload 255 0 0)))))

(defun pixel (display x y)
  (aref (ltd:display-framebuffer display) (+ x (* y (ltd:display-width display)))))

(defun scrollback-view-tests ()
  "A picture that scrolled into the history is drawn again in a view scrolled back to it."
  (let ((screen (lispterm.engine:make-screen :columns 80 :rows 24))
        (display (make-display 80 24)))
    (feed screen (concatenate 'string (red-block "[1;10H") (esc "[24;1H")
                              (make-string 3 :initial-element #\Newline)))
    (draw display screen)
    (check (every (lambda (pixel) (= pixel *background*)) (ltd:display-framebuffer display))
           :picture-left-the-live-screen)
    (ltd:draw-frame display (lispterm::screen-grid screen 3) :cursor-visible nil)
    (check (and (= #xffff0000 (pixel display 72 0)) (= #xffff0000 (pixel display 87 15))
                (= *background* (pixel display 88 0)) (= *background* (pixel display 72 16)))
           :picture-drawn-in-the-scrolled-back-view)
    (ltd:draw-frame display (lispterm::screen-grid screen 2) :cursor-visible nil)
    (check (every (lambda (pixel) (= pixel *background*)) (ltd:display-framebuffer display))
           :picture-gone-one-line-further-down)))

(defun highlight-tests ()
  "A highlighted cell shows its inverted text instead of the picture."
  (let* ((screen (lispterm.engine:make-screen :columns 80 :rows 24))
         (display (make-display 80 24))
         (line (+ 11 (progn (feed screen (red-block "[12;10H"))
                            (lispterm.engine:top-line screen)))))
    (ltd:draw-frame display (lispterm::screen-grid screen 0 (cons line 9) (cons line 10))
                    :cursor-visible nil)
    (check (and (/= #xffff0000 (pixel display 72 176)) (/= *background* (pixel display 72 176)))
           :highlighted-half-shows-the-inversion)
    (check (= #xffff0000 (pixel display 80 176)) :other-half-keeps-the-picture)
    (ltd:draw-frame display (lispterm::screen-grid screen) :cursor-visible nil)
    (check (= #xffff0000 (pixel display 72 176)) :picture-returns-with-the-highlight-gone)))

(defun run-tests ()
  (rgb-placement-tests)
  (scrolling-tests)
  (scrollback-view-tests)
  (highlight-tests)
  (format t "~&(:graphics-placement-checks ~d :passed T)~%" *checks*))
