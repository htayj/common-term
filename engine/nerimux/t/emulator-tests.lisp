(in-package #:nerimux/test/terminal)

(describe "terminal-suite/copy-mode"

  (it "scrollback-accumulates"
    (with-screen (s 5 3)
      (feed-lines s "L0" "L1" "L2" "L3" "L4")
      (expect (= 2 (length (screen-scrollback s))))
      (expect (string= "L2" (row-string s 0 :end 2)))
      (expect (string= "L4" (row-string s 2 :end 2)))))

  (it "copy-offset-projects-history"
    (with-screen (s 5 3)
      (feed-lines s "L0" "L1" "L2" "L3" "L4")
      (setf (screen-copy-mode-p s) t)
      (dolist (group '((0 ((0 "L2") (2 "L4")))
                       (1 ((0 "L1") (1 "L2") (2 "L3")))
                       (2 ((0 "L0") (1 "L1") (2 "L2")))))
        (destructuring-bind (offset checks) group
          (setf (screen-copy-offset s) offset)
          (check-table (loop for (row expected) in checks
                             collect (list (display-row-string s row :end 2)
                                           expected
                                           (format nil "offset ~D row ~D"
                                                   offset row)))
                       :test #'string=)))))

  (it "copy-mode-off-ignores-offset"
    (with-screen (s 5 3)
      (feed-lines s "L0" "L1" "L2" "L3" "L4")
      (setf (screen-copy-mode-p s) nil
            (screen-copy-offset s) 2)
      (expect (string= "L2" (display-row-string s 0 :end 2)))
      (expect (string= "L4" (display-row-string s 2 :end 2))))))

(describe "copy-mode/display-cell-oob"

  (it "display-cell-scrollback-col-oob-returns-blank"
    (with-screen (s 10 3)
      (let ((narrow-row (make-array 3 :initial-element
                                      (nerimux/terminal/types:blank-cell))))
        (setf (nerimux/terminal/types:screen-scrollback s) (list narrow-row))
        (setf (nerimux/terminal/types:screen-copy-mode-p s) t
              (nerimux/terminal/types:screen-copy-offset  s) 1))
      (let ((cell (nerimux/terminal/actions:screen-display-cell s 5 0)))
        (expect (char= #\Space (nerimux/terminal/types:cell-char cell))))))

  (it "display-cell-live-row-oob-returns-blank"
    (with-screen (s 5 3)
      (feed-lines s "L0" "L1" "L2")
      (let ((cell (nerimux/terminal/actions:screen-display-cell s 0 3)))
        (expect (char= #\Space (nerimux/terminal/types:cell-char cell))))))

  (it "display-cell-scrollback-nil-row-returns-blank"
    (with-screen (s 5 3)
      (setf (nerimux/terminal/types:screen-scrollback s) (list nil))
      (setf (nerimux/terminal/types:screen-copy-mode-p s) t
            (nerimux/terminal/types:screen-copy-offset  s) 1)
      (let ((cell (nerimux/terminal/actions:screen-display-cell s 0 0)))
        (expect (char= #\Space (nerimux/terminal/types:cell-char cell)))))))

(describe "terminal-suite/screen-process-bytes-suite"

  (it "screen-process-bytes-start-end-slice"
    (with-screen (s 10 5)
      (let ((buf (map '(simple-array (unsigned-byte 8) (*)) #'char-code "ABCDE")))
        (screen-process-bytes s buf :start 1 :end 3))
      (expect (char= #\B (char-at s 0 0)))
      (expect (char= #\C (char-at s 1 0)))
      (expect (char= #\Space (char-at s 2 0)))))

  (it "screen-process-bytes-empty-slice-is-noop"
    (with-screen (s 10 5)
      (screen-clear-dirty s)
      (let ((buf (map '(simple-array (unsigned-byte 8) (*)) #'char-code "XYZ")))
        (screen-process-bytes s buf :start 0 :end 0))
      (expect (char= #\Space (char-at s 0 0)))))

  (it "screen-process-bytes-processes-full-buffer-by-default"
    (with-screen (s 10 5)
      (let ((buf (map '(simple-array (unsigned-byte 8) (*)) #'char-code "HELLO")))
        (screen-process-bytes s buf))
      (expect (string= "HELLO" (row-string s 0 :end 5))))))

(describe "terminal-suite/trim-scroll-history-suite"

  (it "trim-scroll-history-caps-at-effective-limit"
    (with-screen (s 5 3)
      (let ((cap nerimux/terminal:+max-scrollback-lines+))
        (setf (nerimux/terminal/types:screen-scrollback s)
              (loop repeat (+ cap 50)
                    collect (make-array 5 :initial-element
                                         (nerimux/terminal/types:blank-cell))))
        (nerimux/terminal/actions:trim-scroll-history s)
        (expect (= cap (length (nerimux/terminal/types:screen-scrollback s)))))))

  (it "trim-scroll-history-noop-when-within-limit"
    (with-screen (s 5 3)
      (setf (nerimux/terminal/types:screen-scrollback s)
            (loop repeat 2 collect (make-array 5 :initial-element
                                                 (nerimux/terminal/types:blank-cell))))
      (nerimux/terminal/actions:trim-scroll-history s)
      (expect (= 2 (length (nerimux/terminal/types:screen-scrollback s))))))

  (it "scroll-enforces-history-cap-during-feed"
    (with-screen (s 5 3)
      (let ((cap nerimux/terminal:+max-scrollback-lines+))
        (setf (nerimux/terminal/types:screen-scrollback s)
              (loop repeat (1- cap)
                    collect (make-array 5 :initial-element
                                         (nerimux/terminal/types:blank-cell))))
        (loop for i below 5
              do (feed s (format nil "L~D" i))
              do (feed s (format nil "~C~C" #\Return #\Linefeed)))
        (expect (<= (length (nerimux/terminal/types:screen-scrollback s)) cap))))))

(describe "terminal-suite/decstbm-suite"

  (it "decstbm-sets-scroll-region"
    (with-screen (s 10 10)
      (nerimux/terminal/actions:decstbm s 2 7)
      (expect (= 2 (nerimux/terminal/types:screen-scroll-top    s)))
      (expect (= 7 (nerimux/terminal/types:screen-scroll-bottom s)))))

  (it "decstbm-homes-cursor-to-origin"
    (with-screen (s 10 10)
      (setf (nerimux/terminal/types:screen-cursor-x s) 5
            (nerimux/terminal/types:screen-cursor-y s) 5)
      (nerimux/terminal/actions:decstbm s 2 7)
      (check-cursor s 0 0)))

  (it "decstbm-rejects-invalid-region"
    (with-screen (s 10 10)
      (let ((old-top    (nerimux/terminal/types:screen-scroll-top    s))
            (old-bottom (nerimux/terminal/types:screen-scroll-bottom s)))
        (nerimux/terminal/actions:decstbm s 5 5)
        (expect (= old-top    (nerimux/terminal/types:screen-scroll-top    s)))
        (expect (= old-bottom (nerimux/terminal/types:screen-scroll-bottom s))))))

  (it "decstbm-clamps-bottom-to-height-minus-one"
    (with-screen (s 10 10)
      (nerimux/terminal/actions:decstbm s 0 99)
      (expect (= 9 (nerimux/terminal/types:screen-scroll-bottom s))))))

(describe "terminal-suite/screen-consume-bell-suite"

  (it "screen-consume-bell-pending-and-idempotent"
    (with-screen (s 10 5)
      (screen-process-bytes s (make-array 1 :element-type '(unsigned-byte 8)
                                            :initial-contents '(#x07)))
      (expect (nerimux/terminal/types:screen-bell-pending s))
      (expect (nerimux/terminal/types:screen-consume-bell s))
      (expect (nerimux/terminal/types:screen-bell-pending s) :to-be-falsy)
      (expect (nerimux/terminal/types:screen-consume-bell s) :to-be-falsy))))

(describe "terminal-suite/screen-resize-suite"

  (it "screen-resize-dimensions-table"
    (dolist (row '((10 5  20 10 "grow:   10x5 → 20x10")
                   (20 10 10 5  "shrink: 20x10 → 10x5")))
      (destructuring-bind (init-w init-h new-w new-h desc) row
        (declare (ignore desc))
        (with-screen (s init-w init-h)
          (screen-resize s new-w new-h)
          (expect (= new-w (screen-width  s)))
          (expect (= new-h (screen-height s)))))))

  (it "screen-resize-preserves-content-within-new-bounds"
    (with-screen (s 5 3)
      (feed s "hello")
      (screen-resize s 10 5)
      (check-row s 0 "hello")))

  (it "screen-resize-clamps-cursor-inside-new-bounds"
    (with-screen (s 20 10)
      (feed s (esc "[10;20H"))
      (screen-resize s 5 3)
      (expect (<= (screen-cursor-x s) 4))
      (expect (<= (screen-cursor-y s) 2)))))

;;; The octets of a stream reach the screen by three ways: whole, where runs of text
;;; and the common control sequences are read straight from the octets; one at a
;;; time; and from a vector that is not a simple octet vector, which only the parser's
;;; continuations read.  All three must leave the same screen.

(defvar *way-state* 1)

(defun way-below (n)
  (setf *way-state* (mod (+ (* *way-state* 1103515245) 12345) 2147483648))
  (mod (ash *way-state* -8) n))

(defun way-pick (sequence) (elt sequence (way-below (length sequence))))

(defun way-utf-8 (string)
  (lispterm.engine.compat:string-to-octets string))

(defun way-piece ()
  "A part of a stream, as a list of octets."
  (flet ((text (string) (coerce (way-utf-8 string) 'list))
         (control (format &rest arguments)
           (coerce (way-utf-8 (format nil "~C[~?" #\Escape format arguments)) 'list)))
    (case (way-below 24)
      ((0 1 2) (loop repeat (1+ (way-below 30)) collect (+ 32 (way-below 95))))
      ((3 4) (text (coerce (loop repeat (1+ (way-below 12))
                                 collect (way-pick "漢字かな한글😀👍éàßλж★→─ａ１、©"))
                           'string)))
      (5 (text (coerce (list (way-pick "ae#漢😀क")
                             (code-char (way-pick '(#x301 #x308 #xFE0F #x200D #x1F3FD #x94D))))
                       'string)))
      (6 (control "~D;~DH" (way-below 12) (way-below 45)))
      (7 (control "~A~A" (way-pick '("" 0 1 2 7 99)) (way-pick "ABCDEFGd`ae")))
      (8 (control "~A~A" (way-pick '("" 0 1 2)) (way-pick "JK")))
      (9 (control "~{~A~^;~}m"
                  (loop repeat (1+ (way-below 4))
                        collect (way-pick '(0 1 3 4 7 22 27 31 32 44 45 39 49 91 104
                                            "38;5;196" "48;5;21" "38;2;1;2;3" "48;2;200;100;0"
                                            "58;5;9" "38:5:77" "38:2::9:8:7" "4:3")))))
      (10 (list 13))
      (11 (list 10))
      (12 (list 13 10))
      (13 (control "~D;~Dr" (way-below 8) (way-below 12)))
      (14 (control "?~D~A" (way-pick '(6 7 69 2027 1049)) (way-pick "hl")))
      (15 (control "~D;~Ds" (way-below 10) (way-below 45)))
      (16 (way-pick '((#xC3) (#xE6 #xBC) (#xF0 #x9F #x98) (#xC0 #x80) (#xED #xA0 #x80)
                      (#xF8 #x80 #x80 #x80) (#x80) (#xFF) (#xE6 #x41) (#xE6 #xBC #x1B #x5B #x6D))))
      (17 (control "~A~A" (way-pick '("" 1 3)) (way-pick "@PLMSX")))
      (18 (control "4~A" (way-pick "hl")))
      (19 (coerce (way-utf-8 (format nil "~C[1;~C2H~C[3~C[K" #\Escape #\Return #\Escape #\Escape))
                  'list))
      (20 (list 8))
      (21 (list 9))
      (t (text (format nil "~C[?69h~C[~D;~Ds~C[?7~A~C[~A~A漢a字~A"
                       #\Escape #\Escape (1+ (way-below 6)) (+ 2 (way-below 40))
                       #\Escape (way-pick "llh") #\Escape (way-pick '("999C" "99C2D" "40G" "3G"))
                       (way-pick '("" "x" "한")) (way-pick '("" "b" "글글"))))))))

(defun way-screen-state (screen)
  (flet ((cell-state (cell)
           (list (char-code (cell-char cell)) (cell-fg cell) (cell-bg cell) (cell-attrs cell)
                 (nerimux/terminal/types:cell-attrs2 cell)
                 (nerimux/terminal/types:cell-ul-color cell)
                 (mapcar #'char-code (nerimux/terminal/types:cell-combining cell))
                 (cell-width cell) (nerimux/terminal/types:cell-marks cell))))
    (list (map 'list #'cell-state (nerimux/terminal/types:screen-cells screen))
          (mapcar (lambda (line) (map 'list #'cell-state line))
                  (nerimux/terminal/types:screen-scrollback screen))
          (nerimux/terminal/types:screen-scrollback-wrapped screen)
          (screen-cursor-x screen) (screen-cursor-y screen)
          (nerimux/terminal/types:screen-pending-wrap screen)
          (nerimux/terminal/types:screen-cur-fg screen)
          (nerimux/terminal/types:screen-cur-bg screen)
          (nerimux/terminal/types:screen-cur-attrs screen)
          (nerimux/terminal/types:screen-cur-attrs2 screen)
          (nerimux/terminal/types:screen-cur-ul-color screen)
          (nerimux/terminal/types:screen-last-char screen)
          (copy-seq (or (nerimux/terminal/types:screen-wrap-flags screen) #*))
          (nerimux/terminal/types:screen-scroll-top screen)
          (nerimux/terminal/types:screen-scroll-bottom screen))))

(describe "terminal-suite/ways-to-feed"

  (it "leaves the same screen whether the octets come whole, one at a time or through the parser alone"
    (let ((seed 20261224))
      (dotimes (index 1200)
        (setf *way-state* (+ seed (* 7919 index)))
        (let* ((width (+ 2 (way-below 40)))
               (height (+ 1 (way-below 10)))
               (octets (coerce (loop repeat (1+ (way-below 60)) append (way-piece))
                               '(simple-array (unsigned-byte 8) (*))))
               (whole (make-screen width height))
               (single (make-screen width height))
               (parsed (make-screen width height))
               (chunked (make-screen width height)))
          (handler-case
              (progn
                (screen-process-bytes whole octets)
                (dotimes (position (length octets))
                  (screen-process-bytes single octets :start position :end (1+ position)))
                (screen-process-bytes parsed (make-array (length octets)
                                                         :element-type '(unsigned-byte 8)
                                                         :initial-contents octets
                                                         :adjustable t))
                (loop with start = 0
                      while (< start (length octets))
                      do (let ((end (min (length octets) (+ start 1 (way-below 7)))))
                           (screen-process-bytes chunked octets :start start :end end)
                           (setf start end)))
                (let ((expected (way-screen-state parsed)))
                  (unless (and (equal expected (way-screen-state whole))
                               (equal expected (way-screen-state single))
                               (equal expected (way-screen-state chunked)))
                    (format t "~&ways-to-feed: seed ~D case ~D, ~Dx~D, octets ~S~%"
                            seed index width height octets))
                  (expect (equal expected (way-screen-state whole)))
                  (expect (equal expected (way-screen-state single)))
                  (expect (equal expected (way-screen-state chunked)))))
            (error (condition)
              (format t "~&ways-to-feed: seed ~D case ~D signalled ~A~%" seed index condition)
              (expect nil))))))))
