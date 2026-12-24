(in-package #:nerimux/test/terminal)

(describe "terminal-suite/clear-scrollback-suite"

  (it "clear-scrollback-empties-scrollback-list"
    (with-screen (s 5 3)
      (feed-lines s "L0" "L1" "L2" "L3")
      (expect (plusp (length (nerimux/terminal/types:screen-scrollback s))))
      (nerimux/terminal/actions:clear-scrollback s)
      (expect (null (nerimux/terminal/types:screen-scrollback s)))))

  (it "clear-scrollback-noop-on-empty-scrollback"
    (with-screen (s 5 3)
      (expect (null (nerimux/terminal/types:screen-scrollback s)))
      (finishes (nerimux/terminal/actions:clear-scrollback s))
      (expect (null (nerimux/terminal/types:screen-scrollback s)))))

  (it "clear-scrollback-leaves-visible-grid-intact"
    (with-screen (s 5 3)
      (feed s "hello")
      (feed-lines s "" "L1" "L2" "L3")
      (nerimux/terminal/actions:clear-scrollback s)
      (expect (null (nerimux/terminal/types:screen-scrollback s)))
      (let ((any-non-blank nil))
        (dotimes (y 3)
          (unless (row-blank-p s y)
            (setf any-non-blank t)))
        (expect any-non-blank :to-be-truthy)))))

(describe "terminal-suite/scroll-on-clear-edge-cases"

  (it "ed2-pushes-content-to-scrollback-only-when-the-profile-says-so"
    (loop for (saves-p saved-rows) in '((nil 0) (t 5))
          do (let ((s (profile-screen :default :erase-display-saves-screen saves-p)))
               (feed s "AAAAA")
               (feed s (esc "[2J"))
               (expect (= saved-rows
                          (length (nerimux/terminal/types:screen-scrollback s))))
               (expect (row-blank-p s 0)))))

  (it "ed2-pushes-nothing-by-default"
    (with-screen (s 5 3)
      (feed s "AAAAA")
      (feed s (esc "[2J"))
      (expect (null (nerimux/terminal/types:screen-scrollback s))))))

(describe "terminal-suite/numbered-lines"

  (it "a line keeps its number, size and wrapping when it scrolls off the grid"
    (with-screen (s 5 3)
      (feed s (format nil "ABCDEFG~C~C" #\Return #\Linefeed))
      (feed s (esc "#6"))
      (feed s "WI")
      (flet ((line (number) (nerimux/terminal:screen-text-line s number)))
        (dotimes (round 2)
          (expect (nerimux/terminal:text-line-wrapped-p (line 0)))
          (expect (not (nerimux/terminal:text-line-wrapped-p (line 1))))
          (expect (= 1 (nerimux/terminal:text-line-last-column (line 1))))
          (expect (eql #\6 (nerimux/terminal:text-line-size (line 2))))
          (expect (char= #\W (cell-char (nerimux/terminal:text-line-cell (line 2) 0))))
          (feed s (format nil "~C~C~C" #\Linefeed #\Linefeed #\Linefeed)))
        (expect (= 6 (nerimux/terminal:screen-top-line s)))
        (expect (null (line -1)))
        (expect (null (line 9)))
        (feed s (esc "[3J"))
        (expect (null (line 2)))
        (expect (= 6 (nerimux/terminal:screen-first-line s))))))

  (it "the alternate screen has no lines above its grid"
    (with-screen (s 5 3)
      (feed s (format nil "A~C~C~C" #\Linefeed #\Linefeed #\Linefeed))
      (feed s (esc "[?1049h"))
      (expect (null (nerimux/terminal:screen-text-line s 0)))
      (expect (= 1 (nerimux/terminal:screen-first-line s)))
      (feed s (esc "[?1049l"))
      (expect (nerimux/terminal:screen-text-line s 0)))))

(describe "terminal-suite/decstbm-edge-cases"

  (it "decstbm-repeated-call-updates-region"
    (with-screen (s 10 10)
      (nerimux/terminal/actions:decstbm s 0 4)
      (expect (= 0 (nerimux/terminal/types:screen-scroll-top    s)))
      (expect (= 4 (nerimux/terminal/types:screen-scroll-bottom s)))
      (nerimux/terminal/actions:decstbm s 2 8)
      (expect (= 2 (nerimux/terminal/types:screen-scroll-top    s)))
      (expect (= 8 (nerimux/terminal/types:screen-scroll-bottom s)))))

  (it "decstbm-single-row-region-accepted"
    (with-screen (s 5 5)
      (let ((orig-top    (nerimux/terminal/types:screen-scroll-top    s))
            (orig-bottom (nerimux/terminal/types:screen-scroll-bottom s)))
        (nerimux/terminal/actions:decstbm s 0 0)
        (expect (= orig-top    (nerimux/terminal/types:screen-scroll-top    s)))
        (expect (= orig-bottom (nerimux/terminal/types:screen-scroll-bottom s))))))

  (it "decstbm-minimum-valid-region-top-0-bottom-1"
    (with-screen (s 5 5)
      (nerimux/terminal/actions:decstbm s 0 1)
      (expect (= 0 (nerimux/terminal/types:screen-scroll-top    s)))
      (expect (= 1 (nerimux/terminal/types:screen-scroll-bottom s))))))

(describe "terminal-suite/scroll-dirty-restricted-region"

  (it "scroll-up-marks-dirty-with-restricted-region"
    (with-screen (s 5 5)
      (nerimux/terminal/actions:decstbm s 1 3)
      (screen-clear-dirty s)
      (expect (nerimux/terminal/types:screen-dirty-p s) :to-be-falsy)
      (nerimux/terminal/actions:scroll-up-one s)
      (expect (nerimux/terminal/types:screen-dirty-p s))))

  (it "scroll-down-marks-dirty-with-restricted-region"
    (with-screen (s 5 5)
      (nerimux/terminal/actions:decstbm s 1 3)
      (screen-clear-dirty s)
      (nerimux/terminal/actions:scroll-down-one s)
      (expect (nerimux/terminal/types:screen-dirty-p s)))))

(describe "terminal-suite/scroll-content-verification"

  (it "scroll-up-one-displaces-content-upward"
    (with-screen (s 5 3)
      (feed-lines s "ROW0" "ROW1" "ROW2")
      (nerimux/terminal/actions:scroll-up-one s)
      (check-row s 0 "ROW1")
      (check-row s 1 "ROW2")
      (expect (row-blank-p s 2))))

  (it "scroll-down-one-displaces-content-downward"
    (with-screen (s 5 3)
      (feed-lines s "ROW0" "ROW1" "ROW2")
      (nerimux/terminal/actions:scroll-down-one s)
      (expect (row-blank-p s 0))
      (check-row s 1 "ROW0")
      (check-row s 2 "ROW1"))))

(describe "terminal-suite/scroll-metadata-and-resize"
          (it "scroll-up-one-shifts-line-size-metadata"
              (with-screen (s 5 3)
                           (let ((sizes
                                  (nerimux/terminal/types:screen-line-sizes s)))
                             (setf (gethash 1 sizes) :double-width)
                             (nerimux/terminal/actions:scroll-up-one s)
                             (multiple-value-bind (value present-p)
                                 (gethash 0 sizes)
                               (expect present-p)
                               (expect (eq :double-width value)))
                             (expect (not (nth-value 1 (gethash 1 sizes)))))))
          (it "trim-below-cursor-refills-visible-rows-from-history"
              (with-screen (s 5 4)
                           (setf (nerimux/terminal/types:screen-cursor-y s) 0
                                 (nerimux/terminal/types:screen-scrollback s) (list
                                                                               (make-array
                                                                                2
                                                                                :initial-element
                                                                                (nerimux/terminal/types:blank-cell)))
                                 (nerimux/terminal/types:screen-scrollback-wrapped
                                  s) (list nil nil nil))
                           (nerimux/terminal/actions:trim-below-cursor s)
                           (expect
                            (= 3 (nerimux/terminal/types:screen-cursor-y s)))
                           (expect
                            (null (nerimux/terminal/types:screen-scrollback s)))
                           (expect
                            (null
                             (nerimux/terminal/types:screen-scrollback-wrapped
                              s)))))
          (it "trim-below-cursor-is-noop-on-alt-screen"
              (with-screen (s 5 4)
                           (nerimux/terminal/actions:enter-alt-screen s)
                           (setf (nerimux/terminal/types:screen-cursor-y s) 0
                                 (nerimux/terminal/types:screen-scrollback s) (list
                                                                               (make-array
                                                                                5
                                                                                :initial-element
                                                                                (nerimux/terminal/types:blank-cell))))
                           (nerimux/terminal/actions:trim-below-cursor s)
                           (expect
                            (= 0 (nerimux/terminal/types:screen-cursor-y s)))
                           (expect
                            (= 1
                               (length
                                (nerimux/terminal/types:screen-scrollback s)))))))

(describe "terminal-suite/push-row-to-scrollback-suite"

  (it "scroll-up-one-preserves-newest-first-ordering"
    (with-screen (s 5 4)
      (feed-lines s "ROW0" "ROW1" "ROW2" "ROW3")
      (nerimux/terminal/actions:scroll-up-one s)
      (nerimux/terminal/actions:scroll-up-one s)
      (nerimux/terminal/actions:scroll-up-one s)
      (let ((scrollback (nerimux/terminal/types:screen-scrollback s)))
        (expect (= 3 (length scrollback)))
        (let ((newest-char (cell-char (aref (first scrollback) 0))))
          (expect (char= #\R newest-char))))))

  (it "history-cap-enforced-after-scroll-up-one"
    (with-screen (s 5 3)
      (let ((cap nerimux/terminal:+max-scrollback-lines+))
        (setf (nerimux/terminal/types:screen-scrollback s)
              (loop repeat (1- cap)
                    collect (make-array 5 :initial-element
                                          (nerimux/terminal/types:blank-cell)))
              (nerimux/terminal/types:screen-scrollback-wrapped s)
              (loop repeat (1- cap) collect nil))
        (dotimes (_ 3)
          (nerimux/terminal/actions:scroll-up-one s))
        (expect (<= (length (nerimux/terminal/types:screen-scrollback s)) cap))))))

(describe "terminal-suite/wrap-flag-shift"

  (it "shifts the flags of any rows as REPLACE does, in one word and in several"
    (let ((seed 20261224) (state 20261224))
      (flet ((below (n)
               (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
               (mod (ash state -8) n)))
        (dotimes (trial 20000)
          (let* ((length (1+ (below 90)))
                 (flags (make-array length :element-type 'bit :initial-element 0))
                 (top (1- (below (+ length 3))))
                 (bottom (1- (below (+ length 4))))
                 (screen (make-screen 4 4)))
            (dotimes (row length)
              (setf (sbit flags row) (below 2)))
            (let ((expected (copy-seq flags))
                  (end (min (1+ bottom) length)))
              (when (< -1 top end)
                (replace expected expected :start1 top :start2 (1+ top) :end2 end)
                (setf (sbit expected (1- end)) 0))
              (setf (nerimux/terminal/types:screen-wrap-flags screen) flags)
              (nerimux/terminal/types:%shift-line-wrapped-up screen top bottom)
              (unless (equal expected (nerimux/terminal/types:screen-wrap-flags screen))
                (format t "~&wrap-flag-shift: seed ~D trial ~D length ~D top ~D bottom ~D~%"
                        seed trial length top bottom))
              (expect (equal expected (nerimux/terminal/types:screen-wrap-flags screen))))))))))
