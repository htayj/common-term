(in-package #:nerimux/test/terminal)

(describe "terminal-suite/decstr-action-direct-suite"

  (it "decstr-action-resets-modes-without-clearing-screen"
    (with-screen (s 10 5)
      (feed s "hello")
      (setf (nerimux/terminal/types:screen-insert-mode s)    t
            (nerimux/terminal/types:screen-autowrap s)       nil
            (nerimux/terminal/types:screen-cursor-visible s) nil)
      (nerimux/terminal/actions:set-cursor s 5 0)
      (nerimux/terminal/actions:decstr-action s)
      (expect (not (nerimux/terminal/types:screen-insert-mode s)))
      (expect (nerimux/terminal/types:screen-autowrap s) :to-be-truthy)
      (expect (nerimux/terminal/types:screen-cursor-visible s) :to-be-truthy)
      (expect (string= "hello" (row-string s 0 :end 5)))
      (expect (= 5 (screen-cursor-x s)))))

  (it "decstr-action-resets-sgr-pen"
    (with-screen (s 10 5)
      (setf (nerimux/terminal/types:screen-cur-attrs s) #x01
            (nerimux/terminal/types:screen-cur-fg    s) 1)
      (nerimux/terminal/actions:decstr-action s)
      (expect (= 0 (nerimux/terminal/types:screen-cur-attrs s)))
      (expect (= nerimux/terminal/types:+default-color+ (nerimux/terminal/types:screen-cur-fg s)))))

  (it "decstr-action-clears-app-cursor-keys-bracketed-paste-and-saved-cursor"
    (with-screen (s 10 5)
      (setf (nerimux/terminal/types:screen-app-cursor-keys s) t
            (nerimux/terminal/types:screen-bracketed-paste s) t)
      (nerimux/terminal/actions:save-cursor s)
      (nerimux/terminal/actions:decstr-action s)
      (expect (nerimux/terminal/types:screen-app-cursor-keys s) :to-be-falsy)
      (expect (nerimux/terminal/types:screen-bracketed-paste s) :to-be-falsy)
      (expect (null (nerimux/terminal/types:screen-saved-cursor s))))))

(describe "terminal-suite/decaln-action-direct-suite"

  (it "decaln-action-fills-every-cell-with-e"
    (with-screen (s 5 3)
      (nerimux/terminal/actions:decaln-action s)
      (dotimes (y 3)
        (dotimes (x 5)
          (expect (char= #\E (char-at s x y)))))))

  (it "decaln-action-homes-the-cursor"
    (with-screen (s 10 5)
      (nerimux/terminal/actions:set-cursor s 7 3)
      (nerimux/terminal/actions:decaln-action s)
      (check-cursor s 0 0)))

  (it "decaln-removes-scroll-region-and-origin-mode"
    (with-screen (s 80 24)
      (feed s (esc "[5;10r"))
      (feed s (esc "[?6h"))
      (feed s (esc "#8"))
      (expect (= 0 (nerimux/terminal/types:screen-scroll-top s)))
      (expect (= 23 (nerimux/terminal/types:screen-scroll-bottom s)))
      (expect (nerimux/terminal/types:screen-origin-mode s) :to-be-falsy)
      (check-cursor s 0 0)
      (feed s (esc "[99;1H"))
      (feed s "A")
      (expect (char= #\A (char-at s 0 23)))
      (expect (char= #\E (char-at s 0 9)))))

  (it "decaln-action-marks-screen-dirty"
    (with-screen (s 5 3)
      (screen-clear-dirty s)
      (expect (nerimux/terminal/types:screen-dirty-p s) :to-be-falsy)
      (nerimux/terminal/actions:decaln-action s)
      (expect (nerimux/terminal/types:screen-dirty-p s))))

  (it "decaln-action-overwrites-existing-content"
    (with-screen (s 5 3)
      (feed s "hello")
      (nerimux/terminal/actions:decaln-action s)
      (expect (char= #\E (char-at s 0 0))))))

(describe "terminal-suite/ansi-mode-direct-suite"

  (it "set-ansi-mode-4-sets-insert-mode"
    (with-screen (s 10 5)
      (expect (nerimux/terminal/types:screen-insert-mode s) :to-be-falsy)
      (nerimux/terminal/actions:set-ansi-mode s '(4))
      (expect (nerimux/terminal/types:screen-insert-mode s) :to-be-truthy)))

  (it "reset-ansi-mode-4-clears-insert-mode"
    (with-screen (s 10 5)
      (setf (nerimux/terminal/types:screen-insert-mode s) t)
      (nerimux/terminal/actions:reset-ansi-mode s '(4))
      (expect (nerimux/terminal/types:screen-insert-mode s) :to-be-falsy)))

  (it "set-ansi-mode-20-sets-newline-mode"
    (with-screen (s 10 5)
      (nerimux/terminal/actions:set-ansi-mode s '(20))
      (expect (nerimux/terminal/types:screen-newline-mode s) :to-be-truthy)))

  (it "reset-ansi-mode-20-clears-newline-mode"
    (with-screen (s 10 5)
      (setf (nerimux/terminal/types:screen-newline-mode s) t)
      (nerimux/terminal/actions:reset-ansi-mode s '(20))
      (expect (nerimux/terminal/types:screen-newline-mode s) :to-be-falsy)))

  (it "set-ansi-mode-accepts-multiple-params-in-one-call"
    (with-screen (s 10 5)
      (nerimux/terminal/actions:set-ansi-mode s '(4 20))
      (expect (nerimux/terminal/types:screen-insert-mode s) :to-be-truthy)
      (expect (nerimux/terminal/types:screen-newline-mode s) :to-be-truthy)))

  (it "ansi-mode-unknown-param-is-silently-ignored"
    (with-screen (s 10 5)
      (finishes (nerimux/terminal/actions:set-ansi-mode s '(9999)))
      (finishes (nerimux/terminal/actions:reset-ansi-mode s '(9999)))
      (expect (nerimux/terminal/types:screen-insert-mode s) :to-be-falsy)
      (expect (nerimux/terminal/types:screen-newline-mode s) :to-be-falsy))))

(describe "terminal-suite/title-stack-direct-suite"

  (it "push-title-stack-prepends-current-title"
    (with-screen (s 10 5)
      (nerimux/terminal/actions:set-screen-title s "one")
      (nerimux/terminal/actions:push-title-stack s)
      (expect (equal '("one") (nerimux/terminal/types:screen-title-stack s)))))

  (it "push-title-stack-multiple-pushes-newest-first"
    (with-screen (s 10 5)
      (nerimux/terminal/actions:set-screen-title s "one")
      (nerimux/terminal/actions:push-title-stack s)
      (nerimux/terminal/actions:set-screen-title s "two")
      (nerimux/terminal/actions:push-title-stack s)
      (expect (equal '("two" "one") (nerimux/terminal/types:screen-title-stack s)))))

  (it "push-title-stack-discards-oldest-past-max-depth"
    (with-screen (s 10 5)
      (dotimes (i (1+ nerimux/terminal/types:+title-stack-max-depth+))
        (nerimux/terminal/actions:set-screen-title s (format nil "t~D" i))
        (nerimux/terminal/actions:push-title-stack s))
      (expect (= nerimux/terminal/types:+title-stack-max-depth+
                 (length (nerimux/terminal/types:screen-title-stack s))))))

  (it "pop-title-stack-restores-and-removes-top-entry"
    (with-screen (s 10 5)
      (nerimux/terminal/actions:set-screen-title s "original")
      (nerimux/terminal/actions:push-title-stack s)
      (nerimux/terminal/actions:set-screen-title s "changed")
      (nerimux/terminal/actions:pop-title-stack s)
      (expect (string= "original" (nerimux/terminal/types:screen-title s)))
      (expect (null (nerimux/terminal/types:screen-title-stack s)))))

  (it "pop-title-stack-on-empty-stack-is-noop"
    (with-screen (s 10 5)
      (nerimux/terminal/actions:set-screen-title s "kept")
      (finishes (nerimux/terminal/actions:pop-title-stack s))
      (expect (string= "kept" (nerimux/terminal/types:screen-title s))))))

(describe "terminal-suite/osc-default-color-reset-direct-suite"

  (it "reset-osc-default-fg-restores-constant"
    (with-screen (s 10 5)
      (setf (nerimux/terminal/types:screen-osc-default-fg s) #x123456)
      (nerimux/terminal/actions:reset-osc-default-fg s)
      (expect (= nerimux/terminal/types:+osc-default-fg+
                 (nerimux/terminal/types:screen-osc-default-fg s)))))

  (it "reset-osc-default-bg-restores-constant"
    (with-screen (s 10 5)
      (setf (nerimux/terminal/types:screen-osc-default-bg s) #x654321)
      (nerimux/terminal/actions:reset-osc-default-bg s)
      (expect (= nerimux/terminal/types:+osc-default-bg+
                 (nerimux/terminal/types:screen-osc-default-bg s))))))

(describe "terminal-suite/synchronized-output"

  (it "is stored and reported, and parsing goes on while it is set"
    (with-screen (s 80 24)
      (feed s (esc "[?2026h"))
      (expect (equal (list (esc "[?2026;1$y")) (reply-to s (esc "[?2026$p"))))
      (feed s (esc "[5;10HABC"))
      (expect (equal (list (esc "[5;13R")) (reply-to s (esc "[6n"))))
      (feed s (esc "[?2026l"))
      (expect (equal (list (esc "[?2026;2$y")) (reply-to s (esc "[?2026$p"))))
      (expect (string= "ABC" (row-string s 4 :start 9 :end 12)))))

  (it "tells the host once per update, before the grid changes"
    (with-screen (s 20 5)
      (let ((seen '()))
        (setf (nerimux/terminal:screen-synchronize-hook s)
              (lambda (screen) (push (row-string screen 0 :end 3) seen)))
        (feed s (esc "[Hold~C[?2026h~C[Hnew~C[?2026h" #\Escape #\Escape #\Escape))
        (feed s (esc "[?2026l~C[?2026h" #\Escape))
        (expect (equal '("new" "old") seen)))))

  (it "ends at a soft or hard reset"
    (dolist (reset (list (esc "c") (esc "[!p")))
      (with-screen (s 20 5)
        (feed s (esc "[?2026h"))
        (feed s reset)
        (expect (not (nerimux/terminal:screen-synchronized-output s)))))))

(describe "terminal-suite/in-band-resize"

  (it "reports the size on every enable, with the text area in pixels"
    (with-screen (s 80 24)
      (setf (nerimux/terminal:screen-cell-pixel-width s) 8
            (nerimux/terminal:screen-cell-pixel-height s) 16)
      (dotimes (i 2)
        (expect (equal (list (esc "[48;24;80;384;640t")) (reply-to s (esc "[?2048h")))))
      (expect (equal (list (esc "[?2048;1$y")) (reply-to s (esc "[?2048$p"))))))

  (it "reports unknown pixel sizes as 0"
    (with-screen (s 80 24)
      (expect (equal (list (esc "[48;24;80;0;0t")) (reply-to s (esc "[?2048h"))))))

  (it "reports each completed resize once while set, and nothing after reset"
    (with-screen (s 80 24)
      (flet ((resize (columns rows)
               (nerimux/terminal:screen-resize s columns rows)
               (nerimux/terminal:report-screen-size-change s)
               (nerimux/terminal:report-screen-size-change s)
               (replies s)))
        (setf (nerimux/terminal:screen-cell-pixel-width s) 8
              (nerimux/terminal:screen-cell-pixel-height s) 16)
        (expect (null (resize 90 25)))
        (feed s (esc "[?2048h"))
        (replies s)
        (expect (equal (list (esc "[48;30;100;480;800t")) (resize 100 30)))
        (feed s (esc "[?2048l"))
        (expect (null (resize 80 24)))
        (expect (equal (list (esc "[?2048;2$y")) (reply-to s (esc "[?2048$p")))))))

  (it "is turned off by a hard reset"
    (with-screen (s 80 24)
      (feed s (esc "[?2048h~Cc" #\Escape))
      (expect (not (nerimux/terminal:screen-resize-notifications s))))))
