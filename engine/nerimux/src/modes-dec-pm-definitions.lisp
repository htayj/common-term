(in-package #:nerimux/terminal/actions)

(defvar *defer-column-resize* nil
  "When bound during a host-managed feed, leave physical resizing to the host.")

(defun set-column-mode (screen wide-p)
  (let ((columns (if wide-p 132 80)))
    (unless *defer-column-resize*
      (screen-resize screen columns (screen-height screen)))
    ;; Apply the reset in CSI parameter order without changing the stride.
    (setf (screen-cells screen) (%make-blank-cells (* (screen-width screen) (screen-height screen)))
          (screen-column-mode screen) wide-p
          (screen-geometry-columns screen) columns
          (screen-scroll-top screen) 0
          (screen-scroll-bottom screen) (1- (screen-height screen))
          (screen-cursor-x screen) 0 (screen-cursor-y screen) 0
          (screen-pending-wrap screen) nil (screen-dirty-p screen) t)
    (clrhash (screen-line-sizes screen))
    (nerimux/terminal/types::%clear-all-line-wrapped screen)
    (incf (screen-geometry-generation screen))))

(define-terminal-mode decckm (:dec 1)
  "Cursor keys send application sequences."
  :flag screen-app-cursor-keys)

(define-terminal-mode decanm (:dec 2)
  "ANSI mode; resetting it enters VT52 mode.  It can be set again only with
   ESC < from VT52 mode, and the ANSI parameters after it do not cross modes."
  :state (not (screen-vt52-mode screen))
  :reset ((setf (screen-vt52-mode screen) t
                (screen-vt52-graphics screen) nil
                (screen-pending-wrap screen) nil))
  :reset-ends-parameters t)

(define-terminal-mode deccolm (:dec 3)
  "132-column mode."
  :state (screen-column-mode screen)
  :set ((set-column-mode screen t))
  :reset ((set-column-mode screen nil)))

(define-terminal-mode decscnm (:dec 5)
  "Reverse video for the whole screen."
  :state (screen-reverse-screen screen)
  :set ((setf (screen-reverse-screen screen) t
              (screen-dirty-p screen) t))
  :reset ((setf (screen-reverse-screen screen) nil
                (screen-dirty-p screen) t)))

(define-terminal-mode decom (:dec 6)
  "Origin mode: rows are counted from the top margin."
  :state (screen-origin-mode screen)
  :set ((setf (screen-origin-mode screen) t)
        (set-cursor screen 0 (screen-scroll-top screen)))
  :reset ((setf (screen-origin-mode screen) nil)
          (set-cursor screen 0 0)))

(define-terminal-mode decawm (:dec 7)
  "Autowrap."
  :flag screen-autowrap)

(define-terminal-mode decnrcm (:dec 42)
  "National replacement character sets.  While it is reset SCS cannot select one and
   text written through one already selected is ASCII.  As in xterm, the British set
   is a VT100 set and works either way."
  :flag screen-national-charsets :level 2)

(define-terminal-mode reverse-wrap (:dec 45)
  "Reverse wraparound: with autowrap on, BS and CUB continue from column one onto
   the end of the line above when that line wrapped onto this one."
  :flag screen-reverse-wrap)

(define-terminal-mode dectcem (:dec 25)
  "Text cursor visible."
  :flag screen-cursor-visible)

(define-terminal-mode alternate-screen-47 (:dec 47)
  "Alternate screen buffer."
  :state (and (screen-alt-cells screen) t)
  :set ((enter-alt-screen screen))
  :reset ((exit-alt-screen screen)))

(define-terminal-mode focus-events (:dec 1004)
  "Report focus in and focus out."
  :flag screen-focus-events)

(define-terminal-mode alternate-screen-1047 (:dec 1047)
  "Alternate screen buffer."
  :state (and (screen-alt-cells screen) t)
  :set ((enter-alt-screen screen))
  :reset ((exit-alt-screen screen)))

(define-terminal-mode save-cursor-1048 (:dec 1048)
  "Setting saves the cursor as DECSC does and resetting restores it; it reads
   as set while a saved cursor exists."
  :state (and (screen-saved-cursor screen) t)
  :set ((save-cursor screen))
  :reset ((restore-cursor screen)))

(define-terminal-mode alternate-screen-1049 (:dec 1049)
  "Alternate screen buffer, saving the cursor on entry and restoring it on exit."
  :state (and (screen-alt-cells screen) t)
  :set ((enter-alt-screen screen :save-cursor-p t))
  :reset ((exit-alt-screen screen :restore-cursor-p t)))

(define-terminal-mode extended-reverse-wrap (:dec 1045)
  "Extended reverse wraparound: as mode 45, but onto any line above, and from the
   top margin to the bottom one."
  :flag screen-extended-reverse-wrap)

(define-terminal-mode bracketed-paste (:dec 2004)
  "Bracket pasted text with CSI 200 ~ and CSI 201 ~."
  :flag screen-bracketed-paste)

(defun begin-synchronized-output (screen)
  (unless (screen-synchronized-output screen)
    (when (screen-synchronize-hook screen)
      (funcall (screen-synchronize-hook screen) screen))
    (setf (screen-synchronized-output screen) t)))

(define-terminal-mode synchronized-output (:dec 2026)
  "Synchronized output.  Parsing continues while it is set; the host withholds
   frames and resets the mode when an update takes too long."
  :state (screen-synchronized-output screen)
  :set ((begin-synchronized-output screen))
  :reset ((setf (screen-synchronized-output screen) nil)))

(define-terminal-mode grapheme-clusters (:dec 2027)
  "Count columns per grapheme cluster rather than as wcwidth does."
  :state (screen-grapheme-clusters screen)
  :set ((set-grapheme-clusters screen t))
  :reset ((set-grapheme-clusters screen nil)))

(define-terminal-mode in-band-resize (:dec 2048)
  "In-band size reports, sent on every enable and after each completed resize."
  :state (screen-resize-notifications screen)
  :set ((setf (screen-resize-notifications screen) t)
        (report-screen-size screen))
  :reset ((setf (screen-resize-notifications screen) nil)))
