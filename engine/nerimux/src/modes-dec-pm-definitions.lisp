(in-package #:nerimux/terminal/actions)

(defvar *defer-column-resize* nil
  "When bound during a host-managed feed, leave physical resizing to the host.")

(defconstant +maximum-page-lines+ 300
  "The tallest grid the host accepts.")

(defun request-page-size (screen columns rows)
  "Resize the grid, or leave a request for the host when it manages the size."
  (unless *defer-column-resize*
    (screen-resize screen columns rows))
  (setf (screen-geometry-columns screen) columns
        (screen-geometry-rows screen) rows)
  (incf (screen-geometry-generation screen)))

(defun set-column-mode (screen wide-p &key keep-screen-p keep-size-p)
  (unless keep-size-p
    (request-page-size screen (if wide-p 132 80) (screen-height screen)))
  ;; Apply the reset in CSI parameter order without changing the stride.
  (setf (screen-column-mode screen) wide-p
        (screen-scroll-top screen) 0
        (screen-scroll-bottom screen) (1- (screen-height screen))
        (screen-left-margin screen) 0 (screen-set-right-margin screen) nil
        (screen-cursor-x screen) 0 (screen-cursor-y screen) 0
        (screen-pending-wrap screen) nil (screen-dirty-p screen) t)
  (unless keep-screen-p
    (setf (screen-rows screen) (%make-blank-rows (screen-width screen) (screen-height screen))
          (screen-row-base screen) 0)
    (clrhash (screen-line-sizes screen))
    (nerimux/terminal/types::%clear-all-line-wrapped screen)))

(defun set-columns-per-page (screen parameter)
  "DECSCPP, CSI Pn $ |: 80 columns for 0 or 80 and 132 for 132, keeping the
   screen.  Other widths are ignored."
  (let ((columns (case parameter ((0 80) 80) (132 132))))
    (when (and columns (sequence-honoured-p screen :decscpp))
      (setf (screen-column-mode screen) (= columns 132))
      (request-page-size screen columns (screen-height screen)))))

(defun request-page-lines (screen lines)
  ;; xterm checks one permission, SetWinLines (24), for every line count.
  (when (window-op-allowed-p screen 24)
    (request-page-size screen (screen-width screen) (min lines +maximum-page-lines+))))

(defun set-lines-per-page (screen lines)
  "DECSLPP, CSI Pn t with Pn of 24 or more."
  (when (>= lines 24)
    (request-page-lines screen lines)))

(defun set-lines-per-screen (screen lines)
  "DECSNLS, CSI Pn * |.  The screen always shows the whole page, so this sets
   the page length too."
  (when (and (<= 1 lines 255) (sequence-honoured-p screen :decsnls))
    (request-page-lines screen lines)))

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
  :set ((set-column-mode screen t :keep-screen-p (screen-keep-screen-on-column-change screen)))
  :reset ((set-column-mode screen nil :keep-screen-p (screen-keep-screen-on-column-change screen))))

(define-terminal-mode decscnm (:dec 5)
  "Reverse video for the whole screen."
  :state (screen-reverse-screen screen)
  :set ((setf (screen-reverse-screen screen) t
              (screen-dirty-p screen) t))
  :reset ((setf (screen-reverse-screen screen) nil
                (screen-dirty-p screen) t)))

(define-terminal-mode decom (:dec 6)
  "Origin mode: rows are counted from the top margin and columns from the left
   margin, and the cursor stays inside the margins."
  :state (screen-origin-mode screen)
  :set ((setf (screen-origin-mode screen) t)
        (home-cursor screen))
  :reset ((setf (screen-origin-mode screen) nil)
          (home-cursor screen)))

(define-terminal-mode decawm (:dec 7)
  "Autowrap."
  :flag screen-autowrap)

(define-terminal-mode decnrcm (:dec 42)
  "National replacement character sets.  SCS can select one only while it is set; as
   in xterm, resetting it does not undo a selection."
  :state (screen-national-charsets screen)
  :set ((change-national-charsets screen t))
  :reset ((change-national-charsets screen nil))
  :level 2)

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

(define-terminal-mode declrmm (:dec 69)
  "Left and right margin mode: DECSLRM sets the margins only while it is set, and
   resetting it puts them back at the edges of the page."
  :state (screen-left-right-margin-mode screen)
  :set ((set-left-right-margin-mode screen t))
  :reset ((set-left-right-margin-mode screen nil))
  :level 4)

(define-fixed-terminal-mode decpccm (:dec 64) :permanently-reset
  "Page cursor-coupling mode.  There is one page, so nothing can be uncoupled." :level 4)

(define-terminal-mode decsdm (:dec 80)
  "Sixel display mode: Sixel pictures go to the top left of the screen and neither
   scroll it nor move the cursor."
  :flag screen-sixel-display-mode)

(define-terminal-mode sixel-scrolls-right (:dec 8452)
  "A Sixel picture leaves the cursor right of it rather than below its first column."
  :flag screen-sixel-scrolls-right)

(define-terminal-mode decncsm (:dec 95)
  "DECCOLM keeps the screen contents."
  :flag screen-keep-screen-on-column-change :level 4)

(define-terminal-mode focus-events (:dec 1004)
  "Report focus in and focus out."
  :flag screen-focus-events)

(define-terminal-mode alternate-scroll (:dec 1007)
  "On the alternate screen the mouse wheel sends cursor keys, while no mouse
   tracking mode is on."
  :flag screen-alternate-scroll)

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

(define-terminal-mode arrow-key-swap (:dec 1243)
  "The Left and Right keys change places while the cursor is in a right-to-left
   paragraph."
  :setting :bidi
  :flag screen-arrow-key-swap)

(define-terminal-mode bidi-autodetect (:dec 2501)
  "The direction of a paragraph is that of its first strong character; SCP gives
   the direction of a paragraph that has none."
  :setting :bidi
  :state (logtest +mark-bidi-autodetect+ (screen-bidi-marks screen))
  :set ((change-bidi-marks screen +mark-bidi-autodetect+ t))
  :reset ((change-bidi-marks screen +mark-bidi-autodetect+ nil)))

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
