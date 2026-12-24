(in-package #:nerimux/terminal/actions)

(defun reset-soft-terminal-modes (screen)
  "Reset the modes the DEC soft-reset table lists: cursor visibility, origin,
   insert, cursor keys, keypad, character sets and the scroll region, and end a
   synchronized update.  Autowrap, where DEC and xterm differ, is left to the
   caller."
  (setf (screen-cursor-visible screen) t
        (screen-scroll-top screen) 0
        (screen-scroll-bottom screen) (1- (screen-height screen))
        (screen-national-charsets screen) nil
        (screen-origin-mode screen) nil
        (screen-reverse-wrap screen) nil
        (screen-extended-reverse-wrap screen) nil
        (screen-insert-mode screen) nil
        (screen-app-cursor-keys screen) nil
        (screen-app-keypad screen) nil
        (screen-pending-wrap screen) nil
        (screen-synchronized-output screen) nil
        (screen-bidi-marks screen) 0
        (screen-arrow-key-swap screen) t)
  (reset-charsets screen)
  (reset-checksum-extension screen))

(defun reset-terminal-modes (screen)
  "Reset every terminal mode, the scroll region, the tab stops and the line
   sizes to their power-on defaults."
  (reset-soft-terminal-modes screen)
  (setf (screen-tab-stops screen) :default
        (screen-autowrap screen) t
        (screen-newline-mode screen) nil
        (screen-reverse-screen screen) nil
        (screen-vt52-mode screen) nil
        (screen-vt52-graphics screen) nil)
  (clrhash (screen-line-sizes screen)))

(defun ris-action (screen)
  "RIS, ESC c: hard terminal reset.
   Clears the entire cell grid and the scrollback, homes the cursor, resets all
   SGR attributes, cursor visibility, and restores the scroll region to the full
   screen height."
  ;; RIS supersedes any pending DECCOLM request.  It restores the 80-column grid
  ;; only from 132-column mode, as xterm does; a screen of any other width stays.
  (set-column-mode screen nil :keep-size-p (not (screen-column-mode screen)))
  (setf (screen-alt-cells screen) nil)
  (clear-scrollback screen)
  (set-cursor screen 0 0)
  (reset-sgr-pen screen)
  (reset-terminal-modes screen)
  (set-left-right-margin-mode screen nil)
  (setf (screen-cur-protection screen) 0
        (screen-attribute-extent screen) 0)
  (reset-mouse-state screen)
  (setf (screen-supplemental-set screen) :dec-supplemental
        (screen-resize-notifications screen) nil
        (screen-keep-screen-on-column-change screen) nil
        (screen-saved-modes screen) nil
        (screen-sgr-stack screen) nil
        (screen-sgr-stack-overflow screen) 0
        (screen-current-hyperlink screen) nil
        (screen-zone-marks screen) 0
        (screen-partial-notifications screen) nil)
  (clrhash (screen-soft-charsets screen))
  (incf (screen-reset-generation screen))
  (reset-graphics screen)
  (change-title-modes screen nil nil)
  (reset-profile-state screen))

(defun decstr-action (screen)
  "DECSTR, CSI ! p: soft terminal reset.  Unlike RIS it does not clear the
   screen, move the cursor, or touch the tab stops, line sizes, LNM or DECSCNM.
   Resets the SGR pen, the modes of RESET-SOFT-TERMINAL-MODES, the width policy,
   bracketed paste and the DECSC saved cursor (a later DECRC then homes).
   Autowrap goes off, as in the DEC table, unless the profile's
   SOFT-RESET-AUTOWRAP says otherwise."
  (reset-sgr-pen screen)
  (reset-soft-terminal-modes screen)
  (reset-left-right-margins screen)
  (reset-width-policy screen)
  (setf (screen-cur-protection screen) 0
        (screen-autowrap screen) (screen-setting screen :soft-reset-autowrap)
        (screen-bracketed-paste screen) nil
        (screen-saved-cursor screen) nil))

(defun decscl-action (screen parameter c1-parameter)
  "DECSCL, CSI PARAMETER ; C1-PARAMETER \" p: reset, then select the operating
   level (61 to 65) and the C1 transmission.  At level 2 and above a
   C1-PARAMETER of 1 selects 7-bit controls and 0 or 2 selects 8-bit; level 1 is
   always 7-bit.  A level the terminal-id does not support changes nothing, and
   a VT100-class terminal does not know the sequence."
  (let ((level (decscl-parameter-level parameter)))
    (when (and level
               (<= (max level (sequence-minimum-level :decscl))
                   (screen-maximum-level screen)))
      (ecase (screen-setting screen :decscl-reset)
        (:soft (decstr-action screen))
        (:hard (ris-action screen)))
      (set-operating-level screen level)
      (setf (screen-c1-transmission screen)
            (if (or (= level 1) (= c1-parameter 1)) :7bit :8bit)))))

(defun dectid-action (screen parameter)
  "DECTID, CSI PARAMETER , q: choose the terminal DA1 identifies.  Nothing else
   about the terminal changes; an unknown PARAMETER is ignored.  10 is the
   terminal's own ID."
  (let ((terminal-id (case parameter
                       (0 100) (1 101) (2 102) (5 220) (7 320) (9 420)
                       (10 (profile-terminal-id (screen-profile screen))))))
    (when terminal-id
      (setf (screen-reported-terminal-id screen) terminal-id))))

(defun decaln-action (screen)
  "DECALN, ESC # 8: fill the entire screen with 'E' (the VT100 screen-alignment
   test pattern, used by vttest and terminal conformance suites), remove the
   scroll region, turn origin mode off, then home the cursor.  Each cell becomes
   a default-attribute 'E'."
  (clrhash (screen-line-sizes screen))
  (dotimes (y (screen-height screen))
    (dotimes (x (screen-width screen))
      (setf (screen-cell screen x y) (make-cell :char #\E :marks +mark-occupied+))))
  (repair-text-blocks screen)
  (%clear-all-line-wrapped screen)
  (reset-left-right-margins screen)
  (setf (screen-scroll-top screen) 0
        (screen-scroll-bottom screen) (1- (screen-height screen))
        (screen-origin-mode screen) nil)
  (set-cursor screen 0 0)
  (setf (screen-dirty-p screen) t))
