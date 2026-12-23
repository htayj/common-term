(in-package #:nerimux/terminal/actions)

(defun reset-terminal-modes (screen)
  "Reset all terminal mode flags and scroll region to their VT100 defaults.
   Covers: cursor visibility, autowrap, charset, and the scroll region."
  (setf (screen-cursor-visible screen) t
        (screen-scroll-top screen) 0
        (screen-scroll-bottom screen) (1- (screen-height screen))
        (screen-charset screen) :ascii
        (screen-g0-charset screen) :ascii
        (screen-g1-charset screen) :ascii
        (screen-g2-charset screen) :ascii
        (screen-g3-charset screen) :ascii
        (screen-national-charsets screen) nil
        (screen-single-shift screen) nil
        (screen-active-g screen) :g0
        (screen-tab-stops screen) :default
        (screen-origin-mode screen) nil
        (screen-autowrap screen) t
        (screen-reverse-wrap screen) nil
        (screen-extended-reverse-wrap screen) nil
        (screen-insert-mode screen) nil
        (screen-newline-mode screen) nil
        (screen-reverse-screen screen) nil
        (screen-app-cursor-keys screen) nil
        (screen-app-keypad screen) nil
        (screen-vt52-mode screen) nil
        (screen-vt52-graphics screen) nil
        (screen-pending-wrap screen) nil
        (screen-synchronized-output screen) nil)
  (reset-checksum-extension screen)
  (clrhash (screen-line-sizes screen)))

(defun ris-action (screen)
  "RIS, ESC c: hard terminal reset.
   Clears the entire cell grid, homes the cursor, resets all SGR attributes,
   cursor visibility, and restores the scroll region to the full screen height."
  ;; RIS supersedes any pending DECCOLM request and restores the 80-column grid.
  (set-column-mode screen nil)
  (setf (screen-alt-cells screen) nil)
  (set-cursor screen 0 0)
  (reset-sgr-pen screen)
  (reset-terminal-modes screen)
  (setf (screen-cur-protection screen) 0
        (screen-attribute-extent screen) 0)
  (reset-mouse-state screen)
  (setf (screen-resize-notifications screen) nil
        (screen-keep-screen-on-column-change screen) nil
        (screen-saved-modes screen) nil
        (screen-sgr-stack screen) nil
        (screen-sgr-stack-overflow screen) 0)
  (set-cursor-shape screen 1)
  (clrhash (screen-soft-charsets screen))
  (change-title-modes screen nil nil)
  (reset-profile-state screen))

(defun decstr-action (screen)
  "DECSTR, CSI ! p: soft terminal reset.  Restores modes and the SGR pen to their
   power-on defaults but, unlike RIS, does NOT clear the screen or move the cursor.
   Resets the SGR pen, the terminal modes (charset / origin / autowrap / insert /
   scroll region / cursor visibility / pending wrap / tab stops via
   reset-terminal-modes), bracketed-paste mode, and the DECSC saved-cursor
   (a later DECRC then homes, per xterm)."
  (reset-sgr-pen screen)
  (reset-terminal-modes screen)
  (reset-width-policy screen)
  (setf (screen-cur-protection screen) 0)
  (setf (screen-bracketed-paste screen) nil
        (screen-saved-cursor screen) nil))

(defun decaln-action (screen)
  "DECALN, ESC # 8: fill the entire screen with 'E' (the VT100 screen-alignment
   test pattern, used by vttest and terminal conformance suites), remove the
   scroll region, turn origin mode off, then home the cursor.  Each cell becomes
   a default-attribute 'E'."
  (clrhash (screen-line-sizes screen))
  (dotimes (y (screen-height screen))
    (dotimes (x (screen-width screen))
      (setf (screen-cell screen x y) (make-cell :char #\E :marks +mark-occupied+))))
  (setf (screen-scroll-top screen) 0
        (screen-scroll-bottom screen) (1- (screen-height screen))
        (screen-origin-mode screen) nil)
  (set-cursor screen 0 0)
  (setf (screen-dirty-p screen) t))
