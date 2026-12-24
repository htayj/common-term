(in-package #:nerimux/terminal/actions)

(define-terminal-mode irm (:ansi 4)
  "Insert mode: printed characters shift the rest of the line right."
  :flag screen-insert-mode)

(define-terminal-mode bdsm (:ansi 8)
  "Bidirectional support mode.  Set is implicit: the terminal puts the text of a
   paragraph in visual order.  Reset is explicit: the application has done so."
  :setting :bidi
  :state (not (logtest +mark-bidi-explicit+ (screen-bidi-marks screen)))
  :set ((change-bidi-marks screen +mark-bidi-explicit+ nil))
  :reset ((change-bidi-marks screen +mark-bidi-explicit+ t)))

(define-terminal-mode lnm (:ansi 20)
  "Newline mode: LF, VT and FF also return the carriage."
  :flag screen-newline-mode)

(defmacro define-reset-ansi-modes (&rest modes)
  "Register MODES, each (NAME NUMBER DOCUMENTATION), as recognised but always reset:
   the ANSI modes DEC STD 070 lists for DECRQM and the VT420 does not implement."
  `(progn
     ,@(loop for (name number documentation) in modes
             collect `(define-fixed-terminal-mode ,name (:ansi ,number) :permanently-reset
                        ,documentation :level 3))))

(define-reset-ansi-modes
  (gatm 1 "Guarded area transfer mode.")
  (srtm 5 "Status report transfer mode.")
  (vem 7 "Vertical editing mode.")
  (hem 10 "Horizontal editing mode.")
  (pum 11 "Positioning unit mode.")
  (feam 13 "Format effector action mode.")
  (fetm 14 "Format effector transfer mode.")
  (matm 15 "Multiple area transfer mode.")
  (ttm 16 "Transfer termination mode.")
  (satm 17 "Selected area transfer mode.")
  (tsm 18 "Tabulation stop mode.")
  (ebm 19 "Editing boundary mode."))
