(in-package #:nerimux/terminal/types)

;;; The screen's side of the terminal profile: the state the profile seeds, and
;;; the questions the rest of the engine asks about it.

(defun set-grapheme-clusters (screen on-p)
  "Select how columns are counted, as mode 2027 does.  The two policies track a
   cluster differently, so the one being written ends here."
  (setf (screen-grapheme-clusters screen) on-p)
  (end-cluster (screen-cluster screen)))

(defun reset-width-policy (screen)
  (set-grapheme-clusters screen (eq (profile-width-policy (screen-profile screen))
                                    :grapheme)))

(defun initial-kitty-keyboard-flags (screen)
  (let ((profile (screen-profile screen)))
    (if (eq (profile-keyboard-encoding profile) :kitty)
        (profile-kitty-keyboard-flags profile)
        0)))

(defun initial-modify-other-keys (screen)
  (let ((profile (screen-profile screen)))
    (if (eq (profile-keyboard-encoding profile) :xterm)
        (profile-modify-other-keys profile)
        0)))

(defun reset-keyboard-state (screen)
  "Return every keyboard setting, on both screens, to the start the profile
   configures."
  (setf (screen-kitty-keyboard-flags screen) (initial-kitty-keyboard-flags screen)
        (screen-kitty-keyboard-stack screen) nil
        (screen-other-kitty-keyboard screen) (list (initial-kitty-keyboard-flags screen))
        (screen-modify-other-keys screen) (initial-modify-other-keys screen)
        (screen-format-other-keys screen) (profile-format-other-keys (screen-profile screen))
        (screen-backarrow-sends-backspace screen)
        (profile-backarrow-sends-backspace (screen-profile screen))
        (screen-user-defined-keys screen) nil
        (screen-user-defined-keys-locked screen) nil)
  screen)

(defun reset-checksum-extension (screen)
  (setf (screen-checksum-extension screen)
        (profile-checksum-extension (screen-profile screen))))

(defun reset-sixel-color-registers (screen)
  (setf (screen-sixel-color-registers screen)
        (profile-sixel-color-registers (screen-profile screen))))

(defun reset-sixel-state (screen)
  (let ((profile (screen-profile screen)))
    (setf (screen-sixel-display-mode screen) (not (profile-sixel-scrolling profile))
          (screen-sixel-scrolls-right screen) (profile-sixel-scrolls-right profile)))
  (reset-sixel-color-registers screen))

(defun screen-protected-p (screen)
  "True while DECSCA marks the characters being written as protected from
   selective erase: what DECRQSS and DECCIR report."
  (logtest +mark-protected+ (screen-cur-protection screen)))

(defun default-cursor-style (profile)
  "The DECSCUSR parameter, 1 to 6, for the cursor style PROFILE starts with."
  (+ (ecase (profile-cursor-shape profile) (:block 1) (:underline 3) (:bar 5))
     (if (profile-cursor-blink profile) 0 1)))

(defun screen-cursor-style (screen)
  "The DECSCUSR parameter in force, with 0 as the style it stands for."
  (let ((shape (screen-cursor-shape screen)))
    (if (zerop shape) (default-cursor-style (screen-profile screen)) shape)))

(defun reset-profile-state (screen)
  "Return the state the profile seeds, the operating level, the C1 transmission,
   the terminal-id DA1 reports, the cursor style, the width policy, the checksum
   recipe, the Sixel modes, mode 1007 and the keyboard settings, to its configured
   start.  A hard reset calls this."
  (let ((profile (screen-profile screen)))
    (setf (screen-operating-level screen) (profile-initial-level profile)
          (screen-c1-transmission screen) (profile-c1-transmission profile)
          (screen-reported-terminal-id screen) (profile-terminal-id profile)
          (screen-alternate-scroll screen) (profile-alternate-scroll profile)
          (screen-cursor-shape screen) (default-cursor-style profile)))
  (reset-width-policy screen)
  (reset-checksum-extension screen)
  (reset-sixel-state screen)
  (reset-keyboard-state screen))

(defun screen-setting (screen setting)
  "The value of the profile setting named by the keyword SETTING for SCREEN."
  (profile-setting (screen-profile screen) setting))

(defun screen-maximum-level (screen)
  "The highest operating level SCREEN's terminal-id supports."
  (profile-maximum-level (screen-profile screen)))

(defun set-operating-level (screen level)
  "Select operating LEVEL (1 to 5) as DECSCL does.  Returns true when the level
   was selected and NIL, changing nothing, when LEVEL is not a level or is above
   what the terminal-id supports."
  (when (and (integerp level)
             (<= +minimum-operating-level+ level (screen-maximum-level screen)))
    (setf (screen-operating-level screen) level)
    t))

(defun level-at-least-p (screen level)
  "True when SCREEN's current operating level is LEVEL or higher."
  (>= (screen-operating-level screen) level))

(defun sequence-honoured-p (screen name)
  "True when the level-gated sequence NAME is honoured at SCREEN's current
   operating level.  NAME must have a DEFINE-LEVEL-GATES entry."
  (level-at-least-p screen (sequence-minimum-level name)))

(defun select-c1-transmission (screen transmission)
  "Send later replies with :7BIT or :8BIT controls, as S7C1T and S8C1T do.
   Ignored below the level that has 8-bit controls."
  (when (sequence-honoured-p screen :s7c1t)
    (setf (screen-c1-transmission screen) transmission)))

(defun screen-decscl-setting (screen)
  "The DECSCL parameters in force, as DECRQSS reports them.  Level 1 has no 8-bit
   controls and so no second parameter."
  (format nil "~D~:[~;;~:[1~;0~]~]"
          (level-decscl-parameter (screen-operating-level screen))
          (level-at-least-p screen 2)
          (eq (screen-c1-transmission screen) :8bit)))

(defun window-op-allowed-p (screen op)
  "True when XTWINOPS number OP may be carried out or answered: window ops are
   allowed and OP is not among the disallowed ones."
  (let ((profile (screen-profile screen)))
    (and (profile-allow-window-ops profile)
         (not (member op (profile-disallowed-window-ops profile))))))

(defparameter *feature-categories*
  '("allowColorOps" "allowMouseOps" "allowTcapOps" "allowTitleOps" "allowWindowOps")
  "The xterm permission categories, by resource name, that cover features we have.
   Fonts cannot be queried or changed and pasted controls have no setting.")

(defparameter *window-op-names*
  '((1 . "RestoreWin") (2 . "MinimizeWin") (3 . "SetWinPosition") (4 . "SetWinSizePixels")
    (5 . "RaiseWin") (6 . "LowerWin") (7 . "RefreshWin") (8 . "SetWinSizeChars")
    (9 . "MaximizeWin") (10 . "FullscreenWin") (11 . "GetWinState") (13 . "GetWinPosition")
    (14 . "GetWinSizePixels") (18 . "GetWinSizeChars") (19 . "GetScreenSizeChars")
    (20 . "GetIconTitle") (21 . "GetWinTitle") (22 . "PushTitle") (23 . "PopTitle"))
  "xterm's names for the XTWINOPS numbers.")

(defun refused-features (screen category)
  "What SCREEN's profile refuses of CATEGORY, one of *FEATURE-CATEGORIES*, by
   xterm's names.  Only the window operations have any."
  (let ((profile (screen-profile screen)))
    (when (string= category "allowWindowOps")
      (append (loop for (op . name) in *window-op-names*
                    unless (window-op-allowed-p screen op) collect name)
              (unless (profile-allow-checksum-report profile) '("GetChecksum" "SetChecksum"))
              (unless (profile-allow-osc52-read profile) '("GetSelection"))
              (unless (profile-allow-osc52-write profile) '("SetSelection"))))))

(defun feature-category-allowed-p (screen category)
  (and (null (refused-features screen category))
       (or (string/= category "allowTitleOps")
           (profile-allow-title-ops (screen-profile screen)))))

(defun reported-cursor-style (screen)
  "The cursor style DECRQSS reports: the DECSCUSR parameter in force, with 0
   reported as the profile's DECSCUSR-DEFAULT-REPORT has it."
  (if (and (zerop (screen-cursor-shape screen))
           (zerop (profile-decscusr-default-report (screen-profile screen))))
      0
      (screen-cursor-style screen)))

(defun decrqss-validity-digit (screen valid-p)
  "The digit a DECRQSS reply carries for a valid (VALID-P true) or invalid
   request under SCREEN's profile."
  (let ((valid (profile-decrqss-valid-flag (screen-profile screen))))
    (if valid-p valid (- 1 valid))))

(defun %reply-with-c1-controls (reply)
  "REPLY with its 7-bit introducer (ESC then a byte from @ to _) and its closing
   ESC \\ each replaced by the single C1 control they stand for."
  (let* ((length (length reply))
         (introducer-p (and (>= length 2)
                            (char= (char reply 0) #\Escape)
                            (<= #x40 (char-code (char reply 1)) #x5F)))
         (start (if introducer-p 2 0))
         (terminator-p (and (>= (- length start) 2)
                            (char= (char reply (- length 2)) #\Escape)
                            (char= (char reply (- length 1)) #\\)))
         (end (if terminator-p (- length 2) length)))
    (with-output-to-string (out)
      (when introducer-p
        (write-char (code-char (+ #x40 (char-code (char reply 1)))) out))
      (write-string reply out :start start :end end)
      (when terminator-p
        (write-char (code-char #x9C) out)))))

(defun screen-enqueue-reply (screen reply)
  "Queue REPLY, a report written with 7-bit introducers, for the application.
   Every report goes through here so that the C1 transmission in force decides
   how its introducer and string terminator are sent."
  (push (if (eq (screen-c1-transmission screen) :8bit)
            (%reply-with-c1-controls reply)
            reply)
        (screen-response-queue screen)))
