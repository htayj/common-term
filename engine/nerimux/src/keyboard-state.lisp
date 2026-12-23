(in-package #:nerimux/terminal/actions)

;;; The keyboard state an application selects at run time: the kitty
;;; progressive-enhancement flags and their per-screen stacks, xterm's
;;; modifyOtherKeys and formatOtherKeys, DECNKM, DECBKM and the DECUDK table.
;;; The profile gives the start values; the key encoder reads the result.

(defconstant +kitty-keyboard-stack-depth+ 8
  "Saved flag entries kept per screen; a push onto a full stack drops the oldest.")

(defconstant +kitty-keyboard-flag-mask+ 31)

(defun set-kitty-keyboard-flags (screen flags mode)
  "CSI = flags ; mode u.  MODE 1 replaces the flags, 2 adds the given bits and
   3 removes them; any other mode changes nothing."
  (let ((flags (logand flags +kitty-keyboard-flag-mask+))
        (current (screen-kitty-keyboard-flags screen)))
    (case mode
      (1 (setf (screen-kitty-keyboard-flags screen) flags))
      (2 (setf (screen-kitty-keyboard-flags screen) (logior current flags)))
      (3 (setf (screen-kitty-keyboard-flags screen) (logandc2 current flags))))))

(defun push-kitty-keyboard-flags (screen flags)
  "CSI > flags u: save the flags in force and make FLAGS current."
  (let ((stack (cons (screen-kitty-keyboard-flags screen)
                     (screen-kitty-keyboard-stack screen))))
    (setf (screen-kitty-keyboard-stack screen)
          (if (> (length stack) +kitty-keyboard-stack-depth+)
              (butlast stack)
              stack)
          (screen-kitty-keyboard-flags screen) (logand flags +kitty-keyboard-flag-mask+))))

(defun pop-kitty-keyboard-flags (screen count)
  "CSI < count u: restore the entry COUNT pushes back.  Popping more entries
   than were saved empties the stack and resets every flag."
  (let ((stack (screen-kitty-keyboard-stack screen)))
    (if (> count (length stack))
        (setf (screen-kitty-keyboard-stack screen) nil
              (screen-kitty-keyboard-flags screen) 0)
        (let ((rest (nthcdr (1- count) stack)))
          (setf (screen-kitty-keyboard-flags screen) (first rest)
                (screen-kitty-keyboard-stack screen) (rest rest))))))

(defun enqueue-kitty-keyboard-flags-reply (screen)
  "CSI ? u: report the flags in force as CSI ? flags u."
  (screen-enqueue-reply
   screen (format nil "~C[?~Du" #\Escape (screen-kitty-keyboard-flags screen))))

(defun swap-kitty-keyboard-screens (screen)
  "Exchange the flags and stack in force with the other screen's.  The main and
   the alternate screen each keep their own."
  (let ((other (screen-other-kitty-keyboard screen)))
    (setf (screen-other-kitty-keyboard screen)
          (cons (screen-kitty-keyboard-flags screen) (screen-kitty-keyboard-stack screen))
          (screen-kitty-keyboard-flags screen) (car other)
          (screen-kitty-keyboard-stack screen) (cdr other))))

(defun set-key-modifier-option (screen resource value)
  "XTMODKEYS, CSI > resource ; value m.  VALUE NIL returns the resource to its
   start value.  Only resource 4, modifyOtherKeys, is kept."
  (when (eql resource 4)
    (setf (screen-modify-other-keys screen)
          (if value
              (max 0 (min 2 value))
              (initial-modify-other-keys screen)))))

(defun set-key-format-option (screen resource value)
  "XTFMTKEYS, CSI > resource ; value f.  VALUE NIL returns the resource to its
   start value.  Only resource 4, formatOtherKeys, is kept."
  (when (eql resource 4)
    (setf (screen-format-other-keys screen)
          (if value
              (max 0 (min 1 value))
              (profile-format-other-keys (screen-profile screen))))))

(defun key-modifier-option-report (screen resource)
  "The XTMODKEYS form of RESOURCE's value, without the introducer, or NIL when
   the resource is not kept."
  (when (eql resource 4)
    (format nil ">4;~Dm" (screen-modify-other-keys screen))))

(defun enqueue-key-modifier-option-reply (screen resource)
  "XTQMODKEYS, CSI ? resource m."
  (let ((report (key-modifier-option-report screen resource)))
    (when report
      (screen-enqueue-reply screen (format nil "~C[~A" #\Escape report)))))

(define-terminal-mode decnkm (:dec 66)
  "Numeric keypad mode: set sends application keypad codes, as DECKPAM does."
  :flag screen-app-keypad)

(define-terminal-mode decbkm (:dec 67)
  "Backarrow key mode: set sends BS, reset sends DEL."
  :flag screen-backarrow-sends-backspace)

(defparameter *user-defined-key-numbers*
  '((:f6 . 17) (:f7 . 18) (:f8 . 19) (:f9 . 20) (:f10 . 21) (:f11 . 23)
    (:f12 . 24) (:f13 . 25) (:f14 . 26) (:f15 . 28) (:f16 . 29) (:f17 . 31)
    (:f18 . 32) (:f19 . 33) (:f20 . 34))
  "The DECUDK key selector of each function key that can be programmed.")

(defun load-user-defined-keys (screen clear-all-p lock-p definitions)
  "DECUDK.  DEFINITIONS is a list of (key-number . string).  A locked table is
   left alone.  CLEAR-ALL-P empties the table first; otherwise only the keys
   being defined are replaced.  LOCK-P locks the table afterwards."
  (unless (screen-user-defined-keys-locked screen)
    (let ((table (if clear-all-p nil (copy-alist (screen-user-defined-keys screen)))))
      (loop for (number . string) in definitions
            do (setf table (remove number table :key #'car))
               (when (plusp (length string))
                 (push (cons number string) table)))
      (setf (screen-user-defined-keys screen) table
            (screen-user-defined-keys-locked screen) (and lock-p t)))))

(defun user-defined-key-string (screen key)
  "The string DECUDK loaded for the shifted function key KEY, :F6 to :F20, or NIL."
  (let ((number (cdr (assoc key *user-defined-key-numbers*))))
    (and number (cdr (assoc number (screen-user-defined-keys screen))))))

(defun enqueue-user-defined-key-status-reply (screen)
  "DSR ? 25: CSI ? 20 n while the keys can be loaded, CSI ? 21 n once locked."
  (screen-enqueue-reply
   screen (format nil "~C[?~Dn" #\Escape (if (screen-user-defined-keys-locked screen) 21 20))))

(defun enqueue-keyboard-language-reply (screen)
  "DSR ? 26: North American keyboard, ready, as xterm answers."
  (screen-enqueue-reply screen (format nil "~C[?27;1;0;0n" #\Escape)))
