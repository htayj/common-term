(in-package #:nerimux/terminal/actions)

;;; The key encoder: one key event and the keyboard state in force on the
;;; screen in, the octets for the application out.
;;;
;;; A key event is described the same way by every display backend:
;;;
;;; KEY names the key.
;;;   - A key that types text is a character: what the key gives with no
;;;     modifier in the layout in force (a lower-case letter, a digit,
;;;     punctuation, #\Space).
;;;   - :return :tab :backspace :escape :insert :delete :home :end :prior :next
;;;     :up :down :left :right :f1 to :f35 :menu :print :pause :caps-lock
;;;     :scroll-lock :num-lock.
;;;   - The keypad, by what the key gives at the lock level in force.  Num Lock
;;;     on: :kp0 to :kp9 :kp-period.  Num Lock off: :kp-insert :kp-end :kp-down
;;;     :kp-next :kp-left :kp-begin :kp-right :kp-home :kp-up :kp-prior
;;;     :kp-delete.  Either way: :kp-comma :kp-minus :kp-divide :kp-multiply
;;;     :kp-add :kp-equal :kp-enter :pf1 to :pf4.
;;;   - A modifier pressed on its own: :shift-left :shift-right :control-left
;;;     :control-right :alt-left :alt-right :super-left :super-right :hyper-left
;;;     :hyper-right :meta-left :meta-right :iso-level3-shift :iso-level5-shift.
;;;   - :media-play :media-pause :media-play-pause :media-reverse :media-stop
;;;     :media-fast-forward :media-rewind :media-track-next :media-track-previous
;;;     :media-record :lower-volume :raise-volume :mute-volume.
;;; MODIFIERS is a list drawn from :shift :alt :control :super :hyper :meta
;;;   :caps-lock :num-lock, the state as the event happens: a modifier key's own
;;;   press carries its modifier, its release does not.
;;; TEXT is the string the press types when no Control, Alt, Super, Hyper or
;;;   Meta is held, with Shift, the locks and the layout applied, or NIL for a
;;;   key that types nothing.
;;; SHIFTED-KEY is the character the key gives with Shift in the layout in
;;;   force, or NIL when there is none or it is KEY.
;;; BASE-KEY is the character of the same physical key in the first (US)
;;;   layout, or NIL when it is KEY.
;;; ACTION is :press, :repeat or :release.

(defun %key-modifier-parameter (modifiers)
  (+ 1 (if (member :shift modifiers) 1 0)
     (if (member :alt modifiers) 2 0)
     (if (member :control modifiers) 4 0)))

(defparameter *keypad-position-keys*
  '((:kp0 :kp-insert "0" "p") (:kp1 :kp-end "1" "q") (:kp2 :kp-down "2" "r")
    (:kp3 :kp-next "3" "s") (:kp4 :kp-left "4" "t") (:kp5 :kp-begin "5" "u")
    (:kp6 :kp-right "6" "v") (:kp7 :kp-home "7" "w") (:kp8 :kp-up "8" "x")
    (:kp9 :kp-prior "9" "y") (:kp-period :kp-delete "." "n")
    (:kp-minus nil "-" "m") (:kp-comma nil "," "l")
    (:kp-enter nil #.(string #\Return) "M"))
  "Keypad keys by position: the Num Lock name, the navigation name, the numeric
   text and the final of the application sequence.")

(defun %keypad-position (key)
  (find-if (lambda (row) (or (eq key (first row)) (and (second row) (eq key (second row)))))
           *keypad-position-keys*))

(defun %legacy-key-string (screen key modifiers text)
  (let* ((modifier (%key-modifier-parameter modifiers))
         (vt52 (screen-vt52-mode screen))
         (arrow (cdr (assoc key '((:up . "A") (:down . "B") (:right . "C")
                                  (:left . "D") (:home . "H") (:end . "F")))))
         (function-index (or (position key '(:pf1 :pf2 :pf3 :pf4))
                             (position key '(:f1 :f2 :f3 :f4))))
         (keypad (%keypad-position key))
         (tilde-index (position key '(:insert :delete :prior :next :f5 :f6
                                     :f7 :f8 :f9 :f10 :f11 :f12)))
         (escape-prefixed t)
         (body
           (cond
             (keypad
              (cond ((screen-app-keypad screen)
                     (setf escape-prefixed nil)
                     (format nil "~C~A~A" #\Escape (if vt52 "?" "O") (fourth keypad)))
                    (t (third keypad))))
             ((and vt52 (member key '(:up :down :right :left)))
              (setf escape-prefixed nil)
              (format nil "~C~A" #\Escape arrow))
             (arrow
              (setf escape-prefixed nil)
              (if (= modifier 1)
                  (format nil "~C~A~A" #\Escape (if (screen-app-cursor-keys screen) "O" "[") arrow)
                  (format nil "~C[1;~D~A" #\Escape modifier arrow)))
             (function-index
              (setf escape-prefixed nil)
              (let ((letter (code-char (+ 80 function-index))))
                (cond (vt52 (format nil "~C~C" #\Escape letter))
                      ((= modifier 1) (format nil "~CO~C" #\Escape letter))
                      (t (format nil "~C[1;~D~C" #\Escape modifier letter)))))
             ((and (member :shift modifiers) (user-defined-key-string screen key)))
             (tilde-index
              (setf escape-prefixed nil)
              (let ((number (nth tilde-index '(2 3 5 6 15 17 18 19 20 21 23 24))))
                (if (= modifier 1)
                    (format nil "~C[~D~~" #\Escape number)
                    (format nil "~C[~D;~D~~" #\Escape number modifier))))
             ((eq key :return) (string #\Return))
             ((eq key :backspace)
              (string (code-char (if (screen-backarrow-sends-backspace screen) 8 127))))
             ((eq key :escape) (string #\Escape))
             ((eq key :tab)
              (if (member :shift modifiers) (format nil "~C[Z" #\Escape) (string #\Tab)))
             ((and (characterp key) (member :control modifiers))
              (string (code-char (if (char= key #\?) 127
                                     (logand 31 (char-code (char-upcase key)))))))
             (text)
             ((characterp key) (string key))
             (t ""))))
    (if (and (member :alt modifiers) escape-prefixed)
        (concatenate 'string (string #\Escape) body)
        body)))

(defun encode-key-event (screen key &key modifiers text shifted-key base-key (action :press))
  "The octets SCREEN's application is sent for a key event, or NIL when the
   keyboard state in force sends nothing for it.  The arguments are described
   at the top of this file."
  (declare (ignore shifted-key base-key))
  (unless (eq action :release)
    (let ((string (%legacy-key-string screen key modifiers text)))
      (when (plusp (length string))
        (babel:string-to-octets string :encoding :utf-8)))))
