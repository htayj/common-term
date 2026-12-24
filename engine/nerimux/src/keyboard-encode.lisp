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
;;;
;;; ENCODE-KEY-EVENT reads the keyboard state off the screen into a
;;; KEYBOARD-MODES; everything below it is a function of that and a KEY-EVENT.

(defstruct (keyboard-modes (:copier nil))
  (kitty-flags 0)
  (modify-other-keys 0)
  (format-other-keys 0)
  (application-cursor nil)
  (application-keypad nil)
  (vt52 nil)
  (newline nil)
  (backarrow-sends-backspace nil)
  (num-lock-keypad nil)
  (text-chords :kitty)
  (user-defined-key (constantly nil)))

(defun screen-keyboard-modes (screen)
  (let ((profile (screen-profile screen)))
    (make-keyboard-modes
     :kitty-flags (screen-kitty-keyboard-flags screen)
     :modify-other-keys (screen-modify-other-keys screen)
     :format-other-keys (screen-format-other-keys screen)
     :application-cursor (screen-app-cursor-keys screen)
     :application-keypad (screen-app-keypad screen)
     :vt52 (screen-vt52-mode screen)
     :newline (screen-newline-mode screen)
     :backarrow-sends-backspace (screen-backarrow-sends-backspace screen)
     :num-lock-keypad (profile-num-lock-keypad profile)
     :text-chords (if (screen-vt52-mode screen) :xterm (profile-legacy-text-chords profile))
     :user-defined-key (lambda (key) (user-defined-key-string screen key)))))

(defstruct (key-event (:copier nil))
  key
  (modifiers 0)
  text
  shifted-key
  base-key
  (action :press))

(defconstant +shift-bit+ 1)
(defconstant +alt-bit+ 2)
(defconstant +control-bit+ 4)
(defconstant +meta-bit+ 32)
(defconstant +num-lock-bit+ 128)
(defconstant +lock-bits+ 192)

(defparameter *key-modifier-bits*
  `((:shift . ,+shift-bit+) (:alt . ,+alt-bit+) (:control . ,+control-bit+)
    (:super . 8) (:hyper . 16) (:meta . ,+meta-bit+)
    (:caps-lock . 64) (:num-lock . ,+num-lock-bit+)))

(defun %modifier-bits (modifiers)
  (reduce #'logior modifiers
          :key (lambda (modifier) (or (cdr (assoc modifier *key-modifier-bits*)) 0))
          :initial-value 0))

(defun %held-modifiers (event)
  (logandc2 (key-event-modifiers event) +lock-bits+))

(defun %escape-string (control &rest arguments)
  (format nil "~C~?" #\Escape control arguments))

(defun %key-text (event)
  "The character of a text key with Shift but not Caps Lock applied."
  (let ((key (key-event-key event)))
    (and (characterp key)
         (string (or (and (logtest +shift-bit+ (key-event-modifiers event))
                          (key-event-shifted-key event))
                     key)))))

(defun %typed-text (event)
  "The text of a press as Shift, the locks and the layout give it."
  (or (key-event-text event) (%key-text event)))

;;; Legacy keys

(defparameter *keypad-position-keys*
  '((:kp0 :kp-insert "0" "p") (:kp1 :kp-end "1" "q") (:kp2 :kp-down "2" "r")
    (:kp3 :kp-next "3" "s") (:kp4 :kp-left "4" "t") (:kp5 :kp-begin "5" "u")
    (:kp6 :kp-right "6" "v") (:kp7 :kp-home "7" "w") (:kp8 :kp-up "8" "x")
    (:kp9 :kp-prior "9" "y") (:kp-period :kp-delete "." "n")
    (:kp-minus nil "-" "m") (:kp-comma nil "," "l")
    (:kp-divide nil "/" "o") (:kp-multiply nil "*" "j")
    (:kp-add nil "+" "k") (:kp-equal nil "=" "X")
    (:kp-enter nil #.(string #\Return) "M"))
  "Keypad keys by position: the Num Lock name, the navigation name, the numeric
   text and the final of the application sequence.")

(defparameter *keypad-navigation-keys*
  '((:kp-insert . :insert) (:kp-end . :end) (:kp-down . :down) (:kp-next . :next)
    (:kp-left . :left) (:kp-begin . :begin) (:kp-right . :right) (:kp-home . :home)
    (:kp-up . :up) (:kp-prior . :prior) (:kp-delete . :delete)))

(defparameter *cursor-key-finals*
  '((:up . "A") (:down . "B") (:right . "C") (:left . "D") (:begin . "E")
    (:end . "F") (:home . "H")))

(defparameter *program-function-key-finals*
  '((:pf1 . "P") (:pf2 . "Q") (:pf3 . "R") (:pf4 . "S")
    (:f1 . "P") (:f2 . "Q") (:f3 . "R") (:f4 . "S")))

(defparameter *editing-key-numbers*
  '((:insert . 2) (:delete . 3) (:prior . 5) (:next . 6) (:menu . 29)
    (:f5 . 15) (:f6 . 17) (:f7 . 18) (:f8 . 19) (:f9 . 20) (:f10 . 21) (:f11 . 23)
    (:f12 . 24) (:f13 . 25) (:f14 . 26) (:f15 . 28) (:f16 . 29) (:f17 . 31)
    (:f18 . 32) (:f19 . 33) (:f20 . 34)
    (:f21 . 42) (:f22 . 43) (:f23 . 44) (:f24 . 45) (:f25 . 46) (:f26 . 47)
    (:f27 . 48) (:f28 . 49) (:f29 . 50) (:f30 . 51) (:f31 . 52) (:f32 . 53)
    (:f33 . 54) (:f34 . 55) (:f35 . 56))
  "The number before the tilde.  F21 on continue xterm's numbering.")

(defun %keypad-position (key)
  (find-if (lambda (row) (or (eq key (first row)) (and (second row) (eq key (second row)))))
           *keypad-position-keys*))

(defun %legacy-keypad-string (event modes)
  (destructuring-bind (digit-key navigation-key numeric final)
      (%keypad-position (key-event-key event))
    (cond ((and (keyboard-modes-application-keypad modes)
                (not (and (keyboard-modes-num-lock-keypad modes)
                          (or (logtest +num-lock-bit+ (key-event-modifiers event))
                              (and navigation-key (eq digit-key (key-event-key event)))))))
           (%escape-string "~A~A" (if (keyboard-modes-vt52 modes) "?" "O") final))
          ((logtest +alt-bit+ (key-event-modifiers event)) (%escape-string "~A" numeric))
          (t numeric))))

(defun %legacy-function-key-string (key event modes)
  "The sequence of a cursor, function or editing key, or NIL when KEY is none."
  (let* ((held (if (zerop (keyboard-modes-kitty-flags modes))
                   (logand (%held-modifiers event)
                           (logior +shift-bit+ +alt-bit+ +control-bit+))
                   (%held-modifiers event)))
         (vt52 (keyboard-modes-vt52 modes))
         (cursor (cdr (assoc key *cursor-key-finals*)))
         (program-function (cdr (assoc key *program-function-key-finals*)))
         (user-defined (and (logtest +shift-bit+ held)
                            (funcall (keyboard-modes-user-defined-key modes) key)))
         (number (cdr (assoc key *editing-key-numbers*)))
         (final (or cursor program-function)))
    (cond (user-defined
           (if (logtest +alt-bit+ held) (%escape-string "~A" user-defined) user-defined))
          ((and vt52 (or program-function (member key '(:up :down :right :left))))
           (%escape-string "~A" final))
          ((and final (plusp held)) (%escape-string "[1;~D~A" (1+ held) final))
          (cursor
           (%escape-string "~A~A" (if (keyboard-modes-application-cursor modes) "O" "[") cursor))
          (program-function (%escape-string "O~A" program-function))
          ((null number) nil)
          ((plusp held) (%escape-string "[~D;~D~~" number (1+ held)))
          (t (%escape-string "[~D~~" number)))))

;;; Legacy text keys

(defun %backarrow-code (held modes)
  (if (eq (logtest +control-bit+ held)
          (and (keyboard-modes-backarrow-sends-backspace modes) t))
      127
      8))

(defun %xterm-control-code (char)
  "The C0 code X11 gives CHAR with Control, or NIL when it gives CHAR itself."
  (let ((code (char-code char)))
    (cond ((or (<= #x40 code #x7e) (= code #x20)) (logand code #x1f))
          ((char= char #\2) 0)
          ((char<= #\3 char #\7) (+ 27 (- code (char-code #\3))))
          ((char= char #\8) 127)
          ((char= char #\/) 31))))

(defun %control-key (event)
  "The character Control applies to: a key of a non-Latin layout counts as the
   key in the same place on the US layout."
  (let ((key (key-event-key event))
        (base (key-event-base-key event)))
    (if (and base (> (char-code key) 127)) base key)))

(defun %control-text (event chords)
  (let* ((typed (%typed-text event))
         (char (if (and (= 1 (length typed)) (< (char-code (char typed 0)) 128))
                   (char typed 0)
                   (%control-key event)))
         (code (cond ((char= char #\?) 127)
                     ((and (char= char #\`) (eq chords :kitty)) nil)
                     (t (%xterm-control-code char)))))
    (string (if code (code-char code) char))))

(defun %chord-without-legacy-code-p (event modes)
  "Whether kitty reports the chord as CSI u even with no enhancement in force.
   The chords beyond Control-Shift are left to the enhanced encodings."
  (let ((held (%held-modifiers event))
        (key (key-event-key event)))
    (or (and (= held (logior +shift-bit+ +control-bit+))
             (characterp key)
             (char/= #\Space key))
        (and (plusp (keyboard-modes-kitty-flags modes))
             (>= held (logior +shift-bit+ +alt-bit+ +control-bit+))))))

(defun %legacy-text-key-string (key event modes chords)
  (let ((held (%held-modifiers event)))
    (if (and (eq chords :kitty)
             (or (characterp key) (member key '(:return :tab :backspace :escape)))
             (%chord-without-legacy-code-p event modes))
        (%kitty-sequence event modes)
        (let ((body (case key
                      (:return (string #\Return))
                      (:escape (string #\Escape))
                      (:tab (if (logtest +shift-bit+ held)
                                (%escape-string "[Z")
                                (string #\Tab)))
                      (:backspace (string (code-char (%backarrow-code held modes))))
                      (t (cond ((and (characterp key) (logtest +control-bit+ held))
                                (%control-text event chords))
                               ((and (logtest +alt-bit+ held)
                                     (plusp (keyboard-modes-kitty-flags modes)))
                                (%key-text event))
                               (t (%typed-text event)))))))
          (if (and (plusp (length body)) (logtest +alt-bit+ held))
              (%escape-string "~A" body)
              body)))))

(defun %legacy-key-string (event modes
                           &key (chords (keyboard-modes-text-chords modes))
                             (num-lock-keypad (keyboard-modes-num-lock-keypad modes)))
  (let* ((key (key-event-key event))
         (navigation (and num-lock-keypad (cdr (assoc key *keypad-navigation-keys*))))
         (string (cond (navigation (%legacy-function-key-string navigation event modes))
                       ((%keypad-position key) (%legacy-keypad-string event modes))
                       ((%legacy-function-key-string key event modes))
                       (t (%legacy-text-key-string key event modes chords)))))
    (if (and (keyboard-modes-newline modes) string (plusp (length string))
             (char= #\Return (char string (1- (length string)))))
        (concatenate 'string string (string #\Newline))
        string)))

;;; xterm modifyOtherKeys.  The rules are those of ModifyOtherKeys and
;;; allowedCharModifiers in xterm's input.c, which know Shift, Alt, Control and
;;; Meta, Meta being the bit after Control.

(defconstant +xterm-meta-bit+ 8)
(defconstant +xterm-alt-meta-bits+ (logior +alt-bit+ +xterm-meta-bit+))

(defun %xterm-modifiers (event)
  (let ((held (key-event-modifiers event)))
    (logior (logand held (logior +shift-bit+ +alt-bit+ +control-bit+))
            (if (logtest +meta-bit+ held) +xterm-meta-bit+ 0))))

(defun %xterm-key-code (event modes)
  "The code xterm reports for an ordinary key, or NIL for any other key."
  (let ((key (key-event-key event))
        (typed (%typed-text event)))
    (case key
      (:return 13)
      (:tab 9)
      (:escape 27)
      (:backspace (%backarrow-code (%held-modifiers event) modes))
      (t (when (characterp key)
           (char-code (if (= 1 (length typed)) (char typed 0) key)))))))

(defun %control-letter-p (key code)
  (and (characterp key) (<= #x40 code #x7f)))

(defun %control-alias-p (key code held)
  "Whether the key already sends a control code of its own."
  (or (not (characterp key))
      (and (logtest +control-bit+ held)
           (< code 128)
           (%xterm-control-code (code-char code))
           t)))

(defun %allowed-modifiers (key code held level)
  "The modifiers of HELD that modifyOtherKeys reports at LEVEL."
  (if (> level 1)
      held
      (let* ((editing (member key '(:tab :return)))
             (letter (%control-letter-p key code))
             (allowed
               (cond ((and letter (not (logtest held (lognot +control-bit+)))) held)
                     (editing held)
                     ((%control-alias-p key code held)
                      (if (logtest held +xterm-alt-meta-bits+) held 0))
                     ((logtest +control-bit+ held) held)
                     (t (logandc2 held +shift-bit+)))))
        (cond ((not (logtest allowed +xterm-alt-meta-bits+)) allowed)
              ((not (logtest allowed (lognot +xterm-alt-meta-bits+))) 0)
              ((or editing (and letter (logtest allowed +control-bit+)))
               (logandc2 allowed (logior +xterm-alt-meta-bits+ +control-bit+)))
              (t allowed)))))

(defun %modify-other-key-p (key code held allowed level)
  (flet ((beyond (bit) (logtest allowed (lognot bit))))
    (cond ((zerop held) nil)
          ((eq key :backspace) (and (= level 2) (logtest held (lognot +control-bit+))))
          ((eq key :tab)
           (if (logtest +shift-bit+ held)
               (and (= level 2) (logtest held (lognot +shift-bit+)))
               t))
          ((eq key :return) t)
          ((eq key :escape) (or (= level 2) (logtest held +xterm-alt-meta-bits+)))
          ((zerop allowed) nil)
          ((= level 1)
           (cond ((%control-letter-p key code)
                  (not (member allowed (list +control-bit+ +shift-bit+))))
                 ((%control-alias-p key code held)
                  (and (/= allowed +shift-bit+) (beyond +control-bit+)))
                 (t t)))
          (t (or (%control-letter-p key code) (char= key #\Space) (beyond +shift-bit+))))))

(defun %modify-other-keys-string (event modes)
  (let* ((level (keyboard-modes-modify-other-keys modes))
         (key (key-event-key event))
         (code (%xterm-key-code event modes))
         (held (%xterm-modifiers event))
         (allowed (if code (%allowed-modifiers key code held level) 0)))
    (cond ((not (and code (plusp allowed) (%modify-other-key-p key code held allowed level)))
           (%legacy-key-string event modes :chords :xterm))
          ((= 1 (keyboard-modes-format-other-keys modes))
           (%escape-string "[~D;~Du" code (1+ allowed)))
          (t (%escape-string "[27;~D;~D~~" (1+ allowed) code)))))

;;; The kitty keyboard protocol

(defconstant +kitty-disambiguate+ 1)
(defconstant +kitty-event-types+ 2)
(defconstant +kitty-alternate-keys+ 4)
(defconstant +kitty-all-keys+ 8)
(defconstant +kitty-associated-text+ 16)

(defparameter *kitty-key-codes*
  (let ((table (make-hash-table :test 'eq)))
    (loop for (key number final)
            in '((:escape 27 "u") (:return 13 "u") (:tab 9 "u") (:backspace 127 "u")
                 (:insert 2 "~") (:delete 3 "~") (:prior 5 "~") (:next 6 "~")
                 (:up 1 "A") (:down 1 "B") (:right 1 "C") (:left 1 "D")
                 (:kp-begin 1 "E") (:end 1 "F") (:home 1 "H")
                 (:f1 1 "P") (:f2 1 "Q") (:f3 13 "~") (:f4 1 "S")
                 (:pf1 1 "P") (:pf2 1 "Q") (:pf3 13 "~") (:pf4 1 "S")
                 (:f5 15 "~") (:f6 17 "~") (:f7 18 "~") (:f8 19 "~") (:f9 20 "~")
                 (:f10 21 "~") (:f11 23 "~") (:f12 24 "~"))
          do (setf (gethash key table) (list number final)))
    (loop for (first . keys)
            in '((57358 :caps-lock :scroll-lock :num-lock :print :pause :menu)
                 (57376 :f13 :f14 :f15 :f16 :f17 :f18 :f19 :f20 :f21 :f22 :f23 :f24
                  :f25 :f26 :f27 :f28 :f29 :f30 :f31 :f32 :f33 :f34 :f35
                  :kp0 :kp1 :kp2 :kp3 :kp4 :kp5 :kp6 :kp7 :kp8 :kp9 :kp-period
                  :kp-divide :kp-multiply :kp-minus :kp-add :kp-enter :kp-equal :kp-comma
                  :kp-left :kp-right :kp-up :kp-down :kp-prior :kp-next :kp-home :kp-end
                  :kp-insert :kp-delete)
                 (57428 :media-play :media-pause :media-play-pause :media-reverse :media-stop
                  :media-fast-forward :media-rewind :media-track-next :media-track-previous
                  :media-record :lower-volume :raise-volume :mute-volume
                  :shift-left :control-left :alt-left :super-left :hyper-left :meta-left
                  :shift-right :control-right :alt-right :super-right :hyper-right :meta-right
                  :iso-level3-shift :iso-level5-shift))
          do (loop for key in keys
                   for number from first
                   do (setf (gethash key table) (list number "u"))))
    table)
  "The number and final byte of every key that is not a text key.")

(defparameter *modifier-keys*
  '(:shift-left :shift-right :control-left :control-right :alt-left :alt-right
    :super-left :super-right :hyper-left :hyper-right :meta-left :meta-right
    :iso-level3-shift :iso-level5-shift :caps-lock :scroll-lock :num-lock))

(defun %printable-text (text)
  (and text
       (plusp (length text))
       (notany (lambda (char)
                 (or (< (char-code char) 32) (<= 127 (char-code char) 159)))
               text)
       text))

(defun %kitty-text (event)
  "The text a press or repeat commits, or NIL when it commits none."
  (let ((key (key-event-key event)))
    (and (not (eq :release (key-event-action event)))
         (not (logtest (lognot +shift-bit+) (%held-modifiers event)))
         (%printable-text
          (or (%typed-text event)
              (let ((position (%keypad-position key)))
                (and (eq key (first position)) (third position))))))))

(defun %kitty-sequence (event modes)
  "CSI number : shifted : base ; modifiers : event ; text final, leaving out what
   is not asked for or has its default value."
  (let* ((key (key-event-key event))
         (flags (keyboard-modes-kitty-flags modes))
         (modifiers (if (zerop flags) (%held-modifiers event) (key-event-modifiers event)))
         (alternates (and (logtest +kitty-alternate-keys+ flags) (characterp key)))
         (shifted (and alternates (logtest +shift-bit+ modifiers)
                       (key-event-shifted-key event)))
         (base (and alternates (key-event-base-key event)))
         (event-type (and (logtest +kitty-event-types+ flags)
                          (case (key-event-action event) (:repeat 2) (:release 3))))
         (text (and (logtest +kitty-all-keys+ flags) (logtest +kitty-associated-text+ flags)
                    (%kitty-text event))))
    (destructuring-bind (&optional number final)
        (if (characterp key)
            (list (char-code key) "u")
            (gethash key *kitty-key-codes*))
      (when number
        (with-output-to-string (stream)
          (format stream "~C[" #\Escape)
          (unless (and (= number 1) (zerop modifiers) (not event-type) (not text))
            (format stream "~D" number))
          (when (or shifted base)
            (format stream ":~@[~D~]~@[:~D~]"
                    (and shifted (char-code shifted)) (and base (char-code base))))
          (when (or event-type text (plusp modifiers))
            (format stream ";~@[~D~]~@[:~D~]"
                    (and (or event-type (plusp modifiers)) (1+ modifiers)) event-type))
          (when text
            (format stream ";~{~D~^:~}" (map 'list #'char-code text)))
          (write-string final stream))))))

(defun %key-without-legacy-code-p (key)
  "Whether kitty's legacy encoding too sends the private code of KEY."
  (and (not (eq key :menu))
       (not (assoc key *keypad-navigation-keys*))
       (<= 57344 (or (first (gethash key *kitty-key-codes*)) 0))))

(defun %kitty-key-string (event modes)
  (let* ((flags (keyboard-modes-kitty-flags modes))
         (event-types (logtest +kitty-event-types+ flags))
         (disambiguate (logtest +kitty-disambiguate+ flags))
         (release (eq :release (key-event-action event)))
         (key (if (and (eq :kp-enter (key-event-key event)) (not disambiguate))
                  :return
                  (key-event-key event)))
         (editing-key (member key '(:return :tab :backspace)))
         (text (%kitty-text event)))
    (cond ((logtest +kitty-all-keys+ flags)
           (unless (and release (not event-types))
             (%kitty-sequence event modes)))
          ((member key *modifier-keys*) nil)
          ((and release (or editing-key (not event-types))) nil)
          (text text)
          ((and editing-key
                (or (zerop (%held-modifiers event))
                    (not (or event-types disambiguate))))
           (%legacy-text-key-string key event modes :kitty))
          ((not (or event-types disambiguate (%key-without-legacy-code-p key)))
           (%legacy-key-string event modes :chords :kitty :num-lock-keypad t))
          (t (%kitty-sequence event modes)))))

(defun key-event-string (event modes)
  "The characters sent for EVENT with MODES in force, or NIL."
  (cond ((plusp (keyboard-modes-kitty-flags modes)) (%kitty-key-string event modes))
        ((eq :release (key-event-action event)) nil)
        ((plusp (keyboard-modes-modify-other-keys modes)) (%modify-other-keys-string event modes))
        (t (%legacy-key-string event modes))))

(defun encode-key-event (screen key &key modifiers text shifted-key base-key (action :press))
  "The octets SCREEN's application is sent for a key event, or NIL when the
   keyboard state in force sends nothing for it.  The arguments are described
   at the top of this file."
  (let ((string (key-event-string
                 (make-key-event :key key :modifiers (%modifier-bits modifiers) :text text
                                 :shifted-key shifted-key :base-key base-key :action action)
                 (screen-keyboard-modes screen))))
    (when (plusp (length string))
      (babel:string-to-octets string :encoding :utf-8))))

(defun encode-text (screen text)
  "The octets SCREEN's application is sent for TEXT typed without a key, as an input
   method commits it.  They are TEXT itself, or when the application asked for all
   keys as sequences with their text, a sequence for the key 0, as kitty describes."
  (when (plusp (length text))
    (babel:string-to-octets
     (if (and (= (logior +kitty-all-keys+ +kitty-associated-text+)
                 (logand (screen-kitty-keyboard-flags screen)
                         (logior +kitty-all-keys+ +kitty-associated-text+)))
              (%printable-text text))
         (%escape-string "[0;;~{~D~^:~}u" (map 'list #'char-code text))
         text)
     :encoding :utf-8)))
