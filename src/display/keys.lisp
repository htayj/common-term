(in-package #:lispterm.display)

(defun keypad-definition (key)
  ;; vttest 20251205 keyboard.c num_keypadtab: numeric text, application suffix.
  (rest (find-if (lambda (row) (member key (first row)))
                 '(((:kp0 :kp-insert) "0" "p") ((:kp1 :kp-end) "1" "q") ((:kp2 :kp-down) "2" "r")
                   ((:kp3 :kp-next) "3" "s") ((:kp4 :kp-left) "4" "t") ((:kp5 :kp-begin) "5" "u")
                   ((:kp6 :kp-right) "6" "v") ((:kp7 :kp-home) "7" "w") ((:kp8 :kp-up) "8" "x")
                   ((:kp9 :kp-prior) "9" "y") ((:kp-minus) "-" "m") ((:kp-comma) "," "l")
                   ((:kp-period :kp-delete) "." "n") ((:kp-enter) #.(string #\Return) "M")))))

(defun key-event-bytes (event &key application-cursor application-keypad vt52)
  "Encode a normalized key in ANSI or VT52 cursor/keypad mode."
  (let* ((key (key-event-key event))
         (mods (key-event-modifiers event))
         (modifier (+ 1 (if (member :shift mods) 1 0)
                        (if (member :alt mods) 2 0)
                        (if (member :control mods) 4 0)))
         (arrow (cdr (assoc key '((:up . "A") (:down . "B") (:right . "C")
                                  (:left . "D") (:home . "H") (:end . "F")))))
         (function-index (or (position key '(:pf1 :pf2 :pf3 :pf4))
                             (position key '(:f1 :f2 :f3 :f4))))
         (keypad (keypad-definition key))
         (tilde-index (position key '(:insert :delete :prior :next :f5 :f6
                                     :f7 :f8 :f9 :f10 :f11 :f12)))
         (body
           (cond
             (keypad (if application-keypad
                         (format nil "~c~a~a" #\Esc (if vt52 "?" "O") (second keypad))
                         (first keypad)))
             ((and vt52 (member key '(:up :down :right :left)))
              (format nil "~c~a" #\Esc arrow))
             (arrow (if (= modifier 1)
                        (format nil "~c~a~a" #\Esc (if application-cursor "O" "[") arrow)
                        (format nil "~c[1;~d~a" #\Esc modifier arrow)))
             (function-index
              (let ((letter (code-char (+ 80 function-index))))
                (cond (vt52 (format nil "~c~c" #\Esc letter))
                      ((= modifier 1) (format nil "~cO~c" #\Esc letter))
                      (t (format nil "~c[1;~d~c" #\Esc modifier letter)))))
             (tilde-index
              (let ((number (nth tilde-index '(2 3 5 6 15 17 18 19 20 21 23 24))))
                (if (= modifier 1) (format nil "~c[~d~~" #\Esc number)
                    (format nil "~c[~d;~d~~" #\Esc number modifier))))
             ((eq key :return) (string #\Return))
             ((eq key :backspace) (string (code-char 127)))
             ((eq key :escape) (string #\Esc))
             ((eq key :tab) (if (member :shift mods) (format nil "~c[Z" #\Esc) (string #\Tab)))
             ((and (characterp key) (member :control mods))
              (string (code-char (if (char= key #\?) 127
                                    (logand 31 (char-code (char-upcase key)))))))
             ((key-event-text event))
             ((characterp key) (string key))
             (t ""))))
    (babel:string-to-octets
     (if (and (member :alt mods) (not (or arrow function-index tilde-index
                                         (and keypad application-keypad))))
         (concatenate 'string (string #\Esc) body) body)
     :encoding :utf-8)))

;;; What a key event says, from the keysyms a keyboard layout gives. Both window
;;; backends describe a key through KEY-DESCRIPTION; the names are those of the
;;; key-event contract in engine/nerimux/src/keyboard-encode.lisp.

(defparameter *keysym-keys*
  (let ((table (make-hash-table)))
    (flet ((name (first &rest keys)
             (loop for key in keys for keysym from first
                   do (setf (gethash keysym table) key))))
      (name #xff08 :backspace :tab)
      (name #xff0d :return)
      (name #xff13 :pause :scroll-lock)
      (name #xff1b :escape)
      (name #xff50 :home :left :up :right :down :prior :next :end)
      (name #xff61 :print)
      (name #xff63 :insert)
      (name #xff67 :menu)
      (name #xff7f :num-lock)
      (name #xff8d :kp-enter)
      (name #xff91 :pf1 :pf2 :pf3 :pf4 :kp-home :kp-left :kp-up :kp-right :kp-down
            :kp-prior :kp-next :kp-end :kp-begin :kp-insert :kp-delete)
      (name #xffaa :kp-multiply :kp-add :kp-comma :kp-minus :kp-period :kp-divide
            :kp0 :kp1 :kp2 :kp3 :kp4 :kp5 :kp6 :kp7 :kp8 :kp9)
      (name #xffbd :kp-equal)
      (loop for keysym from #xffbe for number from 1 to 35
            do (name keysym (intern (format nil "F~D" number) :keyword)))
      (name #xffe1 :shift-left :shift-right :control-left :control-right :caps-lock)
      (name #xffe7 :meta-left :meta-right :alt-left :alt-right :super-left :super-right
            :hyper-left :hyper-right)
      (name #xffff :delete)
      (name #xfe03 :iso-level3-shift)
      (name #xfe11 :iso-level5-shift)
      (name #xfe20 :tab)
      (name #x1008ff11 :lower-volume :mute-volume :raise-volume :media-play :media-stop
            :media-track-previous :media-track-next)
      (name #x1008ff1c :media-record)
      (name #x1008ff31 :media-pause)
      (name #x1008ff3e :media-rewind)
      (name #x1008ff97 :media-fast-forward)
      (name #x100810a4 :media-play-pause))
    table))

(defun text-code-p (code)
  (not (or (< code 32) (<= 127 code 159) (<= #xd800 code #xdfff) (> code #x10ffff))))

(defun keysym-char (keysym)
  "The character KEYSYM types, or NIL."
  (let ((code (cond ((< keysym #x100) keysym)
                    ((<= #x1000000 keysym #x110ffff) (- keysym #x1000000))
                    ((<= #xffaa keysym #xffb9) (- keysym #xff80))
                    ((= keysym #xffbd) (char-code #\=))
                    (t (loop for (first code count) in *legacy-keysym-characters*
                             when (< -1 (- keysym first) count)
                               return (+ code (- keysym first)))))))
    (when (and code (text-code-p code)) (code-char code))))

(defun keysym-key (keysym)
  "The contract's name for the key KEYSYM identifies, or NIL."
  (or (gethash keysym *keysym-keys*) (keysym-char keysym)))

(defun keypad-keysym-p (keysym) (<= #xff80 keysym #xffbd))

(defparameter *us-key-characters*
  (let ((table (make-hash-table)))
    (loop for (first characters) in '((10 "1234567890-=") (24 "qwertyuiop[]") (38 "asdfghjkl;'`")
                                      (51 "\\zxcvbnm,./"))
          do (loop for char across characters for code from first
                   do (setf (gethash code table) char)))
    table)
  "What the keys of a US keyboard give, by their X11 (evdev) key codes.")

(defun base-character (key code first-layout-character)
  "The character key CODE has in the first layout, or on a US keyboard when neither
that nor KEY is ASCII, so that shortcuts work with only a non-Latin layout."
  (let ((char (if (or (< (char-code key) 128)
                      (and first-layout-character (< (char-code first-layout-character) 128)))
                  first-layout-character
                  (gethash code *us-key-characters* first-layout-character))))
    (unless (eql char key) char)))

(defun key-description (code chord-p keysym)
  "The key, text, shifted and base-layout key of a press of key CODE, as key-event
initargs, or NIL for a key the contract does not name and for a dead key. CHORD-P is
true while a modifier that turns typing into a chord is held. KEYSYM is called with one of
  :PLAIN    the layout in force and no modifiers
  :LOCKED   the layout in force and Num Lock as it is
  :SHIFTED  the layout in force and Shift
  :TYPED    the layout in force, Shift, the locks and the level shifts as they are
  :BASE     the first layout and no modifiers
and returns the keysym the key gives there, 0 for none."
  (let* ((plain (funcall keysym :plain))
         (typed (keysym-char (funcall keysym :typed)))
         (key (or (keysym-key (if (keypad-keysym-p plain) (funcall keysym :locked) plain))
                  typed))
         (character-p (characterp key)))
    (when (and key (or typed chord-p (not character-p)))
      (let ((shifted (and character-p (keysym-char (funcall keysym :shifted)))))
        (list :key key :text (and typed (string typed))
              :shifted-key (unless (eql shifted key) shifted)
              :base-key (when character-p
                          (base-character key code (keysym-char (funcall keysym :base)))))))))

(defparameter *key-modifiers*
  '((:shift-left . :shift) (:shift-right . :shift)
    (:control-left . :control) (:control-right . :control)
    (:alt-left . :alt) (:alt-right . :alt) (:super-left . :super) (:super-right . :super)
    (:hyper-left . :hyper) (:hyper-right . :hyper) (:meta-left . :meta) (:meta-right . :meta)
    (:caps-lock . :caps-lock) (:num-lock . :num-lock)))

(defparameter *modifier-names*
  '(:shift :control :alt :super :hyper :meta :caps-lock :num-lock))

(defun key-modifier (key) (cdr (assoc key *key-modifiers*)))

(defun modifier-names (assignments)
  "What each of the eight X modifier bits means, as a vector. ASSIGNMENTS holds
a (key . mask) pair for every modifier key of the layout."
  (let ((names (vector :shift :caps-lock :control nil nil nil nil nil)))
    (dolist (name '(:alt :super :hyper :meta :num-lock))
      (loop for (key . mask) in assignments
            when (eq name (key-modifier key))
              do (loop for bit from 3 below 8
                       when (and (logbitp bit mask) (null (aref names bit)))
                         do (setf (aref names bit) name))))
    (unless (or (find :alt names) (aref names 3)) (setf (aref names 3) :alt))
    names))

(defun mask-modifiers (mask names)
  (loop for name in *modifier-names*
        when (loop for bit below 8 thereis (and (logbitp bit mask) (eq name (aref names bit))))
          collect name))

(defun modifiers-mask (modifiers names)
  (loop for bit below 8 when (member (aref names bit) modifiers) sum (ash 1 bit)))

(defun chord-mask (names) (modifiers-mask '(:control :alt :super :hyper :meta) names))

;;; A window system reports the modifiers as they were before each key event. The
;;; keys that are down say what the event itself changes.

(defstruct held-key code key lock-on-p claimed-p)

(defun press-key (held code key modifiers)
  "Return the action, the modifiers with this press applied, and the new list of
keys that are down."
  (let* ((entry (find code held :key #'held-key-code))
         (modifier (key-modifier key))
         (lock-on-p (if entry (held-key-lock-on-p entry) (not (member modifier modifiers))))
         (on-p (and modifier (or lock-on-p (not (member key '(:caps-lock :num-lock)))))))
    (values (if entry :repeat :press)
            (loop for name in *modifier-names*
                  when (if (eq name modifier) on-p (member name modifiers)) collect name)
            (if entry held
                (cons (make-held-key :code code :key key :lock-on-p lock-on-p) held)))))

(defun release-key (held code modifiers)
  "Return the entry of the key that went up, or NIL if its press was never seen,
the modifiers without it, and the new list of keys that are down."
  (let* ((entry (find code held :key #'held-key-code))
         (held (remove entry held))
         (key (and entry (held-key-key entry)))
         (modifier (key-modifier key))
         (on-p (if (member key '(:caps-lock :num-lock))
                   (held-key-lock-on-p entry)
                   (find modifier held :key (lambda (other) (key-modifier (held-key-key other)))))))
    (values entry
            (loop for name in *modifier-names*
                  when (if (eq name modifier) on-p (member name modifiers)) collect name)
            held)))
