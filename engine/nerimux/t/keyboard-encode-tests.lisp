(in-package #:nerimux/test/terminal)

;;; Gestures and bytes transcribed from ttest's kitty-keyboard-protocol,
;;; xterm-modified-keys and dec-vt220/320/420 keyboard behaviours.
;;;
;;; A table row is a ttest test: its slug, then its steps.  A string is fed to the
;;; terminal after ESC.  A list is a tap and what it sends: ((KEY MODIFIER...)
;;; OCTET-OR-STRING...).  Modifiers are pressed before the key and released after
;;; it; locks are toggled on before and off after.  The layout is US.

(defparameter *us-shifted-characters*
  (append (loop for char across "abcdefghijklmnopqrstuvwxyz"
                collect (cons char (char-upcase char)))
          (map 'list #'cons "0123456789`-=[]\\;',./" ")!@#$%^&*(~_+{}|:\"<>?")))

(defparameter *keypad-lock-levels*
  '((:kp0 . :kp-insert) (:kp1 . :kp-end) (:kp2 . :kp-down) (:kp3 . :kp-next)
    (:kp4 . :kp-left) (:kp5 . :kp-begin) (:kp6 . :kp-right) (:kp7 . :kp-home)
    (:kp8 . :kp-up) (:kp9 . :kp-prior) (:kp-period . :kp-delete)))

(defparameter *keypad-operator-text*
  '((:kp-divide . "/") (:kp-multiply . "*") (:kp-minus . "-") (:kp-add . "+")
    (:kp-equal . "=") (:kp-comma . ",")))

(defun key-octets (screen key modifiers &optional (action :press))
  "What SCREEN sends for KEY on a US keyboard, as a list of octets.  :SECOND-GROUP
   is the Y key while a second layout that has Z there is in force."
  (let* ((second-group (eq key :second-group))
         (key (cond (second-group #\z)
                    ((member :num-lock modifiers) key)
                    (t (or (cdr (assoc key *keypad-lock-levels*)) key))))
         (shifted (cdr (assoc key *us-shifted-characters*)))
         (upper (if (and (characterp key) (alpha-char-p key) (member :caps-lock modifiers))
                    (not (member :shift modifiers))
                    (member :shift modifiers)))
         (digit (position key *keypad-lock-levels* :key #'car)))
    (coerce (nerimux/terminal:encode-key-event
             screen key
             :modifiers modifiers
             :text (cond ((characterp key) (string (if (and upper shifted) shifted key)))
                         (digit (string (char "0123456789." digit)))
                         (t (cdr (assoc key *keypad-operator-text*))))
             :shifted-key shifted
             :base-key (and second-group #\y)
             :action action)
            'list)))

(defparameter *modifier-key-names*
  '((:shift :shift-left :shift-right) (:control :control-left :control-right)
    (:alt :alt-left :alt-right) (:super :super-left :super-right)
    (:hyper :hyper-right :hyper-left) (:meta :meta-right :meta-left)))

(defun tap-octets (screen key &rest held)
  "What SCREEN sends for a whole tap of KEY, the modifier keys included."
  (let ((locks (remove-if-not (lambda (name) (member name '(:caps-lock :num-lock))) held))
        (modifiers (remove-if (lambda (name) (member name '(:caps-lock :num-lock))) held))
        (own (first (find key *modifier-key-names* :test (lambda (key row) (member key (rest row))))))
        (state '())
        (sent '()))
    (labels ((emit (key action)
               (setf sent (append sent (key-octets screen key state action))))
             (tap (key) (emit key :press) (emit key :release))
             (modifier-key (modifier) (second (assoc modifier *modifier-key-names*))))
      (dolist (lock locks) (push lock state) (tap lock))
      (dolist (modifier modifiers) (push modifier state) (emit (modifier-key modifier) :press))
      (when own (push own state))
      (emit key :press)
      (when own (setf state (remove own state :count 1)))
      (emit key :release)
      (dolist (modifier (reverse modifiers))
        (setf state (remove modifier state))
        (emit (modifier-key modifier) :release))
      (dolist (lock (reverse locks)) (setf state (remove lock state)) (tap lock)))
    sent))

(defun expected-octets (parts)
  (loop for part in parts
        append (if (stringp part) (map 'list #'char-code part) (list part))))

(defun replay-failures (behaviour rows &rest settings)
  "The taps of ROWS that send something else, as (test tap sent expected)."
  (loop for (slug . steps) in rows
        for screen = (apply #'profile-screen :default settings)
        append (loop for step in steps
                     for sent = (if (stringp step)
                                    (progn (feed screen (esc "~A" step)) nil)
                                    (apply #'tap-octets screen (first step)))
                     for expected = (if (stringp step) nil (expected-octets (rest step)))
                     unless (equal sent expected)
                       collect (list behaviour slug (first step) sent expected))))

(defparameter *kitty-keyboard-replays*
  '(
    ("legacy-ctrl-ascii-map"
      ("slash" ((#\/ :control) 31))
      ("digit-0" ((#\0 :control) "0"))
      ("digit-1" ((#\1 :control) "1"))
      ("digit-2" ((#\2 :control) 0))
      ("digit-3" ((#\3 :control) 27))
      ("digit-4" ((#\4 :control) 28))
      ("digit-5" ((#\5 :control) 29))
      ("digit-6" ((#\6 :control) 30))
      ("digit-7" ((#\7 :control) 31))
      ("digit-8" ((#\8 :control) 127))
      ("digit-9" ((#\9 :control) "9"))
      ("bracket-left" ((#\[ :control) 27))
      ("backslash" ((#\\ :control) 28))
      ("bracket-right" ((#\] :control) 29))
      ("question-mark" ((#\/ :control :shift) 27 "[47;6u"))
      ("at-sign" ((#\2 :control :shift) 27 "[50;6u"))
      ("caret" ((#\6 :control :shift) 27 "[54;6u"))
      ("underscore" ((#\- :control :shift) 27 "[45;6u"))
      ("tilde" ((#\` :control :shift) 27 "[96;6u"))
      ("a" ((#\a :control) 1))
      ("b" ((#\b :control) 2))
      ("c" ((#\c :control) 3))
      ("d" ((#\d :control) 4))
      ("e" ((#\e :control) 5))
      ("f" ((#\f :control) 6))
      ("g" ((#\g :control) 7))
      ("h" ((#\h :control) 8))
      ("i" ((#\i :control) 9))
      ("j" ((#\j :control) 10))
      ("k" ((#\k :control) 11))
      ("l" ((#\l :control) 12))
      ("m" ((#\m :control) 13))
      ("n" ((#\n :control) 14))
      ("o" ((#\o :control) 15))
      ("p" ((#\p :control) 16))
      ("q" ((#\q :control) 17))
      ("r" ((#\r :control) 18))
      ("s" ((#\s :control) 19))
      ("t" ((#\t :control) 20))
      ("u" ((#\u :control) 21))
      ("v" ((#\v :control) 22))
      ("w" ((#\w :control) 23))
      ("x" ((#\x :control) 24))
      ("y" ((#\y :control) 25))
      ("z" ((#\z :control) 26))
      ("space" ((#\  :control) 0))
      ("demo" ((#\i :control) 9)))
    ("legacy-c0-keys"
      ("enter" ((:return) 13) ((:return :control) 13) ((:return :alt) 27 13) ((:return :shift) 13)
      ((:return :control :shift) 13) ((:return :shift :alt) 27 13) ((:return :control :alt) 27 13))
      ("escape" ((:escape) 27) ((:escape :control) 27) ((:escape :alt) 27 27) ((:escape :shift) 27)
      ((:escape :control :shift) 27) ((:escape :shift :alt) 27 27) ((:escape :control :alt) 27 27))
      ("backspace" ((:backspace) 127) ((:backspace :control) 8) ((:backspace :alt) 27 127)
      ((:backspace :shift) 127) ((:backspace :control :shift) 8) ((:backspace :shift :alt) 27 127)
      ((:backspace :control :alt) 27 8))
      ("tab" ((:tab) 9) ((:tab :control) 9) ((:tab :alt) 27 9) ((:tab :shift) 27 "[Z")
      ((:tab :control :shift) 27 "[Z") ((:tab :shift :alt) 27 27 "[Z") ((:tab :control :alt) 27 9))
      ("space" ((#\ ) " ") ((#\  :control) 0) ((#\  :alt) 27 " ") ((#\  :shift) " ")
      ((#\  :control :shift) 0) ((#\  :shift :alt) 27 " ") ((#\  :control :alt) 27 0))
      ("demo" ((:tab :shift) 27 "[Z")))
    ("legacy-text-modifier-matrix"
      ("a" ((#\a :shift) "A") ((#\a :alt) 27 "a") ((#\a :control) 1) ((#\a :shift :alt) 27 "A")
      ((#\a :control :alt) 27 1) ((#\a :control :shift) 27 "[97;6u"))
      ("b" ((#\b :shift) "B") ((#\b :alt) 27 "b") ((#\b :control) 2) ((#\b :shift :alt) 27 "B")
      ((#\b :control :alt) 27 2) ((#\b :control :shift) 27 "[98;6u"))
      ("c" ((#\c :shift) "C") ((#\c :alt) 27 "c") ((#\c :control) 3) ((#\c :shift :alt) 27 "C")
      ((#\c :control :alt) 27 3) ((#\c :control :shift) 27 "[99;6u"))
      ("d" ((#\d :shift) "D") ((#\d :alt) 27 "d") ((#\d :control) 4) ((#\d :shift :alt) 27 "D")
      ((#\d :control :alt) 27 4) ((#\d :control :shift) 27 "[100;6u"))
      ("e" ((#\e :shift) "E") ((#\e :alt) 27 "e") ((#\e :control) 5) ((#\e :shift :alt) 27 "E")
      ((#\e :control :alt) 27 5) ((#\e :control :shift) 27 "[101;6u"))
      ("f" ((#\f :shift) "F") ((#\f :alt) 27 "f") ((#\f :control) 6) ((#\f :shift :alt) 27 "F")
      ((#\f :control :alt) 27 6) ((#\f :control :shift) 27 "[102;6u"))
      ("g" ((#\g :shift) "G") ((#\g :alt) 27 "g") ((#\g :control) 7) ((#\g :shift :alt) 27 "G")
      ((#\g :control :alt) 27 7) ((#\g :control :shift) 27 "[103;6u"))
      ("h" ((#\h :shift) "H") ((#\h :alt) 27 "h") ((#\h :control) 8) ((#\h :shift :alt) 27 "H")
      ((#\h :control :alt) 27 8) ((#\h :control :shift) 27 "[104;6u"))
      ("i" ((#\i :shift) "I") ((#\i :alt) 27 "i") ((#\i :control) 9) ((#\i :shift :alt) 27 "I")
      ((#\i :control :alt) 27 9) ((#\i :control :shift) 27 "[105;6u"))
      ("j" ((#\j :shift) "J") ((#\j :alt) 27 "j") ((#\j :control) 10) ((#\j :shift :alt) 27 "J")
      ((#\j :control :alt) 27 10) ((#\j :control :shift) 27 "[106;6u"))
      ("k" ((#\k :shift) "K") ((#\k :alt) 27 "k") ((#\k :control) 11) ((#\k :shift :alt) 27 "K")
      ((#\k :control :alt) 27 11) ((#\k :control :shift) 27 "[107;6u"))
      ("l" ((#\l :shift) "L") ((#\l :alt) 27 "l") ((#\l :control) 12) ((#\l :shift :alt) 27 "L")
      ((#\l :control :alt) 27 12) ((#\l :control :shift) 27 "[108;6u"))
      ("m" ((#\m :shift) "M") ((#\m :alt) 27 "m") ((#\m :control) 13) ((#\m :shift :alt) 27 "M")
      ((#\m :control :alt) 27 13) ((#\m :control :shift) 27 "[109;6u"))
      ("n" ((#\n :shift) "N") ((#\n :alt) 27 "n") ((#\n :control) 14) ((#\n :shift :alt) 27 "N")
      ((#\n :control :alt) 27 14) ((#\n :control :shift) 27 "[110;6u"))
      ("o" ((#\o :shift) "O") ((#\o :alt) 27 "o") ((#\o :control) 15) ((#\o :shift :alt) 27 "O")
      ((#\o :control :alt) 27 15) ((#\o :control :shift) 27 "[111;6u"))
      ("p" ((#\p :shift) "P") ((#\p :alt) 27 "p") ((#\p :control) 16) ((#\p :shift :alt) 27 "P")
      ((#\p :control :alt) 27 16) ((#\p :control :shift) 27 "[112;6u"))
      ("q" ((#\q :shift) "Q") ((#\q :alt) 27 "q") ((#\q :control) 17) ((#\q :shift :alt) 27 "Q")
      ((#\q :control :alt) 27 17) ((#\q :control :shift) 27 "[113;6u"))
      ("r" ((#\r :shift) "R") ((#\r :alt) 27 "r") ((#\r :control) 18) ((#\r :shift :alt) 27 "R")
      ((#\r :control :alt) 27 18) ((#\r :control :shift) 27 "[114;6u"))
      ("s" ((#\s :shift) "S") ((#\s :alt) 27 "s") ((#\s :control) 19) ((#\s :shift :alt) 27 "S")
      ((#\s :control :alt) 27 19) ((#\s :control :shift) 27 "[115;6u"))
      ("t" ((#\t :shift) "T") ((#\t :alt) 27 "t") ((#\t :control) 20) ((#\t :shift :alt) 27 "T")
      ((#\t :control :alt) 27 20) ((#\t :control :shift) 27 "[116;6u"))
      ("u" ((#\u :shift) "U") ((#\u :alt) 27 "u") ((#\u :control) 21) ((#\u :shift :alt) 27 "U")
      ((#\u :control :alt) 27 21) ((#\u :control :shift) 27 "[117;6u"))
      ("v" ((#\v :shift) "V") ((#\v :alt) 27 "v") ((#\v :control) 22) ((#\v :shift :alt) 27 "V")
      ((#\v :control :alt) 27 22) ((#\v :control :shift) 27 "[118;6u"))
      ("w" ((#\w :shift) "W") ((#\w :alt) 27 "w") ((#\w :control) 23) ((#\w :shift :alt) 27 "W")
      ((#\w :control :alt) 27 23) ((#\w :control :shift) 27 "[119;6u"))
      ("x" ((#\x :shift) "X") ((#\x :alt) 27 "x") ((#\x :control) 24) ((#\x :shift :alt) 27 "X")
      ((#\x :control :alt) 27 24) ((#\x :control :shift) 27 "[120;6u"))
      ("y" ((#\y :shift) "Y") ((#\y :alt) 27 "y") ((#\y :control) 25) ((#\y :shift :alt) 27 "Y")
      ((#\y :control :alt) 27 25) ((#\y :control :shift) 27 "[121;6u"))
      ("z" ((#\z :shift) "Z") ((#\z :alt) 27 "z") ((#\z :control) 26) ((#\z :shift :alt) 27 "Z")
      ((#\z :control :alt) 27 26) ((#\z :control :shift) 27 "[122;6u"))
      ("digit-0" ((#\0 :shift) ")") ((#\0 :alt) 27 "0") ((#\0 :control) "0")
      ((#\0 :shift :alt) 27 ")") ((#\0 :control :alt) 27 "0") ((#\0 :control :shift) 27 "[48;6u"))
      ("digit-1" ((#\1 :shift) "!") ((#\1 :alt) 27 "1") ((#\1 :control) "1")
      ((#\1 :shift :alt) 27 "!") ((#\1 :control :alt) 27 "1") ((#\1 :control :shift) 27 "[49;6u"))
      ("digit-2" ((#\2 :shift) "@") ((#\2 :alt) 27 "2") ((#\2 :control) 0)
      ((#\2 :shift :alt) 27 "@") ((#\2 :control :alt) 27 0) ((#\2 :control :shift) 27 "[50;6u"))
      ("digit-3" ((#\3 :shift) "#") ((#\3 :alt) 27 "3") ((#\3 :control) 27)
      ((#\3 :shift :alt) 27 "#") ((#\3 :control :alt) 27 27) ((#\3 :control :shift) 27 "[51;6u"))
      ("digit-4" ((#\4 :shift) "$") ((#\4 :alt) 27 "4") ((#\4 :control) 28)
      ((#\4 :shift :alt) 27 "$") ((#\4 :control :alt) 27 28) ((#\4 :control :shift) 27 "[52;6u"))
      ("digit-5" ((#\5 :shift) "%") ((#\5 :alt) 27 "5") ((#\5 :control) 29)
      ((#\5 :shift :alt) 27 "%") ((#\5 :control :alt) 27 29) ((#\5 :control :shift) 27 "[53;6u"))
      ("digit-6" ((#\6 :shift) "^") ((#\6 :alt) 27 "6") ((#\6 :control) 30)
      ((#\6 :shift :alt) 27 "^") ((#\6 :control :alt) 27 30) ((#\6 :control :shift) 27 "[54;6u"))
      ("digit-7" ((#\7 :shift) "&") ((#\7 :alt) 27 "7") ((#\7 :control) 31)
      ((#\7 :shift :alt) 27 "&") ((#\7 :control :alt) 27 31) ((#\7 :control :shift) 27 "[55;6u"))
      ("digit-8" ((#\8 :shift) "*") ((#\8 :alt) 27 "8") ((#\8 :control) 127)
      ((#\8 :shift :alt) 27 "*") ((#\8 :control :alt) 27 127) ((#\8 :control :shift) 27 "[56;6u"))
      ("digit-9" ((#\9 :shift) "(") ((#\9 :alt) 27 "9") ((#\9 :control) "9")
      ((#\9 :shift :alt) 27 "(") ((#\9 :control :alt) 27 "9") ((#\9 :control :shift) 27 "[57;6u"))
      ("grave" ((#\` :shift) "~") ((#\` :alt) 27 "`") ((#\` :control) "`")
      ((#\` :shift :alt) 27 "~") ((#\` :control :alt) 27 "`") ((#\` :control :shift) 27 "[96;6u"))
      ("minus" ((#\- :shift) "_") ((#\- :alt) 27 "-") ((#\- :control) "-")
      ((#\- :shift :alt) 27 "_") ((#\- :control :alt) 27 "-") ((#\- :control :shift) 27 "[45;6u"))
      ("equal" ((#\= :shift) "+") ((#\= :alt) 27 "=") ((#\= :control) "=")
      ((#\= :shift :alt) 27 "+") ((#\= :control :alt) 27 "=") ((#\= :control :shift) 27 "[61;6u"))
      ("bracket-left" ((#\[ :shift) "{") ((#\[ :alt) 27 "[") ((#\[ :control) 27)
      ((#\[ :shift :alt) 27 "{") ((#\[ :control :alt) 27 27) ((#\[ :control :shift) 27 "[91;6u"))
      ("bracket-right" ((#\] :shift) "}") ((#\] :alt) 27 "]") ((#\] :control) 29)
      ((#\] :shift :alt) 27 "}") ((#\] :control :alt) 27 29) ((#\] :control :shift) 27 "[93;6u"))
      ("backslash" ((#\\ :shift) "|") ((#\\ :alt) 27 "\\") ((#\\ :control) 28)
      ((#\\ :shift :alt) 27 "|") ((#\\ :control :alt) 27 28) ((#\\ :control :shift) 27 "[92;6u"))
      ("semicolon" ((#\; :shift) ":") ((#\; :alt) 27 ";") ((#\; :control) ";")
      ((#\; :shift :alt) 27 ":") ((#\; :control :alt) 27 ";") ((#\; :control :shift) 27 "[59;6u"))
      ("apostrophe" ((#\' :shift) "\"") ((#\' :alt) 27 "'") ((#\' :control) "'")
      ((#\' :shift :alt) 27 "\"") ((#\' :control :alt) 27 "'") ((#\' :control :shift) 27 "[39;6u"))
      ("comma" ((#\, :shift) "<") ((#\, :alt) 27 ",") ((#\, :control) ",")
      ((#\, :shift :alt) 27 "<") ((#\, :control :alt) 27 ",") ((#\, :control :shift) 27 "[44;6u"))
      ("period" ((#\. :shift) ">") ((#\. :alt) 27 ".") ((#\. :control) ".")
      ((#\. :shift :alt) 27 ">") ((#\. :control :alt) 27 ".") ((#\. :control :shift) 27 "[46;6u"))
      ("slash" ((#\/ :shift) "?") ((#\/ :alt) 27 "/") ((#\/ :control) 31)
      ((#\/ :shift :alt) 27 "?") ((#\/ :control :alt) 27 31) ((#\/ :control :shift) 27 "[47;6u"))
      ("demo" ((#\4 :shift) "$")))
    ("legacy-enter-exception"
      ("scored" "[=1u" ((:return) 13))
      ("demo" "[=1u" ((:return) 13)))
    ("legacy-cursor-key-mode"
      ("up" "[?1h" "[=0u" ((:up) 27 "OA") ((:up :control) 27 "[1;5A") ((:up :alt) 27 "[1;3A")
      ((:up :shift) 27 "[1;2A") ((:up :control :shift) 27 "[1;6A") ((:up :shift :alt) 27 "[1;4A")
      ((:up :control :alt) 27 "[1;7A"))
      ("down" "[?1h" "[=0u" ((:down) 27 "OB") ((:down :control) 27 "[1;5B")
      ((:down :alt) 27 "[1;3B") ((:down :shift) 27 "[1;2B") ((:down :control :shift) 27 "[1;6B")
      ((:down :shift :alt) 27 "[1;4B") ((:down :control :alt) 27 "[1;7B"))
      ("left" "[?1h" "[=0u" ((:left) 27 "OD") ((:left :control) 27 "[1;5D")
      ((:left :alt) 27 "[1;3D") ((:left :shift) 27 "[1;2D") ((:left :control :shift) 27 "[1;6D")
      ((:left :shift :alt) 27 "[1;4D") ((:left :control :alt) 27 "[1;7D"))
      ("right" "[?1h" "[=0u" ((:right) 27 "OC") ((:right :control) 27 "[1;5C")
      ((:right :alt) 27 "[1;3C") ((:right :shift) 27 "[1;2C") ((:right :control :shift) 27 "[1;6C")
      ((:right :shift :alt) 27 "[1;4C") ((:right :control :alt) 27 "[1;7C"))
      ("home" "[?1h" "[=0u" ((:home) 27 "OH") ((:home :control) 27 "[1;5H")
      ((:home :alt) 27 "[1;3H") ((:home :shift) 27 "[1;2H") ((:home :control :shift) 27 "[1;6H")
      ((:home :shift :alt) 27 "[1;4H") ((:home :control :alt) 27 "[1;7H"))
      ("end" "[?1h" "[=0u" ((:end) 27 "OF") ((:end :control) 27 "[1;5F") ((:end :alt) 27 "[1;3F")
      ((:end :shift) 27 "[1;2F") ((:end :control :shift) 27 "[1;6F")
      ((:end :shift :alt) 27 "[1;4F") ((:end :control :alt) 27 "[1;7F"))
      ("demo" "[?1h" "[=0u" ((:up) 27 "OA")))
    ("legacy-functional-cursor-keys"
      ("up" ((:up) 27 "[A") ((:up :control) 27 "[1;5A") ((:up :alt) 27 "[1;3A")
      ((:up :shift) 27 "[1;2A") ((:up :control :shift) 27 "[1;6A") ((:up :shift :alt) 27 "[1;4A")
      ((:up :control :alt) 27 "[1;7A"))
      ("down" ((:down) 27 "[B") ((:down :control) 27 "[1;5B") ((:down :alt) 27 "[1;3B")
      ((:down :shift) 27 "[1;2B") ((:down :control :shift) 27 "[1;6B")
      ((:down :shift :alt) 27 "[1;4B") ((:down :control :alt) 27 "[1;7B"))
      ("left" ((:left) 27 "[D") ((:left :control) 27 "[1;5D") ((:left :alt) 27 "[1;3D")
      ((:left :shift) 27 "[1;2D") ((:left :control :shift) 27 "[1;6D")
      ((:left :shift :alt) 27 "[1;4D") ((:left :control :alt) 27 "[1;7D"))
      ("right" ((:right) 27 "[C") ((:right :control) 27 "[1;5C") ((:right :alt) 27 "[1;3C")
      ((:right :shift) 27 "[1;2C") ((:right :control :shift) 27 "[1;6C")
      ((:right :shift :alt) 27 "[1;4C") ((:right :control :alt) 27 "[1;7C"))
      ("home" ((:home) 27 "[H") ((:home :control) 27 "[1;5H") ((:home :alt) 27 "[1;3H")
      ((:home :shift) 27 "[1;2H") ((:home :control :shift) 27 "[1;6H")
      ((:home :shift :alt) 27 "[1;4H") ((:home :control :alt) 27 "[1;7H"))
      ("end" ((:end) 27 "[F") ((:end :control) 27 "[1;5F") ((:end :alt) 27 "[1;3F")
      ((:end :shift) 27 "[1;2F") ((:end :control :shift) 27 "[1;6F")
      ((:end :shift :alt) 27 "[1;4F") ((:end :control :alt) 27 "[1;7F"))
      ("demo" ((:up) 27 "[A")))
    ("legacy-functional-editing-keys"
      ("insert" ((:insert) 27 "[2~") ((:insert :control) 27 "[2;5~") ((:insert :alt) 27 "[2;3~")
      ((:insert :shift) 27 "[2;2~") ((:insert :control :shift) 27 "[2;6~")
      ((:insert :shift :alt) 27 "[2;4~") ((:insert :control :alt) 27 "[2;7~"))
      ("delete" ((:delete) 27 "[3~") ((:delete :control) 27 "[3;5~") ((:delete :alt) 27 "[3;3~")
      ((:delete :shift) 27 "[3;2~") ((:delete :control :shift) 27 "[3;6~")
      ((:delete :shift :alt) 27 "[3;4~") ((:delete :control :alt) 27 "[3;7~"))
      ("page-up" ((:prior) 27 "[5~") ((:prior :control) 27 "[5;5~") ((:prior :alt) 27 "[5;3~")
      ((:prior :shift) 27 "[5;2~") ((:prior :control :shift) 27 "[5;6~")
      ((:prior :shift :alt) 27 "[5;4~") ((:prior :control :alt) 27 "[5;7~"))
      ("page-down" ((:next) 27 "[6~") ((:next :control) 27 "[6;5~") ((:next :alt) 27 "[6;3~")
      ((:next :shift) 27 "[6;2~") ((:next :control :shift) 27 "[6;6~")
      ((:next :shift :alt) 27 "[6;4~") ((:next :control :alt) 27 "[6;7~"))
      ("menu")
      ("demo" ((:insert) 27 "[2~")))
    ("legacy-functional-f1-f12"
      ("f1" ((:f1) 27 "OP") ((:f1 :control) 27 "[1;5P") ((:f1 :alt) 27 "[1;3P")
      ((:f1 :shift) 27 "[1;2P") ((:f1 :control :shift) 27 "[1;6P") ((:f1 :shift :alt) 27 "[1;4P")
      ((:f1 :control :alt) 27 "[1;7P"))
      ("f2" ((:f2) 27 "OQ") ((:f2 :control) 27 "[1;5Q") ((:f2 :alt) 27 "[1;3Q")
      ((:f2 :shift) 27 "[1;2Q") ((:f2 :control :shift) 27 "[1;6Q") ((:f2 :shift :alt) 27 "[1;4Q")
      ((:f2 :control :alt) 27 "[1;7Q"))
      ("f3" ((:f3) 27 "OR") ((:f3 :control) 27 "[1;5R") ((:f3 :alt) 27 "[1;3R")
      ((:f3 :shift) 27 "[1;2R") ((:f3 :control :shift) 27 "[1;6R") ((:f3 :shift :alt) 27 "[1;4R"))
      ("f4" ((:f4) 27 "OS") ((:f4 :control) 27 "[1;5S") ((:f4 :alt) 27 "[1;3S")
      ((:f4 :shift) 27 "[1;2S") ((:f4 :control :shift) 27 "[1;6S") ((:f4 :shift :alt) 27 "[1;4S")
      ((:f4 :control :alt) 27 "[1;7S"))
      ("f5" ((:f5) 27 "[15~") ((:f5 :control) 27 "[15;5~") ((:f5 :alt) 27 "[15;3~")
      ((:f5 :shift) 27 "[15;2~") ((:f5 :control :shift) 27 "[15;6~")
      ((:f5 :shift :alt) 27 "[15;4~") ((:f5 :control :alt) 27 "[15;7~"))
      ("f6" ((:f6) 27 "[17~") ((:f6 :control) 27 "[17;5~") ((:f6 :alt) 27 "[17;3~")
      ((:f6 :shift) 27 "[17;2~") ((:f6 :control :shift) 27 "[17;6~")
      ((:f6 :shift :alt) 27 "[17;4~") ((:f6 :control :alt) 27 "[17;7~"))
      ("f7" ((:f7) 27 "[18~") ((:f7 :control) 27 "[18;5~") ((:f7 :alt) 27 "[18;3~")
      ((:f7 :shift) 27 "[18;2~") ((:f7 :control :shift) 27 "[18;6~")
      ((:f7 :shift :alt) 27 "[18;4~") ((:f7 :control :alt) 27 "[18;7~"))
      ("f8" ((:f8) 27 "[19~") ((:f8 :control) 27 "[19;5~") ((:f8 :alt) 27 "[19;3~")
      ((:f8 :shift) 27 "[19;2~") ((:f8 :control :shift) 27 "[19;6~")
      ((:f8 :shift :alt) 27 "[19;4~") ((:f8 :control :alt) 27 "[19;7~"))
      ("f9" ((:f9) 27 "[20~") ((:f9 :control) 27 "[20;5~") ((:f9 :alt) 27 "[20;3~")
      ((:f9 :shift) 27 "[20;2~") ((:f9 :control :shift) 27 "[20;6~")
      ((:f9 :shift :alt) 27 "[20;4~") ((:f9 :control :alt) 27 "[20;7~"))
      ("f10" ((:f10) 27 "[21~") ((:f10 :control) 27 "[21;5~") ((:f10 :alt) 27 "[21;3~")
      ((:f10 :shift) 27 "[21;2~") ((:f10 :control :shift) 27 "[21;6~")
      ((:f10 :shift :alt) 27 "[21;4~") ((:f10 :control :alt) 27 "[21;7~"))
      ("f11" ((:f11) 27 "[23~") ((:f11 :control) 27 "[23;5~") ((:f11 :alt) 27 "[23;3~")
      ((:f11 :shift) 27 "[23;2~") ((:f11 :control :shift) 27 "[23;6~")
      ((:f11 :shift :alt) 27 "[23;4~") ((:f11 :control :alt) 27 "[23;7~"))
      ("f12" ((:f12) 27 "[24~") ((:f12 :control) 27 "[24;5~") ((:f12 :alt) 27 "[24;3~")
      ((:f12 :shift) 27 "[24;2~") ((:f12 :control :shift) 27 "[24;6~")
      ((:f12 :shift :alt) 27 "[24;4~") ((:f12 :control :alt) 27 "[24;7~"))
      ("demo" ((:f3) 27 "OR")))
    ("functional-key-table"
      ("scored" "[=1u" ((:f3) 27 "[13~"))
      ("demo" "[=1u" ((:f3) 27 "[13~")))
    ("functional-key-codes"
      ("escape" "[=1u" ((:escape) 27 "[27u"))
      ("enter" "[=1u" ((:return) 13))
      ("tab" "[=1u" ((:tab) 9))
      ("backspace" "[=1u" ((:backspace) 127))
      ("insert" "[=1u" ((:insert) 27 "[2~"))
      ("delete" "[=1u" ((:delete) 27 "[3~"))
      ("page-up" "[=1u" ((:prior) 27 "[5~"))
      ("page-down" "[=1u" ((:next) 27 "[6~"))
      ("up" "[=1u" ((:up) 27 "[A"))
      ("down" "[=1u" ((:down) 27 "[B"))
      ("right" "[=1u" ((:right) 27 "[C"))
      ("left" "[=1u" ((:left) 27 "[D"))
      ("home" "[=1u" ((:home) 27 "[H"))
      ("end" "[=1u" ((:end) 27 "[F"))
      ("print-screen" "[=1u" ((:print) 27 "[57361u"))
      ("pause" "[=1u" ((:pause) 27 "[57362u"))
      ("menu" "[=1u" ((:menu) 27 "[57363u"))
      ("f1" "[=1u" ((:f1) 27 "[P"))
      ("f2" "[=1u" ((:f2) 27 "[Q"))
      ("f3" "[=1u" ((:f3) 27 "[13~"))
      ("f4" "[=1u" ((:f4) 27 "[S"))
      ("f5" "[=1u" ((:f5) 27 "[15~"))
      ("f6" "[=1u" ((:f6) 27 "[17~"))
      ("f7" "[=1u" ((:f7) 27 "[18~"))
      ("f8" "[=1u" ((:f8) 27 "[19~"))
      ("f9" "[=1u" ((:f9) 27 "[20~"))
      ("f10" "[=1u" ((:f10) 27 "[21~"))
      ("f11" "[=1u" ((:f11) 27 "[23~"))
      ("f12" "[=1u" ((:f12) 27 "[24~"))
      ("f13" "[=1u" ((:f13) 27 "[57376u"))
      ("f14" "[=1u" ((:f14) 27 "[57377u"))
      ("f15" "[=1u" ((:f15) 27 "[57378u"))
      ("f16" "[=1u" ((:f16) 27 "[57379u"))
      ("f17" "[=1u" ((:f17) 27 "[57380u"))
      ("f18" "[=1u" ((:f18) 27 "[57381u"))
      ("f19" "[=1u" ((:f19) 27 "[57382u"))
      ("f20" "[=1u" ((:f20) 27 "[57383u"))
      ("f21" "[=1u" ((:f21) 27 "[57384u"))
      ("f22" "[=1u" ((:f22) 27 "[57385u"))
      ("f23" "[=1u" ((:f23) 27 "[57386u"))
      ("f24" "[=1u" ((:f24) 27 "[57387u"))
      ("f25" "[=1u" ((:f25) 27 "[57388u"))
      ("f26" "[=1u" ((:f26) 27 "[57389u"))
      ("f27" "[=1u" ((:f27) 27 "[57390u"))
      ("f28" "[=1u" ((:f28) 27 "[57391u"))
      ("f29" "[=1u" ((:f29) 27 "[57392u"))
      ("f30" "[=1u" ((:f30) 27 "[57393u"))
      ("f31" "[=1u" ((:f31) 27 "[57394u"))
      ("f32" "[=1u" ((:f32) 27 "[57395u"))
      ("f33" "[=1u" ((:f33) 27 "[57396u"))
      ("f34" "[=1u" ((:f34) 27 "[57397u"))
      ("f35" "[=1u" ((:f35) 27 "[57398u"))
      ("media-play" "[=1u" ((:media-play) 27 "[57428u"))
      ("media-pause" "[=1u" ((:media-pause) 27 "[57429u"))
      ("media-play-pause" "[=1u" ((:media-play-pause) 27 "[57430u"))
      ("media-reverse" "[=1u" ((:media-reverse) 27 "[57431u"))
      ("media-stop" "[=1u" ((:media-stop) 27 "[57432u"))
      ("media-fast-forward" "[=1u" ((:media-fast-forward) 27 "[57433u"))
      ("media-rewind" "[=1u" ((:media-rewind) 27 "[57434u"))
      ("media-track-next" "[=1u" ((:media-track-next) 27 "[57435u"))
      ("media-track-previous" "[=1u" ((:media-track-previous) 27 "[57436u"))
      ("media-record" "[=1u" ((:media-record) 27 "[57437u"))
      ("lower-volume" "[=1u" ((:lower-volume) 27 "[57438u"))
      ("raise-volume" "[=1u" ((:raise-volume) 27 "[57439u"))
      ("mute-volume" "[=1u" ((:mute-volume) 27 "[57440u"))
      ("demo" "[=1u" ((:f6) 27 "[17~")))
    ("disambiguated-escape"
      ("scored" "[=1u" ((:escape) 27 "[27u"))
      ("demo" "[=1u" ((:escape) 27 "[27u")))
    ("disambiguated-control-i"
      ("scored" "[=1u" ((#\i :control) 27 "[105;5u"))
      ("demo" "[=1u" ((#\i :control) 27 "[105;5u")))
    ("disambiguated-ascii-chords"
      ("escape" ((:escape) 27) "[=1u" ((:escape) 27 "[27u"))
      ("i" ((#\i) "i") "[=1u" ((#\i) "i") "[=0u" ((#\i :shift) "I") "[=1u" ((#\i :shift) "I")
      "[=0u" ((#\i :alt) 27 "i") "[=1u" ((#\i :alt) 27 "[105;3u") "[=0u" ((#\i :control) 9) "[=1u"
      ((#\i :control) 27 "[105;5u") "[=0u" ((#\i :control :alt) 27 9) "[=1u"
      ((#\i :control :alt) 27 "[105;7u") "[=0u" ((#\i :shift :alt) 27 "I") "[=1u"
      ((#\i :shift :alt) 27 "[105;4u"))
      ("semicolon" ((#\; :control) ";") "[=1u" ((#\; :control) 27 "[59;5u") "[=0u"
      ((#\; :alt) 27 ";") "[=1u" ((#\; :alt) 27 "[59;3u"))
      ("digit-3" ((#\3 :control) 27) "[=1u" ((#\3 :control) 27 "[51;5u") "[=0u"
      ((#\3 :control :alt) 27 27) "[=1u" ((#\3 :control :alt) 27 "[51;7u"))
      ("space" ((#\  :control) 0) "[=1u" ((#\  :control) 27 "[32;5u"))
      ("enter" ((:return) 13) "[=1u" ((:return) 13))
      ("tab" ((:tab) 9) "[=1u" ((:tab) 9))
      ("backspace" ((:backspace) 127) "[=1u" ((:backspace) 127))
      ("demo" "[=1u" ((#\  :control) 27 "[32;5u")))
    ("modifier-mask"
      ("scored" "[=1u" ((#\i :control :shift) 27 "[105;6u"))
      ("demo" "[=1u" ((#\i :control :shift) 27 "[105;6u")))
    ("editing-key-release-gated"
      ("enter" "[=3u" ((:return) 13) "[=8u" ((:return) 27 "[13u") "[=10u"
      ((:return) 27 "[13u" 27 "[13;1:3u"))
      ("tab" "[=3u" ((:tab) 9) "[=8u" ((:tab) 27 "[9u") "[=10u" ((:tab) 27 "[9u" 27 "[9;1:3u"))
      ("backspace" "[=3u" ((:backspace) 127) "[=8u" ((:backspace) 27 "[127u") "[=10u"
      ((:backspace) 27 "[127u" 27 "[127;1:3u"))
      ("demo" "[=10u" ((:return) 27 "[13u" 27 "[13;1:3u")))
    ("release-event"
      ("scored" "[=3u" ((:escape) 27 "[27u" 27 "[27;1:3u"))
      ("demo" "[=3u" ((:escape) 27 "[27u" 27 "[27;1:3u")))
    ("repeat-event"
      ("scored")
      ("demo"))
    ("alternate-key-identity"
      ("scored" "[=5u" ((#\i :control :shift) 27 "[105:73;6u"))
      ("demo" "[=5u" ((#\i :control :shift) 27 "[105:73;6u")))
    ("shifted-alternate-key"
      ("i" "[=5u" ((#\i :control) 27 "[105;5u") ((#\i :control :shift) 27 "[105:73;6u"))
      ("demo" "[=5u" ((#\i :control :shift) 27 "[105:73;6u")))
    ("base-layout-alternate-key"
      ("y" "[=5u" ((#\y :control) 27 "[121;5u") ((:second-group :control) 27 "[122::121;5u"))
      ("demo" "[=5u" ((:second-group :control) 27 "[122::121;5u")))
    ("all-keys-as-escape"
      ("scored" "[=8u" ((#\a) 27 "[97u"))
      ("demo" "[=8u" ((#\a) 27 "[97u")))
    ("associated-text"
      ("scored" "[=24u" ((#\a) 27 "[97;;97u"))
      ("demo" "[=24u" ((#\a) 27 "[97;;97u")))
    ("lock-modifier-bits"
      ("caps-lock" "[=1u" ((#\a) "a") ((#\a :caps-lock) "A") "[=8u" ((#\a) 27 "[97u")
      ((#\a :caps-lock) 27 "[57358;65u" 27 "[97;65u" 27 "[57358u") "[=10u"
      ((#\a) 27 "[97u" 27 "[97;1:3u")
      ((#\a :caps-lock) 27 "[57358;65u" 27 "[57358;65:3u" 27 "[97;65u" 27 "[97;65:3u" 27 "[57358u"
       27 "[57358;1:3u"))
      ("num-lock" "[=1u" ((#\a) "a") ((#\a :num-lock) "a") "[=8u" ((#\a) 27 "[97u")
      ((#\a :num-lock) 27 "[57360;129u" 27 "[97;129u" 27 "[57360u") "[=10u"
      ((#\a) 27 "[97u" 27 "[97;1:3u")
      ((#\a :num-lock) 27 "[57360;129u" 27 "[57360;129:3u" 27 "[97;129u" 27 "[97;129:3u" 27
       "[57360u" 27 "[57360;1:3u"))
      ("caps-lock-and-num-lock" "[=1u" ((#\a) "a") ((#\a :caps-lock :num-lock) "A") "[=8u"
      ((#\a) 27 "[97u")
      ((#\a :caps-lock :num-lock) 27 "[57358;65u" 27 "[57360;193u" 27 "[97;193u" 27 "[57360;65u" 27
       "[57358u")
      "[=10u" ((#\a) 27 "[97u" 27 "[97;1:3u")
      ((#\a :caps-lock :num-lock) 27 "[57358;65u" 27 "[57358;65:3u" 27 "[57360;193u" 27
       "[57360;193:3u" 27 "[97;193u" 27 "[97;193:3u" 27 "[57360;65u" 27 "[57360;65:3u" 27 "[57358u"
       27 "[57358;1:3u"))
      ("demo" "[=8u" ((#\a) 27 "[97u")))
    ("super-hyper-meta-mask"
      ("super" "[=8u" ((#\a) 27 "[97u") ((#\a :super) 27 "[57444;9u" 27 "[97;9u"))
      ("hyper" "[=8u" ((#\a) 27 "[97u") ((#\a :hyper) 27 "[57451;17u" 27 "[97;17u"))
      ("meta" "[=8u" ((#\a) 27 "[97u") ((#\a :meta) 27 "[57452;33u" 27 "[97;33u"))
      ("super-and-hyper-and-meta" "[=8u" ((#\a) 27 "[97u")
      ((#\a :super :hyper :meta) 27 "[57444;9u" 27 "[57451;25u" 27 "[57452;57u" 27 "[97;57u"))
      ("demo" "[=8u" ((#\a :super) 27 "[57444;9u" 27 "[97;9u")))
    ("modifier-as-key"
      ("both-control-keys" "[=10u"
      ((:control-right :control) 27 "[57442;5u" 27 "[57448;5u" 27 "[57448;5:3u" 27 "[57442;1:3u"))
      ("shift-left" ((:shift-left)) "[=1u" ((:shift-left)) "[=8u" ((:shift-left) 27 "[57441;2u")
      "[=10u" ((:shift-left) 27 "[57441;2u" 27 "[57441;1:3u"))
      ("shift-right" ((:shift-right)) "[=1u" ((:shift-right)) "[=8u"
      ((:shift-right) 27 "[57447;2u") "[=10u" ((:shift-right) 27 "[57447;2u" 27 "[57447;1:3u"))
      ("control-left" ((:control-left)) "[=1u" ((:control-left)) "[=8u"
      ((:control-left) 27 "[57442;5u") "[=10u" ((:control-left) 27 "[57442;5u" 27 "[57442;1:3u"))
      ("control-right" ((:control-right)) "[=1u" ((:control-right)) "[=8u"
      ((:control-right) 27 "[57448;5u") "[=10u" ((:control-right) 27 "[57448;5u" 27 "[57448;1:3u"))
      ("alt-left" ((:alt-left)) "[=1u" ((:alt-left)) "[=8u" ((:alt-left) 27 "[57443;3u") "[=10u"
      ((:alt-left) 27 "[57443;3u" 27 "[57443;1:3u"))
      ("alt-right" ((:alt-right)) "[=1u" ((:alt-right)) "[=8u" ((:alt-right) 27 "[57449;3u")
      "[=10u" ((:alt-right) 27 "[57449;3u" 27 "[57449;1:3u"))
      ("super-left" ((:super-left)) "[=1u" ((:super-left)) "[=8u" ((:super-left) 27 "[57444;9u")
      "[=10u" ((:super-left) 27 "[57444;9u" 27 "[57444;1:3u"))
      ("super-right" ((:super-right)) "[=1u" ((:super-right)) "[=8u"
      ((:super-right) 27 "[57450;9u") "[=10u" ((:super-right) 27 "[57450;9u" 27 "[57450;1:3u"))
      ("hyper-left" ((:hyper-left)) "[=1u" ((:hyper-left)) "[=8u" ((:hyper-left) 27 "[57445;17u")
      "[=10u" ((:hyper-left) 27 "[57445;17u" 27 "[57445;1:3u"))
      ("hyper-right" ((:hyper-right)) "[=1u" ((:hyper-right)) "[=8u"
      ((:hyper-right) 27 "[57451;17u") "[=10u" ((:hyper-right) 27 "[57451;17u" 27 "[57451;1:3u"))
      ("meta-left" ((:meta-left)) "[=1u" ((:meta-left)) "[=8u" ((:meta-left) 27 "[57446;33u")
      "[=10u" ((:meta-left) 27 "[57446;33u" 27 "[57446;1:3u"))
      ("meta-right" ((:meta-right)) "[=1u" ((:meta-right)) "[=8u" ((:meta-right) 27 "[57452;33u")
      "[=10u" ((:meta-right) 27 "[57452;33u" 27 "[57452;1:3u"))
      ("iso-level3-shift" ((:iso-level3-shift)) "[=1u" ((:iso-level3-shift)) "[=8u"
      ((:iso-level3-shift) 27 "[57453u") "[=10u"
      ((:iso-level3-shift) 27 "[57453u" 27 "[57453;1:3u"))
      ("iso-level5-shift" ((:iso-level5-shift)) "[=1u" ((:iso-level5-shift)) "[=8u"
      ((:iso-level5-shift) 27 "[57454u") "[=10u"
      ((:iso-level5-shift) 27 "[57454u" 27 "[57454;1:3u"))
      ("scroll-lock" "[=8u" ((:scroll-lock) 27 "[57359u") "[=10u"
      ((:scroll-lock) 27 "[57359u" 27 "[57359;1:3u"))
      ("demo" "[=10u" ((:shift-left) 27 "[57441;2u" 27 "[57441;1:3u"))))
  "Each entry is a behaviour of the kitty-keyboard-protocol standard and its tests.")

(defparameter *num-lock-keypad-replays*
  '(
    ("legacy-keypad-equivalence"
      ("kp-0" ((:insert) 27 "[2~") ((:kp0) 27 "[2~") ((#\0) "0") ((:kp0 :num-lock) "0"))
      ("kp-1" ((:end) 27 "[F") ((:kp1) 27 "[F") ((#\1) "1") ((:kp1 :num-lock) "1"))
      ("kp-2" ((:down) 27 "[B") ((:kp2) 27 "[B") ((#\2) "2") ((:kp2 :num-lock) "2"))
      ("kp-3" ((:next) 27 "[6~") ((:kp3) 27 "[6~") ((#\3) "3") ((:kp3 :num-lock) "3"))
      ("kp-4" ((:left) 27 "[D") ((:kp4) 27 "[D") ((#\4) "4") ((:kp4 :num-lock) "4"))
      ("kp-5" ((:kp5) 27 "[E") ((#\5) "5") ((:kp5 :num-lock) "5"))
      ("kp-6" ((:right) 27 "[C") ((:kp6) 27 "[C") ((#\6) "6") ((:kp6 :num-lock) "6"))
      ("kp-7" ((:home) 27 "[H") ((:kp7) 27 "[H") ((#\7) "7") ((:kp7 :num-lock) "7"))
      ("kp-8" ((:up) 27 "[A") ((:kp8) 27 "[A") ((#\8) "8") ((:kp8 :num-lock) "8"))
      ("kp-9" ((:prior) 27 "[5~") ((:kp9) 27 "[5~") ((#\9) "9") ((:kp9 :num-lock) "9"))
      ("kp-decimal" ((:delete) 27 "[3~") ((:kp-period) 27 "[3~") ((#\.) ".")
      ((:kp-period :num-lock) "."))
      ("kp-divide" ((#\/) "/") ((:kp-divide) "/") ((#\/) "/") ((:kp-divide :num-lock) "/"))
      ("kp-multiply" ((#\8 :shift) "*") ((:kp-multiply) "*") ((#\8 :shift) "*")
      ((:kp-multiply :num-lock) "*"))
      ("kp-subtract" ((#\-) "-") ((:kp-minus) "-") ((#\-) "-") ((:kp-minus :num-lock) "-"))
      ("kp-add" ((#\= :shift) "+") ((:kp-add) "+") ((#\= :shift) "+") ((:kp-add :num-lock) "+"))
      ("kp-enter" ((:return) 13) ((:kp-enter) 13) ((:return) 13) ((:kp-enter :num-lock) 13))
      ("kp-equal" ((#\=) "=") ((:kp-equal) "=") ((#\=) "=") ((:kp-equal :num-lock) "="))
      ("kp-separator" ((#\,) ",") ((:kp-comma) ",") ((#\,) ",") ((:kp-comma :num-lock) ","))
      ("demo" ((:kp4 :num-lock) "4")))
    ("keypad-distinct-identity"
      ("kp-0" ((:kp0) 27 "[2~") ((:kp0 :num-lock) "0") "[=1u" ((:kp0) 27 "[57425u")
      ((:kp0 :num-lock) "0") "[=8u" ((:kp0) 27 "[57425u")
      ((:kp0 :num-lock) 27 "[57360;129u" 27 "[57399;129u" 27 "[57360u"))
      ("kp-1" ((:kp1) 27 "[F") ((:kp1 :num-lock) "1") "[=1u" ((:kp1) 27 "[57424u")
      ((:kp1 :num-lock) "1") "[=8u" ((:kp1) 27 "[57424u")
      ((:kp1 :num-lock) 27 "[57360;129u" 27 "[57400;129u" 27 "[57360u"))
      ("kp-2" ((:kp2) 27 "[B") ((:kp2 :num-lock) "2") "[=1u" ((:kp2) 27 "[57420u")
      ((:kp2 :num-lock) "2") "[=8u" ((:kp2) 27 "[57420u")
      ((:kp2 :num-lock) 27 "[57360;129u" 27 "[57401;129u" 27 "[57360u"))
      ("kp-3" ((:kp3) 27 "[6~") ((:kp3 :num-lock) "3") "[=1u" ((:kp3) 27 "[57422u")
      ((:kp3 :num-lock) "3") "[=8u" ((:kp3) 27 "[57422u")
      ((:kp3 :num-lock) 27 "[57360;129u" 27 "[57402;129u" 27 "[57360u"))
      ("kp-4" ((:kp4) 27 "[D") ((:kp4 :num-lock) "4") "[=1u" ((:kp4) 27 "[57417u")
      ((:kp4 :num-lock) "4") "[=8u" ((:kp4) 27 "[57417u")
      ((:kp4 :num-lock) 27 "[57360;129u" 27 "[57403;129u" 27 "[57360u"))
      ("kp-5" ((:kp5) 27 "[E") ((:kp5 :num-lock) "5") "[=1u" ((:kp5) 27 "[E")
      ((:kp5 :num-lock) "5") "[=8u" ((:kp5) 27 "[E")
      ((:kp5 :num-lock) 27 "[57360;129u" 27 "[57404;129u" 27 "[57360u"))
      ("kp-6" ((:kp6) 27 "[C") ((:kp6 :num-lock) "6") "[=1u" ((:kp6) 27 "[57418u")
      ((:kp6 :num-lock) "6") "[=8u" ((:kp6) 27 "[57418u")
      ((:kp6 :num-lock) 27 "[57360;129u" 27 "[57405;129u" 27 "[57360u"))
      ("kp-7" ((:kp7) 27 "[H") ((:kp7 :num-lock) "7") "[=1u" ((:kp7) 27 "[57423u")
      ((:kp7 :num-lock) "7") "[=8u" ((:kp7) 27 "[57423u")
      ((:kp7 :num-lock) 27 "[57360;129u" 27 "[57406;129u" 27 "[57360u"))
      ("kp-8" ((:kp8) 27 "[A") ((:kp8 :num-lock) "8") "[=1u" ((:kp8) 27 "[57419u")
      ((:kp8 :num-lock) "8") "[=8u" ((:kp8) 27 "[57419u")
      ((:kp8 :num-lock) 27 "[57360;129u" 27 "[57407;129u" 27 "[57360u"))
      ("kp-9" ((:kp9) 27 "[5~") ((:kp9 :num-lock) "9") "[=1u" ((:kp9) 27 "[57421u")
      ((:kp9 :num-lock) "9") "[=8u" ((:kp9) 27 "[57421u")
      ((:kp9 :num-lock) 27 "[57360;129u" 27 "[57408;129u" 27 "[57360u"))
      ("kp-decimal" ((:kp-period) 27 "[3~") ((:kp-period :num-lock) ".") "[=1u"
      ((:kp-period) 27 "[57426u") ((:kp-period :num-lock) ".") "[=8u" ((:kp-period) 27 "[57426u")
      ((:kp-period :num-lock) 27 "[57360;129u" 27 "[57409;129u" 27 "[57360u"))
      ("kp-divide" ((:kp-divide) "/") ((:kp-divide :num-lock) "/") "[=1u" ((:kp-divide) "/")
      ((:kp-divide :num-lock) "/") "[=8u" ((:kp-divide) 27 "[57410u")
      ((:kp-divide :num-lock) 27 "[57360;129u" 27 "[57410;129u" 27 "[57360u"))
      ("kp-multiply" ((:kp-multiply) "*") ((:kp-multiply :num-lock) "*") "[=1u"
      ((:kp-multiply) "*") ((:kp-multiply :num-lock) "*") "[=8u" ((:kp-multiply) 27 "[57411u")
      ((:kp-multiply :num-lock) 27 "[57360;129u" 27 "[57411;129u" 27 "[57360u"))
      ("kp-subtract" ((:kp-minus) "-") ((:kp-minus :num-lock) "-") "[=1u" ((:kp-minus) "-")
      ((:kp-minus :num-lock) "-") "[=8u" ((:kp-minus) 27 "[57412u")
      ((:kp-minus :num-lock) 27 "[57360;129u" 27 "[57412;129u" 27 "[57360u"))
      ("kp-add" ((:kp-add) "+") ((:kp-add :num-lock) "+") "[=1u" ((:kp-add) "+")
      ((:kp-add :num-lock) "+") "[=8u" ((:kp-add) 27 "[57413u")
      ((:kp-add :num-lock) 27 "[57360;129u" 27 "[57413;129u" 27 "[57360u"))
      ("kp-enter" ((:kp-enter) 13) ((:kp-enter :num-lock) 13) "[=1u" ((:kp-enter) 27 "[57414u")
      ((:kp-enter :num-lock) 27 "[57414;129u") "[=8u" ((:kp-enter) 27 "[57414u")
      ((:kp-enter :num-lock) 27 "[57360;129u" 27 "[57414;129u" 27 "[57360u"))
      ("kp-equal" ((:kp-equal) "=") ((:kp-equal :num-lock) "=") "[=1u" ((:kp-equal) "=")
      ((:kp-equal :num-lock) "=") "[=8u" ((:kp-equal) 27 "[57415u")
      ((:kp-equal :num-lock) 27 "[57360;129u" 27 "[57415;129u" 27 "[57360u"))
      ("kp-separator" ((:kp-comma) ",") ((:kp-comma :num-lock) ",") "[=1u" ((:kp-comma) ",")
      ((:kp-comma :num-lock) ",") "[=8u" ((:kp-comma) 27 "[57416u")
      ((:kp-comma :num-lock) 27 "[57360;129u" 27 "[57416;129u" 27 "[57360u"))
      ("demo" "[=8u" ((:kp1) 27 "[57424u"))))
  "The behaviours whose keypad taps with Num Lock off mean the cursor and editing
   keys while no enhancement is on.")

(describe "terminal-suite/key-encoder-ttest-replays"

  (it "sends what the kitty keyboard behaviours expect"
    (loop for (behaviour . rows) in *kitty-keyboard-replays*
          do (expect (null (replay-failures behaviour rows)))))

  (it "sends what the keypad behaviours expect with num-lock-keypad on"
    (loop for (behaviour . rows) in *num-lock-keypad-replays*
          do (expect (null (replay-failures behaviour rows :num-lock-keypad t)))))

  (it "distinguishes a repeated Escape from its first press (repeat-event)"
    (flet ((hold (screen)
             (loop for action in '(:press :repeat :repeat :release)
                   append (key-octets screen :escape '() action))))
      (let ((s (make-screen 80 24)))
        (feed s (esc "[=3u"))
        (expect (equal (expected-octets '(27 "[27u" 27 "[27;1:2u" 27 "[27;1:2u" 27 "[27;1:3u"))
                       (hold s)))
        (feed s (esc "[=1u"))
        (expect (equal (expected-octets '(27 "[27u" 27 "[27u" 27 "[27u")) (hold s))))))

  (it "reports Control-1 at modifyOtherKeys 1 and leaves Control-Space alone"
    (expect (null (replay-failures
                   "modify-other-keys-level-one"
                   '(("scored" "[>4;0f" "[>4;1m"
                      ((#\1 :control) 27 "[27;5;49~") ((#\Space :control) 0)))))))

  (it "reports Control-Space at modifyOtherKeys 2"
    (expect (null (replay-failures
                   "modify-other-keys-level-two"
                   '(("scored" "[>4;0f" "[>4;2m" ((#\Space :control) 27 "[27;5;32~")))))))

  (it "spells the report as CSI u with formatOtherKeys 1"
    (expect (null (replay-failures
                   "format-other-keys-selects-csi-u"
                   '(("scored" "[>4;1f" "[>4;1m" ((#\1 :control) 27 "[49;5u")))))))

  (it "selects the keypad encoding with DECNKM, DECKPAM and DECKPNM"
    (expect (null (replay-failures
                   "decnkm-selects-keypad-encoding"
                   '(("scored" "[20l" "[?66h" ((:kp1) 27 "Oq") "[?66l" ((:kp-enter) 13)
                      "=" ((:kp-enter) 27 "OM") ">" ((:kp1) "1")))))))

  (it "selects the backarrow byte with DECBKM"
    (expect (null (replay-failures
                   "decbkm-selects-backarrow-byte"
                   '(("scored" "[?67h" ((:backspace) 8) "[?67l" ((:backspace) 127)))))))

  (it "sends the string DECUDK loaded for Shift-F6"
    (let ((s (make-screen 80 24)))
      (feed s (format nil "~CP0;1|17/55444B~C\\" #\Escape #\Escape))
      (expect (equal (expected-octets '("UDK")) (tap-octets s :f6 :shift)))
      (expect (equal (expected-octets '(27 "[17~")) (tap-octets s :f6))))))

(describe "terminal-suite/key-encoder-legacy"

  (it "sends C0 codes for Control-Shift chords under legacy-text-chords xterm"
    (let ((rows '(("chords" ((#\- :control :shift) 31) ((#\a :control :shift) 1)
                   ((#\2 :control :shift) 0) ((#\/ :control :shift) 127)
                   ((#\` :control) 0) ((#\` :control :shift) 30)
                   ((#\a :control :shift :alt) 27 1) ((#\3 :control) 27)
                   ((#\1 :control) "1") ((#\a :control) 1) ((#\; :control) ";")))))
      (expect (null (replay-failures "xterm chords" rows :legacy-text-chords :xterm)))
      (dolist (name '(:xterm :vt100 :vt102 :vt220 :vt320 :vt420 :vt520 :vt525))
        (expect (equal '(31) (tap-octets (profile-screen name) #\- :control :shift))))))

  (it "keeps the kitty chords to Control-Shift and Control-grave"
    (expect (null (replay-failures
                   "kitty chords"
                   '(("chords" ((#\- :control :shift) 27 "[45;6u") ((#\a :control :shift) 27 "[97;6u")
                      ((#\` :control) "`") ((#\Space :control :shift) 0)
                      ((#\a :control :shift :alt) 27 1) ((#\- :control :shift :alt) 27 31)
                      ((#\a :super) "a") ((#\a :hyper :meta) "a") ((:up :super) 27 "[A")))))))

  (it "sends C0 codes for Control-Shift chords in VT52 mode"
    (expect (null (replay-failures
                   "vt52" '(("vt52" "[?2l" ((#\a :control :shift) 1) ((:up) 27 "A") ((:pf1) 27 "P")
                             ((:kp1) "1") "=" ((:kp1) 27 "?q")))))))

  (it "sends a line feed after Return in new line mode"
    (expect (null (replay-failures
                   "lnm" '(("lnm" "[20h" ((:return) 13 10) ((:kp-enter) 13 10) ((:return :alt) 27 13 10)
                            "=" ((:kp-enter) 27 "OM") "[20l" ((:return) 13)))))))

  (it "sends the application codes of the PC keypad operators"
    (expect (null (replay-failures
                   "operators" '(("operators" "=" ((:kp-divide) 27 "Oo") ((:kp-multiply) 27 "Oj")
                                  ((:kp-add) 27 "Ok") ((:kp-equal) 27 "OX")))))))

  (it "lets Num Lock override the application keypad only with num-lock-keypad on"
    (let ((s (profile-screen :default :num-lock-keypad t)))
      (feed s (esc "="))
      (expect (equal '(49) (key-octets s :kp1 '(:num-lock))))
      (expect (equal '(13) (key-octets s :kp-enter '(:num-lock))))
      (expect (equal (expected-octets '(27 "OM")) (key-octets s :kp-enter '())))
      (expect (equal (expected-octets '(27 "[F")) (key-octets s :kp1 '()))))
    (let ((s (make-screen 80 24)))
      (feed s (esc "="))
      (expect (equal (expected-octets '(27 "Oq")) (key-octets s :kp1 '(:num-lock))))
      (expect (equal (expected-octets '(27 "Oq")) (key-octets s :kp1 '())))))

  (it "sends the DEC codes of the upper function keys and the menu key"
    (expect (null (replay-failures
                   "function keys"
                   '(("keys" ((:f13) 27 "[25~") ((:f20) 27 "[34~") ((:menu) 27 "[29~")
                      ((:menu :control) 27 "[29;5~") ((:f3 :control :alt) 27 "[1;7R")
                      ((:print)) ((:pause)) ((:mute-volume))))))))

  (it "swaps the backarrow byte with Control and follows DECBKM"
    (expect (null (replay-failures
                   "backarrow" '(("chords" ((:backspace :control) 8) ((:backspace :alt) 27 127)
                                  "[?67h" ((:backspace :control) 127) ((:backspace :alt) 27 8)))))))

  (it "applies Control to the US key of a non-Latin layout"
    (let ((s (make-screen 80 24))
          (es (string (code-char #x441))))
      (expect (equal '(3) (coerce (nerimux/terminal:encode-key-event s (char es 0) :modifiers '(:control)
                                                    :text es :base-key #\c)
                                  'list)))
      (expect (equal '(#xd1 #x81) (coerce (nerimux/terminal:encode-key-event s (char es 0) :text es :base-key #\c)
                                          'list))))))

(defparameter *textless-keys*
  '(:shift-left :shift-right :control-left :control-right :alt-left :alt-right
    :super-left :super-right :hyper-left :hyper-right :meta-left :meta-right
    :iso-level3-shift :iso-level5-shift :caps-lock :scroll-lock :num-lock))

(describe "terminal-suite/key-encoder-silent-events"

  (it "sends nothing for a modifier or lock key unless kitty flag 8 asks for it"
    (dolist (mode '("[=0u" "[?1h" "[?2l" "[>4;1m" "[>4;2m" "[=1u" "[=2u" "[=3u" "[=4u" "[=7u" "[=16u" "[=23u"))
      (let ((s (make-screen 80 24)))
        (feed s (esc "~A" mode))
        (dolist (key *textless-keys*)
          (dolist (modifiers '(() (:shift) (:alt) (:control) (:super) (:hyper) (:meta) (:caps-lock)
                               (:num-lock) (:shift :alt) (:control :alt) (:shift :alt :control)))
            (dolist (action '(:press :repeat :release))
              (dolist (text '(nil ""))
                (expect (null (nerimux/terminal:encode-key-event
                               s key :modifiers modifiers :text text :action action))))))))))

  (it "sends Alt-x as ESC x with the Alt key's own events in between"
    (expect (null (replay-failures
                   "alt" '(("alt" ((#\x :alt) 27 "x") "[>4;1m" ((#\x :alt) 27 "x")))))))

  (it "sends nothing for a release unless kitty flag 2 asks for it"
    (dolist (mode '("[=0u" "=" "[?2l" "[>4;1m" "[>4;2m" "[=1u" "[=4u" "[=8u" "[=29u"))
      (let ((s (make-screen 80 24)))
        (feed s (esc "~A" mode))
        (dolist (key (append '(#\a #\1 #\Space :return :tab :backspace :escape :up :f1 :f6 :f13 :menu
                               :kp1 :kp-enter :kp-add)
                             *textless-keys*))
          (dolist (modifiers '(() (:shift) (:alt) (:control)))
            (expect (null (key-octets s key modifiers :release)))))))))

(describe "terminal-suite/key-encoder-modify-other-keys"

  (it "leaves keys with a known behaviour alone at level 1"
    (expect (null (replay-failures
                   "level 1"
                   '(("level 1" "[>4;1m"
                      ((#\a) "a") ((#\a :shift) "A") ((#\a :control) 1) ((#\a :alt) 27 "a")
                      ((#\a :control :shift) 1) ((#\- :control :shift) 31) ((#\` :control) 0)
                      ((#\a :control :alt) 27 1) ((#\/ :control) 31) ((#\8 :control) 127)
                      ((#\. :control) 27 "[27;5;46~") ((#\1 :control :shift) 27 "[27;6;33~")
                      ((#\/ :control :shift) 27 "[27;6;63~") ((#\1 :control :alt) 27 "[27;7;49~")
                      ((:return) 13) ((:return :shift) 27 "[27;2;13~") ((:return :control) 27 "[27;5;13~")
                      ((:return :alt) 27 13) ((:tab) 9) ((:tab :control) 27 "[27;5;9~")
                      ((:tab :shift) 27 "[Z") ((:escape) 27) ((:escape :control) 27)
                      ((:backspace :control) 8) ((:up :control) 27 "[1;5A")))))))

  (it "reports every modified text key at level 2"
    (expect (null (replay-failures
                   "level 2"
                   '(("level 2" "[>4;2m"
                      ((#\a) "a") ((#\a :shift) 27 "[27;2;65~") ((#\1 :shift) "!")
                      ((#\Space :shift) 27 "[27;2;32~") ((#\a :control) 27 "[27;5;97~")
                      ((#\a :alt) 27 "[27;3;97~") ((#\a :control :shift) 27 "[27;6;65~")
                      ((#\a :meta) 27 "[27;9;97~")
                      ((:tab :shift) 27 "[Z") ((:tab :control :shift) 27 "[27;6;9~")
                      ((:escape :shift) 27 "[27;2;27~") ((:return :alt) 27 "[27;3;13~")
                      ((:backspace) 127) ((:backspace :shift) 27 "[27;2;127~")
                      ((:backspace :control) 8) ((:f1 :shift) 27 "[1;2P")))))))

  (it "gives way to the kitty flags and comes back when they are cleared"
    (expect (null (replay-failures
                   "both"
                   '(("both" "[>4;2m" "[=1u" ((#\a :control) 27 "[97;5u") ((#\a :shift) "A")
                      "[=0u" ((#\a :control) 27 "[27;5;97~"))))))))

(describe "terminal-suite/key-encoder-kitty"

  (it "keeps the kitty key codes whatever the keypad settings and modes say"
    (dolist (setting '(nil t))
      (expect (null (replay-failures
                     "keypad"
                     '(("keypad" "=" "[=1u" ((:kp1) 27 "[57424u") ((:kp1 :num-lock) "1")
                        ((:kp-enter) 27 "[57414u")))
                     :num-lock-keypad setting)))))

  (it "sends no associated text for a release, a chord or a control character"
    (let ((s (make-screen 80 24)))
      (feed s (esc "[=26u"))
      (expect (equal (expected-octets '(27 "[97;2;65u")) (key-octets s #\a '(:shift))))
      (expect (equal (expected-octets '(27 "[97;1:2;97u")) (key-octets s #\a '() :repeat)))
      (expect (equal (expected-octets '(27 "[97;1:3u")) (key-octets s #\a '() :release)))
      (expect (equal (expected-octets '(27 "[97;5u")) (key-octets s #\a '(:control))))
      (expect (equal (expected-octets '(27 "[13u"))
                     (coerce (nerimux/terminal:encode-key-event s :return :text (string #\Return)) 'list))))))
