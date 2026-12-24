;;;; Real X11 keyboard input on a private Xvfb. Keys are pressed with XTEST by
;;;; key code, in the order ttest presses them, under the keymaps ttest installs.
;;;; Checks the events the native window delivers and the bytes the application gets.
(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(defpackage #:lispterm.x11-keyboard.gate
  (:use #:cl) (:local-nicknames (#:x11 #:lispterm.display.x11)))
(in-package #:lispterm.x11-keyboard.gate)

(defparameter *fixtures*
  (merge-pathnames "fixtures/xkb/" (uiop:pathname-directory-pathname *load-truename*)))
(defvar *display-name*)
(defvar *display*)
(defvar *session*)
(defvar *window*)
(defvar *injector*)
(defvar *keyboard* nil "The server's keymap as the injector reads it.")
(defvar *checks* 0)
(defvar *failures* 0)

(defun check (label expected actual)
  (incf *checks*)
  (let ((ok (equalp expected actual)) (*print-pretty* nil))
    (unless ok (incf *failures*))
    (format t "~&(~:[:FAIL~;:ok~] ~S~@[ :expected ~S~]~:[~; :actual ~S~])~%"
            ok label (unless ok expected) (not ok) actual)))

(defun free-display-name ()
  (loop for n from 100 below 200
        unless (or (probe-file (format nil "/tmp/.X11-unix/X~D" n))
                   (probe-file (format nil "/tmp/.X~D-lock" n)))
          return (format nil ":~D" n)
        finally (error "No free test display")))

;;; Injection

(defun open-injector ()
  (setf *injector* (or (xclhb:x-connect nil *display-name*) (error "Injector rejected")))
  (xclhb:set-default-error-handler *injector* (lambda (condition) (error "X error ~S" condition)))
  (x11::start-xkb *injector*)
  (xclhb:init-extension *injector* "XTEST"))

(defun synchronize ()
  (xclhb:get-input-focus-sync *injector*))

(defun fake-key (code down-p)
  (write-sequence (coerce (append (list (xclhb:extension-major-opcode *injector* "XTEST") 2)
                                  (x11::card16-octets 9)
                                  (list (if down-p 2 3) code)
                                  (make-list 30 :initial-element 0))
                          '(vector (unsigned-byte 8)))
                  (xclhb:client-stream *injector*))
  (setf (xclhb:client-request-sequence-number *injector*)
        (ldb (byte 16 0) (1+ (xclhb:client-request-sequence-number *injector*))))
  (synchronize))

(defun lock-group (group)
  (x11::xkb-request *injector* 5
    (append (x11::card16-octets #x100) (list 0 0 1 group 0 0 0 0) (x11::card16-octets 0)))
  (synchronize))

(defun install-keymap (name &key (group 0))
  (uiop:run-program (list (or (uiop:getenv "XKBCOMP") "xkbcomp") "-w" "0"
                          (format nil "-I~A" (string-right-trim "/" (namestring *fixtures*)))
                          (namestring (merge-pathnames (format nil "keymap/~A.xkb" name) *fixtures*))
                          *display-name*)
                    :output t :error-output :output)
  (lock-group group)
  (setf *keyboard* (x11::read-keyboard *injector*))
  (format t "~&(:keymap ~S :group ~D :modifiers ~S)~%" name group (x11::keyboard-modifiers *keyboard*))
  (settle))

(defun key-code (keysym)
  (or (loop for code from 8 to 255
            when (= keysym (x11::key-keysym *keyboard* code 0 0)) return code)
      (error "No key gives keysym ~X" keysym)))

(defparameter *keys*
  '(:shift #xffe1 :control #xffe3 :alt #xffe9 :super #xffeb :hyper #xffee :meta #xffe8
    :caps-lock #xffe5 :num-lock #xff7f))

(defun code-of (key)
  (key-code (etypecase key
              (character (char-code key))
              (integer key)
              (keyword (getf *keys* key)))))

(defun serve-selections ()
  "Carry out what the session asked of the window, as its owner thread does."
  (loop for (operation selection argument)
          in (lispterm.engine:take-selection-requests (lispterm::session-screen *session*))
        when (eq operation :read)
          do (ltd:request-selection *display* selection argument)))

(defun settle (&key (silence 0))
  "Take what the server sent up to now, and then until SILENCE seconds without more."
  (let ((client (x11::x-state-client (ltd:display-backend-state *display*))))
    (synchronize)
    (dotimes (trip 2) (xclhb:get-input-focus-sync client)))
  (loop for events = (ltd:poll-events *display* :timeout silence)
        while events
        append (loop for event in events
                     when (ltd:key-event-p event)
                       do (lispterm::session-event *session* event)
                          (serve-selections)
                       and collect event
                     when (ltd:paste-event-p event) collect event)))

(defun tap (key &key modifiers locks (hold 0) (silence 0))
  "Press KEY as ttest does: lock taps, modifiers down, the key, and back again."
  (flet ((lock (key) (fake-key (code-of key) t) (fake-key (code-of key) nil)))
    (mapc #'lock locks)
    (dolist (modifier modifiers) (fake-key (code-of modifier) t))
    (fake-key (code-of key) t)
    (sleep hold)
    (fake-key (code-of key) nil)
    (dolist (modifier (reverse modifiers)) (fake-key (code-of modifier) nil))
    (mapc #'lock (reverse locks)))
  (settle :silence silence))

(defun take-input ()
  (prog1 (apply #'concatenate 'list (lispterm::session-input-head *session*))
    (setf (lispterm::session-input-head *session*) nil
          (lispterm::session-input-tail *session*) nil
          (lispterm::session-input-pending *session*) 0)))

(defun describe-event (event)
  (if (ltd:paste-event-p event) (list :paste (ltd:paste-event-text event))
      (list (ltd:key-event-key event) (ltd:key-event-action event) (ltd:key-event-modifiers event)
            (ltd:key-event-text event) (ltd:key-event-shifted-key event)
            (ltd:key-event-base-key event))))

(defun events-of (key &rest options)
  (prog1 (mapcar #'describe-event (apply #'tap key options)) (take-input)))

(defun main-event (key &rest options)
  "What the press of KEY itself delivers when it is held with other keys."
  (let ((events (apply #'events-of key options))
        (before (+ (* 2 (length (getf options :locks))) (length (getf options :modifiers)))))
    (nth before events)))

(defun feed (text)
  (lispterm.engine:feed (lispterm::session-screen *session*) (lispterm::utf8 text)))

(defun check-bytes (label expected key &rest options)
  (take-input)
  (apply #'tap key options)
  (check label (coerce (lispterm::utf8 expected) 'list) (take-input)))

(defun esc (text) (format nil "~C~A" #\Esc text))

;;; Checks

(defun check-key (label keysym expected &rest options)
  (check label expected (first (apply #'main-event keysym options))))

(defun identity-checks ()
  (check :letter '((#\a :press nil "a" #\A nil) (#\a :release nil nil #\A nil)) (events-of #\a))
  (check :shift-letter
         '((:shift-left :press (:shift) nil nil nil) (#\a :press (:shift) "A" #\A nil)
           (#\a :release (:shift) nil #\A nil) (:shift-left :release nil nil nil nil))
         (events-of #\a :modifiers '(:shift)))
  (check :caps-letter
         '((:caps-lock :press (:caps-lock) nil nil nil) (:caps-lock :release (:caps-lock) nil nil nil)
           (#\a :press (:caps-lock) "A" #\A nil) (#\a :release (:caps-lock) nil #\A nil)
           (:caps-lock :press nil nil nil nil) (:caps-lock :release nil nil nil nil))
         (events-of #\a :locks '(:caps-lock)))
  (check :shift-caps-letter '(#\a :press (:shift :caps-lock) "a" #\A nil)
         (main-event #\a :modifiers '(:shift) :locks '(:caps-lock)))
  (check :caps-digit '(#\1 :press (:caps-lock) "1" #\! nil) (main-event #\1 :locks '(:caps-lock)))
  (check :chord '(#\i :press (:shift :control :alt :super) "I" #\I nil)
         (main-event #\i :modifiers '(:control :alt :shift :super)))
  (check :space '(#\Space :press nil " " nil nil) (main-event #\Space))
  (loop for (keysym key) in '((#xff1b :escape) (#xff0d :return) (#xff09 :tab) (#xff08 :backspace)
                              (#xff63 :insert) (#xffff :delete) (#xff50 :home) (#xff57 :end)
                              (#xff55 :prior) (#xff56 :next) (#xff52 :up) (#xff54 :down)
                              (#xff51 :left) (#xff53 :right) (#xffbe :f1) (#xffc9 :f12)
                              (#xff67 :menu) (#xff61 :print) (#xff13 :pause) (#xff14 :scroll-lock))
        do (check key (list (list key :press nil nil nil nil) (list key :release nil nil nil nil))
                  (events-of keysym)))
  (check :shift-tab '(:tab :press (:shift) nil nil nil) (main-event #xff09 :modifiers '(:shift)))
  (loop for (keysym key modifier) in '((#xffe1 :shift-left :shift) (#xffe2 :shift-right :shift)
                                       (#xffe3 :control-left :control) (#xffe4 :control-right :control)
                                       (#xffe9 :alt-left :alt) (#xffeb :super-left :super)
                                       (#xffec :super-right :super))
        do (check key (list (list key :press (list modifier) nil nil nil)
                            (list key :release nil nil nil nil))
                  (events-of keysym)))
  (loop for (keysym key) in '((#x1008ff14 :media-play) (#x1008ff15 :media-stop)
                              (#x1008ff16 :media-track-previous) (#x1008ff17 :media-track-next)
                              (#x1008ff1c :media-record) (#x1008ff31 :media-pause)
                              (#x1008ff3e :media-rewind) (#x1008ff97 :media-fast-forward)
                              (#x1008ff11 :lower-volume) (#x1008ff12 :mute-volume)
                              (#x1008ff13 :raise-volume))
        do (check-key key keysym key)))

(defun keypad-checks ()
  (loop for keysym in '(#xff9e #xff9c #xff99 #xff9b #xff96 #xff9d #xff98 #xff95 #xff97 #xff9a #xff9f)
        for off in '(:kp-insert :kp-end :kp-down :kp-next :kp-left :kp-begin :kp-right :kp-home
                     :kp-up :kp-prior :kp-delete)
        for on in '(:kp0 :kp1 :kp2 :kp3 :kp4 :kp5 :kp6 :kp7 :kp8 :kp9 :kp-period)
        for text in '("0" "1" "2" "3" "4" "5" "6" "7" "8" "9" ".")
        do (check off (list off :press nil nil nil nil) (main-event keysym))
           (check on (list on :press '(:num-lock) text nil nil)
                  (main-event keysym :locks '(:num-lock))))
  (loop for (keysym key text) in '((#xffaf :kp-divide "/") (#xffaa :kp-multiply "*")
                                   (#xffad :kp-minus "-") (#xffab :kp-add "+")
                                   (#xffbd :kp-equal "=") (#xff8d :kp-enter nil))
        do (check key (list key :press nil text nil nil) (main-event keysym))))

(defun hyper-meta-checks ()
  (check :hyper-letter '(#\a :press (:hyper) "a" #\A nil) (main-event #\a :modifiers '(:hyper)))
  (check :meta-letter '(#\a :press (:meta) "a" #\A nil) (main-event #\a :modifiers '(:meta)))
  (check :six-modifiers '(#\a :press (:shift :control :alt :super :hyper :meta) "A" #\A nil)
         (main-event #\a :modifiers '(:shift :control :alt :super :hyper :meta)))
  (check :hyper-right '((:hyper-right :press (:hyper) nil nil nil) (:hyper-right :release nil nil nil nil))
         (events-of :hyper))
  (check :meta-right '((:meta-right :press (:meta) nil nil nil) (:meta-right :release nil nil nil nil))
         (events-of :meta)))

(defun extended-key-checks ()
  (loop for number from 13 to 35
        for key = (intern (format nil "F~D" number) :keyword)
        do (check-key key (+ #xffbe (1- number)) key))
  (check-key :kp-separator #xffac :kp-comma)
  (check-key :media-play-pause #x100810a4 :media-play-pause)
  (check :hyper-left '(:hyper-left :press (:hyper) nil nil nil) (main-event #xffed))
  (check :meta-left '(:meta-left :press (:meta) nil nil nil) (main-event #xffe7)))

(defun second-group-checks ()
  (check :second-group-letter '((#\z :press nil "z" #\Z #\y) (#\z :release nil nil #\Z #\y))
         (events-of #\y))
  (check :second-group-control '(#\z :press (:control) "z" #\Z #\y)
         (main-event #\y :modifiers '(:control)))
  (check :second-group-non-ascii
         (list (code-char #xfc) :press nil (string (code-char #xfc)) (code-char #xdc) #\[)
         (main-event #\[))
  (check :second-group-caps (list (code-char #xfc) :press '(:caps-lock) (string (code-char #xdc))
                                  (code-char #xdc) #\[)
         (main-event #\[ :locks '(:caps-lock)))
  (check :second-group-level3 '((:iso-level3-shift :press nil nil nil nil))
         (progn (fake-key (code-of #xffea) t) (prog1 (mapcar #'describe-event (settle)) (take-input))))
  (check :second-group-at-sign '((#\q :press nil "@" #\Q nil) (#\q :release nil nil #\Q nil))
         (events-of #\q))
  (fake-key (code-of #xffea) nil)
  (settle)
  (take-input)
  (check-bytes :second-group-bytes "z" #\y))

(defun repeat-checks ()
  (let* ((events (events-of #\a :hold 1.2)) (actions (mapcar #'second events)))
    (check :held-key-actions (append '(:press)
                                     (make-list (max 1 (- (length actions) 2)) :initial-element :repeat)
                                     '(:release))
           actions)
    (check :held-key-identity '(#\a) (remove-duplicates (mapcar #'first events)))))

(defun held-modifier-checks ()
  "Releasing one of two Shift keys leaves Shift on; a release after the focus moved is not ours."
  (flet ((step-keys (&rest steps)
           (loop for (keysym down-p) in steps do (fake-key (key-code keysym) down-p))
           (prog1 (mapcar (lambda (event) (subseq (describe-event event) 0 3)) (settle)) (take-input))))
    (check :two-shifts '((:shift-left :press (:shift)) (:shift-right :press (:shift))
                         (:shift-left :release (:shift)) (:shift-right :release nil))
           (step-keys '(#xffe1 t) '(#xffe2 t) '(#xffe1 nil) '(#xffe2 nil)))
    (check :down-before-focus-lost '((#\a :press nil)) (step-keys '(97 t)))
    (xclhb:set-input-focus *injector* 0 1 0)
    (synchronize)
    (settle)
    (xclhb:set-input-focus *injector* 0 *window* 0)
    (synchronize)
    (settle)
    (check :up-after-focus-regained nil
           (remove :repeat (remove :press (step-keys '(97 nil)) :key #'second) :key #'second))))

(defun paste-checks ()
  (ltd:set-selection *display* :primary "pasted")
  (settle :silence 0.2)
  (flet ((pastes (&rest options)
           (let ((events (apply #'tap #xff63 :modifiers '(:shift) :silence 0.2 options)))
             (list (loop for event in events
                         when (ltd:paste-event-p event) collect (ltd:paste-event-text event))
                   (take-input)))))
    (check :shift-insert-pastes-once '(("pasted") ()) (pastes :hold 1.2))
    (check :shift-insert-with-locks '(("pasted") ()) (pastes :locks '(:num-lock)))
    (let ((lispterm::*key-bindings* '()))
      (common-term:bind-key "S-Insert" nil)
      (check :unbound-shift-insert (list '() (map 'list #'char-code (esc "[2;2~"))) (pastes)))))

(defmacro with-chords-for-application (&body body)
  "Run BODY with the chords unbound that the window keeps and ttest types."
  `(let ((lispterm::*key-bindings* '()))
     (dolist (chord '("C-S-c" "C-S-v" "C-S-Space" "C-S-F5" "C-S-f" "C-S-z" "C-S-x" "C-S-n"
                      "C-=" "C-+" "C-Kp-Add" "C--" "C-Kp-Minus" "C-0"))
       (common-term:bind-key chord nil))
     ,@body))

(defun legacy-byte-checks ()
  (check-bytes :a "a" #\a)
  (check-bytes :shift-a "A" #\a :modifiers '(:shift))
  (check-bytes :caps-a "A" #\a :locks '(:caps-lock))
  (check-bytes :shift-caps-a "a" #\a :modifiers '(:shift) :locks '(:caps-lock))
  (check-bytes :shift-1 "!" #\1 :modifiers '(:shift))
  (check-bytes :control-c (string (code-char 3)) #\c :modifiers '(:control))
  (check-bytes :alt-x (esc "x") #\x :modifiers '(:alt))
  (check-bytes :up (esc "[A") #xff52)
  (check-bytes :control-right (esc "[1;5C") #xff53 :modifiers '(:control))
  (check-bytes :shift-tab (esc "[Z") #xff09 :modifiers '(:shift))
  (check-bytes :return (string #\Return) #xff0d)
  (check-bytes :f5 (esc "[15~") #xffc2)
  (check-bytes :modifier-alone "" :shift)
  (check-bytes :kp-1 "1" #xff9c)
  (check-bytes :kp-enter (string #\Return) #xff8d)
  (check-bytes :kp-enter-num-lock (string #\Return) #xff8d :locks '(:num-lock))
  (check-bytes :kp-1-num-lock "1" #xff9c :locks '(:num-lock))
  (feed (esc "="))
  (check-bytes :application-kp-1 (esc "Oq") #xff9c)
  (check-bytes :application-kp-enter (esc "OM") #xff8d)
  (feed (esc ">")))

(defun application-bytes (setup keysym &rest options)
  (feed (esc "[=0u"))
  (feed (esc "[?1l"))
  (dolist (sequence setup) (feed (esc sequence)))
  (take-input)
  (apply #'tap keysym options)
  (take-input))

(defun accepted-p (bytes events)
  "Whether BYTES is one of the alternatives for each of EVENTS in turn."
  (if (null events) (null bytes)
      (loop for alternative in (first events)
            thereis (and (eql (length alternative) (or (mismatch alternative bytes) (length bytes)))
                         (accepted-p (nthcdr (length alternative) bytes) (rest events))))))

(defun keypad-setting-gesture-p (setup keysym)
  "Whether only the num-lock-keypad setting gives what kitty sends: a navigation
key of the keypad with no kitty flags in force."
  (and (<= #xff95 keysym #xff9f) (string= "[=0u" (first (last setup)))))

(defun scrollback-keys-gesture-p (keysym modifiers)
  "Whether the window scrolls instead, unless the scrollback-keys setting is off."
  (and (member keysym '(#xff55 #xff56)) (equal modifiers '(:shift))))

(defun expected-events (events setup keysym modifiers)
  "EVENTS, except where this terminal means to differ from kitty."
  (flet ((legacy-key-p (key &rest held)
           (and (= keysym key) (equal modifiers held) (string= "[=0u" (first (last setup))))))
    (cond ((legacy-key-p #xff63 :shift) nil) ; the window pastes
          ;; The terminfo entry gives modified F3 as CSI 1 ; m R, and ttest then has no
          ;; reference for Control+Alt, which no capability names.
          ((legacy-key-p #xffc0 :control :alt) '(((27 91 49 59 55 82))))
          (t events))))

(defun kitty-gesture-checks ()
  "Every key tap of ttest's kitty-keyboard-protocol tests."
  (let ((keymap nil) (exact 0) (count 0) (with-setting 0) (scrolling 0)
        (keypad-session (lispterm::make-session
                         nil 24 80 (lispterm.engine:make-profile :default :num-lock-keypad t)))
        (scrollback-session (lispterm::make-session
                             nil 24 80 (lispterm.engine:make-profile :default :scrollback-keys nil))))
    (with-open-file (in (merge-pathnames "../kitty-keyboard-gestures.sexp" *fixtures*))
      (loop for gesture = (read in nil) while gesture
            do (destructuring-bind (fixture setup keysym modifiers locks events name) gesture
                 (unless (eq keymap fixture)
                   (setf keymap fixture)
                   (install-keymap (string-downcase fixture) :group (if (eq fixture :second-group) 1 0)))
                 (let* ((setting-p (keypad-setting-gesture-p setup keysym))
                        (scroll-p (scrollback-keys-gesture-p keysym modifiers))
                        (bytes (let ((*session* (cond (setting-p keypad-session)
                                                      (scroll-p scrollback-session)
                                                      (t *session*))))
                                 (application-bytes setup keysym :modifiers modifiers :locks locks)))
                        (events (expected-events events setup keysym modifiers)))
                   (incf count)
                   (when setting-p (incf with-setting))
                   (when scroll-p
                     (incf scrolling)
                     (check (list name :window-scrolls) nil
                            (application-bytes setup keysym :modifiers modifiers :locks locks)))
                   (if (accepted-p bytes events) (incf *checks*)
                       (check (list name setup modifiers locks) (mapcar #'first events) bytes))
                   (when (equal bytes (mapcan (lambda (event) (copy-list (first event))) events))
                     (incf exact))))))
    (format t "~&(:kitty-gestures ~D :as-kitty-itself ~D :with-num-lock-keypad ~D :without-scrollback-keys ~D)~%"
            count exact with-setting scrolling)
    (check :kitty-gestures-present t (plusp count))))

(defun modify-other-keys-checks ()
  (flet ((bytes= (label expected setup keysym &rest options)
           (check label (coerce (lispterm::utf8 expected) 'list)
                  (apply #'application-bytes setup keysym options))))
    (bytes= :level-1-control-1 (esc "[27;5;49~") '("[>4;0f" "[>4;1m") #\1 :modifiers '(:control))
    (bytes= :level-1-control-space (string (code-char 0)) '("[>4;0f" "[>4;1m") #\Space :modifiers '(:control))
    (bytes= :level-2-control-space (esc "[27;5;32~") '("[>4;0f" "[>4;2m") #\Space :modifiers '(:control))
    (bytes= :format-1-control-1 (esc "[49;5u") '("[>4;1f" "[>4;1m") #\1 :modifiers '(:control))
    (feed (esc "[>4m"))
    (feed (esc "[>4f"))))

(defun repeat-report-checks ()
  "Holding Escape sends presses alone, or repeats and a release with event types on."
  (let* ((bytes (application-bytes '("[=3u") #xff1b :hold 1.2))
         (string (map 'string #'code-char bytes))
         (repeat (esc "[27;1:2u"))
         (count (loop for start = (search repeat string) then (search repeat string :start2 (1+ start))
                      while start count t)))
    (check :escape-repeats t (plusp count))
    (check :escape-hold (format nil "~A~V@{~A~:*~}~*~A" (esc "[27u") count repeat (esc "[27;1:3u"))
           string)))

(defun run ()
  (install-keymap "us")
  (identity-checks)
  (keypad-checks)
  (repeat-checks)
  (held-modifier-checks)
  (paste-checks)
  (legacy-byte-checks)
  (install-keymap "hyper-meta")
  (hyper-meta-checks)
  (install-keymap "extended-keys")
  (extended-key-checks)
  (install-keymap "second-group" :group 1)
  (second-group-checks)
  (check :dead-key nil (events-of #\`))
  (check :dead-key-composes "â" (fourth (main-event #\a)))
  (check :and-is-over "a" (fourth (main-event #\a)))
  (events-of #\`)
  (check-bytes :composed-bytes "â" #\a)
  (install-keymap "us")
  (with-chords-for-application
    (modify-other-keys-checks)
    (repeat-report-checks)
    (kitty-gesture-checks))
  (install-keymap "us")
  (feed (esc "[=0u"))
  (check :keymap-restored '(#\y :press nil "y" #\Y nil) (main-event #\y)))

(let* ((*display-name* (free-display-name)) (*display* nil) (*injector* nil)
       (server (uiop:launch-program (list "Xvfb" *display-name* "-screen" "0" "1024x768x24"
                                          "-nolisten" "tcp"))))
  (unwind-protect
       (progn
         (loop repeat 250
               until (probe-file (format nil "/tmp/.X11-unix/X~A" (subseq *display-name* 1)))
               do (sleep .02))
         (setf *display* (ltd:open-display :backend :x11 :renderer :cpu
                                           :display-name *display-name* :columns 80 :rows 24)
               *window* (getf (ltd:display-metrics *display*) :window-id))
         (let ((*session* (lispterm::make-session nil 24 80)))
           (open-injector)
           (xclhb:set-input-focus *injector* 0 *window* 0)
           (synchronize)
           (settle)
           (run)))
    (when *injector* (close (xclhb:client-stream *injector*) :abort t))
    (when *display* (ltd:close-display *display*))
    (uiop:terminate-process server)
    (uiop:wait-process server))
  (format t "~&X11 KEYBOARD GATE ~:[FAIL ~D of ~D~;PASS ~*~D~]~%" (zerop *failures*) *failures* *checks*)
  (unless (zerop *failures*) (uiop:quit 1)))
