;;;; Key chords, and what the window does with the ones it keeps for itself.
(in-package #:lispterm)

;;; A chord is (KEY . MODIFIERS). KEY is what LTD:KEY-EVENT calls it, never an upper
;;; case letter, and MODIFIERS are in the order of *CHORD-MODIFIERS*.

(defparameter *chord-modifiers*
  '((#\C . :control) (#\M . :alt) (#\A . :alt) (#\S . :shift) (#\s . :super) (#\H . :hyper))
  "The letters that name modifiers in a chord. A modifier is written with its first.")

(defparameter *key-names*
  (append '(("Space" . #\Space) ("PageUp" . :prior) ("PageDown" . :next)
            ("Enter" . :return) ("Esc" . :escape))
          (loop for key in (remove-duplicates
                            (loop for key being the hash-values of ltd::*keysym-keys*
                                  collect key))
                unless (ltd:key-modifier key)
                  collect (cons (string-capitalize key) key))))

(defun make-chord (key modifiers)
  (let ((upper-p (and (characterp key) (upper-case-p key))))
    (cons (if upper-p (char-downcase key) key)
          (loop for modifier in (remove-duplicates (mapcar #'cdr *chord-modifiers*))
                when (or (member modifier modifiers) (and upper-p (eq modifier :shift)))
                  collect modifier))))

(defun parse-chord (text)
  "Read a chord such as \"C-S-c\", \"M-F4\" or \"S-Prior\"."
  (let ((modifiers '()) (start 0))
    (loop for modifier = (and (< (+ start 2) (length text))
                              (char= #\- (char text (1+ start)))
                              (cdr (assoc (char text start) *chord-modifiers*)))
          while modifier
          do (push modifier modifiers) (incf start 2))
    (let* ((name (subseq text start))
           (key (if (and (= 1 (length name)) (ltd::text-code-p (char-code (char name 0))))
                    (char name 0)
                    (cdr (assoc name *key-names* :test #'string-equal)))))
      (unless key (error "Unknown key ~S in the key chord ~S" name text))
      (make-chord key modifiers))))

(defun chord-text (chord)
  "What PARSE-CHORD reads as CHORD."
  (destructuring-bind (key . modifiers) chord
    (format nil "~{~C-~}~A"
            (loop for modifier in modifiers collect (car (rassoc modifier *chord-modifiers*)))
            (cond ((eql key #\Space) "Space")
                  ((characterp key) key)
                  (t (string-capitalize key))))))

(defun event-chords (event)
  "The chords a key event can be meant as, the likeliest first: by the key's own
character, by the one it has in the first layout, and by the one Shift gives it."
  (let* ((modifiers (substitute :alt :meta (ltd:key-event-modifiers event)))
         (base-key (ltd:key-event-base-key event))
         (shifted-key (ltd:key-event-shifted-key event)))
    (append (list (make-chord (ltd:key-event-key event) modifiers))
            (when base-key (list (make-chord base-key modifiers)))
            (when (and shifted-key (member :shift modifiers))
              (list (make-chord shifted-key (remove :shift modifiers)))))))

;;; A command is (REPEATS-P FUNCTION . ARGUMENTS), called with the session first.
;;; REPEATS-P says whether it runs again while the key is held down.

(defparameter *key-actions*
  '((:copy "Copy the highlighted text to the clipboard."
     nil session-copy)
    (:paste "Paste the clipboard."
     nil session-paste-selection :clipboard)
    (:paste-primary "Paste the primary selection."
     nil session-paste-selection :primary)
    (:selection-mode "Start selecting with the keyboard, or stop."
     nil session-toggle-selection-mode)
    (:search "Find text in the scrollback, or go to the next match."
     t session-search)
    (:font-size-up "Draw the text larger."
     t session-change-font-size :up)
    (:font-size-down "Draw the text smaller."
     t session-change-font-size :down)
    (:font-size-reset "Draw the text in the size the window opened with."
     nil session-change-font-size :reset)
    (:reload-configuration "Read custom.lisp and init.lisp again."
     nil session-request-reload)
    (:scroll-line-up "Scroll back by a line."
     t session-scroll :line 1)
    (:scroll-line-down "Scroll forward by a line."
     t session-scroll :line -1)
    (:scroll-half-page-up "Scroll back by half a window."
     t session-scroll :half-page 1)
    (:scroll-half-page-down "Scroll forward by half a window."
     t session-scroll :half-page -1)
    (:scroll-page-up "Scroll back by a window."
     t session-scroll :page 1)
    (:scroll-page-down "Scroll forward by a window."
     t session-scroll :page -1)
    (:scroll-to-top "Scroll to the oldest line kept."
     nil session-scroll :all 1)
    (:scroll-to-bottom "Scroll to the newest line."
     nil session-scroll :all -1)
    (:previous-prompt "Scroll back to the prompt before the first line shown."
     t session-scroll-to-prompt 1)
    (:next-prompt "Scroll forward to the next prompt, or to the bottom."
     t session-scroll-to-prompt -1)
    (:select-last-output "Select what the last command wrote."
     nil session-select-last-output)
    (:open-link "Open the link under the pointer, or at the cursor of selection mode."
     nil session-open-link)
    (:new-window "Open another window in the shell's directory."
     nil session-open-window))
  "What keys can be bound to: (NAME DOCUMENTATION . COMMAND).")

(defun action-command (action) (cddr (assoc action *key-actions*)))
(defun scroll-action-p (action) (eq 'session-scroll (second (action-command action))))

(defun chord-table (&rest chords-and-values)
  (loop for (chord value) on chords-and-values by #'cddr
        collect (cons (parse-chord chord) value)))

(defparameter *default-key-bindings*
  (chord-table "S-Prior" :scroll-half-page-up "S-Next" :scroll-half-page-down
               "S-Insert" :paste-primary
               "C-S-c" :copy "C-S-v" :paste
               "C-S-Space" :selection-mode "C-S-f" :search
               "C-S-z" :previous-prompt "C-S-x" :next-prompt
               "C-S-n" :new-window
               "C-+" :font-size-up "C-=" :font-size-up "C-Kp-Add" :font-size-up
               "C--" :font-size-down "C-Kp-Minus" :font-size-down
               "C-0" :font-size-reset
               "C-S-F5" :reload-configuration))

(defvar *key-bindings* '()
  "The user's bindings, from chord to action, which hide the default ones. NIL as
an action gives the chord to the application.")

(defun bind-key (chord action)
  "Have the window run ACTION, one of *KEY-ACTIONS*, when CHORD is pressed, or send
CHORD to the application when ACTION is NIL. CHORD is text: the modifiers C- (Control),
S- (Shift), M- (Alt), s- (Super) and H- (Hyper) before a character or a key name,
as in \"C-S-c\", \"M-Up\" or \"S-PageUp\"."
  (unless (or (null action) (action-command action))
    (error "Unknown key action ~S; the actions are ~{~S~^, ~}" action
           (mapcar #'first *key-actions*)))
  (let ((chord (parse-chord chord)))
    (setf *key-bindings* (acons chord action
                                (remove chord *key-bindings* :key #'car :test #'equal))))
  action)

(defun key-bindings ()
  "The bindings in force, as a list of (CHORD ACTION)."
  (loop for (chord . action) in (remove-duplicates (append *key-bindings* *default-key-bindings*)
                                                   :key #'car :test #'equal :from-end t)
        when action collect (list (chord-text chord) action)))

(defun default-binding-allowed-p (action scrollback-keys-p default-keys)
  (and (ecase default-keys
         (:all t)
         (:paste-only (eq action :paste-primary))
         (:none nil))
       (or scrollback-keys-p (not (scroll-action-p action)))))

(defun key-action (event scrollback-keys-p &optional (default-keys :all))
  "The action EVENT is bound to, or NIL. DEFAULT-KEYS says which of the default
bindings count, and those that scroll count only with SCROLLBACK-KEYS-P. The
user's own bindings always count, and hide the default ones however the key is
written: one for \"C-+\" also hides that of \"C-S-=\" where Shift with = gives +."
  (let* ((chords (event-chords event))
         (own (loop for chord in chords
                    thereis (assoc chord *key-bindings* :test #'equal))))
    (if own
        (cdr own)
        (loop for chord in chords
              for default = (cdr (assoc chord *default-key-bindings* :test #'equal))
              when (and default (default-binding-allowed-p default scrollback-keys-p default-keys))
                return default))))

(defparameter *selection-mode-keys*
  (flet ((move (motion) (list t 'session-move-keyboard-cursor motion))
         (toggle (unit) (list nil 'session-toggle-keyboard-selection unit)))
    (chord-table "h" (move :left) "Left" (move :left)
                 "l" (move :right) "Right" (move :right)
                 "k" (move :up) "Up" (move :up)
                 "j" (move :down) "Down" (move :down)
                 "C-b" (move :page-up) "Prior" (move :page-up)
                 "C-f" (move :page-down) "Next" (move :page-down)
                 "0" (move :line-start) "Home" (move :line-start)
                 "$" (move :line-end) "End" (move :line-end)
                 "g" (move :top) "S-g" (move :bottom)
                 "v" (toggle :character) "Space" (toggle :character)
                 "/" '(nil session-search)
                 "n" '(t session-repeat-search :older) "S-n" '(t session-repeat-search :newer)
                 "S-v" (toggle :line) "C-v" (toggle :block)
                 "y" '(nil session-copy-and-leave) "Return" '(nil session-copy-and-leave)
                 "q" '(nil session-leave-selection-mode)
                 "Escape" '(nil session-leave-selection-mode)))
  "The commands of the keys that mean something only while selecting with the keyboard.")

(defun selection-mode-command (event)
  (loop for chord in (event-chords event)
        thereis (cdr (assoc chord *selection-mode-keys* :test #'equal))))
