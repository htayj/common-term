(in-package #:nerimux/terminal/actions)

;;; The mode registry.  Every ANSI mode (CSI Pn h / l) and DEC private mode
;;; (CSI ? Pn h / l) the engine recognises has exactly one entry here, made by
;;; DEFINE-TERMINAL-MODE or DEFINE-FIXED-TERMINAL-MODE.  SM, RM and DECRQM all
;;; read the entry, so a mode that can be set can always be reported, and a
;;; number with no entry is ignored by SM and RM and answers 0 to DECRQM.

(defstruct (terminal-mode (:constructor %make-terminal-mode))
  (name nil :type symbol :read-only t)
  (space :dec :type (member :ansi :dec) :read-only t)
  (number 0 :type (integer 0) :read-only t)
  (documentation "" :type string :read-only t)
  (level nil :type (or null (integer 1 5)) :read-only t)
  (setting nil :type symbol :read-only t)
  (fixed nil :type (member nil :permanently-set :permanently-reset) :read-only t)
  (reader nil :type (or null function) :read-only t)
  (setter nil :type (or null function) :read-only t)
  (resetter nil :type (or null function) :read-only t)
  (set-ends-parameters nil :type boolean :read-only t)
  (reset-ends-parameters nil :type boolean :read-only t))

(defvar *ansi-modes* (make-hash-table :test 'eql))
(defvar *dec-private-modes* (make-hash-table :test 'eql))

(defun %mode-table (space)
  (ecase space
    (:ansi *ansi-modes*)
    (:dec *dec-private-modes*)))

(defun register-terminal-mode (mode)
  "Enter MODE in the registry, replacing any entry with its space and number."
  (setf (gethash (terminal-mode-number mode) (%mode-table (terminal-mode-space mode)))
        mode))

(defun find-terminal-mode (space number)
  "The registry entry for mode NUMBER in SPACE (:ansi or :dec), or NIL."
  (values (gethash number (%mode-table space))))

(defun list-terminal-modes (&optional space)
  "Registered modes ordered by number: those of SPACE, or ANSI then DEC private."
  (flet ((modes (space)
           (sort (loop for mode being the hash-values of (%mode-table space) collect mode)
                 #'< :key #'terminal-mode-number)))
    (if space
        (modes space)
        (append (modes :ansi) (modes :dec)))))

(defmacro define-terminal-mode (name (space number) documentation
                                &key (flag nil flag-p) (state nil state-p) set reset level
                                     setting set-ends-parameters reset-ends-parameters)
  "Register a mode the application can set and reset.

   NAME is the mode's mnemonic, SPACE is :ansi or :dec, NUMBER its parameter.
   Give either
     :flag ACCESSOR   a boolean SCREEN accessor that is the whole mode: SM
                      stores T, RM stores NIL and DECRQM reports it; or
     :state FORM      evaluated with SCREEN bound, true when the mode is set,
     :set (FORM...) and :reset (FORM...)
                      what SM and RM do, with SCREEN bound.
   :level N           the mode exists only at operating level N and above;
                      below it SM and RM ignore it and DECRQM answers 0.
                      Leave it out for a mode honoured at every level.
   :setting KEYWORD   the mode exists only while that boolean profile setting
                      is true.
   :set-ends-parameters and :reset-ends-parameters
                      the rest of the parameter list is dropped after this
                      mode is set or reset, for a mode that changes how
                      sequences are read."
  (when (and flag-p (or state-p set reset))
    (error "Mode ~S: give :flag, or :state with :set and :reset, not both" name))
  (unless (or flag-p state-p)
    (error "Mode ~S needs :flag or :state so that DECRQM can report it" name))
  `(register-terminal-mode
    (%make-terminal-mode
     :name ',name :space ,space :number ,number :documentation ,documentation
     :level ,level :setting ,setting
     :set-ends-parameters ,set-ends-parameters
     :reset-ends-parameters ,reset-ends-parameters
     :reader (lambda (screen)
               (declare (ignorable screen))
               ,(if flag-p `(,flag screen) state))
     :setter (lambda (screen)
               (declare (ignorable screen))
               ,@(if flag-p `((setf (,flag screen) t)) set)
               nil)
     :resetter (lambda (screen)
                 (declare (ignorable screen))
                 ,@(if flag-p `((setf (,flag screen) nil)) reset)
                 nil))))

(defmacro define-fixed-terminal-mode (name (space number) state documentation &key level)
  "Register a mode that is recognised but cannot be changed.  STATE is
   :permanently-set or :permanently-reset, which is what DECRQM answers (3 or
   4); SM and RM leave it alone.  :level is as for DEFINE-TERMINAL-MODE."
  `(register-terminal-mode
    (%make-terminal-mode
     :name ',name :space ,space :number ,number :documentation ,documentation
     :level ,level :fixed ,state)))

(defun mode-honoured-p (screen mode)
  "True when MODE exists at SCREEN's current operating level and in its profile."
  (let ((level (terminal-mode-level mode)) (setting (terminal-mode-setting mode)))
    (and (or (null level) (level-at-least-p screen level))
         (or (null setting) (screen-setting screen setting)))))

(defun %honoured-mode (screen space number)
  (let ((mode (and (integerp number) (find-terminal-mode space number))))
    (and mode (mode-honoured-p screen mode) mode)))

(defun mode-report-code (screen space number)
  "The DECRPM value for mode NUMBER in SPACE: 0 not recognised, 1 set, 2 reset,
   3 permanently set, 4 permanently reset."
  (let ((mode (%honoured-mode screen space number)))
    (cond ((null mode) 0)
          ((eq (terminal-mode-fixed mode) :permanently-set) 3)
          ((eq (terminal-mode-fixed mode) :permanently-reset) 4)
          ((funcall (terminal-mode-reader mode) screen) 1)
          (t 2))))

(defun mode-set-p (screen space number)
  "True when mode NUMBER in SPACE is set, changeable or not.  NIL for a mode
   that is reset or not recognised."
  (member (mode-report-code screen space number) '(1 3)))

(defun change-mode (screen space number set-p)
  "Set (SET-P true) or reset one mode as SM or RM would.  Unrecognised and
   fixed modes are left alone.  Returns true when the remaining parameters of
   the sequence must be dropped."
  (let ((mode (%honoured-mode screen space number)))
    (when (and mode (null (terminal-mode-fixed mode)))
      (cond (set-p
             (funcall (terminal-mode-setter mode) screen)
             (terminal-mode-set-ends-parameters mode))
            (t
             (funcall (terminal-mode-resetter mode) screen)
             (terminal-mode-reset-ends-parameters mode))))))

(defun change-modes (screen space parameters set-p)
  "Apply SM or RM to each of PARAMETERS in order."
  (dolist (number parameters)
    (when (change-mode screen space number set-p)
      (return))))

(defun dec-pm-set (screen params)
  "Handle DEC private mode set sequences (?XXXh)."
  (change-modes screen :dec params t))

(defun dec-pm-reset (screen params)
  "Handle DEC private mode reset sequences (?XXXl)."
  (change-modes screen :dec params nil))

(defun set-ansi-mode (screen params)
  "ANSI Set Mode (CSI Ps h)."
  (change-modes screen :ansi params t))

(defun reset-ansi-mode (screen params)
  "ANSI Reset Mode (CSI Ps l)."
  (change-modes screen :ansi params nil))

(defconstant +save-cursor-mode+ 1048)

(defun save-private-modes (screen params)
  "XTSAVE (CSI ? Pm s): remember the value of each DEC private mode named.  For
   mode 1048, whose value is the cursor itself, this saves the cursor."
  (dolist (number params)
    (cond ((eql number +save-cursor-mode+)
           (change-mode screen :dec number t))
          ((member (mode-report-code screen :dec number) '(1 2))
           (setf (screen-saved-modes screen)
                 (acons number (and (mode-set-p screen :dec number) t)
                        (remove number (screen-saved-modes screen) :key #'car)))))))

(defun restore-private-modes (screen params)
  "XTRESTORE (CSI ? Pm r): give each mode named the value XTSAVE remembered.  One
   never saved, or already at that value, is left alone."
  (dolist (number params)
    (let ((saved (assoc number (screen-saved-modes screen))))
      (when (cond ((eql number +save-cursor-mode+)
                   (change-mode screen :dec number nil))
                  ((and saved (not (eq (cdr saved)
                                       (and (mode-set-p screen :dec number) t))))
                   (change-mode screen :dec number (cdr saved))))
        (return)))))
