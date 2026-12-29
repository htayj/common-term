(defpackage #:nerimux/terminal/profile
  (:use #:cl)
  (:documentation
   "DOMAIN layer: the terminal profile.  A TERMINAL-PROFILE is the set of
    configured answers to the questions the standards disagree on: which DEC
    terminal we claim to be, how keys are encoded, how wide text is counted,
    which reports an application may ask for.  It plays the part of xterm's
    resources (decTerminalID, allowWindowOps, modifyOtherKeys and so on).

    The profile holds configuration only.  State an application changes at run
    time (the current DECSCL level, the current C1 transmission) lives on the
    SCREEN and starts from the profile; see nerimux/terminal/types.

    DEFINE-PROFILE-SETTINGS below is the single place a setting is added.
    DEFINE-TERMINAL-PROFILE names a bundle of overrides for --profile.
    DEFINE-LEVEL-GATES records the lowest operating level that honours a
    sequence.")
  (:export
   #:terminal-profile
   #:terminal-profile-p
   #:copy-terminal-profile
   #:make-profile
   #:profile-name
   #:profile-setting
   #:profile-setting-names
   #:profile-setting-type
   #:profile-setting-default
   #:profile-setting-documentation
   #:describe-profile-settings
   #:parse-profile-setting
   #:invalid-profile-setting
   #:terminal-profile-names
   #:terminal-profile-documentation
   #:define-terminal-profile
   #:+minimum-operating-level+
   #:+maximum-operating-level+
   #:terminal-id-level
   #:profile-maximum-level
   #:profile-initial-level
   #:decscl-parameter-level
   #:level-decscl-parameter
   #:define-level-gates
   #:sequence-minimum-level
   #:level-gate-names
   #:profile-terminal-id
   #:profile-operating-level
   #:profile-c1-transmission
   #:profile-keyboard-encoding
   #:profile-modify-other-keys
   #:profile-format-other-keys
   #:profile-kitty-keyboard-flags
   #:profile-backarrow-sends-backspace
   #:profile-num-lock-keypad
   #:profile-legacy-text-chords
   #:profile-width-policy
   #:profile-allow-osc52-read
   #:profile-allow-osc52-write
   #:profile-allow-title-ops
   #:profile-allow-window-ops
   #:profile-disallowed-window-ops
   #:profile-decscusr-default-report
   #:profile-cursor-blink
   #:profile-cursor-shape
   #:profile-cursor-blink-interval
   #:profile-decrqss-valid-flag
   #:profile-advertise-color
   #:profile-soft-reset-autowrap
   #:profile-decscl-reset
   #:profile-guarded-areas
   #:profile-selective-erase-rendition
   #:profile-margin-beyond-page
   #:profile-allow-checksum-report
   #:profile-checksum-extension
   #:profile-checksum-request
   #:profile-british-set-needs-national-mode
   #:profile-national-mode-resets-charsets
   #:profile-norwegian-danish-set
   #:profile-kitty-graphics
   #:profile-allow-graphics-file-transmission
   #:profile-sixel-graphics
   #:profile-sixel-scrolling
   #:profile-sixel-scrolls-right
   #:profile-sixel-color-registers
   #:profile-sixel-color-binding
   #:profile-sixel-aspect-ratio
   #:profile-sixel-maximum-size
   #:profile-inline-images
   #:profile-text-sizing
   #:profile-bold-is-bright
   #:profile-erase-display-saves-screen
   #:profile-scrollback-keys
   #:profile-scroll-on-key
   #:profile-default-keys
   #:profile-alternate-scroll
   #:profile-allow-paste-controls
   #:profile-allow-notifications
   #:profile-bell-is-urgent
   #:profile-visual-bell
   #:profile-scroll-on-output
   #:profile-reflow-on-resize
   #:profile-bidi
   #:profile-scrollback-lines))

(in-package #:nerimux/terminal/profile)

(define-condition invalid-profile-setting (error)
  ((setting :initarg :setting :reader invalid-profile-setting-name)
   (detail :initarg :detail :reader invalid-profile-setting-detail))
  (:report (lambda (condition stream)
             (format stream "Terminal profile setting ~(~A~): ~A"
                     (invalid-profile-setting-name condition)
                     (invalid-profile-setting-detail condition)))))

(defun %invalid (setting control &rest arguments)
  (error 'invalid-profile-setting :setting setting
                                  :detail (apply #'format nil control arguments)))

;;; Setting types are a small closed language so one declaration gives both the
;;; validity check and the reading of a launcher string:
;;;   :boolean  (:integer LOW HIGH)  (:member VALUE...)  (:optional TYPE)  (:list TYPE)

(defun setting-value-valid-p (type value)
  (if (eq type :boolean)
      (typep value 'boolean)
      (destructuring-bind (kind &rest arguments) type
        (ecase kind
          (:integer (and (integerp value) (<= (first arguments) value (second arguments))))
          (:member (and (member value arguments) t))
          (:optional (or (null value) (setting-value-valid-p (first arguments) value)))
          (:list (and (listp value)
                      (every (lambda (element)
                               (setting-value-valid-p (first arguments) element))
                             value)))))))

(defun describe-setting-type (type)
  (if (eq type :boolean)
      "true or false"
      (destructuring-bind (kind &rest arguments) type
        (ecase kind
          (:integer (format nil "an integer from ~D to ~D" (first arguments) (second arguments)))
          (:member (format nil "one of ~{~(~A~)~^, ~}" arguments))
          (:optional (format nil "~A, or none" (describe-setting-type (first arguments))))
          (:list (format nil "a comma-separated list, each ~A"
                         (describe-setting-type (first arguments))))))))

(defun parse-setting-text (setting type text)
  (flet ((fail ()
           (%invalid setting "~S is not ~A" text (describe-setting-type type))))
    (if (eq type :boolean)
        (cond ((member text '("true" "yes" "on" "1") :test #'string-equal) t)
              ((member text '("false" "no" "off" "0") :test #'string-equal) nil)
              (t (fail)))
        (destructuring-bind (kind &rest arguments) type
          (ecase kind
            (:integer
             (let ((value (handler-case (parse-integer text) (parse-error () nil))))
               (if (setting-value-valid-p type value) value (fail))))
            (:member
             (or (find-if (lambda (candidate)
                            (string-equal text (princ-to-string candidate)))
                          arguments)
                 (fail)))
            (:optional
             (if (member text '("" "none" "default") :test #'string-equal)
                 nil
                 (parse-setting-text setting (first arguments) text)))
            (:list
             (if (member text '("" "none") :test #'string-equal)
                 '()
                 (loop for start = 0 then (1+ end)
                       for end = (position #\, text :start start)
                       collect (parse-setting-text setting (first arguments)
                                                   (subseq text start end))
                       while end))))))))

(defvar *profile-settings* '()
  "One (KEYWORD TYPE DEFAULT DOCUMENTATION) entry per setting, in table order.")

(defmacro define-profile-settings (&body settings)
  "Define TERMINAL-PROFILE from SETTINGS, each (NAME TYPE DEFAULT DOCUMENTATION).
   NAME becomes the slot, the reader PROFILE-NAME, the keyword accepted by
   MAKE-PROFILE and PROFILE-SETTING, and the name the launcher's --set takes."
  (flet ((keyword (name) (intern (symbol-name name) :keyword))
         (reader (name) (intern (format nil "PROFILE-~A" name))))
    `(progn
       (defstruct (terminal-profile (:constructor %make-terminal-profile)
                                    (:conc-name profile-))
         "Configured terminal behaviour; see the package documentation."
         (name :default :type keyword)
         ,@(loop for (name nil default) in settings
                 collect `(,name ',default)))
       ,@(loop for (name nil nil documentation) in settings
               collect `(setf (documentation ',(reader name) 'function) ,documentation))
       (setf *profile-settings*
             ',(loop for (name type default documentation) in settings
                     collect (list (keyword name) type default documentation)))
       (defun profile-setting (profile setting)
         "The value of the setting named by the keyword SETTING in PROFILE."
         (ecase setting
           ,@(loop for (name) in settings
                   collect `(,(keyword name) (,(reader name) profile)))))
       (defun (setf profile-setting) (value profile setting)
         (check-setting-value setting value)
         (ecase setting
           ,@(loop for (name) in settings
                   collect `(,(keyword name) (setf (,(reader name) profile) value))))))))

(defun setting-entry (setting)
  (or (assoc setting *profile-settings*)
      (%invalid setting "there is no such setting; the settings are ~{~(~A~)~^, ~}"
                (profile-setting-names))))

(defun profile-setting-names ()
  "Every setting keyword, in table order."
  (mapcar #'first *profile-settings*))

(defun profile-setting-type (setting) (second (setting-entry setting)))
(defun profile-setting-default (setting) (third (setting-entry setting)))
(defun profile-setting-documentation (setting) (fourth (setting-entry setting)))

(defun check-setting-value (setting value)
  (let ((type (profile-setting-type setting)))
    (unless (setting-value-valid-p type value)
      (%invalid setting "~S is not ~A" value (describe-setting-type type)))
    value))

(define-profile-settings
  (terminal-id (:member 100 102 220 320 420 520 525) 420
   "The DEC terminal we identify as (xterm decTerminalID).  It selects the
    device-attribute replies and caps the operating level DECSCL may select.")
  (operating-level (:optional (:integer 61 65)) nil
   "The DECSCL conformance level the terminal starts at and returns to on a hard
    reset, as the DECSCL parameter (61 is level 1, 65 is level 5).  None means
    the highest level TERMINAL-ID supports.  It may not exceed that level.")
  (c1-transmission (:member :7bit :8bit) :7bit
   "Whether replies start with 7-bit introducers (ESC [) or 8-bit C1 controls,
    until S7C1T, S8C1T or DECSCL changes it.")
  (keyboard-encoding (:member :legacy :xterm :kitty) :legacy
   "The key encoding in force at start: the DEC/xterm legacy codes, xterm's
    modifyOtherKeys scheme, or the kitty keyboard protocol.")
  (modify-other-keys (:integer 0 2) 0
   "xterm modifyOtherKeys at start, used when KEYBOARD-ENCODING is :xterm.")
  (format-other-keys (:integer 0 1) 0
   "xterm formatOtherKeys: 0 sends CSI 27 ; modifier ; code ~, 1 sends CSI code ; modifier u.")
  (kitty-keyboard-flags (:integer 0 31) 0
   "kitty progressive-enhancement flags at start, used when KEYBOARD-ENCODING is :kitty.")
  (backarrow-sends-backspace :boolean nil
   "DECBKM at start: true makes the backarrow key send BS, false makes it send DEL.")
  (num-lock-keypad :boolean nil
   "Whether Num Lock chooses what the keypad sends (xterm numLock): on, its
    digits even in application mode; off, the cursor and editing keys.  False
    leaves the choice to DECKPAM and DECNKM alone, as on a DEC keyboard.")
  (legacy-text-chords (:member :kitty :xterm) :kitty
   "Control-Shift with a text key, and Control-`, while no keyboard protocol is
    on.  :kitty sends CSI code ; 6 u and a plain `; :xterm sends the C0 code of
    the shifted character, so Control-_ is US and Control-Shift-A is SOH, and
    NUL for Control-`.")
  (width-policy (:member :wcwidth :grapheme) :wcwidth
   "How columns are counted at start: as the wcwidth specification measures a
    string (mode 2027 reset), or per UAX 29 grapheme cluster (mode 2027 set).
    They differ on VS15, which narrows a wide emoji only under wcwidth, and on
    spacing marks and repeated Hangul jamo.")
  (allow-osc52-read :boolean nil
   "Whether OSC 52 may read the clipboard back to the application.  Any program
    or remote host whose output reaches the terminal could then read it, so it
    is off, as xterm's GetSelection is.")
  (allow-osc52-write :boolean t
   "Whether OSC 52 may set the clipboard.")
  (allow-title-ops :boolean t
   "Whether the application may change the window and icon titles (xterm allowTitleOps).")
  (allow-window-ops :boolean t
   "Whether XTWINOPS (CSI Ps t) is honoured at all (xterm allowWindowOps).")
  (disallowed-window-ops (:list (:integer 1 65535)) (20 21)
   "XTWINOPS numbers refused while ALLOW-WINDOW-OPS is true (xterm
    disallowedWindowOps).  20 and 21 are the icon-label and title reports.")
  (decscusr-default-report (:integer 0 1) 1
   "What DECRQSS reports for the cursor style after DECSCUSR 0: 1 for the style
    it stands for, which DEC documents as style 1, or 0 for the 0 that was sent.")
  (cursor-shape (:member :block :underline :bar) :block
   "The shape of the default cursor style: the one at start, after a hard reset
    and after DECSCUSR 0.")
  (cursor-blink :boolean t
   "Whether the default cursor style is a blinking one.  Nothing blinks while
    CURSOR-BLINK-INTERVAL is 0.")
  (cursor-blink-interval (:integer 0 60000) 0
   "How many milliseconds a cursor of a blinking style stays on, and then off.  0
    draws every style steady.")
  (decrqss-valid-flag (:integer 0 1) 1
   "The digit a DECRQSS reply carries for a valid request; the other digit marks
    an invalid one.  DEC terminals and current xterm send 1, the VT510 manual
    and older xterm 0.")
  (advertise-color :boolean t
   "Whether DA1 lists ANSI colour (feature 22).")
  (soft-reset-autowrap :boolean nil
   "Whether DECSTR leaves autowrap on.  False is the DEC soft-reset table; true
    is xterm, which restores its autoWrap resource.")
  (decscl-reset (:member :soft :hard) :soft
   "The reset DECSCL performs: :soft (DECSTR) as the VT220 manual, DEC STD 070
    and xterm have it, or :hard (RIS) as the VT320 to VT520 manuals have it.")
  (guarded-areas :boolean t
   "Whether SPA and EPA (ESC V, ESC W) guard text from ED, EL and ECH, as in
    ECMA-48 and xterm.  DEC terminals have only DECSCA, which those erases ignore.")
  (selective-erase-rendition (:member :clear :keep) :clear
   "What DECSED and DECSEL do to the rendition of a character they erase: xterm
    clears it, DEC STD 070 keeps it.  DECSERA keeps it in both.")
  (margin-beyond-page (:member :last-column :ignore) :last-column
   "What DECSLRM does with a right margin beyond the last column of the page:
    xterm takes the last column, DEC STD 070 ignores the whole request.")
  (allow-checksum-report :boolean t
   "Whether DECRQCRA, which lets an application read the screen back, is answered
    and XTCHECKSUM is honoured (xterm's GetChecksum and SetChecksum window ops).")
  (checksum-extension (:integer 0 63) 0
   "The XTCHECKSUM bits in force at start and after a reset (xterm
    checksumExtension).  0 is the recipe of DEC's terminals.")
  (checksum-request (:member :xterm :dec) :xterm
   "How DECRQCRA reads its parameters.  xterm ignores the page number and answers
    0 for an impossible rectangle; DEC takes page 0 as all of page memory and
    ignores an impossible rectangle.")
  (british-set-needs-national-mode :boolean nil
   "Whether the British set (ESC ( A) shows a pound sign above level 1 only while
    DECNRCM is set, as in xterm and on the VT220 and later.  The VT100 always does.")
  (national-mode-resets-charsets :boolean nil
   "Whether changing DECNRCM returns G0 to G3 to their power-on sets, as DEC STD 070
    says.  xterm leaves them.")
  (norwegian-danish-set (:member :vt220 :vt320) :vt220
   "Which Norwegian/Danish set to use: that of the VT220 and xterm, or the later one
    that keeps the ASCII @ ^ ` and ~.")
  (kitty-graphics :boolean t
   "Whether the kitty graphics protocol is honoured.  When it is not, its
    commands are consumed without effect or answer.")
  (allow-graphics-file-transmission :boolean nil
   "Whether a graphics command may name a local file to read the picture from.
    Any program or remote host whose output reaches the terminal could then have
    files read, so it is off.")
  (sixel-graphics :boolean t
   "Whether Sixel pictures (DCS q) are shown and DA1 lists them (feature 4).")
  (sixel-scrolling :boolean t
   "Whether DECSDM (mode 80) starts reset, so that a Sixel picture starts at the
    cursor and scrolls the screen (xterm sixelScrolling).")
  (sixel-scrolls-right :boolean nil
   "Whether mode 8452 starts set, so that a Sixel picture leaves the cursor right of
    it rather than below its first column (xterm sixelScrollsRight).")
  (sixel-color-registers (:integer 2 1024) 1024
   "How many colour registers a Sixel picture has until XTSMGRAPHICS changes it
    (xterm numColorRegisters).")
  (sixel-color-binding (:member :late :early) :late
   "What giving a colour register a new colour does to the Sixels already drawn with
    it.  :late recolours them, as on the VT340 and in xterm; :early leaves them, as
    pictures with more colours than registers expect.")
  (sixel-aspect-ratio :boolean nil
   "Whether the pixel shape a Sixel picture asks for is honoured, as on the VT340.
    False draws square pixels, as xterm does.")
  (sixel-maximum-size (:integer 16 10000) 4096
   "The widest and the tallest Sixel picture, in pixels; what lies beyond is cut off
    (xterm maxGraphicSize, there 1000).")
  (inline-images :boolean t
   "Whether the inline images of iTerm2 (OSC 1337 File) are shown.")
  (text-sizing :boolean t
   "Whether the kitty text sizing protocol (OSC 66) is honoured.  When it is not,
    its text is consumed without being written.")
  (bold-is-bright :boolean t
   "Whether bold text in one of the first eight colours is shown in the bright one of
    the same name, as well as bold (xterm boldColors).")
  (erase-display-saves-screen :boolean nil
   "Whether ED 2 adds the screen it erases to the scrollback (xterm cdXtraScroll).")
  (scrollback-keys :boolean t
   "Whether Shift with Page Up and Page Down scrolls the window through the
    scrollback, as in xterm.  False sends those keys to the application, as kitty does.")
  (default-keys (:member :all :paste-only :none) :all
   "Which of the window's default key bindings are in force: all of them; only
    Shift-Insert, which pastes the primary selection, as in xterm; or none, so
    that every key goes to the application.  Bindings the user makes always count.")
  (alternate-scroll :boolean nil
   "Whether mode 1007 is on at start (xterm alternateScroll): on the alternate
    screen the mouse wheel sends cursor keys, unless mouse tracking is on.")
  (allow-paste-controls :boolean nil
   "Whether pasted text keeps BS, DEL, ENQ, EOT, ESC and NUL.  False puts a space
    in place of each, as xterm does; true is as in kitty.  Either way a pasted
    CSI 201 ~ is dropped, so that text cannot end a bracketed paste early.")
  (allow-notifications :boolean t
   "Whether OSC 9, OSC 99 and OSC 777 show desktop notifications.  xterm has none.")
  (bell-is-urgent :boolean t
   "Whether BEL marks a window without the focus as wanting attention (xterm
    bellIsUrgent, which xterm itself leaves off).")
  (visual-bell :boolean nil
   "Whether BEL flashes the window (xterm visualBell).")
  (scroll-on-key :boolean t
   "Whether a key that sends something returns a scrolled window to the bottom
    (xterm scrollKey, which xterm itself leaves off).")
  (scroll-on-output :boolean t
   "Whether output returns a scrolled window to the bottom (xterm scrollTtyOutput).
    False keeps the lines in view where they are.")
  (reflow-on-resize :boolean t
   "Whether a new window size wraps the lines of the screen and the scrollback again,
    as in kitty, foot and alacritty.  False cuts the lines or leaves them short, as
    xterm does and DEC terminals do.  A page size the application asks for always does.")
  (bidi :boolean t
   "Whether right-to-left text is put in visual order (the Terminal Working Group's
    BiDi recommendation, as in VTE): BDSM, SCP and the modes 2501 and 1243.  False
    shows every line as it was sent, and those sequences do nothing, as in xterm.")
  (scrollback-lines (:integer 0 100000) 10000
   "How many lines that scrolled off the top are kept (xterm saveLines).  0 keeps
    none."))

(defvar *terminal-profiles* '()
  "Named profiles as (KEYWORD DOCUMENTATION . OVERRIDE-PLIST), in definition order.")

(defun check-overrides (overrides)
  (loop for (setting value) on overrides by #'cddr
        do (check-setting-value setting value)))

(defmacro define-terminal-profile (name documentation &rest overrides)
  "Name a profile: the default settings with OVERRIDES, a plist of setting
   keywords and values, applied.  Redefining a name replaces it."
  `(progn
     (check-overrides ',overrides)
     (setf *terminal-profiles*
           (append (remove ,name *terminal-profiles* :key #'first)
                   (list (list* ,name ,documentation ',overrides))))
     ,name))

(defun terminal-profile-names ()
  "Every named profile, in definition order."
  (mapcar #'first *terminal-profiles*))

(defun profile-designator-keyword (designator)
  (etypecase designator
    (keyword designator)
    (string (intern (string-upcase designator) :keyword))))

(defun named-profile-entry (designator)
  (let ((name (profile-designator-keyword designator)))
    (or (assoc name *terminal-profiles*)
        (%invalid :profile "there is no profile ~(~A~); the profiles are ~{~(~A~)~^, ~}"
                  name (terminal-profile-names)))))

(defun terminal-profile-documentation (designator)
  (second (named-profile-entry designator)))

(defconstant +minimum-operating-level+ 1)
(defconstant +maximum-operating-level+ 5)

(defun terminal-id-level (terminal-id)
  "The highest operating level a terminal identifying as TERMINAL-ID supports:
   1 for the VT100 family, then the hundreds digit (VT220 2, VT320 3, VT420 4, VT5xx 5)."
  (max +minimum-operating-level+
       (min +maximum-operating-level+ (floor terminal-id 100))))

(defun decscl-parameter-level (parameter)
  "The operating level a DECSCL first parameter (61 to 65) selects, or NIL."
  (when (and (integerp parameter) (<= 61 parameter 65))
    (- parameter 60)))

(defun level-decscl-parameter (level)
  "The DECSCL parameter (61 to 65) that selects operating LEVEL."
  (+ 60 level))

(defun profile-maximum-level (profile)
  "The highest operating level PROFILE's terminal-id supports."
  (terminal-id-level (profile-terminal-id profile)))

(defun profile-initial-level (profile)
  "The operating level PROFILE starts at and a hard reset restores."
  (let ((parameter (profile-operating-level profile)))
    (if parameter
        (decscl-parameter-level parameter)
        (profile-maximum-level profile))))

(defun check-profile (profile)
  (when (> (profile-initial-level profile) (profile-maximum-level profile))
    (%invalid :operating-level "~D is above level ~D, the highest a terminal-id of ~D supports"
              (profile-operating-level profile)
              (level-decscl-parameter (profile-maximum-level profile))
              (profile-terminal-id profile)))
  profile)

(defun make-profile (&optional (base :default) &rest overrides)
  "Build a TERMINAL-PROFILE.  BASE names a profile (keyword or string) or is a
   TERMINAL-PROFILE to copy; OVERRIDES is a plist of setting keywords and
   values applied on top.  Signals INVALID-PROFILE-SETTING for an unknown
   profile or setting, an out-of-range value, or an operating level the
   terminal-id cannot reach."
  (let ((profile
          (if (terminal-profile-p base)
              (copy-terminal-profile base)
              (destructuring-bind (name documentation &rest named) (named-profile-entry base)
                (declare (ignore documentation))
                (let ((profile (%make-terminal-profile :name name)))
                  (loop for (setting value) on named by #'cddr
                        do (setf (profile-setting profile setting) value))
                  profile)))))
    (loop for (setting value) on overrides by #'cddr
          do (setf (profile-setting profile setting) value))
    (check-profile profile)))

(defun parse-profile-setting (name text)
  "Read launcher text into a setting.  NAME is the setting's name in any case;
   TEXT is its value.  Returns the setting keyword and the parsed value."
  (let ((setting (intern (string-upcase name) :keyword)))
    (values setting (parse-setting-text setting (profile-setting-type setting) text))))

(defun describe-profile-settings (&optional (stream *standard-output*))
  "Print every profile and setting with its values and default to STREAM."
  (format stream "Profiles:~%")
  (loop for (name documentation) in *terminal-profiles*
        do (format stream "  ~(~A~)~20T~A~%" name documentation))
  (format stream "Settings:~%")
  (loop for (name type default documentation) in *profile-settings*
        do (format stream "  ~(~A~)~%      ~A; default ~(~A~)~%      ~A~%"
                   name (describe-setting-type type)
                   (cond ((eq default t) "true")
                         ((null default) (if (eq type :boolean) "false" "none"))
                         ((listp default) (format nil "~{~A~^,~}" default))
                         (t default))
                   (substitute #\Space #\Newline
                               (remove-duplicate-spaces documentation)))))

(defun remove-duplicate-spaces (text)
  (with-output-to-string (out)
    (loop with previous-space = nil
          for char across text
          for space = (member char '(#\Space #\Newline))
          unless (and space previous-space)
            do (write-char (if space #\Space char) out)
          do (setf previous-space space))))

(define-terminal-profile :default
  "VT420 identity with xterm extensions")
(define-terminal-profile :xterm
  "xterm's shipped behaviour: VT420 identity, DECSCUSR 0 reported as 1"
  :decscusr-default-report 1
  :soft-reset-autowrap t
  :british-set-needs-national-mode t
  :legacy-text-chords :xterm :kitty-graphics nil
  :sixel-graphics nil :inline-images nil :text-sizing nil
  :scroll-on-key nil :reflow-on-resize nil :bidi nil)
(define-terminal-profile :kitty
  "kitty keyboard protocol and grapheme-cluster widths"
  :keyboard-encoding :kitty :width-policy :grapheme :scrollback-keys nil)
(define-terminal-profile :vt100
  "DEC VT100" :terminal-id 100 :advertise-color nil :decscusr-default-report 1
  :guarded-areas nil :selective-erase-rendition :keep :checksum-request :dec
  :legacy-text-chords :xterm :kitty-graphics nil
  :sixel-graphics nil :inline-images nil :text-sizing nil :reflow-on-resize nil :bidi nil
  :bold-is-bright nil)
(define-terminal-profile :vt102
  "DEC VT102" :terminal-id 102 :advertise-color nil :decscusr-default-report 1
  :guarded-areas nil :selective-erase-rendition :keep :checksum-request :dec
  :legacy-text-chords :xterm :kitty-graphics nil
  :sixel-graphics nil :inline-images nil :text-sizing nil :reflow-on-resize nil :bidi nil
  :bold-is-bright nil)
(define-terminal-profile :vt220
  "DEC VT220" :terminal-id 220 :advertise-color nil :decscusr-default-report 1
  :guarded-areas nil :selective-erase-rendition :keep :checksum-request :dec
  :british-set-needs-national-mode t :national-mode-resets-charsets t
  :legacy-text-chords :xterm :kitty-graphics nil
  :sixel-graphics nil :inline-images nil :text-sizing nil :reflow-on-resize nil :bidi nil
  :bold-is-bright nil)
(define-terminal-profile :vt320
  "DEC VT320" :terminal-id 320 :advertise-color nil :decscusr-default-report 1
  :guarded-areas nil :selective-erase-rendition :keep :checksum-request :dec
  :british-set-needs-national-mode t :national-mode-resets-charsets t
  :norwegian-danish-set :vt320
  :legacy-text-chords :xterm :kitty-graphics nil
  :sixel-graphics nil :inline-images nil :text-sizing nil :reflow-on-resize nil :bidi nil
  :bold-is-bright nil)
(define-terminal-profile :vt420
  "DEC VT420" :terminal-id 420 :advertise-color nil :decscusr-default-report 1
  :guarded-areas nil :selective-erase-rendition :keep :checksum-request :dec
  :margin-beyond-page :ignore
  :british-set-needs-national-mode t :national-mode-resets-charsets t
  :norwegian-danish-set :vt320
  :legacy-text-chords :xterm :kitty-graphics nil
  :sixel-graphics nil :inline-images nil :text-sizing nil :reflow-on-resize nil :bidi nil
  :bold-is-bright nil)
(define-terminal-profile :vt520
  "DEC VT520" :terminal-id 520 :advertise-color nil :decscusr-default-report 1
  :guarded-areas nil :selective-erase-rendition :keep :checksum-request :dec
  :margin-beyond-page :ignore
  :british-set-needs-national-mode t :national-mode-resets-charsets t
  :norwegian-danish-set :vt320
  :legacy-text-chords :xterm :kitty-graphics nil
  :sixel-graphics nil :inline-images nil :text-sizing nil :reflow-on-resize nil :bidi nil
  :bold-is-bright nil)
(define-terminal-profile :vt525
  "DEC VT525, the colour VT520" :terminal-id 525 :decscusr-default-report 1
  :guarded-areas nil :selective-erase-rendition :keep :checksum-request :dec
  :margin-beyond-page :ignore
  :british-set-needs-national-mode t :national-mode-resets-charsets t
  :norwegian-danish-set :vt320
  :legacy-text-chords :xterm :kitty-graphics nil
  :sixel-graphics nil :inline-images nil :text-sizing nil :reflow-on-resize nil :bidi nil
  :bold-is-bright nil)

(defvar *level-gates* (make-hash-table :test 'eq)
  "Sequence keyword to (LEVEL . DOCUMENTATION).")

(defmacro define-level-gates (&body gates)
  "Record, for each (NAME LEVEL DOCUMENTATION), that the sequence NAME is first
   honoured at operating LEVEL.  Gate only what a real terminal of a lower
   level ignores; a sequence xterm honours at every level needs no entry."
  `(progn
     ,@(loop for (name level documentation) in gates
             do (check-type name keyword)
                (check-type level (integer 1 5))
             collect `(setf (gethash ,name *level-gates*) (cons ,level ,documentation)))
     t))

(defun sequence-minimum-level (name)
  "The lowest operating level that honours the sequence NAME.  An unregistered
   name is a programming error, so that a misspelt gate cannot pass silently."
  (car (or (gethash name *level-gates*)
           (error "~S is not a level-gated sequence; add it with DEFINE-LEVEL-GATES" name))))

(defun level-gate-names ()
  (sort (loop for name being the hash-keys of *level-gates* collect name)
        #'string< :key #'symbol-name))

(define-level-gates
  (:decscl 2 "DECSCL, select conformance level")
  (:decstr 2 "DECSTR, soft terminal reset")
  (:s7c1t 2 "S7C1T and S8C1T, select 7-bit or 8-bit C1 transmission")
  (:da2 2 "DA2, secondary device attributes")
  (:decsca 2 "DECSCA, DECSED and DECSEL, protection and selective erase")
  (:decudk 2 "DECUDK, user-defined keys")
  (:decdld 2 "DECDLD, soft character sets")
  (:c1-receive 2 "8-bit C1 control characters received from the host")
  (:dectid 4 "DECTID, select terminal ID")
  (:da3 3 "DA3, tertiary device attributes")
  (:decrqm 2 "DECRQM, request mode")
  (:decrqss 2 "DECRQSS, request selection or setting")
  (:decrqpsr 3 "DECRQPSR and DECRSPS, presentation state reports and restore")
  (:decrqtsr 3 "DECRQTSR and DECRSTS, terminal state report and restore")
  (:decrqupss 3 "DECRQUPSS, user-preferred supplemental set")
  (:decsasd 3 "DECSASD and DECSSDT, status display")
  (:decxcpr 3 "DECXCPR, extended cursor position report")
  (:rectangles 4 "DECCRA, DECERA, DECFRA, DECSERA, DECCARA, DECRARA and DECSACE")
  (:decrqcra 4 "DECRQCRA, checksum of a rectangular area")
  (:declrmm 4 "DECLRMM and DECSLRM, left and right margins")
  (:decic 4 "DECIC and DECDC, insert and delete column")
  (:decfi 4 "DECFI and DECBI, forward and back index")
  (:decscpp 3 "DECSCPP, columns per page")
  (:decsnls 4 "DECSNLS, lines per screen")
  (:pages 4 "NP, PP, PPA, PPR and PPB, page memory")
  (:decrqde 3 "DECRQDE, request displayed extent")
  (:decst8c 4 "DECST8C, set tab stops every eight columns")
  (:decncsm 4 "DECNCSM, no clearing screen on column change"))
