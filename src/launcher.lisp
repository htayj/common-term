;;;; Executable entry points. Merely loading this file opens no terminal.
(in-package #:lispterm)

(defvar *configuration* '()
  "What the init files asked for with CONFIGURE: a plist of the options of OPEN,
and under :SETTINGS a plist of terminal profile settings.")

(defun configure (&rest options
                  &key font font-size bold-font italic-font bold-italic-font
                    fallback-fonts system-fallback emoji-font font-features ligatures
                    rows columns backend renderer title window-class decorations input-method
                    padding center-grid background-opacity resize-increments
                    profile settings keys term theme foreground background cursor-color
                    selection-foreground selection-background palette
                    scrollbar search-regexp link-command link-schemes
                    notification-command bell-command new-window-command)
  "Set what a window opens with unless the command line says otherwise. FONT is
a font file or the name of a family and FONT-SIZE its height in pixels. BOLD-FONT,
ITALIC-FONT and BOLD-ITALIC-FONT are those faces, which a family has by itself.
FALLBACK-FONTS lists the fonts to try in order for a character FONT lacks, and with
SYSTEM-FALLBACK those fontconfig knows come after them. EMOJI-FONT draws emoji in
colour; with SYSTEM-FALLBACK the system's does unless one is named. FONT-FEATURES
lists strings that turn OpenType features of the fonts on or off, as (\"ss01\" \"-liga\").
LIGATURES says when characters are joined in the ligatures a font has: :NEVER, :ALWAYS,
or :CURSOR, the default, which is always but for the ligature the cursor is on. PROFILE names a
terminal profile and SETTINGS is a plist of its settings to change, as
(:scroll-on-key nil). KEYS is a plist from key chords to the actions BIND-KEY gives
them, as (\"C-S-c\" :copy). TERM is the terminfo entry programs are told to use,
as \"common-term\". THEME names a theme, and FOREGROUND, BACKGROUND, CURSOR-COLOR,
SELECTION-FOREGROUND and SELECTION-BACKGROUND are colours, and PALETTE a list of up
to 256, that replace the theme's. Later calls add to earlier ones, but one with a
THEME forgets the colours of those. DECORATIONS says who draws the title bar on
Wayland: the compositor or else the window (:auto), the window (:client) or nobody
(:none). INPUT-METHOD, true unless set to NIL, has text composed with the input method
of the desktop. PADDING is how many pixels the window has around the grid, or a list of how many
beside it and how many above and below; what is left over beyond whole cells goes right of
and below the grid, or with CENTER-GRID on both sides. BACKGROUND-OPACITY, from 0.0 to 1.0,
is that of the default background, all else staying opaque. With RESIZE-INCREMENTS, the
default, an X11 window asks to be resized by whole cells. SCROLLBAR is true to show a scrollbar, and
SEARCH-REGEXP to have searches begin as regular expressions. LINK-COMMAND,
NOTIFICATION-COMMAND, BELL-COMMAND and NEW-WINDOW-COMMAND are programs with their
arguments, as (\"xdg-open\"), or NIL, and LINK-SCHEMES is a list of what kinds of
links may be opened; see *DEFAULT-WINDOW-OPTIONS*."
  (declare (ignore font font-size bold-font italic-font bold-italic-font
                   fallback-fonts system-fallback emoji-font font-features ligatures
                   rows columns backend renderer title window-class decorations input-method profile term
                   padding center-grid background-opacity resize-increments
                   theme foreground background cursor-color selection-foreground
                   selection-background palette scrollbar search-regexp
                   link-command link-schemes notification-command bell-command
                   new-window-command))
  (when (member :theme options)
    (dolist (name *color-options*) (remf *configuration* name)))
  (loop for (name value) on options by #'cddr
        do (case name
             (:settings
              (loop for (setting setting-value) on settings by #'cddr
                    do (setf (getf (getf *configuration* :settings) setting) setting-value)))
             (:keys (loop for (chord action) on keys by #'cddr do (bind-key chord action)))
             (t (if (window-option-p name)
                    (set-window-option name value)
                    (setf (getf *configuration* name)
                          (if (member name *color-options*) (parse-color-option name value) value))))))
  *configuration*)

(defun configuration-directory ()
  (flet ((set-p (name)
           (let ((value (uiop:getenv name))) (and value (plusp (length value)) value))))
    (uiop:ensure-directory-pathname
     (or (set-p "COMTERM_CONFIG_DIR")
         (let ((base (set-p "XDG_CONFIG_HOME")))
           (and base (merge-pathnames "common-term/" (uiop:ensure-directory-pathname base))))
         (merge-pathnames ".config/common-term/" (user-homedir-pathname))))))

(defun configuration-file (name)
  (merge-pathnames (make-pathname :name name :type "lisp") (configuration-directory)))

(defun load-configuration ()
  "Load custom.lisp, which holds settings saved by programs, and then init.lisp,
which the user writes and so has the last word, from the configuration
directory. An error in a file is reported and the rest of that file skipped. Return
whether there was none."
  (setf *configuration* '() *key-bindings* '() *user-themes* '()
        *window-options* '())
  (unless (find-package '#:common-term-user)
    (make-package '#:common-term-user :use '(#:cl)))
  (loop with sound-p = t
        for name in '("custom" "init")
        for file = (configuration-file name)
        when (probe-file file)
          do (handler-case (let ((*package* (find-package '#:common-term-user)))
                             (load file))
               (error (condition)
                 (setf sound-p nil)
                 (format *error-output* "common-term: error in ~A: ~A~%" file condition)))
        finally (return sound-p)))

(defun configured-profile-p (profile-name profile-overrides)
  (or profile-name profile-overrides
      (getf *configuration* :profile) (getf *configuration* :settings)))

(defun parse-padding-option (text)
  "The value of --padding: N, or HxV for different ones beside the grid and above it."
  (let ((cross (position #\x text)))
    (handler-case (if cross
                      (list (parse-integer text :end cross) (parse-integer text :start (1+ cross)))
                      (parse-integer text))
      (parse-error () (error "--padding requires N or HxV, not ~S" text)))))

(defun parse-opacity-option (text)
  "The number, exactly, that TEXT writes with digits and perhaps a point."
  (let ((point (position #\. text)) (digits (remove #\. text :count 1)))
    (unless (and (plusp (length digits)) (every #'digit-char-p digits))
      (error "--background-opacity requires a number from 0.0 to 1.0, not ~S" text))
    (/ (parse-integer digits) (expt 10 (if point (- (length text) point 1) 0)))))

(defun launcher-options (arguments)
  (let ((options (list :backend :auto :renderer :auto :rows 30 :columns 100
                       :window-class "common-term"))
        (autolith-p nil) (argv nil) (profile-name nil) (profile-overrides '())
        (fallback-fonts '()) (font-features '()))
    (loop for (name value) on *configuration* by #'cddr
          unless (member name (list* :profile :settings :term :theme *color-options*))
            do (setf (getf options name) value))
    (let ((colors (configured-colors *configuration*)))
      (when colors (setf (getf options :colors) colors)))
    (labels ((value (name)
               (or (pop arguments) (error "Missing value after ~A" name)))
             (positive (name)
               (let ((number (parse-integer (value name))))
                 (unless (plusp number) (error "~A requires a positive integer" name))
                 number))
             (yes-or-no (name)
               (let ((text (value name)))
                 (cond ((string= text "yes") t)
                       ((string= text "no") nil)
                       (t (error "~A requires yes or no, not ~S" name text))))))
      (loop while arguments for argument = (pop arguments) do
        (cond
          ((string= argument "--autolith") (setf autolith-p t))
          ((string= argument "--backend")
           (let ((name (value argument)))
             (setf (getf options :backend)
                   (cond ((string= name "auto") :auto)
                         ((string= name "x11") :x11)
                         ((string= name "wayland") :wayland)
                         (t (error "Unknown backend ~S" name))))))
          ((string= argument "--renderer")
           (let ((name (value argument)))
             (setf (getf options :renderer)
                   (cond ((string= name "auto") :auto)
                         ((string= name "gpu") :gpu)
                         ((string= name "cpu") :cpu)
                         (t (error "Unknown renderer ~S" name))))))
          ((string= argument "--display")
           (setf (getf options :display-name) (value argument)))
          ((string= argument "--title")
           (setf (getf options :title) (value argument)))
          ((string= argument "--class")
           (setf (getf options :window-class) (value argument)))
          ((string= argument "--decorations")
           (let ((name (value argument)))
             (setf (getf options :decorations)
                   (cond ((string= name "auto") :auto)
                         ((string= name "client") :client)
                         ((string= name "none") :none)
                         (t (error "Unknown decorations ~S" name))))))
          ((string= argument "--input-method")
           (let ((name (value argument)))
             (setf (getf options :input-method)
                   (cond ((string= name "on") t)
                         ((string= name "off") nil)
                         (t (error "Unknown input method setting ~S; use on or off" name))))))
          ((string= argument "--padding")
           (setf (getf options :padding) (parse-padding-option (value argument))))
          ((string= argument "--center-grid")
           (setf (getf options :center-grid) (yes-or-no argument)))
          ((string= argument "--background-opacity")
           (setf (getf options :background-opacity) (parse-opacity-option (value argument))))
          ((string= argument "--resize-increments")
           (setf (getf options :resize-increments) (yes-or-no argument)))
          ((string= argument "--rows")
           (setf (getf options :rows) (positive argument)))
          ((string= argument "--columns")
           (setf (getf options :columns) (positive argument)))
          ((string= argument "--font")
           (setf (getf options :font) (value argument)))
          ((string= argument "--bold-font")
           (setf (getf options :bold-font) (value argument)))
          ((string= argument "--italic-font")
           (setf (getf options :italic-font) (value argument)))
          ((string= argument "--bold-italic-font")
           (setf (getf options :bold-italic-font) (value argument)))
          ((string= argument "--fallback-font") (push (value argument) fallback-fonts))
          ((string= argument "--system-fallback") (setf (getf options :system-fallback) t))
          ((string= argument "--emoji-font")
           (setf (getf options :emoji-font) (value argument)))
          ((string= argument "--font-feature") (push (value argument) font-features))
          ((string= argument "--ligatures")
           (let ((name (value argument)))
             (setf (getf options :ligatures)
                   (cond ((string= name "never") :never)
                         ((string= name "cursor") :cursor)
                         ((string= name "always") :always)
                         (t (error "Unknown ligatures ~S" name))))))
          ((string= argument "--font-size")
           (setf (getf options :font-size) (positive argument)))
          ((string= argument "--no-init"))
          ((string= argument "--profile") (setf profile-name (value argument)))
          ((string= argument "--terminal-id")
           (push (list "terminal-id" (value argument)) profile-overrides))
          ((string= argument "--set")
           (let* ((assignment (value argument))
                  (equals (position #\= assignment)))
             (unless equals (error "--set requires NAME=VALUE, not ~S" assignment))
             (push (list (subseq assignment 0 equals) (subseq assignment (1+ equals)))
                   profile-overrides)))
          ((string= argument "--") (setf argv arguments arguments nil))
          ((member argument '("-h" "--help") :test #'string=)
           (format t "Usage: common-term [--autolith] [--backend auto|x11|wayland]~%                [--renderer auto|gpu|cpu]~%                [--display NAME] [--title TITLE] [--class NAME]~%                [--decorations auto|client|none] [--input-method on|off]~%                [--padding N|HxV] [--center-grid yes|no]~%                [--background-opacity 0.0-1.0] [--resize-increments yes|no]~%                [--rows N] [--columns N]~%                [--font FONT] [--font-size PIXELS] [--no-init]~%                [--bold-font FONT] [--italic-font FONT] [--bold-italic-font FONT]~%                [--fallback-font FONT]... [--system-fallback] [--emoji-font FONT]~%                [--font-feature FEATURE]... [--ligatures never|cursor|always]~%                [--profile NAME] [--terminal-id ID] [--set SETTING=VALUE]...~%                [-- PROGRAM ARG...]~%~%--font names a font file or a family such as \"DejaVu Sans Mono\", drawn --font-size~%pixels high, or as near that as a bitmap font has. --bold-font, --italic-font and~%--bold-italic-font name those faces; without one that of the family is used, or~%the regular face is struck twice or slanted. --fallback-font names a font for the~%characters it lacks and may be repeated; --system-fallback has fontconfig find one~%for the rest. --emoji-font names the font that draws emoji in colour; with~%--system-fallback the system's is used unless one is named. --font-feature turns an~%OpenType feature of the fonts on or off, as ss01 or -liga, and may be repeated.~%--ligatures says when the ligatures of a font are drawn: always, never, or always but~%under the cursor, which is the default. --no-init skips custom.lisp and init.lisp in the~%configuration directory, ~~/.config/common-term.~%~%--class is the window class on X11 and the app-id on Wayland. --decorations says~%who draws the title bar on Wayland: the compositor or else common-term, common-term,~%or nobody. --input-method off takes text from the keyboard alone and not from the~%input method of the desktop, such as fcitx or ibus.~%~%--padding is how many pixels the window has around the grid, or how many beside it~%and how many above and below, as 8x4. What is left over beyond whole cells goes right~%of and below the grid, or with --center-grid yes on both sides. --background-opacity~%is that of the default background; text, other backgrounds and pictures stay opaque.~%--resize-increments no lets a window manager on X11 choose sizes between whole cells.~%~%--profile selects a terminal profile; --set changes one of its settings and~%may be repeated.~%~%")
           (lispterm.engine:describe-profile-settings *standard-output*)
           (return-from launcher-options (values nil nil :help)))
          (t (error "Unknown option ~S; use -- before program arguments" argument)))))
    (when fallback-fonts (setf (getf options :fallback-fonts) (reverse fallback-fonts)))
    (when font-features (setf (getf options :font-features) (reverse font-features)))
    (when (configured-profile-p profile-name profile-overrides)
      (let ((settings (copy-list (getf *configuration* :settings))))
        (loop for (name text) in (reverse profile-overrides)
              do (multiple-value-bind (setting value)
                     (lispterm.engine:parse-profile-setting name text)
                   (setf (getf settings setting) value)))
        (setf (getf options :profile)
              (apply #'lispterm.engine:make-profile
                     (or profile-name (getf *configuration* :profile) :default)
                     settings))))
    (values options autolith-p argv)))

(defvar *command-line* '() "The arguments this program was started with.")

(defun follow-font-configuration (host settings)
  "A function of *SETTINGS-HOOKS*: draw the window of HOST with the font configured
now, or with that of the command line, which still has the last word."
  (declare (ignore settings))
  ;; What is wrong with the other options was reported when the files were read.
  (let ((options (let ((*error-output* (make-broadcast-stream)))
                   (launcher-options *command-line*))))
    (handler-bind ((error (lambda (condition)
                            (format *error-output* "common-term: the font stays as it was: ~A~%"
                                    condition))))
      (window-change-font host options))))

(pushnew 'follow-font-configuration *settings-hooks*)

(defun follow-chrome-configuration (host settings)
  "A function of *SETTINGS-HOOKS*: give the window of HOST the padding and the opacity
configured now, or those of the command line."
  (declare (ignore settings))
  (let ((options (let ((*error-output* (make-broadcast-stream)))
                   (launcher-options *command-line*))))
    (handler-bind ((error (lambda (condition)
                            (format *error-output* "common-term: the padding and the opacity ~
                                                    stay as they were: ~A~%" condition))))
      (window-change-chrome host options))))

(pushnew 'follow-chrome-configuration *settings-hooks*)

(defun export-terminal-name ()
  "Name the configured terminfo entry, or the default one, in TERM. A configured
entry is also looked for among those built or installed with common-term."
  (let ((name (getf *configuration* :term)) (directory (uiop:getenv "LISPTERM_TERMINFO")))
    (when name
      (setf (lispterm.engine:terminal-name) name)
      (when (plusp (length directory))
        (sb-posix:setenv "TERMINFO_DIRS"
                         (format nil "~A:~@[~A~]" directory (uiop:getenv "TERMINFO_DIRS")) 1))))
  (sb-posix:setenv "TERM" (lispterm.engine:terminal-name) 1)
  (sb-posix:setenv "COLORTERM" "truecolor" 1))

(defun configuration-reader (arguments)
  "A *RELOAD-FUNCTION* for a program started with the command line ARGUMENTS, which
still have the last word. An error in a file leaves everything as it was."
  (lambda ()
    (multiple-value-bind (configuration bindings themes window-options settings)
        (let ((*configuration* '()) (*key-bindings* '()) (*user-themes* '())
              (*window-options* '()))
          (when (load-configuration)
            (let ((options (launcher-options arguments)))
              (values *configuration* *key-bindings* *user-themes* *window-options*
                      (list :profile (getf options :profile :default)
                            :colors (getf options :colors)
                            :scrollbar (getf options :scrollbar)
                            :search-regexp (getf options :search-regexp))))))
      (when settings
        (setf *configuration* configuration *key-bindings* bindings *user-themes* themes
              *window-options* window-options)
        settings))))

(defun reload-on-signal ()
  (sb-sys:enable-interrupt sb-unix:sigusr1
                           (lambda (signal info context)
                             (declare (ignore signal info context))
                             (reload-configuration))))

(defun rebuild-terminal-streams ()
  "Use fresh UTF-8 fd streams after the disposable process's dup2."
  (let ((input (sb-sys:make-fd-stream 0 :input t :buffering :none
                                   :external-format :utf-8 :auto-close nil))
        (output (sb-sys:make-fd-stream 1 :output t :buffering :line
                                    :external-format :utf-8 :auto-close nil))
        (errors (sb-sys:make-fd-stream 2 :output t :buffering :line
                                    :external-format :utf-8 :auto-close nil)))
    (setf *standard-input* input *standard-output* output *error-output* errors
          *trace-output* errors
          *terminal-io* (make-two-way-stream input output)
          *query-io* *terminal-io* *debug-io* *terminal-io*))
  nil)

(defun launch-autolith (options arguments)
  "Call actual Autolith MAIN synchronously in this heap's original thread."
  (unless (eq sb-thread:*current-thread* (sb-thread:main-thread))
    (error "Graphical Autolith must start on the original main thread"))
  (asdf:load-system "lispterm/autolith")
  (let* ((pty (lispterm.pty:open-pty :rows (getf options :rows)
                                     :columns (getf options :columns)))
         (host nil)
         (diagnostic-fd (sb-posix:dup 2))
         (diagnostics (sb-sys:make-fd-stream diagnostic-fd :output t
                                           :buffering :line :auto-close t)))
    (unwind-protect
         (progn
           (finish-output *standard-output*)
           (finish-output *error-output*)
           (lispterm.pty:attach-slave-to-stdio pty :disposable t)
           (rebuild-terminal-streams)
           (export-terminal-name)
           (sb-posix:setenv "AUTOLITH_SESSION_STYLE" "direct" 1)
           ;; ASDF/Autolith bootstrap diagnostics retain a separate stream.
           (setf host (apply #'open :pty pty options))
           (uiop:symbol-call :lispterm.autolith :adopt-host host :hosted-main-p t)
           (let* ((package (find-package :lispterm.autolith))
                  (runtime-symbol (find-symbol "*AUTOMATIC-RUNTIME*" package))
                  (thread-symbol (find-symbol "*AUTOMATIC-MAIN-THREAD*" package))
                  (runtime (symbol-value (find-symbol "*RUNTIME*" package))))
             (progv (list runtime-symbol thread-symbol)
                 (list runtime sb-thread:*current-thread*)
               (format diagnostics "LISPTERM main pid=~D main-thread=~S tty0=~S tty1=~S tty2=~S session-style=~A~%"
                       (sb-posix:getpid)
                       (eq sb-thread:*current-thread* (sb-thread:main-thread))
                       (plusp (cffi:foreign-funcall "isatty" :int 0 :int))
                       (plusp (cffi:foreign-funcall "isatty" :int 1 :int))
                       (plusp (cffi:foreign-funcall "isatty" :int 2 :int))
                       (uiop:getenv "AUTOLITH_SESSION_STYLE"))
               (finish-output diagnostics)
               (uiop:symbol-call :autolith :main arguments))))
      ;; The slave remains the controlling terminal until process death. Closing
      ;; its master can SIGHUP this disposable process, so suppress HUP at exit.
      (sb-sys:enable-interrupt sb-unix:sighup :ignore)
      ; mallet:suppress no-ignore-errors -- each step of the way out is taken whatever the one before did
      (when host
        (ignore-errors (uiop:symbol-call :lispterm.autolith :forget-host host))
        (ignore-errors (close host)))
      ; mallet:suppress no-ignore-errors -- the diagnostics are closed whatever this does
      (ignore-errors (lispterm.pty:close-pty pty))
      (cl:close diagnostics))))

(defun display-failures (errors)
  "The display and display-close entries of HOST-ERRORS output, oldest first.
The window owner records them when it detaches after an error; a window the
user closed and a child that exited record neither."
  (reverse (remove-if-not (lambda (entry)
                            (member (getf entry :operation) '(:display :display-close)))
                          errors)))

(defun failure-line (entry)
  (format nil "common-term: ~(~A~) error: ~A" (getf entry :operation) (getf entry :message)))

(defun run-shell (options argv)
  "Run ARGV in a window until it exits or the window goes away, then close the
host and reap the child. Return the exit code: 1 after reporting display or
close errors on *ERROR-OUTPUT*, otherwise 0."
  (export-terminal-name)
  (let* ((host (apply #'open :argv argv options))
         (pty (session-pty (host-session host)))
         (close-error nil))
    (unwind-protect
         (progn
           (loop for status = (status host)
                 until (or (member (getf status :state) '(:closed :detached))
                           (member (getf status :process-state) '(:exited :signaled)))
                 do (sleep .05))
           (handler-case (close host)
             ;; The host closed; input the child never read goes with the window.
             (input-cancelled () nil)
             (error (condition) (setf close-error condition)))
           (let ((failures (display-failures (host-errors host))))
             (dolist (entry failures)
               (format *error-output* "~A~%" (failure-line entry)))
             (when close-error
               (format *error-output* "common-term: close error: ~A~%" close-error))
             (finish-output *error-output*)
             (if (or failures close-error) 1 0)))
      ;; A host whose display cannot close keeps its PTY and child. They are
      ;; ours alone, so hang up, kill if needed, and reap before leaving.
      (lispterm.pty:close-pty pty))))

(defun main (&optional (arguments (uiop:command-line-arguments)))
  "Start a graphical shell, or Autolith in the current SBCL image.
The shell ends this process with status 1 after a display or close error."
  (reload-on-signal)
  (unless (or (member "--no-init" (subseq arguments 0 (position "--" arguments :test #'string=))
                      :test #'string=)
              (plusp (length (uiop:getenv "COMTERM_NO_INIT"))))
    (load-configuration)
    (setf *reload-function* (configuration-reader arguments)))
  (setf *command-line* arguments)
  (multiple-value-bind (options autolith-p argv) (launcher-options arguments)
    (setf *launch-options*
          (remove "--autolith" (subseq arguments 0 (position "--" arguments :test #'string=))
                  :test #'string=))
    (unless (eq argv :help)
      (if autolith-p
          (launch-autolith options argv)
          (let ((code (run-shell options argv)))
            (unless (zerop code)
              (finish-output *standard-output*)
              ;; An owner whose display cannot close is still running: leave
              ;; without waiting for it.
              (sb-ext:exit :code code :abort t))))))
  nil)
