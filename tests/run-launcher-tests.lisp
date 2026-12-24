;;;; scripts/sbcl --script tests/run-launcher-tests.lisp [pure] [transport] [compositor]
;;;; No section name runs all three. The transport section replaces the X11
;;;; transport of this disposable image; the compositor section starts a private
;;;; headless compositor and runs bin/lispterm against it as a subprocess.
(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm/launcher")

(defpackage #:lispterm.launcher.tests (:use #:cl))
(in-package #:lispterm.launcher.tests)

(defparameter *root* (asdf:system-source-directory "lispterm"))
(defvar *checks* 0)

(defun check (name value &optional detail)
  (incf *checks*)
  (format t "~S~%" (list :check name :pass (not (null value)))) (finish-output)
  (unless value (error "Launcher check failed: ~S~@[ ~A~]" name detail)))

(defun eventually (function &optional (timeout 10))
  (let ((end (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (loop for value = (funcall function)
          when value return value
          when (> (get-internal-real-time) end) return nil
          do (sleep .02))))

;;; Owned child processes are identified by pid and kernel start time.

(defun process-fields (pid)
  "Fields of /proc/PID/stat from the state onward, or NIL without a process."
  (let ((stat (ignore-errors (uiop:read-file-string (format nil "/proc/~D/stat" pid)))))
    (when stat
      (remove "" (uiop:split-string (subseq stat (1+ (position #\) stat :from-end t))))
              :test #'equal))))
(defun process-parent (pid) (let ((fields (process-fields pid))) (and fields (parse-integer (second fields)))))
(defun process-start (pid) (nth 19 (process-fields pid)))
(defun process-live-p (pid start)
  "True while the process recorded as PID and START runs. A zombie has ended."
  (let ((fields (process-fields pid)))
    (and fields (equal start (nth 19 fields)) (string/= "Z" (first fields)))))
(defun kill-owned (pid start)
  (when (and pid (process-live-p pid start)) (sb-posix:kill pid sb-posix:sigkill)))

(defun read-pid (file)
  (let ((text (and (probe-file file) (ignore-errors (uiop:read-file-string file)))))
    (and text (parse-integer text :junk-allowed t))))

(defun child-argv (pidfile &key stubborn (then "exec sleep 300"))
  "A child that records its pid in PIDFILE. STUBBORN ignores the terminal hangup."
  (list "sh" "-c" (format nil "~:[~;trap '' HUP; ~]echo $$ > \"$0\"; ~A" stubborn then)
        (namestring pidfile)))

;;; Pure: which recorded errors mean that the window broke.

(defun pure-tests ()
  (check :default-decorations
         (null (getf (lispterm::launcher-options nil) :decorations)))
  (loop for (name value) in '(("auto" :auto) ("client" :client) ("none" :none))
        do (check (list :decorations name)
                  (eq value (getf (lispterm::launcher-options (list "--decorations" name)) :decorations))))
  (check :unknown-decorations
         (handler-case (progn (lispterm::launcher-options '("--decorations" "server")) nil)
           (error () t)))
  (let ((lispterm::*configuration* nil))
    (lispterm:configure :decorations :none)
    (check :configured-decorations
           (eq :none (getf (lispterm::launcher-options nil) :decorations)))
    (check :command-line-overrides-decorations
           (eq :auto (getf (lispterm::launcher-options '("--decorations" "auto")) :decorations))))
  (check :input-method-by-default (getf (lispterm::launcher-options nil) :input-method t))
  (loop for (name value) in '(("on" t) ("off" nil))
        do (check (list :input-method name)
                  (eq value (getf (lispterm::launcher-options (list "--input-method" name)) :input-method :unset))))
  (check :unknown-input-method-setting
         (handler-case (progn (lispterm::launcher-options '("--input-method" "fcitx")) nil)
           (error () t)))
  (let ((lispterm::*configuration* nil))
    (lispterm:configure :input-method nil)
    (check :configured-input-method
           (null (getf (lispterm::launcher-options nil) :input-method :unset)))
    (check :command-line-overrides-input-method
           (eq t (getf (lispterm::launcher-options '("--input-method" "on")) :input-method))))
  (check :default-window-class
         (equal "common-term" (getf (lispterm::launcher-options nil) :window-class)))
  (multiple-value-bind (options autolith argv)
      (lispterm::launcher-options
       (list "--backend" "wayland" "--class" "ct-custom" "--" "cmd" "--class" "child"))
    (declare (ignore autolith))
    (check :wayland-accepts-window-class
           (and (eq (getf options :backend) :wayland)
                (equal (getf options :window-class) "ct-custom")))
    (check :child-class-argument-passthrough (equal argv '("cmd" "--class" "child"))))
  (check :no-profile-option-by-default
         (null (getf (lispterm::launcher-options nil) :profile)))
  (let ((options (lispterm::launcher-options (list "--font" "/fonts/a.ttf" "--font-size" "18"))))
    (check :font-options
           (and (equal "/fonts/a.ttf" (getf options :font)) (= 18 (getf options :font-size)))))
  (let ((options (lispterm::launcher-options
                  (list "--bold-font" "/fonts/b.ttf" "--italic-font" "/fonts/i.ttf"
                        "--bold-italic-font" "/fonts/bi.ttf"))))
    (check :font-face-options
           (and (equal "/fonts/b.ttf" (getf options :bold-font))
                (equal "/fonts/i.ttf" (getf options :italic-font))
                (equal "/fonts/bi.ttf" (getf options :bold-italic-font)))))
  (let ((lispterm::*configuration* '()))
    (lispterm:configure :bold-font "/fonts/cb.otb" :italic-font "/fonts/ci.otb"
                        :bold-italic-font "/fonts/cbi.otb")
    (let ((options (lispterm::launcher-options (list "--italic-font" "/fonts/i.ttf"))))
      (check :configured-font-faces
             (and (equal "/fonts/cb.otb" (getf options :bold-font))
                  (equal "/fonts/i.ttf" (getf options :italic-font))
                  (equal "/fonts/cbi.otb" (getf options :bold-italic-font))))))
  (check :no-scrollbar-by-default (null (getf (lispterm::launcher-options nil) :scrollbar)))
  (let ((lispterm::*configuration* '()))
    (lispterm:configure :fallback-fonts '("Configured") :system-fallback t)
    (check :configured-fallback-fonts
           (let ((options (lispterm::launcher-options nil)))
             (and (equal '("Configured") (getf options :fallback-fonts))
                  (getf options :system-fallback))))
    (check :fallback-font-options-replace-them-in-order
           (equal '("First One" "/fonts/2.ttf")
                  (getf (lispterm::launcher-options
                         (list "--fallback-font" "First One" "--fallback-font" "/fonts/2.ttf"))
                        :fallback-fonts))))
  (check :no-fallback-by-default
         (let ((options (lispterm::launcher-options nil)))
           (not (or (getf options :fallback-fonts) (getf options :system-fallback)))))
  (check :emoji-font-option
         (equal "Noto Color Emoji"
                (getf (lispterm::launcher-options (list "--emoji-font" "Noto Color Emoji")) :emoji-font)))
  (check :font-feature-options-replace-the-configured-ones-in-order
         (let ((lispterm::*configuration* (list :font-features '("zero") :ligatures :never)))
           (and (equal '("zero") (getf (lispterm::launcher-options nil) :font-features))
                (eq :never (getf (lispterm::launcher-options nil) :ligatures))
                (equal '("-liga" "ss01")
                       (getf (lispterm::launcher-options
                              (list "--font-feature" "-liga" "--font-feature" "ss01"))
                             :font-features))
                (eq :always (getf (lispterm::launcher-options (list "--ligatures" "always"))
                                  :ligatures)))))
  (check :ligatures-option-names-a-mode
         (and (null (getf (lispterm::launcher-options nil) :ligatures))
              (handler-case (progn (lispterm::launcher-options (list "--ligatures" "sometimes")) nil)
                (error () t))))
  (check :font-configuration-carries-features-and-ligatures
         (equal '(:font-features ("ss01") :ligatures :cursor)
                (lispterm::font-configuration '(:font-features ("ss01") :ligatures :cursor))))
  (check :system-fallback-option
         (getf (lispterm::launcher-options (list "--system-fallback")) :system-fallback))
  (check :no-font-option-by-default
         (null (getf (lispterm::launcher-options (list "--no-init")) :font)))
  (let ((directory (uiop:ensure-directory-pathname
                    (uiop:run-program '("mktemp" "-d") :output '(:string :stripped t))))
        (saved (uiop:getenv "COMTERM_CONFIG_DIR")))
    (flet ((write-file (name text)
             (with-open-file (out (merge-pathnames name directory) :direction :output
                                                                  :if-exists :supersede)
               (write-string text out))))
      (unwind-protect
           (progn
             (setf (uiop:getenv "COMTERM_CONFIG_DIR") (namestring directory))
             (write-file "custom.lisp"
                         "(common-term:configure :font \"/fonts/saved.pcf\" :rows 40 :settings '(:scroll-on-key nil))")
             (write-file "init.lisp"
                         "(common-term:configure :font \"/fonts/mine.ttf\" :font-size 20 :profile :vt220 :settings '(:scroll-on-output nil))")
             (lispterm::load-configuration)
             (let* ((options (lispterm::launcher-options nil))
                    (profile (getf options :profile)))
               (check :init-file-has-the-last-word (equal "/fonts/mine.ttf" (getf options :font)))
               (check :custom-file-is-kept-where-init-is-silent (= 40 (getf options :rows)))
               (check :init-file-sets-other-options (= 20 (getf options :font-size)))
               (check :init-file-names-a-profile
                      (= 220 (lispterm.engine:profile-setting profile :terminal-id)))
               (check :settings-of-both-files-apply
                      (not (or (lispterm.engine:profile-setting profile :scroll-on-key)
                               (lispterm.engine:profile-setting profile :scroll-on-output)))))
             (let* ((options (lispterm::launcher-options
                              (list "--font" "/fonts/now.otb" "--rows" "12" "--profile" "vt100"
                                    "--set" "scroll-on-key=true")))
                    (profile (getf options :profile)))
               (check :command-line-overrides-the-init-files
                      (and (equal "/fonts/now.otb" (getf options :font)) (= 12 (getf options :rows))
                           (= 100 (lispterm.engine:profile-setting profile :terminal-id))
                           (lispterm.engine:profile-setting profile :scroll-on-key)
                           (not (lispterm.engine:profile-setting profile :scroll-on-output)))))
             (write-file "init.lisp"
                         "(common-term:configure :keys '(\"C-S-c\" nil \"F5\" :paste)) (common-term:bind-key \"C-S-Up\" :scroll-line-up)")
             (lispterm::load-configuration)
             (check :init-file-binds-keys
                    (let ((bindings (common-term:key-bindings)))
                      (and (null (assoc "C-S-c" bindings :test #'equal))
                           (equal '("F5" :paste) (assoc "F5" bindings :test #'equal))
                           (equal '("C-S-Up" :scroll-line-up) (assoc "C-S-Up" bindings :test #'equal))
                           (equal '("C-S-v" :paste) (assoc "C-S-v" bindings :test #'equal)))))
             (check :keys-are-no-window-option
                    (null (getf (lispterm::launcher-options nil) :keys)))
             (write-file "init.lisp"
                         "(common-term:configure :link-command '(\"browser\") :link-schemes '(\"gemini\") :bell-command nil)")
             (lispterm::load-configuration)
             (check :init-file-names-programs
                    (and (equal '("browser") (lispterm::window-option :link-command))
                         (equal '("gemini") (lispterm::window-option :link-schemes))
                         (eq :auto (lispterm::window-option :notification-command))
                         (eq :absent (getf (lispterm::launcher-options nil) :link-command :absent))))
             (write-file "init.lisp" "(common-term:configure :link-command \"browser %s\")")
             (check :a-command-line-is-no-command
                    (search "must be a list of strings"
                            (with-output-to-string (*error-output*) (lispterm::load-configuration))))
             (check :loading-again-forgets-old-programs
                    (equal '("xdg-open") (lispterm::window-option :link-command)))
             (write-file "init.lisp"
                         "(common-term:configure :scrollbar t :search-regexp t :keys '(\"M-s\" :search))")
             (lispterm::load-configuration)
             (let ((options (lispterm::launcher-options nil)))
               (check :init-file-asks-for-a-scrollbar (eq t (getf options :scrollbar)))
               (check :init-file-chooses-regexps (eq t (getf options :search-regexp)))
               (check :init-file-binds-search
                      (equal '("M-s" :search)
                             (assoc "M-s" (common-term:key-bindings) :test #'equal))))
             (write-file "init.lisp" "(common-term:configure :rows 50) (error \"broken\")")
             (let ((*error-output* (make-broadcast-stream)))
               (lispterm::load-configuration))
             (check :loading-again-forgets-old-bindings (null lispterm::*key-bindings*))
             (check :error-in-an-init-file-keeps-what-came-before
                    (= 50 (getf (lispterm::launcher-options nil) :rows))))
        (setf lispterm::*configuration* '())
        (setf (uiop:getenv "COMTERM_CONFIG_DIR") (or saved ""))
        (uiop:delete-directory-tree directory :validate t))))
  (let ((saved (mapcar (lambda (name) (cons name (uiop:getenv name)))
                       '("TERM" "COLORTERM" "TERMINFO_DIRS" "LISPTERM_TERMINFO")))
        (default (lispterm.engine:terminal-name)))
    (unwind-protect
         (progn
           (sb-posix:setenv "LISPTERM_TERMINFO" "/built" 1)
           (sb-posix:setenv "TERMINFO_DIRS" "/system" 1)
           (lispterm::export-terminal-name)
           (check :default-term-and-search-path
                  (and (equal "xterm-256color" (uiop:getenv "TERM"))
                       (equal "/system" (uiop:getenv "TERMINFO_DIRS"))))
           (lispterm:configure :term "common-term")
           (check :term-is-not-a-window-option
                  (eq :absent (getf (lispterm::launcher-options nil) :term :absent)))
           (lispterm::export-terminal-name)
           (check :configured-term
                  (and (equal "common-term" (uiop:getenv "TERM"))
                       (equal "common-term" (lispterm.engine:terminal-name))))
           (check :configured-term-is-looked-for-first
                  (equal "/built:/system" (uiop:getenv "TERMINFO_DIRS")))
           (sb-posix:unsetenv "TERMINFO_DIRS")
           (lispterm::export-terminal-name)
           (check :default-terminfo-directories-stay (equal "/built:" (uiop:getenv "TERMINFO_DIRS"))))
      (setf lispterm::*configuration* '() (lispterm.engine:terminal-name) default)
      (loop for (name . value) in saved
            do (if value (sb-posix:setenv name value 1) (sb-posix:unsetenv name)))))
  (let ((profile (getf (lispterm::launcher-options
                        (list "--profile" "vt220" "--set" "c1-transmission=8bit"
                              "--set" "disallowed-window-ops=none"))
                       :profile)))
    (check :profile-option-selects-a-named-profile
           (= 220 (lispterm.engine:profile-setting profile :terminal-id)))
    (check :set-option-overrides-profile-settings
           (and (eq :8bit (lispterm.engine:profile-setting profile :c1-transmission))
                (null (lispterm.engine:profile-setting profile :disallowed-window-ops)))))
  (check :terminal-id-option-overrides-the-default-profile
         (= 520 (lispterm.engine:profile-setting
                 (getf (lispterm::launcher-options (list "--terminal-id" "520")) :profile)
                 :terminal-id)))
  (dolist (arguments '(("--profile" "vt999") ("--set" "terminal-id") ("--set" "no-such=1")
                       ("--set" "terminal-id=421") ("--profile")
                       ("--profile" "vt220" "--set" "operating-level=64")))
    (check (list :rejects arguments)
           (handler-case (progn (lispterm::launcher-options arguments) nil)
             (error () t))))
  (check :help-lists-profiles-and-settings
         (let ((text (with-output-to-string (*standard-output*)
                       (lispterm::launcher-options (list "--help")))))
           (and (search "--profile" text) (search "vt525" text)
                (search "decrqss-valid-flag" text))))
  (check :missing-window-class-value
         (handler-case (progn (lispterm::launcher-options (list "--class")) nil)
           (error () t)))
  (let* ((ring (list (list :time 4 :operation :display-close :message "close failed")
                     (list :time 3 :operation :display :message "connection lost")
                     (list :time 2 :operation :pty :message "read failed")
                     (list :time 1 :operation :input-cancelled :message "cancelled")))
         (failures (lispterm::display-failures ring)))
    (check :display-failures-oldest-first
           (equal '(:display :display-close) (mapcar (lambda (entry) (getf entry :operation)) failures)))
    (check :ordinary-errors-are-not-display-failures
           (null (lispterm::display-failures (cddr ring))))
    (check :no-errors-no-failures (null (lispterm::display-failures nil)))
    (check :failure-line
           (equal "common-term: display error: connection lost"
                  (lispterm::failure-line (first failures))))))

;;; Transport: the real host, PTY and child on a fake display transport.

(defvar *poll* (constantly nil) "Called by every fake poll: returns events or signals.")
(defvar *fail-close* nil)
(defmethod lispterm.display:backend-open ((backend (eql :x11)) display)
  (declare (ignore backend display)))
(defmethod lispterm.display:backend-close ((backend (eql :x11)) display)
  (declare (ignore backend display))
  (when *fail-close*
    (error 'lispterm.display:display-error :detail "Injected native close failure")))
(defmethod lispterm.display:backend-poll ((backend (eql :x11)) display timeout)
  (declare (ignore backend display timeout))
  (funcall *poll*))
(defmethod lispterm.display:backend-blit ((backend (eql :x11)) display framebuffer rectangles)
  (declare (ignore backend display framebuffer rectangles)))
(defmethod lispterm.display:backend-set-title ((backend (eql :x11)) display title)
  (declare (ignore backend display title)))

(defun run-fake-shell (directory name &key stubborn then poll fail-close)
  "Run the launcher's shell path; POLL acts once the child has recorded its pid.
Return the exit code, the launcher's stderr text, and whether the child is gone."
  (let* ((pidfile (merge-pathnames (format nil "~(~A~).pid" name) directory))
         (errors (make-string-output-stream))
         (pid nil) (start nil))
    (setf *fail-close* fail-close
          *poll* (lambda ()
                   (when (and poll (or pid (setf pid (read-pid pidfile))))
                     (unless start (setf start (process-start pid)))
                     (funcall poll))))
    (unwind-protect
         (let ((code (let ((*error-output* errors))
                       (lispterm::run-shell '(:backend :x11 :renderer :cpu :rows 5 :columns 20)
                                            (child-argv pidfile :stubborn stubborn
                                                                :then (or then "exec sleep 300"))))))
           (values code (get-output-stream-string errors)
                   (and (read-pid pidfile) (not (process-fields (read-pid pidfile))))))
      (setf *poll* (constantly nil) *fail-close* nil)
      ;; A display that could not close keeps its owner; release it now.
      (loop for host being the hash-values of lispterm::*hosts*
            do (ignore-errors (lispterm:close host)))
      (kill-owned pid start))))

(defun transport-tests ()
  (let ((directory (merge-pathnames (format nil ".build/launcher-tests-~D/" (sb-posix:getpid)) *root*)))
    (ensure-directories-exist directory)
    (unwind-protect
         (flet ((lost () (error 'lispterm.display:display-connection-lost
                                :detail "Injected transport loss"))
                (closed () (list (lispterm.display:make-close-event))))
           (multiple-value-bind (code errors gone-p) (run-fake-shell directory :user-close :poll #'closed)
             (check :user-close-exits-zero (eql 0 code))
             (check :user-close-is-silent (equal "" errors) errors)
             (check :user-close-reaps-child gone-p))
           (multiple-value-bind (code errors gone-p) (run-fake-shell directory :child-exit :then "exit 3")
             (check :child-exit-exits-zero (eql 0 code))
             (check :child-exit-is-silent (equal "" errors) errors)
             (check :child-exit-reaps-child gone-p))
           (multiple-value-bind (code errors gone-p) (run-fake-shell directory :display-error :poll #'lost)
             (check :display-error-exits-nonzero (eql 1 code))
             (check :display-error-is-printed
                    (search "common-term: display error: Display: Injected transport loss" errors) errors)
             (check :display-error-reaps-child gone-p))
           ;; The display cannot close either, and the child ignores the hangup.
           (multiple-value-bind (code errors gone-p)
               (run-fake-shell directory :close-failure :poll #'lost :fail-close t :stubborn t)
             (check :close-failure-exits-nonzero (eql 1 code))
             (check :close-failure-prints-display-error
                    (search "common-term: display error: Display: Injected transport loss" errors) errors)
             (check :close-failure-prints-display-close-error
                    (search "common-term: display-close error: Display: Injected native close failure" errors)
                    errors)
             (check :close-failure-prints-close-error (search "common-term: close error: " errors) errors)
             (check :close-failure-reaps-stubborn-child gone-p))
           (check :no-host-left (null (lispterm:status))))
      (uiop:delete-directory-tree directory :validate t))))

;;; Compositor: bin/lispterm as a subprocess of a private headless compositor.

(defun fixture (name &rest arguments)
  (apply #'uiop:symbol-call :lispterm.gpu.tests name arguments))
(defun swaymsg (&rest arguments)
  (fixture :fixture-command
           (list* (format nil "SWAYSOCK=~A" (uiop:getenv "SWAYSOCK")) "swaymsg" arguments)
           :ignore-error-status t))

(defun run-lispterm (directory name event &key stubborn (launcher "bin/lispterm"))
  "Start bin/lispterm, wait for its window and child, call EVENT with the window
title, and wait for the exit. Return exit code, stderr text, and child liveness."
  (let* ((title (format nil "launcher-~(~A~)-~D" name (sb-posix:getpid)))
         (pidfile (merge-pathnames (format nil "~(~A~).pid" name) directory))
         (stdout (merge-pathnames (format nil "~(~A~).stdout" name) directory))
         (stderr (merge-pathnames (format nil "~(~A~).stderr" name) directory))
         (process (uiop:launch-program
                    (append (list (namestring (merge-pathnames launcher *root*))
                                 "--backend" "wayland" "--title" title "--rows" "10" "--columns" "40" "--")
                           (child-argv pidfile :stubborn stubborn))
                   :input nil :output stdout :error-output stderr))
         (launcher (uiop:process-info-pid process))
         (pid nil) (start nil))
    (unwind-protect
         (progn
           (check (list name :window-mapped)
                  (eventually (lambda () (and (uiop:process-alive-p process)
                                              (search title (swaymsg "-t" "get_tree" "-r"))))
                              90)
                  stderr)
           (check (list name :child-started) (setf pid (eventually (lambda () (read-pid pidfile)))))
           (setf start (process-start pid))
           (check (list name :child-owned-by-launcher) (eql launcher (process-parent pid)))
           (sleep 1)                    ; frames are presented before the event
           (check (list name :launcher-running) (uiop:process-alive-p process) stderr)
           (funcall event title)
           (check (list name :launcher-exited)
                  (eventually (lambda () (not (uiop:process-alive-p process))) 30))
           (let ((code (uiop:wait-process process))
                 (errors (uiop:read-file-string stderr)))
             (format t "LAUNCHER ~(~A~) exit=~D child-live=~S stdout=~A stderr=~A~%~A"
                     name code (process-live-p pid start) stdout stderr errors)
             (values code errors (process-live-p pid start))))
      (when (uiop:process-alive-p process) (uiop:terminate-process process :urgent t))
      (uiop:wait-process process)
      (kill-owned pid start))))

(defun compositor-tests ()
  (dolist (name '("DISPLAY" "WAYLAND_DISPLAY" "WAYLAND_SOCKET"))
    (check (list :no-inherited-endpoint name) (not (uiop:getenv name))))
  (dolist (file '("registry" "fixture-tests" "direct-compositor"))
    (load (merge-pathnames (format nil "tests/gpu/~A.lisp" file) *root*)))
  (fixture :call-with-direct-compositor
           (lambda (directory)
             (multiple-value-bind (code errors live-p)
                 (run-lispterm directory :window-close
                                (lambda (title)
                                  (check :common-term-app-id
                                         (search "common-term" (swaymsg "-t" "get_tree" "-r")))
                                  (swaymsg (format nil "[title=\"~A\"] kill" title)))
                                :launcher "bin/common-term")
                (check :window-close-exits-zero (eql 0 code))
                (check :window-close-prints-no-error (not (search "common-term:" errors)) errors)
               (check :window-close-child-gone (not live-p)))
             (multiple-value-bind (code errors live-p)
                 (run-lispterm directory :disconnect
                               (lambda (title) (declare (ignore title)) (swaymsg "exit"))
                               :stubborn t)
               (check :disconnect-exits-nonzero (and (integerp code) (plusp code)) code)
               (check :disconnect-prints-display-error (search "common-term: display error: " errors) errors)
               (check :disconnect-child-gone (not live-p))))))

(handler-case
    (let ((sections (or (uiop:command-line-arguments) '("pure" "transport" "compositor"))))
      (dolist (section sections)
        (cond ((equal section "pure") (pure-tests))
              ((equal section "transport") (transport-tests))
              ((equal section "compositor") (compositor-tests))
              (t (error "Unknown launcher test section ~S" section))))
      (format t "launcher PASS ~D checks ~{~A~^ ~}~%" *checks* sections))
  (error (condition)
    (format *error-output* "Launcher verification failed: ~A~%" condition)
    (uiop:quit 1)))
