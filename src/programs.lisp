;;;; What the user configured beyond the terminal profile, and the programs the window
;;;; starts: to open links, show notifications, ring the bell and open windows.
(in-package #:lispterm)

(defparameter *default-window-options*
  '(:link-command ("xdg-open")
    :link-schemes ("http" "https" "file" "mailto")
    :notification-command :auto
    :bell-command nil
    :new-window-command :auto)
  "The options of CONFIGURE that apply while a window runs. A command is a list of the
program and its arguments, which no shell ever sees, or NIL for none. More arguments
are added at its end. :AUTO finds a suitable program.")

(defvar *window-options* '() "Those the user set, which hide the default ones.")

(defun window-option-p (name) (and (member name *default-window-options*) t))

(defun window-option (name)
  (getf *window-options* name (getf *default-window-options* name)))

(defun string-list-p (value) (and (listp value) (every #'stringp value)))

(defun set-window-option (name value)
  (unless (or (string-list-p value)
              (and (eq value :auto) (eq :auto (getf *default-window-options* name))))
    (error "~S must be a list of strings~:[~;, or :auto~], not ~S" name
           (eq :auto (getf *default-window-options* name)) value))
  (setf (getf *window-options* name) value))

(defun find-program (name)
  "Whether the program NAME is on PATH."
  (loop for directory in (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":")
        thereis (and (string/= directory "")
                     (probe-file (sb-ext:parse-native-namestring
                                  (format nil "~A/~A" directory name))))))

(defun native-directory (path)
  "PATH as the pathname of an existing directory, or NIL. Nothing in PATH is special."
  (and (plusp (length path)) (char= #\/ (char path 0)) (not (find #\Nul path))
       (let ((directory (sb-ext:parse-native-namestring path nil *default-pathname-defaults*
                                                        :as-directory t)))
         (and (ignore-errors (uiop:directory-exists-p directory)) directory))))

(defun start-program (argv &key directory output-p)
  "Start ARGV on its own, in DIRECTORY if that is given, and return its process. With
OUTPUT-P what it prints can be read from there."
  (apply #'sb-ext:run-program (first argv) (rest argv)
         :search t :wait nil :input nil :output (if output-p :stream nil) :error nil
         (when directory (list :directory directory))))

;;; An application can ask for programs to be started faster than anyone wants them.

(defstruct (allowance (:constructor make-allowance (limit interval &aux (left limit))))
  "Lets LIMIT things through at once, and one more every INTERVAL seconds."
  limit interval left (since 0))

(defun allow-p (allowance now)
  "Whether one more thing may happen at NOW, a time in seconds."
  (with-accessors ((limit allowance-limit) (interval allowance-interval)
                   (left allowance-left) (since allowance-since))
      allowance
    (let ((earned (max 0 (floor (- now since) interval))))
      (setf left (min limit (+ left earned))
            since (if (= left limit) now (+ since (* earned interval))))
      (when (plusp left) (decf left) t))))

;;; Starting another window

(defvar *launch-options* '()
  "The command line options this program was started with, without the shell's command.")

(defun new-window-command ()
  (let ((command (window-option :new-window-command)))
    (if (eq command :auto)
        (cons (let ((program (uiop:getenv "COMTERM_PROGRAM")))
                (if (plusp (length program)) program
                    (namestring (asdf:system-relative-pathname "lispterm" "bin/common-term"))))
              *launch-options*)
        command)))

(defun local-host-p (host)
  "Whether HOST, as a URL names it, is this machine. NIL stands for no name."
  (or (null host)
      (flet ((short (name) (subseq name 0 (position #\. name))))
        (let ((own (machine-instance)))
          (or (string-equal host "") (string-equal host "localhost") (string-equal host own)
              ;; One of them may lack the domain.
              (and (string-equal (short host) (short own))
                   (or (string-equal host (short host)) (string-equal own (short own)))))))))
