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

(defun native-directory (path)
  "PATH as the pathname of an existing directory, or NIL. Nothing in PATH is special."
  (and (plusp (length path)) (char= #\/ (char path 0)) (not (find #\Nul path))
       (let ((directory (sb-ext:parse-native-namestring path nil *default-pathname-defaults*
                                                        :as-directory t)))
         ; mallet:suppress no-ignore-errors -- a program may name anything as its directory
         (and (ignore-errors (uiop:directory-exists-p directory)) directory))))

;; SB-EXT:POSIX-ENVIRON signals an error where a value is not UTF-8.
(defun environment-entries ()
  "The NAME=VALUE strings of the environment, with ? for what is not UTF-8."
  (loop with environ = (sb-alien:extern-alien "environ" (* sb-sys:system-area-pointer))
        for index from 0
        for entry = (sb-alien:deref environ index)
        until (zerop (sb-sys:sap-int entry))
        collect (sb-ext:octets-to-string
                 (coerce (loop for offset from 0
                               for octet = (sb-sys:sap-ref-8 entry offset)
                               until (zerop octet) collect octet)
                         '(vector (unsigned-byte 8)))
                 :external-format '(:utf-8 :replacement #\?))))

(defun variable-value (name entries)
  (loop for entry in entries
        for equals = (position #\= entry)
        when (and equals (string= name (subseq entry 0 equals))) return (subseq entry (1+ equals))))

(defun recorded-value (text)
  "TEXT with \\\\ and \\n read as scripts/caller-environment writes them."
  (with-output-to-string (out)
    (loop with escaped-p = nil
          for char across text
          do (cond (escaped-p (write-char (if (char= char #\n) #\Newline char) out)
                              (setf escaped-p nil))
                   ((char= char #\\) (setf escaped-p t))
                   (t (write-char char out))))))

(defun caller-environment ()
  "What to change in the environment for a program the terminal starts, as a list of
(NAME . VALUE) with NIL for a variable to unset. The start scripts change some for the
terminal alone and record what their caller had."
  (let ((record (variable-value "COMTERM_CALLER_ENVIRONMENT" (environment-entries))))
    (when record
      (cons (list "COMTERM_CALLER_ENVIRONMENT")
            (loop for line in (remove-duplicates (uiop:split-string record :separator '(#\Newline))
                                                 :test #'string=)
                  for equals = (position #\= line)
                  unless (string= line "")
                    collect (cons (subseq line 0 equals)
                                  (and equals (recorded-value (subseq line (1+ equals))))))))))

(defun changed-environment (changes)
  (append (loop for (name . value) in changes when value collect (format nil "~A=~A" name value))
          (remove-if (lambda (entry)
                       (assoc (subseq entry 0 (position #\= entry)) changes :test #'string=))
                     (environment-entries))))

(defun find-program (name)
  "Whether the program NAME is on the PATH of the programs the terminal starts."
  (loop with path = (variable-value "PATH" (changed-environment (caller-environment)))
        for directory in (uiop:split-string (or path "") :separator ":")
        thereis (and (string/= directory "")
                     (probe-file (sb-ext:parse-native-namestring
                                  (format nil "~A/~A" directory name))))))

(defun start-program (argv &key directory output-p)
  "Start ARGV on its own, in DIRECTORY if that is given, and return its process. With
OUTPUT-P what it prints can be read from there."
  (apply #'sb-ext:run-program (first argv) (rest argv)
         :environment (changed-environment (caller-environment))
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
