;;;; Reading the init files again while windows are open. Whoever asks only sets a
;;;; flag, so a signal handler can. One window owner then reads the files, and
;;;; each applies the result to its own window.
(in-package #:lispterm)

(defvar *reload-function* nil
  "Called to read the init files again. It returns the settings to apply, a new
plist of :PROFILE, :COLORS, :SCROLLBAR and :SEARCH-REGEXP, or NIL to leave every window as it is.")
(defvar *reload-requested-p* nil)
(defvar *reload-lock* (sb-thread:make-mutex :name "common-term reload"))
(defvar *settings* nil "What the latest reload returned.")
(defvar *settings-hooks* '()
  "Functions of a host and the settings, called on the owner of its window after
a reload, for what the settings change beyond the screen: its font, for one.")

(defun reload-configuration ()
  "Have the open windows read custom.lisp and init.lisp again and follow them."
  (setf *reload-requested-p* t))

(defun session-request-reload (session)
  (declare (ignore session))
  (reload-configuration))

(defun read-configuration-again (host)
  (when (shiftf *reload-requested-p* nil)
    (handler-case
        (let ((settings (and *reload-function* (funcall *reload-function*))))
          (when settings (setf *settings* settings)))
      (error (condition)
        (format *error-output* "common-term: the configuration stays as it was: ~A~%" condition)
        (host-record-error host :reload condition)))))

(defun apply-settings (host settings)
  (let ((session (host-session host)))
    (sb-thread:with-mutex ((session-lock session))
      (session-change-profile session (getf settings :profile))
      (session-set-view-options session (getf settings :scrollbar) (getf settings :search-regexp))
      (session-set-colors session (getf settings :colors))))
  (dolist (hook *settings-hooks*) (funcall hook host settings)))

(defun follow-configuration (host)
  "Read the init files if that was asked for, and apply what the last reading gave.
Call on the window owner, without locks."
  (when *reload-requested-p*
    (sb-thread:with-mutex (*reload-lock* :wait-p nil)
      (read-configuration-again host)))
  (let ((settings *settings*))
    (unless (eq settings (host-settings host))
      (setf (host-settings host) settings)
      (handler-case (apply-settings host settings)
        (error (condition) (host-record-error host :reload condition))))))
