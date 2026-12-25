;;;; Showing desktop notifications through notify-send or gdbus, or a program the user
;;;; names. Text from the terminal is only ever an argument, never part of a command line.
(in-package #:lispterm)

(defun notifier ()
  "How notifications are shown: :NOTIFY-SEND, :GDBUS, the user's own command, or NIL."
  (let ((command (window-option :notification-command)))
    (cond ((not (eq command :auto)) command)
          ((find-program "notify-send") :notify-send)
          ((find-program "gdbus") :gdbus))))

(defun markup-text (text)
  "TEXT as the body of a notification, in which <, > and & mean markup."
  (with-output-to-string (out)
    (loop for char across text
          do (case char
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\& (write-string "&amp;" out))
               (t (write-char char out))))))

(defun escaped-text (text characters)
  "TEXT with a backslash before each of CHARACTERS."
  (with-output-to-string (out)
    (loop for char across text
          do (when (find char characters) (write-char #\\ out))
             (write-char char out))))

(defun notify-send-command (notification &key follow-p replace)
  "FOLLOW-P has it stay until the notification closes, and print the number the desktop
gave it and then what the user did. REPLACE is the number of the one this replaces."
  (destructuring-bind (&key title body (urgency 1) expire report-p &allow-other-keys) notification
    `("notify-send" "--app-name=common-term"
      ,(format nil "--urgency=~A" (elt '("low" "normal" "critical") urgency))
      ,@(when expire (list (format nil "--expire-time=~D" expire)))
      ,@(when replace (list (format nil "--replace-id=~A" replace)))
      ,@(when follow-p '("--print-id" "--wait"))
      ,@(when (and follow-p report-p) '("--action=default=Open"))
      "--" ,title
      ;; notify-send reads C escapes in the body.
      ,@(unless (string= body "") (list (escaped-text (markup-text body) "\\"))))))

(defun gdbus-command (notification)
  "The arguments of Notify are GVariant text, in which strings are quoted."
  (destructuring-bind (&key title body (urgency 1) expire &allow-other-keys) notification
    (flet ((quoted (text)
             (format nil "'~A'" (substitute #\Space #\Newline (escaped-text text "\\'")))))
      (list "gdbus" "call" "--session" "--dest" "org.freedesktop.Notifications"
            "--object-path" "/org/freedesktop/Notifications"
            "--method" "org.freedesktop.Notifications.Notify"
            "'common-term'" "uint32 0" "''" (quoted title) (quoted (markup-text body)) "@as []"
            (format nil "{'urgency': <byte ~D>}" urgency) (format nil "int32 ~D" (or expire -1))))))

(defun notification-command (notifier notification &rest options)
  (case notifier
    (:notify-send (apply #'notify-send-command notification options))
    (:gdbus (gdbus-command notification))
    (t (append notifier (list (getf notification :title) (getf notification :body))))))

;;; Notifications whose fate the application may ask for

(defstruct shown-notification
  "One that notify-send waits for. OUTPUT is what it printed so far."
  id process report-p close-report-p (output (make-string-output-stream)) (lines '()))

(defparameter *maximum-shown-notifications* 32
  "Beyond this many, notifications are shown without waiting for what becomes of them.")

(defun read-shown-notification (shown)
  "Take what notify-send has printed, without waiting for more."
  (let ((stream (sb-ext:process-output (shown-notification-process shown))))
    (loop for char = (read-char-no-hang stream nil nil)
          while char
          do (if (char= char #\Newline)
                 (setf (shown-notification-lines shown)
                       (append (shown-notification-lines shown)
                               (list (get-output-stream-string (shown-notification-output shown)))))
                 (write-char char (shown-notification-output shown))))))

(defun desktop-number (shown)
  "The number the desktop gave the notification, or NIL while it is not known."
  (let ((line (first (shown-notification-lines shown))))
    (and line (plusp (length line)) (every #'digit-char-p line) line)))

(defun close-shown-notification (shown)
  "Take the notification off the desktop. notify-send does so when interrupted."
  ; mallet:suppress no-ignore-errors -- the process may have ended by itself
  (ignore-errors (sb-ext:process-kill (shown-notification-process shown) sb-posix:sigint)))
