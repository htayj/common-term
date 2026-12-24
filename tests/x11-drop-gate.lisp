;;;; Drops, pings and window properties on a private Xvfb. A second client is the
;;;; source of the drags (XDND) and stands in for the window manager; what the
;;;; application reads from its terminal is what is checked.
(defpackage #:lispterm.x11-drop.gate
  (:use #:cl) (:export #:run) (:local-nicknames (#:x11 #:lispterm.display.x11)))
(in-package #:lispterm.x11-drop.gate)

(defvar *directory*)
(defvar *display-name*)
(defvar *host*)
(defvar *window*)
(defvar *peer* nil "The source of the drags: a display of its own.")
(defvar *messages* nil "Client messages the peer got, newest first, as (type . data).")
(defvar *offers* nil "What the peer gives for each type of XdndSelection.")
(defvar *read* 0)
(defvar *checks* 0)
(defvar *failures* 0)

(defun check (label expected actual)
  (incf *checks*)
  (let ((ok (equalp expected actual)) (*print-pretty* nil))
    (unless ok (incf *failures*))
    (format t "~&(~:[:FAIL~;:ok~] ~S~@[ :expected ~S~]~:[~; :actual ~S~])~%"
            ok label (unless ok expected) (not ok) actual)))

(defun state () (ltd:display-backend-state *peer*))
(defun client () (x11::x-state-client (state)))
(defun peer-window () (x11::x-state-window (state)))
(defun atom-of (name) (x11::atom-id (client) name))
(defun name-of (atom)
  (map 'string #'code-char (xclhb:get-atom-name-reply-name (xclhb:get-atom-name-sync (client) atom))))

(defun wait-until (predicate &optional (seconds 3))
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        do (ltd:poll-events *peer* :timeout .01)
        thereis (funcall predicate)
        while (< (get-internal-real-time) deadline)))

(defun open-peer ()
  (setf *peer* (ltd:open-display :backend :x11 :renderer :cpu :display-name *display-name*
                                 :window-class "source" :columns 10 :rows 2)
        *messages* nil)
  (xclhb:set-event-handler (client) 33
    (lambda (event)
      (push (cons (xclhb:client-message-event-type event)
                  (coerce (xclhb:client-message-event-data event) 'list))
            *messages*)))
  (xclhb:set-event-handler (client) 30 #'give-offer))

(defun give-offer (event)
  "Answer a request for XdndSelection with the text offered as its target."
  (let* ((target (xclhb:selection-request-event-target event))
         (text (cdr (assoc target *offers*)))
         (property (xclhb:selection-request-event-property event)))
    (when text
      (let ((octets (babel:string-to-octets text :encoding :utf-8)))
        (xclhb:change-property (client) 0 (xclhb:selection-request-event-requestor event) property
                               target 8 (length octets) octets)))
    (x11::send-selection-notify (state) event (if text property 0))
    (xclhb:flush (client))))

(defun send (name &rest data)
  (x11::send-client-message (state) *window* *window* (atom-of name)
                            (append data (make-list (- 5 (length data)) :initial-element 0))))

(defun message (name)
  "The data of the next message NAME from the terminal."
  (let ((type (atom-of name)) (found nil))
    (wait-until (lambda () (setf found (assoc type *messages*))))
    (setf *messages* (remove found *messages*))
    (rest found)))

(defun input ()
  (with-open-file (stream (merge-pathnames "input" *directory*) :element-type '(unsigned-byte 8))
    (let ((octets (make-array (max 0 (- (file-length stream) *read*)) :element-type '(unsigned-byte 8))))
      (file-position stream *read*)
      (read-sequence octets stream)
      (babel:octets-to-string octets :encoding :utf-8))))
(defun check-input (label expected)
  (wait-until (lambda () (string= expected (input))) 2)
  (let ((read (input)))
    (incf *read* (length (babel:string-to-octets read :encoding :utf-8)))
    (check label expected read)))
(defun pasted (text) (format nil "~c[200~~~A~c[201~~" #\Esc text #\Esc))

(defun enter (offers &key (version 5) listed-p)
  "Start a drag of OFFERS, pairs of types and texts, and move it over the terminal."
  (let ((atoms (mapcar (lambda (offer) (atom-of (car offer))) offers)))
    (setf *offers* (mapcar #'cons atoms (mapcar #'cdr offers)))
    (xclhb:set-selection-owner (client) (peer-window) (atom-of "XdndSelection") 0)
    (when listed-p
      (xclhb:change-property (client) 0 (peer-window) (atom-of "XdndTypeList") xclhb:+atom--atom+ 32
                             (length atoms) (x11::atom-octets atoms)))
    (apply #'send "XdndEnter" (peer-window) (logior (ash version 24) (if listed-p 1 0))
           (loop for index below 3 collect (or (nth index atoms) 0)))
    (send "XdndPosition" (peer-window) 0 0 0 (atom-of "XdndActionCopy"))))

(defun drop (label offers expected &rest options)
  (apply #'enter offers options)
  (let ((status (message "XdndStatus")))
    (check (list label :status) (list *window* (if expected 1 0)) (subseq status 0 2))
    (check (list label :action) (if expected (atom-of "XdndActionCopy") 0) (fifth status)))
  (when expected
    (send "XdndDrop" (peer-window) 0 0)
    (check-input label (pasted expected))
    (check (list label :finished) (list *window* 1 (atom-of "XdndActionCopy"))
           (subseq (message "XdndFinished") 0 3))))

(defun drops ()
  (let ((files (format nil "file:///tmp/a%20b~c~cfile:///tmp/c~c~c" #\Return #\Newline #\Return #\Newline)))
    (drop :files `(("text/plain" . "wrong") ("text/uri-list" . ,files)) "'/tmp/a b' /tmp/c")
    (drop :listed-types `(("image/png" . "x") ("text/html" . "x") ("image/bmp" . "x")
                          ("text/uri-list" . ,files) ("STRING" . "wrong"))
          "'/tmp/a b' /tmp/c" :listed-p t)
    (drop :text '(("text/plain;charset=utf-8" . "héllo")) "héllo")
    (drop :old-version '(("UTF8_STRING" . "three")) "three" :version 3)
    (drop :no-text '(("image/png" . "x")) nil)
    (send "XdndLeave" (peer-window))
    (check-input :nothing-pasted "")
    (enter '(("UTF8_STRING" . "left")))
    (message "XdndStatus")
    (send "XdndLeave" (peer-window))
    (send "XdndDrop" (peer-window) 0 0)
    (check-input :left-before-the-drop "")
    (enter '(("text/plain" . "one")))
    (message "XdndStatus")
    (setf *offers* nil)
    (send "XdndDrop" (peer-window) 0 0)
    (check :refused-text-ends-the-drag '(0 0) (subseq (message "XdndFinished") 1 3))
    (check-input :refused-text "")
    (send "XdndPosition" (1+ (peer-window)))
    (send "XdndDrop" (1+ (peer-window)))
    (enter '(("UTF8_STRING" . "too old")) :version 2)
    (sleep .1)
    (ltd:poll-events *peer* :timeout .1)
    (check :strangers-and-old-versions-get-no-answer nil *messages*)
    (drop :still-works '(("UTF8_STRING" . "again")) "again")))

(defun vanished-source ()
  (enter '(("UTF8_STRING" . "x") ("a" . "") ("b" . "") ("c" . "")) :listed-p t)
  (send "XdndDrop" (peer-window) 0 0)
  (xclhb:flush (client))
  (ltd:close-display *peer*)
  (open-peer)
  (drop :after-a-source-vanished '(("UTF8_STRING" . "fine")) "fine")
  (check :host-errors nil (lispterm:host-errors *host*)))

(defun window-property (name)
  (let ((reply (xclhb:get-property-sync (client) 0 *window* (atom-of name) 0 0 1024)))
    (values (xclhb:get-property-reply-value reply) (xclhb:get-property-reply-format reply))))
(defun atoms-property (name)
  (map 'list #'name-of (xclhb:card8-vector->card32-vector
                        (coerce (window-property name) '(simple-array (unsigned-byte 8) (*))))))
(defun text-property (name) (map 'string #'code-char (window-property name)))

(defun properties ()
  (check :protocols '("WM_DELETE_WINDOW" "_NET_WM_PING") (atoms-property "WM_PROTOCOLS"))
  (check :window-type '("_NET_WM_WINDOW_TYPE_NORMAL") (atoms-property "_NET_WM_WINDOW_TYPE"))
  (check :accepts-drops #(5 0 0 0) (window-property "XdndAware"))
  (check :process (xclhb:card32->card8-vector (sb-posix:getpid)) (window-property "_NET_WM_PID"))
  (check :machine (machine-instance) (text-property "WM_CLIENT_MACHINE"))
  (check :class (format nil "common-term~ccommon-term~c" (code-char 0) (code-char 0))
         (text-property "WM_CLASS")))

(defun ping ()
  "The answer goes to the root window, where a window manager selects such messages."
  (let ((root (x11::x-state-root (state))))
    (apply #'xclhb:change-window-attributes (client) root (ash 1 11)
           (append (make-list 11 :initial-element 0) (list (ash 1 19)) (make-list 3 :initial-element 0)))
    (send "WM_PROTOCOLS" (atom-of "_NET_WM_PING") 1234 *window*)
    (check :ping (list (atom-of "_NET_WM_PING") 1234 *window* 0 0) (message "WM_PROTOCOLS"))
    (send "UTF8_STRING" (atom-of "WM_DELETE_WINDOW"))
    (sleep .1)
    (check :only-wm-protocols-closes :attached (getf (lispterm:status *host*) :state))
    (send "WM_PROTOCOLS" (atom-of "WM_DELETE_WINDOW"))
    (check :delete-closes :detached
           (progn (wait-until (lambda () (eq :detached (getf (lispterm:status *host*) :state))))
                  (getf (lispterm:status *host*) :state)))))

(defun free-display-name ()
  (loop for n from 100 below 200
        unless (or (probe-file (format nil "/tmp/.X11-unix/X~D" n))
                   (probe-file (format nil "/tmp/.X~D-lock" n)))
          return (format nil ":~D" n)
        finally (error "No free test display")))

(defun run ()
  (uiop:with-temporary-file (:pathname marker)
    (let* ((*directory* (uiop:ensure-directory-pathname (format nil "~A.d" (namestring marker))))
           (*display-name* (free-display-name))
           (server (uiop:launch-program
                    (list "Xvfb" *display-name* "-screen" "0" "1024x768x24" "-nolisten" "tcp")))
           (*host* nil))
      (ensure-directories-exist *directory*)
      (unwind-protect
           (progn
             (loop repeat 250
                   until (probe-file (format nil "/tmp/.X11-unix/X~A" (subseq *display-name* 1)))
                   do (sleep .02))
             (open-peer)
             (setf *host* (lispterm:open
                           :backend :x11 :renderer :cpu :display-name *display-name*
                           :argv (list "/bin/sh" "-c" "stty raw -echo; printf '\\033[?2004h'; exec cat > \"$1\""
                                       "child" (namestring (merge-pathnames "input" *directory*)))))
             (wait-until (lambda () (probe-file (merge-pathnames "input" *directory*))))
             (wait-until (lambda ()
                           (setf *window* (getf (getf (lispterm:status *host*) :geometry) :window-id))))
             (wait-until (lambda () (nerimux/terminal:screen-bracketed-paste
                                     (lispterm::session-screen (lispterm::host-session *host*)))))
             (properties)
             (drops)
             (vanished-source)
             (ping))
        (when *host* (handler-case (lispterm:close *host*) (lispterm:host-error () nil)))
        (when *peer* (ltd:close-display *peer*))
        (uiop:terminate-process server)
        (uiop:wait-process server)
        (uiop:delete-directory-tree *directory* :validate (constantly t)))))
  (format t "~&X11 DROP GATE ~:[FAIL ~D of ~D~;PASS ~*~D~]~%" (zerop *failures*) *failures* *checks*)
  (zerop *failures*))
