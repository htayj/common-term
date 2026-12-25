(in-package #:nerimux/terminal/parser)

;;; Desktop notifications: OSC 9 (iTerm2), OSC 777 (rxvt-unicode) and OSC 99 (kitty).
;;; What is to be shown waits on the screen for the host as a plist, either
;;;   (:show ID :title TEXT :body TEXT :urgency 0, 1 or 2, :when :always, :unfocused or
;;;    :invisible, :expire MILLISECONDS or NIL, :report-p BOOLEAN :close-report-p BOOLEAN)
;;; where ID is NIL unless OSC 99 gave one, and only OSC 99 gives what follows :body, or
;;;   (:close ID).

(defparameter *maximum-waiting-notifications* 32
  "Notifications beyond this many that the host has not taken are dropped, and so are
   further ones of OSC 99 that are still incomplete.")
(defparameter *maximum-notification-octets* 65536
  "What is kept of the title and of the body while OSC 99 sends them in parts.")
(defparameter *maximum-notification-title* 256)
(defparameter *maximum-notification-body* 2048)

(defun %notification-text (text limit)
  "TEXT without controls or surrounding blanks, cut to LIMIT characters."
  (let ((text (string-trim '(#\Space #\Newline)
                           (substitute-if #\Space
                                          (lambda (char)
                                            (and (char/= char #\Newline) (%control-char-p char)))
                                          text))))
    (subseq text 0 (min limit (length text)))))

(defun %queue-notification (screen entry)
  (when (< (length (screen-desktop-notifications screen)) *maximum-waiting-notifications*)
    (push entry (screen-desktop-notifications screen))))

(defun %show-notification (screen title body &rest options &key id &allow-other-keys)
  "Have the host show TITLE and BODY.  A body alone serves as the title."
  (let ((title (substitute #\Space #\Newline
                           (%notification-text title *maximum-notification-title*)))
        (body (%notification-text body *maximum-notification-body*))
        (options (copy-list options)))
    (remf options :id)
    (when (string= title "")
      (setf title (substitute #\Space #\Newline
                              (subseq body 0 (min *maximum-notification-title* (length body))))
            body ""))
    (unless (string= title "")
      (%queue-notification screen (list* :show id :title title :body body options)))))

(defun take-desktop-notifications (screen)
  "Return what the host is to do about notifications, oldest first, and forget it."
  (prog1 (reverse (screen-desktop-notifications screen))
    (setf (screen-desktop-notifications screen) nil)))

(defun %notifications-allowed-p (screen)
  (profile-allow-notifications (screen-profile screen)))

(defun %conemu-command-p (body)
  "OSC 9 ; NUMBER ; is a ConEmu command, such as the progress reports of 9 ; 4."
  (let ((end (position-if-not #'digit-char-p body)))
    (and end (<= 1 end 2) (char= #\; (char body end)))))

(defun %handle-osc-9 (screen body)
  (when (and (%notifications-allowed-p screen) (not (%conemu-command-p body)))
    (%show-notification screen body "")))

(defun %handle-osc-777 (screen body)
  "OSC 777 ; notify ; TITLE ; BODY.  Its other commands are not for a terminal like this."
  (let* ((title (position #\; body))
         (text (and title (position #\; body :start (1+ title)))))
    (when (and title (string= "notify" body :end2 title) (%notifications-allowed-p screen))
      (%show-notification screen (subseq body (1+ title) text)
                          (if text (subseq body (1+ text)) "")))))

;;; OSC 99 ; METADATA ; PAYLOAD.  METADATA is KEY=VALUE pairs with colons between them.

(defun %notification-metadata (text)
  "An alist from the one-character keys of TEXT to their values."
  (loop for pair in (lispterm.engine.compat:split-string text :separator #\:)
        when (and (>= (length pair) 2) (char= #\= (char pair 1)))
          collect (cons (char pair 0) (subseq pair 2))))

(defun %notification-id (metadata)
  "The identifier in METADATA, of only the characters kitty allows, or NIL."
  (let ((id (remove-if-not (lambda (char)
                             (and (< (char-code char) 128)
                                  (or (alphanumericp char) (find char "-_+."))))
                           (or (cdr (assoc #\i metadata)) ""))))
    (unless (string= id "") (subseq id 0 (min 256 (length id))))))

(defun %payload-octets (payload base64-p)
  (if base64-p
      (let* ((digits (string-right-trim "=" payload)) (excess (mod (length digits) 4)))
        (if (and (/= excess 1)
                 (every (lambda (char) (%alphabet-index +base64-alphabet+ char)) digits))
            (%base64-decode (format nil "~A~[~;~;==~;=~]" digits excess))
            #()))
      (lispterm.engine.compat:string-to-octets payload :encoding :utf-8)))

(defstruct (partial-notification (:conc-name partial-))
  "An OSC 99 notification, of which more may follow.  TITLE and BODY are octets, since
   the parts may divide a character."
  id metadata (title #() :type vector) (body #() :type vector))

(defun %joined-octets (kept more)
  (let ((octets (concatenate '(vector (unsigned-byte 8)) kept more)))
    (subseq octets 0 (min *maximum-notification-octets* (length octets)))))

(defun %octets-text (octets)
  (lispterm.engine.compat:octets-to-string octets :encoding :utf-8 :errorp nil
                                                  :replacement #\REPLACEMENT_CHARACTER))

(defun %show-partial-notification (screen partial)
  (flet ((value (key) (cdr (assoc key (partial-metadata partial)))))
    (let ((actions (lispterm.engine.compat:split-string (or (value #\a) "") :separator #\,))
          (expire (handler-case (parse-integer (or (value #\w) "")) (parse-error () nil))))
      (%show-notification
       screen (%octets-text (partial-title partial)) (%octets-text (partial-body partial))
       :id (partial-id partial)
       :urgency (or (position (value #\u) '("0" "1" "2") :test #'equal) 1)
       :when (cond ((equal (value #\o) "unfocused") :unfocused)
                   ((equal (value #\o) "invisible") :invisible)
                   (t :always))
       :expire (and (typep expire '(integer 0 #x7fffffff)) expire)
       :report-p (and (member "report" actions :test #'string=) t)
       :close-report-p (equal (value #\c) "1")))))

(defun %add-notification-part (screen id metadata title-p payload)
  (let* ((entry (find id (screen-partial-notifications screen) :key #'partial-id :test #'equal))
         (partial (or entry (make-partial-notification :id id)))
         (octets (%payload-octets payload (equal "1" (cdr (assoc #\e metadata)))))
         (more-p (equal "0" (cdr (assoc #\d metadata)))))
    (setf (partial-metadata partial)
          (remove-duplicates (append metadata (partial-metadata partial))
                             :key #'car :from-end t))
    (if title-p
        (setf (partial-title partial) (%joined-octets (partial-title partial) octets))
        (setf (partial-body partial) (%joined-octets (partial-body partial) octets)))
    (cond (more-p
           (unless (or entry (>= (length (screen-partial-notifications screen))
                                 *maximum-waiting-notifications*))
             (push partial (screen-partial-notifications screen))))
          (t (setf (screen-partial-notifications screen)
                   (remove partial (screen-partial-notifications screen)))
             (%show-partial-notification screen partial)))))

(defun %report-notification (screen id metadata payload)
  "Queue an OSC 99 reply.  As in kitty it ends with ST, whatever ended the request."
  (screen-enqueue-reply screen (format nil "~C]99;i=~A~@[:~A~];~A~A" #\Escape (or id "0")
                                       metadata payload *string-terminator*)))

(defun report-notification-activated (screen id)
  "Tell the application that the user activated the notification ID."
  (%report-notification screen id nil ""))

(defun report-notification-closed (screen id)
  (%report-notification screen id "p=close" ""))

(defun %notification-features (screen)
  "What the answer to an OSC 99 query lists.  Activation, closing and what else needs to
   follow a notification on the desktop depend on the host."
  (let ((reports-p (screen-notification-reports-p screen)))
    (format nil "~:[~;a=report:c=1:~]o=always,unfocused,invisible:p=title,body,?~:[~;,close,alive~]:u=0,1,2:w=1"
            reports-p reports-p)))

(defun %handle-osc-99 (screen body)
  (when (%notifications-allowed-p screen)
    (let* ((end (position #\; body))
           (metadata (%notification-metadata (subseq body 0 end)))
           (payload (if end (subseq body (1+ end)) ""))
           (id (%notification-id metadata))
           (kind (or (cdr (assoc #\p metadata)) "title")))
      (flet ((kind-p (name) (string= kind name)))
        (cond ((kind-p "?")
               (%report-notification screen id "p=?" (%notification-features screen)))
              ((kind-p "alive")
               (when id
                 (%report-notification screen id "p=alive"
                                       (format nil "~{~A~^,~}" (screen-live-notifications screen)))))
              ((kind-p "close") (when id (%queue-notification screen (list :close id))))
              ((kind-p "title") (%add-notification-part screen id metadata t payload))
              ;; A part we have no use for, such as an icon, can still be the last.
              (t (%add-notification-part screen id metadata nil
                                         (if (kind-p "body") payload ""))))))))
