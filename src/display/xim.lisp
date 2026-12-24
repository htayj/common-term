;;;; Input methods on X11: a client of the X Input Method protocol over the display's own
;;;; connection. It never waits for the server. Until one has answered, and after one has
;;;; gone, keys are used here as if there were none.
(in-package #:lispterm.display.x11)

(defparameter *xim-timeout* 5 "Seconds an input method may take to answer.")
(defparameter *forwarded-presses-kept* 64)
(defconstant +xim-message-room+ 20 "Octets of a message that fit a client message.")

;; Preedit styles are 1 area, 2 callbacks, 4 position, 8 nothing and 16 none; status
;; styles are #x400 nothing and #x800 none. Those for which nothing has to be drawn
;; outside the grid are here, the best first.
(defparameter *xim-styles* '(#x402 #x802 #x404 #x804 #x408 #x808 #x410 #x810))

;; A message on its way: its octets, once they are here.
(defstruct packet octets (ready-p nil))

;; PHASE is :WAITING without a server, :CONNECTING or :READY. GENERATION tells answers to
;; an earlier server from those that count. FORWARDED holds the latest presses the server
;; was given, newest first, each with its release if that came here meanwhile, as (PRESS .
;; RELEASE). IN-FLIGHT is the key a synchronous server has not finished with, and KEYS are
;; those that wait for it, oldest first.
(defstruct xim
  display window (phase :waiting) (generation 0) deadline server
  ;; How many of *XIM-SETUP-REPLIES* are here.
  (step 0) im ic im-attributes ic-attributes encoding style
  (partial #()) (inbox nil) (leftovers nil) (sent 0)
  (forward-mask 0) (synchronous-mask 0) (focused-p nil)
  (forwarded nil) (in-flight nil) (awaiting-p nil) (keys nil)
  ;; TEXT is what the server composes. It is SHOWN-P unless empty or without the focus.
  ;; RESETS counts the resets not answered yet, before which nothing it draws counts.
  (text "") (feedback nil) (caret 0) (shown-p nil) (resets 0) spot sent-spot)

(defparameter *xim-atoms*
  (append '("XIM_SERVERS" "_XIM_XCONNECT" "_XIM_PROTOCOL" "_XIM_MOREDATA")
          (loop for index below 20 collect (format nil "_COMMON_TERM_XIM~D" index))))

(defun wanted-server-name ()
  "The input method that XMODIFIERS names, :NONE for none, or NIL for any."
  (let* ((modifiers (or (uiop:getenv "XMODIFIERS") "")) (start (search "@im=" modifiers)))
    (when start
      (let ((name (subseq modifiers (+ start 4) (position #\@ modifiers :start (1+ start)))))
        (cond ((string= name "") nil)
              ((member name '("none" "local") :test #'string=) :none)
              (t name))))))

(defun server-wanted-p (atom-name)
  (let ((wanted (wanted-server-name)) (prefix "@server="))
    (and (uiop:string-prefix-p prefix atom-name)
         (or (null wanted) (equal wanted (subseq atom-name (length prefix)))))))

(defun xim-state (xim) (display-backend-state (xim-display xim)))
(defun xim-client (xim) (x-state-client (xim-state xim)))

(defun open-xim (display root)
  "Begin to look for an input method, and notice those that start later."
  (let* ((state (display-backend-state display)) (client (x-state-client state))
         (window (xclhb:allocate-resource-id client)) (xim (make-xim :display display :window window)))
    (unless (eq :none (wanted-server-name))
      (loop for name in *xim-atoms*
            do (setf (gethash name (x-state-atoms state)) (atom-id client name)))
      ;; InputOnly, never mapped: messages to the client have it as their address.
      (apply #'xclhb:create-window client 0 window root 0 0 1 1 0 2 0 0
             (make-list 15 :initial-element 0))
      (select-events client root (ash 1 22))
      (setf (x-state-xim state) xim)
      (find-xim-server xim))))

(defun select-events (client window mask)
  (apply #'xclhb:change-window-attributes client window (ash 1 11)
         (append (make-list 11 :initial-element 0) (list mask) (make-list 3 :initial-element 0))))

(defun xim-forget-server (xim)
  "Return to the state without a server, and use the keys it still had."
  (let ((keys (append (when (xim-in-flight xim) (list (xim-in-flight xim))) (xim-keys xim)))
        (forwarded (xim-forwarded xim)))
    (incf (xim-generation xim))
    (setf (xim-phase xim) :waiting (xim-deadline xim) nil (xim-server xim) nil
          (xim-step xim) 0 (xim-im xim) nil (xim-ic xim) nil (xim-style xim) nil
          (xim-partial xim) #() (xim-inbox xim) nil (xim-leftovers xim) nil
          (xim-forward-mask xim) 0 (xim-synchronous-mask xim) 0
          (xim-forwarded xim) nil
          (xim-in-flight xim) nil (xim-awaiting-p xim) nil (xim-keys xim) nil
          (xim-resets xim) 0 (xim-sent-spot xim) nil)
    (clear-preedit xim)
    (dolist (key keys)
      (use-key xim key)
      (let ((release (cdr (assoc key forwarded)))) (when release (use-key xim release))))))

(defun xim-await (xim)
  (setf (xim-deadline xim)
        (+ (get-internal-real-time) (* *xim-timeout* internal-time-units-per-second))))

(defun check-xim-deadline (state)
  (let ((xim (x-state-xim state)))
    (when (and xim (xim-deadline xim) (>= (get-internal-real-time) (xim-deadline xim)))
      (xim-forget-server xim))))

;;; Finding a server

(defun find-xim-server (xim)
  "Connect to the first wanted server among those listed on the root window."
  (let* ((state (xim-state xim)) (client (xim-client xim)) (generation (incf (xim-generation xim))))
    (setf (xim-phase xim) :connecting)
    (xim-await xim)
    (labels ((ask (function &rest arguments)
               (destructuring-bind (callback . rest) arguments
                 (note-foreign-request
                  state (apply function client
                               (lambda (reply)
                                 (when (= generation (xim-generation xim)) (funcall callback reply)))
                               rest)))
               ;; Most of these are sent while a reply is read, when nothing else sends them off.
               (xclhb:flush client))
             (try (atoms)
               (if (null atoms)
                   (setf (xim-phase xim) :waiting (xim-deadline xim) nil)
                   (ask #'xclhb:get-atom-name
                        (lambda (reply)
                          (if (server-wanted-p (map 'string #'code-char (xclhb:get-atom-name-reply-name reply)))
                              (ask #'xclhb:get-selection-owner
                                   (lambda (reply)
                                     (let ((owner (xclhb:get-selection-owner-reply-owner reply)))
                                       (if (zerop owner)
                                           (try (rest atoms))
                                           (connect-xim xim owner))))
                                   (first atoms))
                              (try (rest atoms))))
                        (first atoms)))))
      (ask #'xclhb:get-property
           (lambda (reply)
             (try (when (= 32 (xclhb:get-property-reply-format reply))
                    (coerce (xclhb:card8-vector->card32-vector
                             (coerce (xclhb:get-property-reply-value reply)
                                     '(simple-array (unsigned-byte 8) (*))))
                            'list))))
           0 (x-state-root state) (named-atom state "XIM_SERVERS") xclhb:+atom--atom+ 0 1024))))

(defun connect-xim (xim owner)
  (let ((state (xim-state xim)))
    (send-client-message state owner owner (named-atom state "_XIM_XCONNECT")
                         (list (xim-window xim) 0 0 0 0))))

(defun xim-servers-changed (state window atom)
  (let ((xim (x-state-xim state)))
    (when (and xim (eq :waiting (xim-phase xim)) (= window (x-state-root state))
               (= atom (named-atom state "XIM_SERVERS")))
      (find-xim-server xim))))

(defun xim-window-destroyed (state window)
  (let ((xim (x-state-xim state)))
    (when (and xim (eql window (xim-server xim)))
      (xim-forget-server xim)
      (find-xim-server xim))))

;;; Messages. Short ones are inside a client message. Others are appended to a property
;;; of the receiver, and the client message has their length and the property.

(defun send-xim (xim octets)
  (let* ((state (xim-state xim)) (client (xim-client xim)) (server (xim-server xim))
         (size (length octets)) (protocol (named-atom state "_XIM_PROTOCOL")))
    (if (<= size +xim-message-room+)
        (let ((message (client-message-octets server protocol nil)))
          (setf (aref message 1) 8)
          (replace message octets :start1 12)
          (note-foreign-request state (xclhb:send-event client 0 server 0 message))
          (xclhb:flush client))
        (let ((property (named-atom state (format nil "_COMMON_TERM_XIM~D" (mod (xim-sent xim) 20)))))
          (incf (xim-sent xim))
          (note-foreign-request
           state (xclhb:change-property client xclhb:+prop-mode--append+ server property
                                        xclhb:+atom--string+ 8 size octets))
          (send-client-message state server server protocol (list size property 0 0 0))))))

(defun xim-client-message (state event octets)
  "Take the client message EVENT, whose OCTETS are as sent, if it is an input method's."
  (let ((xim (x-state-xim state)) (type (xclhb:client-message-event-type event))
        (long-p (= 32 (xclhb:client-message-event-format event)))
        (data (xclhb:client-message-event-data event)))
    (when (and xim (= (xclhb:client-message-event-window event) (xim-window xim)))
      (flet ((is (name) (= type (named-atom state name)))
             (inline-octets () (concatenate 'vector (xim-partial xim) (subseq octets 12 32))))
        (cond ((is "_XIM_XCONNECT")
               (when (and (eq :connecting (xim-phase xim)) (null (xim-server xim)))
                 (setf (xim-server xim) (aref data 0))
                 (note-foreign-request
                  state (select-events (xim-client xim) (xim-server xim) (ash 1 17)))
                 (send-xim xim (xim-connect-message))))
              ((null (xim-server xim)))
              ((is "_XIM_MOREDATA") (setf (xim-partial xim) (inline-octets)))
              ((and (is "_XIM_PROTOCOL") long-p) (read-xim-property xim (aref data 0) (aref data 1)))
              ((is "_XIM_PROTOCOL")
               (receive-packet xim (make-packet :octets (inline-octets) :ready-p t))
               (setf (xim-partial xim) #()))))
      t)))

(defun receive-packet (xim packet)
  (when (xim-server xim)
    (setf (xim-inbox xim) (append (xim-inbox xim) (list packet)))
    (read-inbox xim)))

(defun read-xim-property (xim size property)
  "Read a message of SIZE octets. The property may hold the next one as well, which is
kept for the message that announces it."
  (let ((packet (make-packet)) (generation (xim-generation xim)) (client (xim-client xim)))
    (receive-packet xim packet)
    (xclhb:get-property
     client
     (lambda (reply)
       (when (= generation (xim-generation xim))
         (let ((all (concatenate 'vector (getf (xim-leftovers xim) property)
                                 (when (= 8 (xclhb:get-property-reply-format reply))
                                   (xclhb:get-property-reply-value reply)))))
           (setf (packet-octets packet) (subseq all 0 (min size (length all)))
                 (packet-ready-p packet) t
                 (getf (xim-leftovers xim) property) (subseq all (min size (length all))))
           (read-inbox xim))))
     1 (xim-window xim) property 0 0 65536)
    (xclhb:flush client)))

(defun read-inbox (xim)
  "Act on the messages that are here, in the order they were sent."
  (let ((generation (xim-generation xim)))
    (handler-case
        (loop while (and (= generation (xim-generation xim)) (xim-inbox xim)
                         (packet-ready-p (first (xim-inbox xim))))
              do (loop for (opcode . body) in (split-messages (packet-octets (pop (xim-inbox xim))))
                       while (= generation (xim-generation xim))
                       do (xim-message-received xim (xim-message-name opcode)
                                                (make-xim-reader body))))
      (xim-error () (xim-forget-server xim)))))

;;; Setting up

(defun xim-attribute-number (xim name)
  (or (cdr (assoc name (xim-ic-attributes xim) :test #'string=))
      (error 'xim-error :detail (format nil "The server has no ~A" name))))

(defun preedit-attributes (xim)
  "Where the cursor is, as an attribute, or nothing if the server or the style has no use for it."
  (let ((names (xim-ic-attributes xim)) (spot (xim-spot xim)))
    (if (and spot (logtest 6 (xim-style xim))
             (assoc "preeditAttributes" names :test #'string=)
             (assoc "spotLocation" names :test #'string=))
        (xim-attribute (xim-attribute-number xim "preeditAttributes")
                       (xim-attribute (xim-attribute-number xim "spotLocation")
                                      (xim-octets (list 16 (first spot)) (list 16 (second spot)))))
        #())))

(defun create-input-context (xim styles)
  (let ((style (find-if (lambda (style) (member style styles)) *xim-styles*))
        (window (xim-octets (list 32 (x-state-window (xim-state xim))))))
    (unless style (error 'xim-error :detail "No style in common"))
    (setf (xim-style xim) style (xim-sent-spot xim) (xim-spot xim))
    (send-xim xim (xim-create-message
                   (xim-im xim)
                   (concatenate 'vector
                                (xim-attribute (xim-attribute-number xim "inputStyle")
                                               (xim-octets (list 32 style)))
                                (xim-attribute (xim-attribute-number xim "clientWindow") window)
                                (xim-attribute (xim-attribute-number xim "focusWindow") window)
                                (preedit-attributes xim))))))

(defun read-styles (octets)
  (let* ((reader (make-xim-reader octets)) (count (read-field reader 16)))
    (read-field reader 16)
    (loop repeat count collect (read-field reader 32))))

(defun ask-styles (xim)
  (let ((id (cdr (assoc "queryInputStyle" (xim-im-attributes xim) :test #'string=))))
    (if id
        (send-xim xim (xim-get-values-message (xim-im xim) id))
        (create-input-context xim '(#x408)))))

(defun xim-locale ()
  (or (loop for name in '("LC_ALL" "LC_CTYPE" "LANG")
            for value = (uiop:getenv name)
            when (and (plusp (length value)) (< (length value) 128) (every #'graphic-char-p value)
                      (every (lambda (char) (< (char-code char) 128)) value))
              return value)
      "C"))

(defparameter *xim-setup-replies*
  '(:connect-reply :open-reply :encoding-negotiation-reply :get-im-values-reply :create-ic-reply)
  "The answers to the messages that set up an input context, in their order.")

(defun setup-reply-p (xim name)
  "Whether NAME is the answer that is waited for, and go on to the next if so. A server
without a list of styles is not asked for them."
  (when (eq name (if (and (eq name :create-ic-reply) (xim-style xim)) name
                     (nth (xim-step xim) *xim-setup-replies*)))
    (incf (xim-step xim))))

(defun xim-message-received (xim name reader)
  (when (or (not (member name *xim-setup-replies*))
            (and (eq :connecting (xim-phase xim)) (setup-reply-p xim name)))
    (act-on-message xim name reader)))

(defun act-on-message (xim name reader)
  (flet ((here-p () (and (xim-ic xim) (= (read-field reader 16) (xim-im xim))
                         (= (read-field reader 16) (xim-ic xim))))
         (send (name &rest words)
           (send-xim xim (apply #'xim-context-message name (xim-im xim) (xim-ic xim) words))))
    (case name
      (:connect-reply (send-xim xim (xim-open-message (xim-locale))))
      (:open-reply
       (setf (xim-im xim) (read-field reader 16)
             (xim-im-attributes xim) (read-attribute-names reader (read-field reader 16))
             (xim-ic-attributes xim) (let ((size (read-field reader 16)))
                                       (read-field reader 16)
                                       (read-attribute-names reader size)))
       (send-xim xim (xim-encodings-message (xim-im xim) '("UTF8_STRING" "COMPOUND_TEXT"))))
      (:encoding-negotiation-reply
       (read-field reader 16) (read-field reader 16)
       (setf (xim-encoding xim) (if (zerop (read-field reader 16)) :utf-8 :compound-text))
       (ask-styles xim))
      (:get-im-values-reply
       (read-field reader 16)
       (create-input-context xim (read-styles (or (cdr (first (read-attribute-values
                                                               reader (read-field reader 16))))
                                                  #()))))
      (:create-ic-reply
       (read-field reader 16)
       (setf (xim-ic xim) (read-field reader 16) (xim-phase xim) :ready (xim-deadline xim) nil)
       (when (xim-focused-p xim) (send :set-ic-focus))
       (send-spot xim))
      ((:error :auth-required :disconnect-reply)
       (unless (eq :ready (xim-phase xim)) (error 'xim-error :detail "Refused by the server")))
      (:set-event-mask
       (when (here-p)
         (setf (xim-forward-mask xim) (read-field reader 32)
               (xim-synchronous-mask xim) (read-field reader 32))))
      (:forward-event
       (when (here-p)
         (let ((flags (read-field reader 16)))
           (read-field reader 16)
           (key-returned xim (read-octets reader 32))
           (when (logbitp 0 flags) (send :sync-reply)))))
      (:sync (when (here-p) (send :sync-reply)))
      (:sync-reply (when (here-p) (key-finished xim)))
      (:commit
       (when (here-p)
         (let* ((flags (read-field reader 16)) (text (read-commit xim reader flags)))
           (unless (string= text "") (queue-event (xim-display xim) (make-text-event :text text)))
           (when (logbitp 0 flags) (send :sync-reply)))))
      (:preedit-start (when (here-p) (send :preedit-start-reply -1)))
      (:reset-ic-reply
       (when (here-p) (setf (xim-resets xim) (max 0 (1- (xim-resets xim))))))
      (:preedit-draw (when (and (here-p) (zerop (xim-resets xim))) (preedit-drawn xim reader)))
      (:preedit-caret
       (when (here-p)
         (let ((position (read-signed reader)))
           (move-preedit-caret xim position (read-field reader 32))
           (send :preedit-caret-reply (xim-caret xim)))))
      (:preedit-done (when (here-p) (clear-preedit xim))))))

(defun xim-text-of (xim octets)
  (if (eq :utf-8 (xim-encoding xim))
      (babel:octets-to-string (coerce octets '(vector (unsigned-byte 8))) :encoding :utf-8 :errorp nil)
      (compound-text octets)))

(defun read-commit (xim reader flags)
  "The text of a commit: characters if FLAGS has 2, else that of a keysym if it has 4."
  (let ((keysym (when (logbitp 2 flags) (read-field reader 16) (read-field reader 32))))
    (cond ((logbitp 1 flags) (xim-text-of xim (read-octets reader (read-field reader 16))))
          (t (let ((char (and keysym (ltd::keysym-char keysym)))) (if char (string char) ""))))))

;;; Text being composed. The server changes a part of it at a time.

(defun show-preedit (xim)
  "Say what is being composed now, unless that is nothing and was nothing."
  (let ((show-p (and (xim-focused-p xim) (string/= "" (xim-text xim)))))
    (cond (show-p (announce-preedit xim))
          ((xim-shown-p xim) (queue-event (xim-display xim) (make-preedit-event))))
    (setf (xim-shown-p xim) show-p)))

(defun announce-preedit (xim)
  (let* ((feedback (xim-feedback xim)) ; 1 is reversed and 4 highlighted
         (marked (lambda (value) (logtest 5 value)))
         (start (position-if marked feedback)) (end (position-if marked feedback :from-end t)))
    (queue-event (xim-display xim)
                 (make-preedit-event :text (xim-text xim) :caret (xim-caret xim)
                                     :start start :end (and end (1+ end))))))

(defun clear-preedit (xim)
  (setf (xim-text xim) "" (xim-feedback xim) nil (xim-caret xim) 0)
  (show-preedit xim))

(defun preedit-drawn (xim reader)
  (let* ((caret (read-signed reader)) (first (read-signed reader)) (count (read-signed reader))
         (status (read-field reader 32))
         (string (xim-text-of xim (read-octets reader (read-field reader 16))))
         (feedback (progn (skip-padding reader)
                          (let ((size (read-field reader 16)))
                            (read-field reader 16)
                            (loop repeat (floor size 4) collect (read-field reader 32)))))
         (text (xim-text xim)) (length (length text))
         (start (max 0 (min first length))) (end (max start (min (+ first count) length)))
         (keep-text-p (and (logbitp 0 status) (not (logbitp 1 status))))
         (string (cond (keep-text-p (subseq text start end)) ((logbitp 0 status) "") (t string)))
         (feedback (loop repeat (length string)
                         collect (if (logbitp 1 status) 0 (or (pop feedback) 0)))))
    (setf (xim-text xim) (concatenate 'string (subseq text 0 start) string (subseq text end))
          (xim-feedback xim) (append (subseq (xim-feedback xim) 0 start) feedback
                                     (subseq (xim-feedback xim) end))
          (xim-caret xim) (max 0 (min caret (length (xim-text xim)))))
    (show-preedit xim)))

(defun move-preedit-caret (xim position direction)
  (let ((length (length (xim-text xim))) (caret (xim-caret xim)))
    (setf (xim-caret xim)
          (max 0 (min length (case direction
                               (0 (1+ caret)) (1 (1- caret)) (8 0) (9 length) (10 position)
                               (t caret)))))
    (show-preedit xim)))

(defun reset-xim (xim)
  (when (eq :ready (xim-phase xim))
    (clear-preedit xim)
    (incf (xim-resets xim))
    (send-xim xim (xim-context-message :reset-ic (xim-im xim) (xim-ic xim)))))

;;; The focus and the cursor

(defun focus-xim (state focused-p)
  (let ((xim (x-state-xim state)))
    (when xim
      (setf (xim-focused-p xim) focused-p)
      (show-preedit xim)
      (when (eq :ready (xim-phase xim))
        (send-xim xim (xim-context-message (if focused-p :set-ic-focus :unset-ic-focus)
                                           (xim-im xim) (xim-ic xim)))))))

(defun send-spot (xim)
  (when (and (eq :ready (xim-phase xim)) (not (equal (xim-spot xim) (xim-sent-spot xim))))
    (let ((attributes (preedit-attributes xim)))
      (setf (xim-sent-spot xim) (xim-spot xim))
      (when (plusp (length attributes))
        (send-xim xim (xim-set-values-message (xim-im xim) (xim-ic xim) attributes))))))

(defun display-xim (display)
  "The input method client of DISPLAY, or NIL if it has none or no connection."
  (let ((state (display-backend-state display))) (and state (x-state-xim state))))

(defmethod backend-place-input-method ((backend (eql :x11)) display x y width height)
  "The spot is where text would stand on its base line, so windows open below the cell."
  (declare (ignore width))
  (let ((xim (display-xim display)))
    (when xim
      (setf (xim-spot xim) (list x (+ y height)))
      (handler-case (send-spot xim)
        (stream-error (condition) (error 'display-connection-lost :detail condition))))))

(defmethod backend-reset-input-method ((backend (eql :x11)) display)
  (let ((xim (display-xim display)))
    (when xim
      (handler-case (reset-xim xim)
        (stream-error (condition) (error 'display-connection-lost :detail condition))))))

;;; Keys. An event the server wants goes there, and comes back if it has no use for it.

(defun key-event-field (octets) (xclhb:read-card16 (coerce octets '(simple-array (unsigned-byte 8) (*))) 28))
(defun key-press-p (octets) (= 2 (logand #x7f (aref octets 0))))

(defun use-key (xim octets)
  (dispatch-key (xim-display xim) (key-press-p octets) (aref octets 1) (key-event-field octets)))

(defun xim-takes-key (state octets)
  "Send the key event of OCTETS to the input method, and return whether it wants it."
  (let ((xim (x-state-xim state)))
    (when (and xim (eq :ready (xim-phase xim)))
      (cond ((logtest (xim-forward-mask xim) (if (key-press-p octets) 1 2))
             (when (key-press-p octets) (note-forwarded xim octets))
             (setf (xim-keys xim) (append (xim-keys xim) (list octets)))
             (forward-keys xim)
             t)
            ((not (key-press-p octets))
             ;; It ends every press of the key, of which the server may keep any.
             (dolist (entry (xim-forwarded xim))
               (when (and (= (aref octets 1) (forwarded-code entry)) (null (cdr entry)))
                 (setf (cdr entry) octets)))
             nil)))))

(defun forwarded-code (entry) (aref (car entry) 1))

(defun note-forwarded (xim octets)
  "Remember the press of OCTETS. A server says nothing of those it keeps, so only some
of the latest are."
  (let ((entries (cons (list octets) (xim-forwarded xim))))
    (setf (xim-forwarded xim) (subseq entries 0 (min *forwarded-presses-kept* (length entries))))))

(defun returned-entry (xim octets)
  "Take out the entry of the press that comes back as OCTETS, with those before it, which
the server has kept."
  (let* ((entries (xim-forwarded xim))
         (entry (or (find-if (lambda (entry) ; the same key at the same time
                               (and (= (aref octets 1) (forwarded-code entry))
                                    (not (mismatch octets (car entry) :start1 4 :end1 8 :start2 4 :end2 8))))
                             entries)
                    (find (aref octets 1) entries :key #'forwarded-code :from-end t))))
    (when entry
      (setf (xim-forwarded xim) (ldiff entries (member entry entries)))
      entry)))

(defun forward-keys (xim)
  (loop while (and (xim-keys xim) (not (xim-awaiting-p xim)))
        do (let* ((octets (pop (xim-keys xim))) (press-p (key-press-p octets))
                  (synchronous-p (logtest (xim-synchronous-mask xim) (if press-p 1 2))))
             (when synchronous-p
               (setf (xim-awaiting-p xim) t (xim-in-flight xim) octets)
               (xim-await xim))
             (send-xim xim (xim-forward-message (xim-im xim) (xim-ic xim) octets
                                                :synchronous-p synchronous-p)))))

(defun key-returned (xim octets)
  "Use a key the server has no use for, and its release if that came first."
  (setf (xim-in-flight xim) nil)
  (when (member (logand #x7f (aref octets 0)) '(2 3))
    (let ((entry (and (key-press-p octets) (returned-entry xim octets))))
      (use-key xim octets)
      (when (cdr entry) (use-key xim (cdr entry))))))

(defun key-finished (xim)
  (setf (xim-awaiting-p xim) nil (xim-in-flight xim) nil (xim-deadline xim) nil)
  (forward-keys xim))

(defun xim-status (state)
  (let ((xim (x-state-xim state)))
    (when xim
      (list :phase (xim-phase xim) :style (xim-style xim) :encoding (xim-encoding xim)
            :spot (xim-sent-spot xim)))))
