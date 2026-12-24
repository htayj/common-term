(in-package #:lispterm.display.x11)

;;; Client messages: closing, liveness and drag and drop (XDND, version 5).

(defconstant +xdnd-version+ 5)
(defconstant +root-message-mask+ (logior (ash 1 19) (ash 1 20))
  "SubstructureNotify and SubstructureRedirect, which window managers select.")

(defun client-message-octets (window type data)
  (let ((octets (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref octets 0) xclhb:+client-message-event+ (aref octets 1) 32)
    (loop for value in (list* window type data) for start from 4 by 4
          do (replace octets (xclhb:card32->card8-vector value) :start1 start))
    octets))

(defun send-client-message (state destination window type data &optional (mask 0))
  (let ((client (x-state-client state)))
    (note-foreign-request
     state (xclhb:send-event client 0 destination mask (client-message-octets window type data)))
    (xclhb:flush client)))

(defun open-atoms (client names)
  "A table from each of NAMES to its atom."
  (let ((atoms (make-hash-table :test #'equal)))
    (dolist (name names atoms)
      (setf (gethash name atoms) (atom-id client name)))))

(defun named-atom (state name)
  (or (gethash name (x-state-atoms state)) (error "Atom ~A was not opened" name)))

(defparameter *window-atoms*
  (append '("WM_PROTOCOLS" "WM_DELETE_WINDOW" "_NET_WM_PING" "_NET_WM_WINDOW_TYPE"
            "_NET_WM_WINDOW_TYPE_NORMAL" "XdndAware" "XdndEnter" "XdndPosition" "XdndStatus"
            "XdndLeave" "XdndDrop" "XdndFinished" "XdndSelection" "XdndTypeList"
            "XdndActionCopy")
          ltd::*dropped-types*))

(defun set-atoms-property (state name type &rest atoms)
  (xclhb:change-property (x-state-client state) xclhb:+prop-mode--replace+
                         (x-state-window state) (named-atom state name) type 32
                         (length atoms) (atom-octets atoms)))

(defun open-client-messages (display state root)
  "Say which messages the window understands, and act on them."
  (setf (x-state-root state) root
        (x-state-atoms state) (open-atoms (x-state-client state) *window-atoms*))
  (set-atoms-property state "WM_PROTOCOLS" xclhb:+atom--atom+
                      (named-atom state "WM_DELETE_WINDOW") (named-atom state "_NET_WM_PING"))
  (set-atoms-property state "_NET_WM_WINDOW_TYPE" xclhb:+atom--atom+
                      (named-atom state "_NET_WM_WINDOW_TYPE_NORMAL"))
  (set-atoms-property state "XdndAware" xclhb:+atom--atom+ +xdnd-version+)
  (xclhb:set-event-handler (x-state-client state) xclhb:+client-message-event+
                           (lambda (event) (client-message display state event))))

(defun client-message (display state event)
  (let ((type (xclhb:client-message-event-type event))
        (data (xclhb:client-message-event-data event)))
    (when (and (not (xim-client-message
                     state event (subseq (xclhb:client-input-buffer (x-state-client state)) 0 32)))
               (= 32 (xclhb:client-message-event-format event)))
      (flet ((is (name) (= type (named-atom state name))))
        (cond ((is "WM_PROTOCOLS") (window-manager-message display state data))
              ((is "XdndEnter") (drag-enter state data))
              ((is "XdndPosition") (drag-position state data))
              ((is "XdndLeave") (when (drag-from state data) (setf (x-state-drag state) nil)))
              ((is "XdndDrop") (drag-drop state data)))))))

(defun window-manager-message (display state data)
  (let ((protocol (aref data 0)))
    (cond ((= protocol (named-atom state "WM_DELETE_WINDOW"))
           (queue-event display (make-close-event)))
          ((= protocol (named-atom state "_NET_WM_PING"))
           ;; The answer is the same message sent to the root window.
           (send-client-message state (x-state-root state) (x-state-root state)
                                (named-atom state "WM_PROTOCOLS") (coerce data 'list)
                                +root-message-mask+)))))

;;; Drag and drop

(defun drag-from (state data)
  "The drag in progress, if DATA is from its source."
  (let ((drag (x-state-drag state)))
    (and drag (= (aref data 0) (drag-source drag)) drag)))

(defun dropped-type-atom (state atoms)
  (loop for name in ltd::*dropped-types*
        for atom = (named-atom state name)
        when (find atom atoms) return atom))

(defun drag-enter (state data)
  (let* ((source (aref data 0)) (flags (aref data 1)) (version (ash flags -24))
         (drag (make-drag :source source :version version)))
    (setf (x-state-drag state) nil)
    (when (<= 3 version)
      (setf (x-state-drag state) drag)
      (if (logbitp 0 flags) ; more than three types, listed on the source window
          (read-drag-types state drag)
          (learn-drag-types state drag (subseq data 2 5))))))

(defun read-drag-types (state drag)
  (let ((client (x-state-client state)))
    (note-foreign-request
     state
     (xclhb:get-property
      client
      (lambda (reply)
        (learn-drag-types state drag
                          (when (= 32 (xclhb:get-property-reply-format reply))
                            (xclhb:card8-vector->card32-vector
                             (coerce (xclhb:get-property-reply-value reply)
                                     '(simple-array (unsigned-byte 8) (*)))))))
      0 (drag-source drag) (named-atom state "XdndTypeList") xclhb:+atom--atom+ 0 1024))
    (xclhb:flush client)))

(defun learn-drag-types (state drag atoms)
  (setf (drag-type drag) (dropped-type-atom state atoms) (drag-ready-p drag) t)
  (when (and (drag-position-p drag) (eq drag (x-state-drag state)))
    (answer-position state drag)))

(defun drag-position (state data)
  (let ((drag (drag-from state data)))
    (when drag
      (setf (drag-position-p drag) t)
      (when (drag-ready-p drag) (answer-position state drag)))))

(defun answer-position (state drag)
  "Take a copy anywhere in the window, or nothing."
  (setf (drag-position-p drag) nil)
  (let ((accept-p (drag-type drag)))
    (send-client-message state (drag-source drag) (drag-source drag)
                         (named-atom state "XdndStatus")
                         (list (x-state-window state) (if accept-p 1 0) 0 0
                               (if accept-p (named-atom state "XdndActionCopy") 0)))))

(defun drag-drop (state data)
  (let ((drag (drag-from state data)))
    (when drag
      (setf (x-state-drag state) nil)
      (unless (and (drag-type drag)
                   (request-conversion
                    state (make-conversion :selection (named-atom state "XdndSelection")
                                           :token drag :target (drag-type drag)
                                           :time (aref data 2))))
        (finish-drag state drag nil)))))

(defun finish-drag (state drag taken-p)
  (send-client-message state (drag-source drag) (drag-source drag)
                       (named-atom state "XdndFinished")
                       (list (x-state-window state) (if taken-p 1 0)
                             (if taken-p (named-atom state "XdndActionCopy") 0) 0 0)))

(defun deliver-drop (display state conversion text)
  (let* ((type (loop for name in ltd::*dropped-types*
                     when (= (named-atom state name) (conversion-target conversion)) return name))
         (paste (and text (ltd::dropped-text type text))))
    (finish-drag state (conversion-token conversion) (and text t))
    (when paste (queue-event display (make-paste-event :text paste)))))
