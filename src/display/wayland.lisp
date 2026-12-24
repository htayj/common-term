(in-package #:lispterm.display.wayland)

;; GPU module installs these hooks after the display system is loaded.
(defvar *direct-present-hook* nil)
(defvar *direct-close-hook* nil)
(defvar *direct-metrics-hook* nil)

;;; Selections. The clipboard is wl_data_device_manager and the primary selection
;;; is zwp_primary_selection_device_manager_v1, which numbers its requests differently.
(defstruct selection-device
  selection manager id
  (version 1)
  ;; Offers by object ID, each with its MIME types; OFFER is the current one.
  (offers nil) offer drag
  ;; Whether the compositor announced a selection since SOURCE was set.
  source (announced-p nil))
;; One pipe being filled or drained by poll. DELIVER takes the text read, or NIL.
(defstruct transfer fd octets (offset 0) deadline deliver)

(cffi:defcfun ("pipe2" %pipe2) :int (fds :pointer) (flags :int))
(cffi:defcfun ("fcntl" %fcntl) :int (fd :int) (command :int) &rest)
(cffi:defcfun ("read" %read) :long (fd :int) (data :pointer) (count :unsigned-long))
(cffi:defcfun ("write" %write) :long (fd :int) (data :pointer) (count :unsigned-long))

(defparameter *text-mime-types*
  '("text/plain;charset=utf-8" "UTF8_STRING" "text/plain" "STRING" "TEXT"))
(defparameter *transfer-timeout* 5)

(defun set-nonblocking (fd)
  (let ((flags (%fcntl fd 3))) ; F_GETFL, then F_SETFL with O_NONBLOCK
    (when (or (minusp flags) (minusp (%fcntl fd 4 :int (logior flags #x800))))
      (wire-error "fcntl"))))

;; Something held over the window. TYPE is what it is read as, or NIL when it has no
;; text, and ACTION what the compositor says a drop would do, 0 for nothing.
(defstruct drag offer type (action 0))

(defun primary-device-p (device) (eq :primary (selection-device-selection device)))

(defun bind-selection-manager (state name interface version)
  (flet ((bind (selection &optional (version 1))
           (make-selection-device
            :selection selection :version version
            :manager (registry-bind state name interface version (constantly nil)))))
    (cond ((and (string= interface "wl_data_device_manager")
                (not (wayland-state-clipboard-device state)))
           (setf (wayland-state-clipboard-device state) (bind :clipboard (min 3 version))))
          ((and (string= interface "zwp_primary_selection_device_manager_v1")
                (not (wayland-state-primary-device state)))
           (setf (wayland-state-primary-device state) (bind :primary))))))
(pushnew 'bind-selection-manager *protocol-global-hooks*)

(defun destroy-offer (state device id)
  (when id
    (setf (selection-device-offers device)
          (remove id (selection-device-offers device) :key #'first))
    ;; The compositor may already have sent this object more events.
    (setf (gethash id (wire-handlers (wayland-state-wire state))) (constantly nil))
    (wire-send (wayland-state-wire state) id (if (primary-device-p device) 1 2))))

(defun announce-offer (state device id)
  (let ((offer (list id)))
    (push offer (selection-device-offers device))
    (setf (gethash id (wire-handlers (wayland-state-wire state)))
          (lambda (id opcode payload)
            (declare (ignore id))
            (case opcode
              (0 (push (payload-string payload 0) (rest offer)))
              (2 (let ((drag (selection-device-drag device)))
                   (when (and drag (eql (first offer) (drag-offer drag)))
                     (setf (drag-action drag) (bytes-u32 payload 0))))))))))

(defun begin-drag (state device serial offer)
  "Say whether OFFER, held over the window, can be dropped on it."
  (let ((wire (wayland-state-wire state))
        (type (lispterm.display::dropped-type
               (rest (assoc offer (selection-device-offers device))))))
    (setf (selection-device-drag device)
          ;; Before version 3 there are no actions: accepting a type is all.
          (make-drag :offer offer :type type
                     :action (if (< (selection-device-version device) 3) 1 0)))
    (wire-send wire offer 0 serial (if type (wl-string type) 0))
    (when (and type (>= (selection-device-version device) 3))
      (wire-send wire offer 4 1 1)))) ; copy, and prefer to copy

(defun leave-drag (state device)
  (let ((drag (shiftf (selection-device-drag device) nil)))
    (when drag (destroy-offer state device (drag-offer drag)))))

(defun drop-drag (state device)
  "Paste what was dropped."
  (let* ((drag (shiftf (selection-device-drag device) nil))
         (offer (and drag (drag-offer drag))) (type (and drag (drag-type drag))))
    (cond ((null drag))
          ((or (null type) (zerop (drag-action drag))) (destroy-offer state device offer))
          (t (receive-offer
              state offer 1 type
              (lambda (text)
                (let ((paste (and text (lispterm.display::dropped-text type text))))
                  (when paste (protocol-emit state :paste :text paste)))
                (when (and text (>= (selection-device-version device) 3))
                  (wire-send (wayland-state-wire state) offer 3))
                (destroy-offer state device offer)))))))

(defun selection-device-event (state device opcode payload)
  (flet ((object (offset)
           (let ((id (bytes-u32 payload offset))) (unless (zerop id) id))))
    (cond ((= opcode 0) (announce-offer state device (object 0)))
          ((= opcode (if (primary-device-p device) 1 5))
           (let ((old (selection-device-offer device)))
             (setf (selection-device-offer device) (object 0)
                   (selection-device-announced-p device) t)
             (destroy-offer state device old)))
          ((= opcode 1)
           (leave-drag state device)
           (when (object 16) (begin-drag state device (bytes-u32 payload 0) (object 16))))
          ((= opcode 2) (leave-drag state device))
          ((= opcode 4) (drop-drag state device)))))

(defun open-selection-devices (state)
  (let ((wire (wayland-state-wire state)))
    (dolist (device (list (wayland-state-clipboard-device state)
                          (wayland-state-primary-device state)))
      (when (and device (wayland-state-seat state))
        (let ((device device))
          (setf (selection-device-id device)
                (wire-id wire :selection-device
                         (lambda (id opcode payload)
                           (declare (ignore id))
                           (selection-device-event state device opcode payload)))))
        (wire-send wire (selection-device-manager device) 1 (selection-device-id device)
                   (wayland-state-seat state))))))

(defun find-selection-device (state selection)
  (let ((device (ecase selection
                  (:clipboard (wayland-state-clipboard-device state))
                  (:primary (wayland-state-primary-device state)))))
    (and device (selection-device-id device) device)))

(defun new-transfer-deadline ()
  (+ (get-internal-real-time) (* *transfer-timeout* internal-time-units-per-second)))

(defun send-opcode (device) (if (primary-device-p device) 0 1))

(defun give-up-source (state device source)
  (when (eql source (selection-device-source device))
    (setf (selection-device-source device) nil)
    (protocol-emit state :selection-lost :selection (selection-device-selection device)))
  (let ((wire (wayland-state-wire state)))
    ;; Events sent before the compositor sees the request can still arrive.
    (setf (gethash source (wire-handlers wire))
          (lambda (id opcode payload)
            (declare (ignore id payload))
            (when (= opcode (send-opcode device)) (%close (wire-fd-pop wire)))))
    (wire-send wire source 1)))

(defun source-event (state device octets id opcode payload)
  "Handle an event for the source ID that offers OCTETS."
  (let ((send (send-opcode device)))
    (cond ((= opcode send)
           (let ((fd (wire-fd-pop (wayland-state-wire state))))
             (payload-string payload 0)
             (push (make-transfer :fd fd :octets octets :deadline (new-transfer-deadline))
                   (wayland-state-transfers state))
             (set-nonblocking fd)))
          ((= opcode (1+ send))
           (give-up-source state device id)))))

(defun confirm-source (state device source)
  "A compositor drops a claim older than the current owner's without saying so,
but announces an accepted one to the focused client before it answers a sync."
  (let* ((wire (wayland-state-wire state))
         (callback (wire-id wire :callback
                            (lambda (id opcode payload)
                              (declare (ignore opcode payload))
                              (remhash id (wire-handlers wire))
                              (when (and (wayland-state-focused-p state)
                                         (eql source (selection-device-source device))
                                         (not (selection-device-announced-p device)))
                                (give-up-source state device source))))))
    (wire-send wire 1 0 callback)))

(defun protocol-set-selection (state selection text)
  "Offer TEXT as SELECTION. A compositor only accepts this from a client that has
had keyboard input, so without any the selection is reported lost at once."
  (let ((device (find-selection-device state selection))
        (serial (wayland-state-input-serial state))
        (octets (babel:string-to-octets text :encoding :utf-8))
        (wire (wayland-state-wire state)))
    (if (and device serial (<= (length octets) lispterm.display:+selection-limit+))
        (let ((source (wire-id wire :selection-source
                               (lambda (id opcode payload)
                                 (source-event state device octets id opcode payload)))))
          (wire-send wire (selection-device-manager device) 0 source)
          (dolist (type *text-mime-types*) (wire-send wire source 0 (wl-string type)))
          (wire-send wire (selection-device-id device) (if (primary-device-p device) 0 1)
                     source serial)
          ;; The compositor cancels the previous source, which then destroys itself.
          (setf (selection-device-source device) source
                (selection-device-announced-p device) nil)
          (confirm-source state device source))
        (protocol-emit state :selection-lost :selection selection))))

(defun receive-offer (state offer opcode type deliver)
  "Read OFFER as TYPE through its request OPCODE. DELIVER takes the text, or NIL."
  (cffi:with-foreign-object (fds :int 2)
    (when (minusp (%pipe2 fds #x80000)) (wire-error "pipe2")) ; O_CLOEXEC
    (let ((reader (cffi:mem-aref fds :int 0)) (writer (cffi:mem-aref fds :int 1)))
      (push (make-transfer :fd reader :deadline (new-transfer-deadline) :deliver deliver
                           :octets (make-array 0 :element-type '(unsigned-byte 8)
                                                 :adjustable t :fill-pointer t))
            (wayland-state-transfers state))
      (unwind-protect
           (progn
             (set-nonblocking reader)
             (wire-send (wayland-state-wire state) offer opcode
                        (wl-string type) (list :fd writer)))
        (%close writer)))))

(defun protocol-request-selection (state selection deliver)
  "Start reading SELECTION and return true, or return NIL when it has no text."
  (let* ((device (find-selection-device state selection))
         (offer (and device (selection-device-offer device)))
         (types (rest (assoc offer (selection-device-offers device))))
         (type (find-if (lambda (type) (member type types :test #'string=)) *text-mime-types*)))
    (when (and offer type)
      (receive-offer state offer (if (primary-device-p device) 0 1) type deliver)
      t)))

(defun transfer-text (transfer)
  (let ((octets (coerce (transfer-octets transfer) '(simple-array (unsigned-byte 8) (*)))))
    (handler-case (babel:octets-to-string octets :encoding :utf-8)
      (babel:character-decoding-error () nil))))

(defun pump-read (transfer)
  "Return :MORE, :DONE or :FAILED."
  (cffi:with-foreign-object (data :uint8 65536)
    (loop for count = (%read (transfer-fd transfer) data 65536)
          do (cond ((zerop count) (return :done))
                   ((minusp count) (return (if (member (errno) '(4 11)) :more :failed)))
                   ((> (+ count (length (transfer-octets transfer)))
                       lispterm.display:+selection-limit+)
                    (return :failed)))
             (dotimes (i count)
               (vector-push-extend (cffi:mem-aref data :uint8 i) (transfer-octets transfer))))))

(defun pump-write (transfer)
  "Return :MORE, :DONE or :FAILED."
  (let* ((octets (transfer-octets transfer)) (size (length octets)))
    (cffi:with-pointer-to-vector-data (data octets)
      (loop
        (when (= size (transfer-offset transfer)) (return :done))
        (let ((count (%write (transfer-fd transfer)
                             (cffi:inc-pointer data (transfer-offset transfer))
                             (- size (transfer-offset transfer)))))
          (if (minusp count)
              (return (if (member (errno) '(4 11)) :more :failed))
              (incf (transfer-offset transfer) count)))))))

(defun protocol-pump-transfers (state)
  (dolist (transfer (copy-list (wayland-state-transfers state)))
    (let* ((deliver (transfer-deliver transfer))
           (status (if deliver (pump-read transfer) (pump-write transfer))))
      (when (and (eq status :more) (>= (get-internal-real-time) (transfer-deadline transfer)))
        (setf status :failed))
      (unless (eq status :more)
        (setf (wayland-state-transfers state) (remove transfer (wayland-state-transfers state)))
        (%close (transfer-fd transfer))
        (when deliver
          (funcall deliver (when (eq status :done) (transfer-text transfer))))))))

(defun protocol-close-transfers (state)
  (dolist (transfer (shiftf (wayland-state-transfers state) nil))
    (%close (transfer-fd transfer))))

(defstruct wayland-window protocol events (pending-frame-p nil))
(defun window-protocol (display)
  (wayland-window-protocol (lispterm.display:display-backend-state display)))
(defun backend-failure (condition)
  (error 'lispterm.display:display-connection-lost :detail condition))
(defun convert-event (event display)
  (destructuring-bind (kind &rest args) event
    (case kind
      (:key (apply #'lispterm.display:make-key-event args))
      (:focus (apply #'lispterm.display:make-focus-event args))
      (:mouse (let ((repeat (pixel-repeat (window-protocol display))))
                (apply #'lispterm.display:make-mouse-event
                       :x (- (getf args :x) (* repeat (lispterm.display:display-origin-x display)))
                       :y (- (getf args :y) (* repeat (lispterm.display:display-origin-y display)))
                       args)))
      (:close (lispterm.display:make-close-event))
      (:selection (apply #'lispterm.display:make-selection-event args))
      (:selection-lost (apply #'lispterm.display:make-selection-lost-event args))
      (:paste (apply #'lispterm.display:make-paste-event args))
      (:text (apply #'lispterm.display:make-text-event args))
      (:preedit (apply #'lispterm.display:make-preedit-event args))
      (:resize (let* ((state (window-protocol display))
                      (width (framebuffer-length state (getf args :width)))
                      (height (framebuffer-length state (getf args :height))))
                 (apply #'lispterm.display:make-resize-event
                        :columns (lispterm.display:grid-layout display width height)
                        :rows (nth-value 1 (lispterm.display:grid-layout display width height))
                        :width width :height height
                        args))))))
(defun title-bar-height (display)
  (+ 8 (lispterm.display:font-height (lispterm.display:base-font display))))
(defun adopt-scale (display scale)
  "Take the font for an output of SCALE. Return its density and the logical width and
height that hold the present grid in it."
  (let ((base (lispterm.display:base-font display)) (old (lispterm.display:display-font display)))
    (multiple-value-bind (shown density) (lispterm.display::font-for-scale base scale)
      (setf (lispterm.display::display-scale display) scale)
      (lispterm.display::show-font display base shown density)
      (unless (eq old base) (lispterm.display::close-font old))
      (multiple-value-bind (width height)
          (lispterm.display:window-size-for display (lispterm.display:display-columns display)
                                            (lispterm.display:display-rows display))
        (values density (values (ceiling width density)) (values (ceiling height density)))))))
(defmethod lispterm.display::backend-font-changed ((backend (eql :wayland)) display)
  "The window keeps its size, so a title bar of another height leaves the terminal more
or less of it."
  (declare (ignore backend))
  (let* ((state (window-protocol display)) (inset (title-inset state)))
    (setf (wayland-state-title-height state) (title-bar-height display)
          (wayland-state-density state) (lispterm.display::display-density display)
          (wayland-state-height state)
          (max 1 (+ (wayland-state-height state) (- inset (title-inset state)))))
    (incf (wayland-state-generation state))
    (values (framebuffer-length state (wayland-state-width state))
            (framebuffer-length state (wayland-state-height state)))))
(defmethod lispterm.display:backend-open ((backend (eql :wayland)) display)
  (declare (ignore backend))
  (let ((window (make-wayland-window)))
    (setf (lispterm.display:display-backend-state display) window)
    (setf (wayland-window-protocol window)
          (protocol-open
            :name (lispterm.display:display-name display)
            :width (lispterm.display:display-width display)
            :height (lispterm.display:display-height display)
            :title (lispterm.display:display-title display)
            :app-id (lispterm.display:display-window-class display)
            :decorations (lispterm.display:display-decorations display)
            :title-height (title-bar-height display)
            :compose (lispterm.display:display-compose display)
            :input-method (lispterm.display:display-input-method display)
            :title-font (lambda () (lispterm.display:display-font display))
            :opaque-test (lambda () (= 255 (lispterm.display:display-alpha display)))
            :density-chooser (lambda (scale) (adopt-scale display scale))
            :event-sink (lambda (event) (push event (wayland-window-events window)))
            :resize-sink (lambda (width height scale)
                           (lispterm.display:resize-display
                            display (lispterm.display::scale-length width (lispterm.display::display-density display))
                            (lispterm.display::scale-length height (lispterm.display::display-density display)))
                           (setf (wayland-window-pending-frame-p window) nil)
                           (push (list :resize :width width :height height :scale scale)
                                 (wayland-window-events window)))))
    (open-selection-devices (wayland-window-protocol window))
    (open-text-input (wayland-window-protocol window))
    window))
(defmethod lispterm.display:backend-close ((backend (eql :wayland)) display)
  (declare (ignore backend))
  (let ((window (lispterm.display:display-backend-state display)))
    (when window
      (when (wayland-window-protocol window)
        (protocol-close-transfers (wayland-window-protocol window))
        (close-text-input (wayland-window-protocol window)))
      (protocol-close (wayland-window-protocol window))
        (when *direct-close-hook* (funcall *direct-close-hook* display))
      (setf (lispterm.display:display-backend-state display) nil))))
(defun flush-window (display window)
  (when (wayland-window-pending-frame-p window)
    ;; A negotiated direct presenter returns :unsupported, :busy, or :presented.
    ;; Only the unsupported case is allowed to request a CPU readback buffer.
    (let ((direct (if *direct-present-hook* (funcall *direct-present-hook* display)
                      :unsupported)))
      (when (or (eq direct :presented)
                (and (eq direct :unsupported)
                     (protocol-present (wayland-window-protocol window)
                                       (lispterm.display:display-framebuffer display)
                                       (lispterm.display:display-width display)
                                       (lispterm.display:display-height display))))
        (setf (wayland-window-pending-frame-p window) nil)))))
(defmethod lispterm.display:backend-blit ((backend (eql :wayland)) display framebuffer rectangles)
  (declare (ignore backend framebuffer rectangles))
  (let ((window (lispterm.display:display-backend-state display)))
    (setf (wayland-window-pending-frame-p window) t)
    (handler-case (flush-window display window)
      (error (c) (backend-failure c)))))
(defmethod lispterm.display::backend-wait-descriptors ((backend (eql :wayland)) display)
  (declare (ignore backend))
  (let* ((window (lispterm.display:display-backend-state display))
         (state (and window (wayland-window-protocol window)))
         (wire (and state (wayland-state-wire state))))
    (when (and wire (>= (wire-fd wire) 0)) (list (wire-fd wire)))))
(defmethod lispterm.display:backend-poll ((backend (eql :wayland)) display timeout)
  (declare (ignore backend))
  (let* ((window (lispterm.display:display-backend-state display))
         (state (wayland-window-protocol window)))
    (handler-case
        (progn
          ;; Bound repeat latency without starting a timer thread.
          (let ((wait (if (wayland-state-repeat-key state)
                          (min (or timeout 0) .02) (or timeout 0))))
            (protocol-pump state wait))
          (keyboard-repeat state)
          (protocol-pump-transfers state)
          (protocol-collect-buffers state)
          (flush-window display window)
          (refresh-frame state)
          (mapcar (lambda (event) (convert-event event display))
                  (prog1 (nreverse (wayland-window-events window))
                    (setf (wayland-window-events window) nil))))
      (error (c) (backend-failure c)))))
(defmethod lispterm.display:backend-set-title ((backend (eql :wayland)) display title)
  (declare (ignore backend))
  (handler-case
      (let ((state (window-protocol display)))
        (setf (wayland-state-title state) title)
        (wire-send (wayland-state-wire state) (wayland-state-toplevel state) 2 (wl-string title)))
    (error (c) (backend-failure c))))
(defmethod lispterm.display:backend-set-selection ((backend (eql :wayland)) display selection text)
  (declare (ignore backend))
  (handler-case (protocol-set-selection (window-protocol display) selection text)
    (error (c) (backend-failure c))))
(defmethod lispterm.display:backend-request-selection
    ((backend (eql :wayland)) display selection token)
  (declare (ignore backend))
  (handler-case
      (let ((state (window-protocol display)))
        (protocol-request-selection
         state selection
         (lambda (text) (protocol-emit state :selection :token token :text text))))
    (error (c) (backend-failure c))))
(defun protocol-demand-attention (state)
  "Activate the surface with a token that no input earned. Compositors then mark the
window instead of giving it the focus."
  (let ((wire (wayland-state-wire state)) (activation (wayland-state-activation state)))
    (when (and activation (not (wayland-state-activation-pending-p state)))
      (setf (wayland-state-activation-pending-p state) t)
      (let ((token (wire-id wire :activation-token
                            (lambda (id opcode payload)
                              (when (= opcode 0)
                                (setf (wayland-state-activation-pending-p state) nil)
                                (wire-send wire activation 2 (wl-string (payload-string payload 0))
                                           (wayland-state-surface state))
                                (wire-send wire id 4))))))
        (wire-send wire activation 1 token)
        (wire-send wire token 1 (wl-string (wayland-state-app-id state)))
        (wire-send wire token 3)))))

(defmethod lispterm.display:backend-set-urgent ((backend (eql :wayland)) display urgent-p)
  "The compositor takes the mark away itself when the window gets the focus."
  (declare (ignore backend))
  (when urgent-p
    (handler-case (protocol-demand-attention (window-protocol display))
      (error (c) (backend-failure c)))))
(defmethod lispterm.display:backend-place-input-method ((backend (eql :wayland)) display x y width height)
  (declare (ignore backend))
  (handler-case (place-text-input (window-protocol display) x y width height)
    (error (c) (backend-failure c))))
(defmethod lispterm.display:backend-reset-input-method ((backend (eql :wayland)) display)
  (declare (ignore backend))
  (handler-case (reset-text-input (window-protocol display))
    (error (c) (backend-failure c))))
(defmethod lispterm.display:backend-metrics ((backend (eql :wayland)) display)
  (declare (ignore backend))
  (let ((state (window-protocol display)))
    (list :configure-serial (wayland-state-configure-serial state)
          :configure-states (copy-list (wayland-state-states state))
          :configure-generation (wayland-state-configure-generation state)
          :commit-generation (wayland-state-commit-generation state)
          :frame-generation (wayland-state-frame-generation state)
          :committed-request-id (wayland-state-committed-request-id state)
          :committed-epoch (wayland-state-committed-epoch state)
          :frame-request-id (wayland-state-frame-request-id state)
          :frame-epoch (wayland-state-frame-epoch state)
          :committed-width (wayland-state-committed-width state)
          :committed-height (wayland-state-committed-height state)
          :committed-buffer-width (wayland-state-committed-buffer-width state)
          :committed-buffer-height (wayland-state-committed-buffer-height state)
          :buffer-generation (wayland-state-generation state)
          :buffer-width (buffer-length state (wayland-state-width state))
          :buffer-height (buffer-length state (wayland-state-height state))
          :geometry-transaction (wayland-state-geometry-phase state)
          :frame-pending-p (wayland-state-frame-pending-p state)
          :buffer-scale (pixel-repeat state)
          :output-scale (wayland-state-scale state)
          :title-bar-height (title-inset state)
          :text-input (text-input-status state)
          :configured-p (wayland-state-configured-p state)
          :native-wayland-p t
          :direct-presentation (when *direct-metrics-hook*
                                 (funcall *direct-metrics-hook* state)))))

(defmethod lispterm.display:backend-request-size ((backend (eql :wayland)) display request)
  (declare (ignore backend))
  (let ((state (window-protocol display)))
    (setf (wayland-state-geometry-display state) display
          (wayland-state-geometry-next state) request)
    (protocol-geometry-start state)))
(defmethod lispterm.display:backend-cancel-size ((backend (eql :wayland)) display request)
  (declare (ignore backend))
  (let ((state (window-protocol display)))
    (when state
      (when (eq request (wayland-state-geometry-next state))
        (setf (wayland-state-geometry-next state) nil))
      (protocol-geometry-close state))))
