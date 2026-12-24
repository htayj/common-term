;;;; Native Lisp X11 transport. Pixel storage and glyphs belong to the shared core.

(in-package #:lispterm.display.x11)

(defconstant +paste-limit+ (* 1024 1024))
(defparameter *maximum-queued-conversions* 16)

;; TOKEN is :PASTE, the token of a selection read, or the drag a drop ends. TARGET is
;; the type asked for; text is asked for as UTF-8 first when it is NIL.
(defstruct conversion
  selection token time target deadline reading-p)

(defstruct owned-selection atom text time)

;; What is held over the window. TYPE is the atom it is read as, or NIL when it has no
;; text; READY-P is false until the source's list of types has been read, and a position
;; that arrives before is answered then.
(defstruct drag source version type ready-p (position-p nil))

(defstruct x-state
  client
  window
  gc
  depth
  bpp
  pad
  byte-order
  red-mask
  green-mask
  blue-mask
  ;; The bits of a pixel for its alpha, 0 where the window is opaque, and whether the
  ;; server could have given it a visual with some.
  (alpha-mask 0) argb-server-p
  events
  keyboard held-keys stale-keymap-p
  refreshing
  pending-keys geometry-next geometry-query-p geometry-sent-size configure-sequence
  paste-property utf8-string conversion queued-conversions
  clipboard targets timestamp utf8-text stamp-property
  owned-selections pending-claims foreign-requests root atoms drag
  ;; The XIM client, or NIL when input methods are not used.
  xim
  ;; The server time of the last key or button event, which a paste answers.
  (input-time xclhb:+time--current-time+))

(defun queue-event (d event) (push event (x-state-events (display-backend-state d))))

(defun atom-id (c name)
  (let* ((bytes (babel:string-to-octets name :encoding :utf-8))
         (reply (xclhb:intern-atom-sync c 0 (length bytes) bytes)))
    (xclhb:intern-atom-reply-atom reply)))

(defun deliver-conversion (display conversion text)
  (let ((token (conversion-token conversion)))
    (cond ((typep token 'drag)
           (deliver-drop display (display-backend-state display) conversion text))
          ((not (eq token :paste))
           (queue-event display (make-selection-event :token token :text text)))
          (text (queue-event display (make-paste-event :text text))))))

(defun convert-selection (state target)
  (let ((conversion (x-state-conversion state)) (client (x-state-client state)))
    (setf (conversion-target conversion) target)
    (xclhb:convert-selection client (x-state-window state) (conversion-selection conversion)
                             target (x-state-paste-property state) (conversion-time conversion))
    (xclhb:flush client)))

(defun start-conversion (state conversion)
  (setf (x-state-conversion state) conversion
        (conversion-deadline conversion) (+ (get-internal-real-time)
                                            (* 5 internal-time-units-per-second)))
  (xclhb:delete-property (x-state-client state) (x-state-window state)
                         (x-state-paste-property state))
  (convert-selection state (or (conversion-target conversion) (x-state-utf8-string state))))

(defun request-conversion (state conversion)
  "Conversions share one property, so they run one at a time. Return NIL when too
many are waiting."
  (cond ((null (x-state-conversion state)) (start-conversion state conversion) t)
        ((< (length (x-state-queued-conversions state)) *maximum-queued-conversions*)
         (setf (x-state-queued-conversions state)
               (append (x-state-queued-conversions state) (list conversion)))
         t)))

(defun finish-conversion (display state text)
  (let ((conversion (shiftf (x-state-conversion state) nil))
        (client (x-state-client state)))
    (xclhb:delete-property client (x-state-window state) (x-state-paste-property state))
    (xclhb:flush client)
    (deliver-conversion display conversion text)
    (when (x-state-queued-conversions state)
      (start-conversion state (pop (x-state-queued-conversions state))))))

(defun selection-text (reply target)
  ;; A different type (including INCR), a partial read, or invalid text
  ;; is not usable. X11 STRING is ISO-8859-1, not UTF-8.
  (when (and (= target (xclhb:get-property-reply-type reply))
             (= 8 (xclhb:get-property-reply-format reply))
             (zerop (xclhb:get-property-reply-bytes-after reply)))
    (let ((bytes (xclhb:get-property-reply-value reply)))
      (when (<= 1 (length bytes) +paste-limit+)
        (handler-case
            (babel:octets-to-string bytes :encoding
                                   (if (= target xclhb:+atom--string+) :latin-1 :utf-8))
          (babel:character-decoding-error () nil))))))

(defun read-conversion (display state conversion)
  (let ((client (x-state-client state))
        (target (conversion-target conversion)))
    (setf (conversion-reading-p conversion) t)
    (xclhb:get-property client
      (lambda (reply) (finish-conversion display state (selection-text reply target)))
      0 (x-state-window state) (x-state-paste-property state) target
      0 (/ +paste-limit+ 4))
    (xclhb:flush client)))

(defun selection-notify (display event)
  (let* ((state (display-backend-state display))
         (conversion (x-state-conversion state))
         (property (xclhb:selection-notify-event-property event)))
    (when (and conversion (not (conversion-reading-p conversion))
               (= (x-state-window state) (xclhb:selection-notify-event-requestor event))
               (= (conversion-selection conversion) (xclhb:selection-notify-event-selection event))
               (= (conversion-time conversion) (xclhb:selection-notify-event-time event))
               (= (conversion-target conversion) (xclhb:selection-notify-event-target event)))
      (cond ((= property (x-state-paste-property state)) (read-conversion display state conversion))
            ((zerop property)
             (if (and (= (conversion-target conversion) (x-state-utf8-string state))
                      (not (typep (conversion-token conversion) 'drag)))
                 (convert-selection state xclhb:+atom--string+)
                 (finish-conversion display state nil)))))))

(defun selection-atom (state selection)
  (ecase selection
    (:clipboard (x-state-clipboard state))
    (:primary xclhb:+atom--primary+)))

(defun find-owned-selection (state atom)
  (find atom (x-state-owned-selections state) :key #'owned-selection-atom))

(defun claim-pending-selections (state time)
  (let ((client (x-state-client state)))
    (dolist (claim (nreverse (shiftf (x-state-pending-claims state) nil)))
      (destructuring-bind (atom . text) claim
        (xclhb:set-selection-owner client (x-state-window state) atom time)
        (setf (x-state-owned-selections state)
              (cons (make-owned-selection :atom atom :text text :time time)
                    (remove atom (x-state-owned-selections state) :key #'owned-selection-atom)))))
    (xclhb:flush client)))

(defmethod backend-set-selection ((backend (eql :x11)) display selection text)
  (handler-case
      (let* ((state (display-backend-state display)) (client (x-state-client state)))
        (push (cons (selection-atom state selection) text) (x-state-pending-claims state))
        ;; ICCCM 2.1 wants a server time for the claim. Appending nothing to a
        ;; property makes the server send one in PropertyNotify.
        (xclhb:change-property client xclhb:+prop-mode--append+ (x-state-window state)
                               (x-state-stamp-property state) xclhb:+atom--string+ 8 0
                               (make-array 0 :element-type '(unsigned-byte 8)))
        (xclhb:flush client))
    (stream-error (e) (error 'display-connection-lost :detail e))))

(defmethod backend-request-selection ((backend (eql :x11)) display selection token)
  (handler-case
      (let* ((state (display-backend-state display)) (paste-p (eq token :paste))
             (atom (selection-atom state selection)))
        ;; Coalesce repeated pastes while one is outstanding.
        (unless (and paste-p
                     (find-if (lambda (conversion)
                                (and conversion (eq :paste (conversion-token conversion))
                                     (= atom (conversion-selection conversion))))
                              (cons (x-state-conversion state) (x-state-queued-conversions state))))
          (request-conversion state (make-conversion
                                     :selection atom :token token
                                     :time (if paste-p (x-state-input-time state)
                                               xclhb:+time--current-time+)))))
    (stream-error (e) (error 'display-connection-lost :detail e))))

(defun property-notify (state event)
  (when (and (= (x-state-stamp-property state) (xclhb:property-notify-event-atom event))
             (x-state-pending-claims state))
    (claim-pending-selections state (xclhb:property-notify-event-time event))))

(defun time-before-p (time reference)
  "Whether the 32-bit server TIME precedes REFERENCE, allowing for wraparound."
  (logbitp 31 (ldb (byte 32 0) (- time reference))))

(defun selection-clear (display event)
  (let* ((state (display-backend-state display))
         (atom (xclhb:selection-clear-event-selection event))
         (owned (find-owned-selection state atom)))
    (when (and owned (not (time-before-p (xclhb:selection-clear-event-time event)
                                         (owned-selection-time owned))))
      (setf (x-state-owned-selections state) (remove owned (x-state-owned-selections state)))
      (queue-event display (make-selection-lost-event
                            :selection (if (= atom xclhb:+atom--primary+) :primary :clipboard))))))

(defun atom-octets (atoms)
  (apply #'concatenate '(vector (unsigned-byte 8)) (mapcar #'xclhb:card32->card8-vector atoms)))

(defun latin-1-octets (text)
  (babel:string-to-octets (substitute-if #\? (lambda (char) (> (char-code char) 255)) text)
                          :encoding :latin-1))

(defun selection-reply (state owned target)
  "Return the type, format and octets of OWNED converted to TARGET, or NIL."
  (let ((text (owned-selection-text owned)))
    (cond ((= target (x-state-targets state))
           (values xclhb:+atom--atom+ 32
                   (atom-octets (list (x-state-targets state) (x-state-timestamp state)
                                      (x-state-utf8-string state) (x-state-utf8-text state)
                                      xclhb:+atom--string+))))
          ((= target (x-state-timestamp state))
           (values xclhb:+atom--integer+ 32 (atom-octets (list (owned-selection-time owned)))))
          ((or (= target (x-state-utf8-string state)) (= target (x-state-utf8-text state)))
           (values target 8 (babel:string-to-octets text :encoding :utf-8)))
          ((= target xclhb:+atom--string+)
           (values target 8 (latin-1-octets text))))))

(defun note-foreign-request (state sequence)
  "The window a selection is sent to can disappear at any time, so errors from
SEQUENCE say nothing about this display."
  (let ((sequences (cons sequence (x-state-foreign-requests state))))
    (setf (x-state-foreign-requests state) (subseq sequences 0 (min 64 (length sequences))))))

(defun handle-x-error (state condition)
  (unless (member (xclhb:x-error-sequence-number condition) (x-state-foreign-requests state))
    (error 'display-error :detail condition)))

(defun send-selection-notify (state event property)
  (let ((octets (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
        (requestor (xclhb:selection-request-event-requestor event)))
    (xclhb::write-selection-notify-event
     octets (xclhb::make-offset 0)
     (xclhb:make-selection-notify-event
      :code xclhb:+selection-notify-event+
      :time (xclhb:selection-request-event-time event) :requestor requestor
      :selection (xclhb:selection-request-event-selection event)
      :target (xclhb:selection-request-event-target event) :property property))
    (note-foreign-request state (xclhb:send-event (x-state-client state) 0 requestor 0 octets))))

(defun selection-request (display event)
  (let* ((state (display-backend-state display)) (client (x-state-client state))
         (target (xclhb:selection-request-event-target event))
         (time (xclhb:selection-request-event-time event))
         ;; Obsolete clients leave the property out and expect the target there.
         (property (if (zerop (xclhb:selection-request-event-property event)) target
                       (xclhb:selection-request-event-property event)))
         (owned (find-owned-selection state (xclhb:selection-request-event-selection event))))
    (multiple-value-bind (type format octets)
        (when (and owned (or (zerop time)
                             (not (time-before-p time (owned-selection-time owned)))))
          (selection-reply state owned target))
      (cond ((and octets (<= (length octets) +selection-limit+))
             (note-foreign-request
              state (xclhb:change-property client xclhb:+prop-mode--replace+
                                           (xclhb:selection-request-event-requestor event)
                                           property type format (/ (length octets) (/ format 8))
                                           octets))
             (send-selection-notify state event property))
            (t (send-selection-notify state event 0))))
    (xclhb:flush client)))

(defun queue-mouse-event (display action button x y state)
  (queue-event display
    (make-mouse-event :action action :button button
      :x (- x (display-origin-x display)) :y (- y (display-origin-y display))
      :modifiers (state-modifiers (x-state-keyboard (display-backend-state display)) state))))

(defun dispatch-key-press (display state code description modifiers)
  (multiple-value-bind (action modifiers held)
      (ltd::press-key (x-state-held-keys state) code (getf description :key) modifiers)
    (setf (x-state-held-keys state) held)
    (queue-event display (apply #'make-key-event :action action :modifiers modifiers
                                description))))

(defun dispatch-key-release (display state code description modifiers)
  (multiple-value-bind (entry modifiers held)
      (ltd::release-key (x-state-held-keys state) code modifiers)
    (setf (x-state-held-keys state) held)
    (when entry
      (queue-event display (apply #'make-key-event :action :release :modifiers modifiers
                                  :key (ltd::held-key-key entry) :text nil description)))))

(defun dispatch-key (display down-p code state-field)
  (let ((state (display-backend-state display)))
    (if (x-state-refreshing state)
        (push (list down-p code state-field) (x-state-pending-keys state))
        (let* ((keyboard (x-state-keyboard state)) (compose (display-compose display))
               (description (translate-key keyboard code state-field))
               (modifiers (state-modifiers keyboard state-field)))
          (cond ((not down-p)
                 (ltd::compose-release compose code)
                 (dispatch-key-release display state code description modifiers))
                (t (let ((description
                           (ltd::compose-press
                            compose code (typed-keysym keyboard code state-field) description
                            :chord-p (state-chord-p keyboard state-field)
                            :repeat-p (find code (x-state-held-keys state)
                                            :key #'ltd::held-key-code))))
                     (when description
                       (dispatch-key-press display state code description modifiers)))))))))

(defun refresh-keymap (display)
  (let ((state (display-backend-state display)))
    (setf (x-state-stale-keymap-p state) t)
    (unless (x-state-refreshing state)
      (setf (x-state-refreshing state) t)
      (unwind-protect
           ;; The keymap can change again while a reply is on its way.
           (loop while (shiftf (x-state-stale-keymap-p state) nil)
                 do (setf (x-state-keyboard state) (read-keyboard (x-state-client state))))
        (setf (x-state-refreshing state) nil))
      (dolist (event (nreverse (shiftf (x-state-pending-keys state) nil)))
        (apply #'dispatch-key display event)))))

(defun set-window-identity (display client window)
  (let* ((name (display-window-class display))
         (class (babel:string-to-octets name :encoding :latin-1))
         (width (1+ (length class)))
         (value (make-array (* 2 width) :element-type '(unsigned-byte 8) :initial-element 0))
         (hostname (babel:string-to-octets (machine-instance) :encoding :latin-1)))
    (when (find 0 class)
      (error 'display-error :detail "Window class must not contain NUL"))
    (replace value class)
    (replace value class :start1 width)
    (xclhb:change-property client xclhb:+prop-mode--replace+ window xclhb:+atom--wm-class+
                           xclhb:+atom--string+ 8 (length value) value)
    (xclhb:change-property client xclhb:+prop-mode--replace+ window (atom-id client "_NET_WM_PID")
                           xclhb:+atom--cardinal+ 32 1
                           (xclhb:card32->card8-vector (sb-unix:unix-getpid)))
    (xclhb:change-property client xclhb:+prop-mode--replace+ window xclhb:+atom--wm-client-machine+
                           xclhb:+atom--string+ 8 (length hostname) hostname)))
(defmethod backend-open ((backend (eql :x11)) d)
  (let* ((c (or (xclhb:x-connect nil (display-name d)) (error "X connection rejected")))
         (state (setf (display-backend-state d) (make-x-state :client c)))
         (info (xclhb:client-server-information c))
         (screen (elt (xclhb:setup-roots info) 0))
         (translucent (translucent-visual info screen))
         (argb (unless (= 255 (display-alpha d)) translucent))
         (depth (if argb 32 (xclhb:screen-root-depth screen)))
         (fmt (find depth (xclhb:setup-pixmap-formats info) :key #'xclhb:format-depth))
         (visual
          (or argb
              (loop for dep across (xclhb:screen-allowed-depths screen)
                    thereis (find (xclhb:screen-root-visual screen) (xclhb:depth-visuals dep) :key
                                  #'xclhb:visualtype-visual-id))))
         (win (xclhb:allocate-resource-id c))
         (gc (xclhb:allocate-resource-id c)))
    (setf (display-backend-state d) state
          (x-state-window state) win
          (x-state-gc state) gc
          (x-state-depth state) depth
          (x-state-bpp state) (xclhb:format-bits-per-pixel fmt)
          (x-state-pad state) (xclhb:format-scanline-pad fmt)
          (x-state-byte-order state) (xclhb:setup-image-byte-order info)
          (x-state-red-mask state) (xclhb:visualtype-red-mask visual)
          (x-state-green-mask state) (xclhb:visualtype-green-mask visual)
          (x-state-blue-mask state) (xclhb:visualtype-blue-mask visual)
          (x-state-alpha-mask state) (if argb (visual-alpha-mask argb) 0)
          (x-state-argb-server-p state) (and translucent t))
    (unless (or argb (= 255 (display-alpha d)))
      (setf (display-alpha d) 255)
      (resize-display d (display-width d) (display-height d)))
    (unless
        (and (member (x-state-bpp state) '(16 24 32)) (= 4 (xclhb:visualtype-class visual)))
      (error "X11 requires a TrueColor 16/24/32-bit visual"))
    (xclhb:set-default-error-handler c (lambda (e) (handle-x-error state e)))
    (apply #'xclhb:create-window c depth win (xclhb:screen-root screen) 0 0 (display-width d)
           (display-height d) 0 1 (xclhb:visualtype-visual-id visual)
           ;; A window of another depth than its parent needs a border and colours of its own.
           (logior (ash 1 11) (if argb (logior (ash 1 3) (ash 1 13)) 0))
           (append (make-list 11 :initial-element 0)
                   (list (logior 1 (ash 1 xclhb:+event-mask--key-release+)
                                 (ash 1 xclhb:+event-mask--button-press+)
                                 (ash 1 xclhb:+event-mask--button-release+)
                                 (ash 1 xclhb:+event-mask--pointer-motion+)
                                 (ash 1 15) (ash 1 17) (ash 1 21) (ash 1 22)))
                   (list 0 (if argb (create-window-colormap c screen argb) 0) 0)))
    (apply #'xclhb:create-gc c gc win 0 (make-list 23 :initial-element 0))
    (start-xkb c)
    (xclhb:set-extension-event-handler c "XKEYBOARD" 0
      (lambda (kind) (when (<= kind 1) (refresh-keymap d)))) ; new keyboard, new map
    (refresh-keymap d)
    (setf (x-state-paste-property state) (atom-id c "_COMMON_TERM_PRIMARY")
          (x-state-utf8-string state) (atom-id c "UTF8_STRING")
          (x-state-clipboard state) (atom-id c "CLIPBOARD")
          (x-state-targets state) (atom-id c "TARGETS")
          (x-state-timestamp state) (atom-id c "TIMESTAMP")
          (x-state-utf8-text state) (atom-id c "text/plain;charset=utf-8")
          (x-state-stamp-property state) (atom-id c "_COMMON_TERM_SELECTION_TIME"))
    (xclhb:set-event-handler c 28 (lambda (e)
                                   (xim-servers-changed state (xclhb:property-notify-event-window e)
                                                        (xclhb:property-notify-event-atom e))
                                   (property-notify state e)))
    (xclhb:set-event-handler c 29 (lambda (e) (selection-clear d e)))
    (xclhb:set-event-handler c 30 (lambda (e) (selection-request d e)))
    (xclhb:set-event-handler c 31 (lambda (e) (selection-notify d e)))
    (xclhb:set-event-handler c 2
      (lambda (e)
        (setf (x-state-input-time state) (xclhb:key-press-event-time e))
        (unless (xim-takes-key state (subseq (xclhb:client-input-buffer c) 0 32))
          (dispatch-key d t (xclhb:key-press-event-detail e) (xclhb:key-press-event-state e)))))
    (xclhb:set-event-handler c 3
      (lambda (e)
        (unless (xim-takes-key state (subseq (xclhb:client-input-buffer c) 0 32))
          (dispatch-key d nil (xclhb:key-release-event-detail e) (xclhb:key-release-event-state e)))))
    (xclhb:set-event-handler c 4
      (lambda (e)
        (setf (x-state-input-time state) (xclhb:button-press-event-time e))
        (queue-mouse-event d :press (xclhb:button-press-event-detail e)
                           (xclhb:button-press-event-event-x e) (xclhb:button-press-event-event-y e)
                           (xclhb:button-press-event-state e))))
    (xclhb:set-event-handler c 5
      (lambda (e)
        (setf (x-state-input-time state) (xclhb:button-release-event-time e))
        (queue-mouse-event d :release (xclhb:button-release-event-detail e)
                           (xclhb:button-release-event-event-x e) (xclhb:button-release-event-event-y e)
                           (xclhb:button-release-event-state e))))
    (xclhb:set-event-handler c 6
      (lambda (e)
        (queue-mouse-event d :motion nil
                           (xclhb:motion-notify-event-event-x e) (xclhb:motion-notify-event-event-y e)
                           (xclhb:motion-notify-event-state e))))
    (xclhb:set-event-handler c 12
                             (lambda (e)
                               (declare (ignore e))
                               (setf (display-damage d)
                                       (list
                                        (list 0 0 (display-width d) (display-height d))))))
    (xclhb:set-event-handler c 22
      (lambda (e)
        ;; The generated event drops the SendEvent bit and the sequence. The
        ;; input buffer still contains the current event; sequence is diagnostic.
        (let ((bytes (xclhb:client-input-buffer c)))
          (x11-handle-configure d (xclhb:configure-notify-event-window e)
            (xclhb:configure-notify-event-width e) (xclhb:configure-notify-event-height e)
            (xclhb::read-card16 bytes 2) (logbitp 7 (aref bytes 0))))))
    (xclhb:set-event-handler c 9
                             (lambda (e)
                               (declare (ignore e))
                               (setf (x-state-held-keys state) nil)
                               (ltd::reset-compose (display-compose d))
                               (focus-xim state t)
                               (queue-event d (make-focus-event :focused-p t))))
    (xclhb:set-event-handler c 10
                             (lambda (e)
                               (declare (ignore e))
                               ;; A key released from here on is another window's.
                               (setf (x-state-held-keys state) nil)
                               (ltd::reset-compose (display-compose d))
                               (focus-xim state nil)
                               (queue-event d (make-focus-event :focused-p nil))))
    ;; An unmapped window counts as iconified, as in xterm.
    (xclhb:set-event-handler c 18 (lambda (e) (declare (ignore e)) (setf (display-iconified-p d) t)))
    (xclhb:set-event-handler c 19 (lambda (e) (declare (ignore e)) (setf (display-iconified-p d) nil)))
    (xclhb:set-event-handler c 17
                             (lambda (e)
                               (let ((window (xclhb:destroy-notify-event-window e)))
                                 (if (= window win)
                                     (queue-event d (make-close-event))
                                     (xim-window-destroyed state window)))))
    (xclhb:set-event-handler c 34 (lambda (e) (declare (ignore e)) (refresh-keymap d)))
    (open-client-messages d state (xclhb:screen-root screen))
    (when (display-input-method d) (open-xim d (xclhb:screen-root screen)))
    (backend-set-title backend d (display-title d))
    (backend-set-icon-name backend d (display-title d))
    (set-window-identity d c win)
    (set-size-hints d)
    (xclhb:map-window c win)
    (xclhb:flush c)))

(defmethod backend-close ((backend (eql :x11)) d)
  (let ((s (display-backend-state d)))
    (when s
      ;; The auto-close stream owns the socket; disconnect also frees its X
      ;; resources. Retain the client and resource IDs on any nonlocal exit so
      ;; CLOSE-DISPLAY can retry cleanup rather than declaring quiescence.
      (close (xclhb:client-stream (x-state-client s)) :abort t)
      (setf (display-backend-state d) nil))))

(defun process-packet (c)
  (let ((buffer (xclhb:client-input-buffer c)))
    (unless (= 32 (read-sequence buffer (xclhb:client-stream c) :end 32))
      (error 'display-connection-lost :detail "X11 peer closed"))
    (let ((type (aref buffer 0)))
      (case type
        (0 (xclhb::process-error c buffer))
        (1 (xclhb::process-reply c buffer))
        (otherwise (xclhb::process-event c type buffer))))))

(defmethod backend-wait-descriptors ((backend (eql :x11)) d)
  (let* ((s (display-backend-state d))
         (c (and s (x-state-client s)))
         (stream (and c (xclhb:client-stream c))))
    (when (and stream (open-stream-p stream)) (list (sb-sys:fd-stream-fd stream)))))

(defmethod backend-poll ((backend (eql :x11)) d timeout)
  (handler-case
   (let* ((s (display-backend-state d))
          (c (x-state-client s))
          (stream (xclhb:client-stream c))
          (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
       (check-xim-deadline s)
       ;; An unresponsive owner must not permanently disable selections.
       (let ((conversion (x-state-conversion s)))
         (when (and conversion (not (conversion-reading-p conversion))
                    (>= (get-internal-real-time) (conversion-deadline conversion)))
           (finish-conversion d s nil)))
     (loop do (loop while (or (listen stream)
                              (sb-sys:wait-until-fd-usable (sb-sys:fd-stream-fd stream) :input
                                                           0))
                    do (process-packet c))
           when (or (x-state-events s) (>= (get-internal-real-time) deadline)) return (prog1
                                                                                          (nreverse
                                                                                           (x-state-events
                                                                                            s))
                                                                                        (setf (x-state-events
                                                                                               s)
                                                                                                nil))
           do (sleep (min 0.005 timeout))))
   (stream-error (e) (error 'display-connection-lost :detail e))))

(defun channel-pixel (value mask)
  (let ((shift (1- (integer-length (logand mask (- mask))))))
    (ash (round (* value (ash mask (- shift))) 255) shift)))

(defun channel-table (mask)
  "What CHANNEL-PIXEL gives each of the 256 values of a channel under MASK."
  (let ((table (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)))
    (unless (zerop mask)
      (dotimes (value 256) (setf (aref table value) (channel-pixel value mask))))
    table))

(defun pack-image-rows (framebuffer bytes width y count stride octets lsb-first-p
                        alpha red green blue)
  "Write COUNT rows of FRAMEBUFFER from row Y into BYTES as the server's pixels of OCTETS
octets, whose channels the four tables place."
  (declare (type (simple-array (unsigned-byte 32) (*)) framebuffer alpha red green blue)
           (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type (integer 0 65535) width y count) (type (integer 0 #.(* 4 65536)) stride)
           (type (integer 1 4) octets)
           (optimize speed))
  (dotimes (dy count)
    (let ((source (* (+ y dy) width)) (target (* dy stride)))
      (declare (type (integer 0 #.most-positive-fixnum) source target))
      (dotimes (x width)
        (let* ((rgb (aref framebuffer (+ source x)))
               (pixel (logior (aref alpha (ldb (byte 8 24) rgb)) (aref red (ldb (byte 8 16) rgb))
                              (aref green (ldb (byte 8 8) rgb)) (aref blue (ldb (byte 8 0) rgb))))
               (p (+ target (* x octets))))
          (declare (type (unsigned-byte 32) pixel))
          (dotimes (i octets)
            (setf (aref bytes (+ p i))
                  (ldb (byte 8 (* 8 (if lsb-first-p i (- octets i 1)))) pixel))))))))

(defun damaged-rows (rectangles height)
  "The first row and the row after the last that RECTANGLES, each (X Y WIDTH HEIGHT),
touch within HEIGHT rows."
  (loop for (nil y nil rows) in rectangles
        minimize y into first maximize (+ y rows) into end
        finally (return (values (max 0 (min first height)) (max 0 (min end height))))))

(defun put-image-rows (client window gc width height y depth bytes)
  "Send XCLHB:PUT-IMAGE's request for HEIGHT rows of Z-format pixels in BYTES at row Y:
its header, then the pixels as they are, which the general encoder writes one octet at
a time."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes))
  (let* ((padded (* 4 (ceiling (length bytes) 4)))
         (header (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0))
         (stream (xclhb:client-stream client))
         (number (xclhb:client-request-sequence-number client)))
    (xclhb::write-card8 header 0 72)
    (xclhb::write-card8 header 1 xclhb:+image-format--zpixmap+)
    (xclhb::write-card16 header 2 (/ (+ 24 padded) 4))
    (xclhb::write-card32 header 4 window)
    (xclhb::write-card32 header 8 gc)
    (xclhb::write-card16 header 12 width)
    (xclhb::write-card16 header 14 height)
    (xclhb::write-int16 header 16 0)
    (xclhb::write-int16 header 18 y)
    (xclhb::write-card8 header 20 0)
    (xclhb::write-card8 header 21 depth)
    (write-sequence header stream)
    (write-sequence bytes stream)
    (dotimes (index (- padded (length bytes))) (write-byte 0 stream))
    (setf (xclhb:client-request-sequence-number client) (if (= number #xffff) 0 (1+ number)))
    number))

(defmethod backend-blit ((backend (eql :x11)) d framebuffer rectangles)
  (handler-case
   (let* ((s (display-backend-state d))
          (c (x-state-client s))
          (w (display-width d))
          (h (display-height d))
          (bpp (x-state-bpp s))
          (stride (* (/ (x-state-pad s) 8) (ceiling (* w bpp) (x-state-pad s))))
          (limit
           (min 240000
                (-
                 (* 4 (xclhb:setup-maximum-request-length (xclhb:client-server-information c)))
                 32)))
          (lines (max 1 (floor limit stride)))
          (framebuffer (coerce framebuffer '(simple-array (unsigned-byte 32) (*))))
          (alpha (channel-table (x-state-alpha-mask s))) (red (channel-table (x-state-red-mask s)))
          (green (channel-table (x-state-green-mask s)))
          (blue (channel-table (x-state-blue-mask s))))
     (when (> stride limit)
       (error 'display-error :detail "X11 row exceeds negotiated request size"))
     ;; Only the rows that were drawn are sent again.
     (multiple-value-bind (first end) (damaged-rows rectangles h)
       (loop for y from first below end by lines
             for count = (min lines (- end y))
             do (let ((bytes (make-array (* stride count) :element-type '(unsigned-byte 8)
                                                         :initial-element 0)))
                  (pack-image-rows framebuffer bytes w y count stride (/ bpp 8)
                                   (zerop (x-state-byte-order s)) alpha red green blue)
                  (put-image-rows c (x-state-window s) (x-state-gc s) w count y
                                  (x-state-depth s) bytes))))
     (x11-geometry-presented d)
     (xclhb:flush c))
   (stream-error (e) (error 'display-connection-lost :detail e))))

(defun set-window-name (d property net-property name)
  "Set the ICCCM PROPERTY, whose STRING type is ISO-8859-1, and its EWMH counterpart."
  (let* ((s (display-backend-state d))
         (c (x-state-client s))
         (latin-1 (latin-1-octets name))
         (utf-8 (babel:string-to-octets name :encoding :utf-8)))
    (xclhb:change-property c xclhb:+prop-mode--replace+ (x-state-window s) property
                           xclhb:+atom--string+ 8 (length latin-1) latin-1)
    (xclhb:change-property c xclhb:+prop-mode--replace+ (x-state-window s)
                           (atom-id c net-property) (atom-id c "UTF8_STRING")
                           8 (length utf-8) utf-8)
    (xclhb:flush c)))

(defmethod backend-set-title ((backend (eql :x11)) d title)
  (set-window-name d xclhb:+atom--wm-name+ "_NET_WM_NAME" title))

(defmethod backend-set-icon-name ((backend (eql :x11)) d name)
  (set-window-name d xclhb:+atom--wm-icon-name+ "_NET_WM_ICON_NAME" name))

(defconstant +urgency-hint+ 256)

(defun send-net-wm-state (state action name)
  "Ask the window manager to do ACTION, 1 to add or 0 to remove, to a _NET_WM_STATE."
  (let* ((client (x-state-client state))
         (root (xclhb:screen-root (elt (xclhb:setup-roots (xclhb:client-server-information client)) 0)))
         (octets (concatenate
                  '(vector (unsigned-byte 8))
                  (vector 33 32 0 0)
                  (atom-octets (list (x-state-window state) (atom-id client "_NET_WM_STATE")
                                     action (atom-id client name) 0 1 0)))))
    ;; SubstructureNotify and SubstructureRedirect, as EWMH asks.
    (xclhb:send-event client 0 root (logior (ash 1 19) (ash 1 20)) octets)))

(defmethod backend-set-urgent ((backend (eql :x11)) display urgent-p)
  (handler-case
      (let* ((state (display-backend-state display)) (client (x-state-client state)))
        (xclhb:change-property client xclhb:+prop-mode--replace+ (x-state-window state)
                               xclhb:+atom--wm-hints+ xclhb:+atom--wm-hints+ 32 9
                               (atom-octets (cons (if urgent-p +urgency-hint+ 0)
                                                  (make-list 8 :initial-element 0))))
        (send-net-wm-state state (if urgent-p 1 0) "_NET_WM_STATE_DEMANDS_ATTENTION")
        (xclhb:flush client))
    (stream-error (e) (error 'display-connection-lost :detail e))))

(defmethod backend-metrics ((backend (eql :x11)) d)
  (let ((s (display-backend-state d)))
    (when s
      (list :configure-sequence (x-state-configure-sequence s)
            :window-id (x-state-window s) :depth (x-state-depth s) :bits-per-pixel
            (x-state-bpp s) :input-method (xim-status s)))))

(defun x11-target-matches-p (request width height)
  (and request (= width (lispterm.display:geometry-request-width request))
       (= height (lispterm.display:geometry-request-height request))))
(defun x11-geometry-configured (display width height)
  (let ((request (ltd:display-geometry-request display)))
    (when (and request (eq (ltd:geometry-request-phase request) :pending)
               (x11-target-matches-p request width height))
      (ltd:geometry-result display request :surface-ready)
      (setf (display-damage display) (list (list 0 0 width height))))))

(defun x11-handle-configure (display window width height sequence synthetic-p)
  (let ((s (display-backend-state display)))
    (when (and (not synthetic-p) (eql window (x-state-window s))
               (not (and (= width (display-width display)) (= height (display-height display)))))
      (resize-display display width height)
      (let ((request (ltd:display-geometry-request display)))
        (setf (x-state-configure-sequence s) sequence)
        (when (equal (x-state-geometry-sent-size s) (cons width height))
          (setf (x-state-geometry-sent-size s) nil))
        (queue-event display (make-resize-event :width width :height height
                               :rows (display-rows display) :columns (display-columns display)
                               :serial sequence))
        ;; A size change is actual even if it does not match the current
        ;; request. X event order does not tell us whether a WM is done.
        (if (x11-target-matches-p request width height)
            (x11-geometry-configured display width height)
            (when (and request (member (ltd:geometry-request-phase request) '(:surface-ready :closing)))
              (ltd:geometry-result display request :pending)))))))

(defun x11-start-size-request (display)
  (let* ((s (display-backend-state display)) (request (x-state-geometry-next s)))
    (when request
      (let* ((c (x-state-client s))
             (width (ltd:geometry-request-width request))
             (height (ltd:geometry-request-height request))
             (sent (x-state-geometry-sent-size s)))
        (cond ((or (not (x11-target-matches-p request (display-width display) (display-height display)))
                   (and sent (not (equal sent (cons width height)))))
               ;; A still-outstanding different target can make the cached
               ;; local size stale. Send a reverse even if the cache matches it.
               (setf (x-state-geometry-next s) nil (x-state-geometry-sent-size s) (cons width height))
               (xclhb:configure-window c (x-state-window s)
                                      (logior (ash 1 xclhb:+config-window--width+)
                                              (ash 1 xclhb:+config-window--height+))
                                      0 0 width height 0 0 0)
               (xclhb:flush c))
              ((not (x-state-geometry-query-p s))
               (setf (x-state-geometry-next s) nil (x-state-geometry-query-p s) t)
               ;; Query only a possible no-op. Never use a reply to publish a
               ;; changed size: a genuine size ConfigureNotify must do that.
               (xclhb:get-geometry c
                 (lambda (reply)
                   (setf (x-state-geometry-query-p s) nil)
                   (when (and (ltd:geometry-current-p display request)
                              (x11-target-matches-p request (display-width display) (display-height display))
                              (x11-target-matches-p request (xclhb:get-geometry-reply-width reply)
                                                              (xclhb:get-geometry-reply-height reply)))
                     (x11-geometry-configured display width height))
                   (x11-start-size-request display))
                 (x-state-window s))
               (xclhb:flush c)))))))
(defmethod lispterm.display:backend-request-size ((backend (eql :x11)) display request)
  (declare (ignore backend))
  (setf (x-state-geometry-next (display-backend-state display)) request)
  (x11-start-size-request display))
(defmethod lispterm.display:backend-cancel-size ((backend (eql :x11)) display request)
  (declare (ignore backend request))
  (let ((s (display-backend-state display)))
    (when s (setf (x-state-geometry-next s) nil))))
(defun x11-geometry-presented (display)
  (let ((r (lispterm.display:display-geometry-request display))
        (s (display-backend-state display)))
    (when (and (not (x-state-geometry-query-p s))
               (eq :surface-ready (getf (lispterm.display:geometry-status display) :phase))
               (x11-target-matches-p r (display-width display) (display-height display)))
      (setf (x-state-geometry-query-p s) t)
      (lispterm.display:geometry-result display r :closing)
      ;; Ordered after PutImage: server-compatible, not externally visible.
      (xclhb:get-geometry (x-state-client s)
        (lambda (reply)
          (setf (x-state-geometry-query-p s) nil)
          (when (and (ltd:geometry-current-p display r)
                     (eq (ltd:geometry-request-phase (ltd:display-geometry-request display)) :closing)
                     (x11-target-matches-p r (xclhb:get-geometry-reply-width reply)
                                           (xclhb:get-geometry-reply-height reply))
                     (x11-target-matches-p r (display-width display) (display-height display)))
            (incf (lispterm.display:display-presentation-generation display))
            (lispterm.display:geometry-result display r :settled :server-compatible))
          (x11-start-size-request display))
        (x-state-window s)))))
