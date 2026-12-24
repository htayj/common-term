(defpackage #:lispterm
  (:nicknames #:common-term #:comterm)
  (:use #:cl)
  (:shadow #:open #:close)
  (:export #:open #:close #:main #:configure #:define-theme #:theme-names #:save-configuration
           #:reload-configuration #:bind-key #:key-bindings #:lispterm-error
           #:host #:status #:reopen #:quiesce #:resume #:detach-for-saver
           #:host-error #:host-error-host #:host-timeout #:host-errors #:invalidate #:send-input
           #:input-backpressure #:input-backpressure-pending #:input-backpressure-requested
           #:input-cancelled #:input-cancelled-bytes))
(defpackage #:lispterm.colors
  (:use #:cl)
  (:export #:+default-foreground+ #:+default-background+ #:palette-color))
(defpackage #:lispterm.engine.compat
  (:nicknames #:common-term.engine.compat)
  (:use #:cl)
  (:export #:char-width #:decode-error #:lock #:make-lock #:with-lock-held
           #:octets-to-string #:string-to-octets #:parse-integer-or-nil
           #:split-string #:version-string))
(defpackage #:lispterm.engine
  (:nicknames #:common-term.engine)
  (:use #:cl)
  (:shadow #:make-screen #:resize #:rows #:columns)
  (:export #:make-profile #:profile #:profile-names #:profile-setting #:profile-setting-names
           #:parse-profile-setting #:describe-profile-settings #:terminal-name
           #:make-screen #:feed #:reply-octets #:resize #:rows #:columns #:cursor-row
           #:cursor-column #:cell-at #:cell-character #:cell-width #:cell-text-block
           #:cell-combining #:cell-glyph #:cell-image #:cursor-shape
           #:change-profile #:parse-color #:set-colors #:default-foreground
           #:default-background #:cursor-color #:cursor-blink-interval
           #:cell-default-foreground-p #:cell-default-background-p
           #:cell-foreground #:cell-background #:cell-bold-p #:cell-inverse-p
           #:cell-underline-p #:cell-blink-p
           #:cell-italic-p #:cell-faint-p #:cell-concealed-p #:cell-strikethrough-p
           #:cell-overline-p #:cell-underline-style #:cell-underline-color #:line-size #:logical-columns #:reverse-screen-p
           #:dirty-p #:look-stamp #:row-cells #:clear-damage #:palette-color
           #:synchronized-output-p #:end-synchronized-output #:on-synchronized-output
           #:set-cell-pixels #:report-size-change #:set-window-state
           #:title #:icon-label #:name-window
           #:first-line #:top-line #:text-line #:text-lines #:text-line-size #:text-line-cell #:text-line-cells
           #:text-line-wrapped-p #:text-line-columns #:text-line-last-column
           #:own-selection #:owned-selection #:request-selection
           #:release-selection #:take-selection-requests #:discard-selection-reads
           #:answer-selection-read #:report-mouse-event #:encode-key-event
           #:encode-text #:reset-generation
           #:bidi-p #:line-order #:line-orders #:line-order-to-visual #:line-order-to-logical
           #:line-order-levels #:line-order-rtl-p #:visual-column #:logical-column
           #:column-rtl-p #:paragraph-rtl-p #:cursor-line #:*bidi-paragraph-limit*
           #:cell-hyperlink #:mouse-tracking-p #:wheel-sends-keys-p #:bracketed-paste-p
           #:consume-bell #:working-directory #:prompt-lines #:last-output
           #:take-notifications #:live-notifications #:notification-reports-p
           #:report-notification-activated #:report-notification-closed))

;;; Opt-in stage tracing for latency measurement, shared by the display,
;;; session and window layers. Nothing is timed or allocated while the hook is NIL.
(defpackage #:lispterm.trace
  (:nicknames #:common-term.trace)
  (:use #:cl)
  (:export #:*trace* #:*trace-failure* #:trace-event #:monotonic-ns))
(in-package #:lispterm.trace)
(defvar *trace* nil
  "NIL, or (STAGE TIME-NS &rest PLIST), called synchronously on the reporting
thread, sometimes inside session/protocol critical sections. Hooks must not
reenter production operations, block indefinitely, mutate or retain live objects,
or transfer control out using THROW/GO/RETURN-FROM. Ordinary ERRORs are contained;
arbitrary nonlocal exits cannot be contained portably. Use ERROR to abort a hook.
Set the global value for owner-thread tracing. Retire and drain reporters before
snapshotting. Replacing this variable alone does not quiesce an entered hook.")
(defvar *trace-failure* nil
  "Sticky failure evidence from the trace boundary. Reset only before installing
a hook, then check after draining it. Non-NIL invalidates the measurement. When
reporters fail concurrently, which failure is retained is unspecified.")
(defvar *reporting-trace* nil)

;; Serialize admission with retirement, not the reporting work. The disabled
;; macro path never touches this state. Replacing *TRACE* directly is not drain.
(defvar *trace-boundary-lock* (sb-thread:make-mutex :name "trace boundary"))
(defvar *trace-boundary-drained* (sb-thread:make-waitqueue :name "trace boundary"))
(defvar *trace-boundary-active* 0)
(defun admit-trace-boundary ()
  (sb-thread:with-mutex (*trace-boundary-lock*)
    (when *trace*
      (incf *trace-boundary-active*)
      *trace*)))
(defun leave-trace-boundary ()
  (sb-thread:with-mutex (*trace-boundary-lock*)
    (decf *trace-boundary-active*)
    (when (zerop *trace-boundary-active*)
      (sb-thread:condition-broadcast *trace-boundary-drained*))))
(defun retire-trace-boundary ()
  "Disable global tracing and drain clock, arguments and hook invocations."
  (when *reporting-trace* (error "Cannot retire tracing from its reporter"))
  (sb-thread:with-mutex (*trace-boundary-lock*)
    (setf *trace* nil)
    (loop while (plusp *trace-boundary-active*)
          do (sb-thread:condition-wait *trace-boundary-drained* *trace-boundary-lock*))))
(declaim (inline monotonic-ns))
(defun monotonic-ns ()
  "CLOCK_MONOTONIC in integer nanoseconds."
  (multiple-value-bind (seconds nanoseconds)
      (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* seconds 1000000000) nanoseconds)))
(defmacro trace-event (stage &rest plist)
  "Report STAGE. Disabled tracing evaluates neither clock nor argument forms.
Contain ordinary errors, suppress recursive reports and retain failure evidence.
The hook contract forbids arbitrary nonlocal control transfer and production
reentry; suppressing nested trace calls cannot make arbitrary callbacks safe."
  (let ((hook (gensym "HOOK")))
    `(when *trace*
       (let ((,hook (admit-trace-boundary)))
         (when ,hook
           (unwind-protect
                (if *reporting-trace*
                    (setf *trace-failure* :recursive-trace)
                    (let ((*reporting-trace* t))
                      (handler-case
                          (funcall ,hook ,stage (monotonic-ns) ,@plist)
                        (error (condition)
                          (setf *trace-failure* condition)))))
             (leave-trace-boundary)))))))
