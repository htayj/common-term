(in-package #:lispterm.display)

(define-condition display-error (error)
  ((detail :initarg :detail :reader display-error-detail))
  (:report (lambda (condition stream)
             (format stream "Display: ~a" (display-error-detail condition)))))
(define-condition display-open-failed (display-error)
  ((display :initarg :display :reader display-open-failed-display)
   (cleanup-error :initarg :cleanup-error :initform nil
                  :reader display-open-failed-cleanup-error)))

;; These accessors are part of the recovery interface, not backend internals.
(export '(display-cleanup-pending-p display-open-failed-display
          display-open-failed-cleanup-error))
(define-condition display-connection-lost (display-error) ())

(defvar *display-epoch-counter* 0)
(defvar *display-epoch-lock* (sb-thread:make-mutex :name "lispterm display epoch"))
(defun next-display-epoch ()
  (sb-thread:with-mutex (*display-epoch-lock*) (incf *display-epoch-counter*)))

(defstruct display
  (epoch (next-display-epoch))
  backend backend-state name title configuration font framebuffer-storage damage
  (window-class "common-term") (decorations :auto)
  (renderer-request :cpu) (renderer-kind :cpu) renderer-context renderer-state
  renderer-fallback-reason (renderer-pending-p nil) (readback-pending-p nil)
  (process-id (sb-unix:unix-getpid))
  (columns 80) (rows 24) (width 0) (height 0) (open-p nil)
  ;; Kept by backends that are told when the window is minimised.
  (iconified-p nil)
  ;; The scale of the output, and the framebuffer pixels drawn for a logical pixel.
  ;; UNSCALED-FONT is the font asked for when FONT is another made for that scale.
  (scale 1) (density 1) (unscaled-font nil)
  ;; The padding asked for, in logical pixels, and whether the grid is centred. Then, in
  ;; framebuffer pixels, where the grid begins and the padding there is room for.
  (padding-x 0) (padding-y 0) (center-grid nil)
  (origin-x 0) (origin-y 0) (inset-x 0) (inset-y 0)
  ;; How opaque the default background is, in 255ths, and what X11 windows are told of
  ;; the sizes that hold whole cells.
  (alpha 255) (resize-increments t)
  geometry-request (geometry-epoch 0) (presentation-generation 0) (metric-generation 0)
  (cleanup-pending-p nil) unavailable-reads
  owner grid
  ;; For each row, the cells DRAW-FRAME was last given for it, while the grid still
  ;; shows them: NIL once anything else has drawn in the row.
  row-inputs
  cursor-row cursor-col cursor-visible (cursor-shape :block) cursor-color
  ;; The colour and size of the strip outside the grid as last painted, or NIL.
  margins
  ;; The rectangle the scrollbar was last drawn in, or NIL.
  scrollbar
  (reverse-screen nil) (blink-phase t)
  ;; Whether to use an input method, and the COMPOSE of the keyboard, or NIL.
  (input-method t) compose)

(defgeneric backend-open (backend display))
(defgeneric backend-close (backend display))
(defgeneric backend-poll (backend display timeout))
(defgeneric backend-blit (backend display framebuffer rectangles))
(defgeneric backend-set-title (backend display title))
(defgeneric backend-set-icon-name (backend display name)
  (:documentation "Name the minimised window NAME, where the window system has such a name."))
(defmethod backend-set-icon-name (backend display name)
  (declare (ignore backend display name))
  nil)
(defgeneric backend-set-urgent (backend display urgent-p)
  (:documentation "Ask the user to look at the window, or with URGENT-P NIL stop asking."))
(defmethod backend-set-urgent (backend display urgent-p)
  (declare (ignore backend display urgent-p))
  nil)
(defgeneric backend-metrics (backend display))
(defmethod backend-metrics (backend display)
  (declare (ignore backend display))
  nil)

(defgeneric backend-opacity-p (backend display)
  (:documentation "Whether the window can let through what is behind it: T, NIL, or
:REOPENED when only another window in its place could."))
(defmethod backend-opacity-p (backend display)
  (declare (ignore backend display))
  t)
(defgeneric backend-chrome-changed (backend display)
  (:documentation "Take note of a new padding or opacity."))
(defmethod backend-chrome-changed (backend display)
  (declare (ignore backend display))
  nil)

(defgeneric backend-font-changed (backend display)
  (:documentation "Take note of a new font and density. Return the width and height the
framebuffer has with them, in the window as it is."))
(defmethod backend-font-changed (backend display)
  (declare (ignore backend))
  (values (display-width display) (display-height display)))

(defun padding-pixels (d)
  "The padding asked for, across and down, in framebuffer pixels."
  (values (scale-length (display-padding-x d) (display-density d))
          (scale-length (display-padding-y d) (display-density d))))

(defun grid-layout (d width height)
  "The columns and rows in WIDTH by HEIGHT framebuffer pixels, where the grid begins and
how wide the padding is, across and down."
  (multiple-value-bind (padding-x padding-y) (padding-pixels d)
    (multiple-value-bind (columns x inset-x)
        (axis-layout width (font-width (display-font d)) padding-x (display-center-grid d))
      (multiple-value-bind (rows y inset-y)
          (axis-layout height (font-height (display-font d)) padding-y (display-center-grid d))
        (values columns rows x y inset-x inset-y)))))

(defun window-size-for (d columns rows)
  "The framebuffer pixels of a window with COLUMNS by ROWS cells and the padding."
  (multiple-value-bind (padding-x padding-y) (padding-pixels d)
    (values (+ (* columns (font-width (display-font d))) (* 2 padding-x))
            (+ (* rows (font-height (display-font d))) (* 2 padding-y)))))

(defun grid-area-arguments (d)
  "What the GPU renderer is told of the part of the window that holds the cells, which
without padding is all of it."
  (let ((left (display-origin-x d)) (top (display-origin-y d)))
    (unless (every #'zerop (list left top (display-inset-x d) (display-inset-y d)))
      (list :left left :top top
            :area-width (- (display-width d) left (display-inset-x d))
            :area-height (- (display-height d) top (display-inset-y d))))))

(defun backdrop-color (d color)
  "COLOR as the default background, which lets through some of what is behind the window."
  (blend-ink color +clear+ (display-alpha d)))

(defun clear-framebuffer (d width height)
  (make-array (* width height) :element-type '(unsigned-byte 32)
                               :initial-element (color-pixel (backdrop-color d *default-background*))))

(defun clear-gpu-window (d)
  "Have a new GPU target begin with a translucent background. By itself it is opaque."
  (unless (= 255 (display-alpha d))
    (gpu-call "RENDERER-WRITE-REMAINDER" (display-renderer-state d) 0 0
              (display-width d) (display-height d) (backdrop-color d *default-background*))))

(defun assert-owner (display)
  (unless (eq (display-owner display) sb-thread:*current-thread*)
    (error 'display-error :detail "Display must be used on its owning thread"))
  (unless (= (display-process-id display) (sb-unix:unix-getpid))
    (error 'display-error :detail "Display resources cannot be inherited across fork")))

(declaim (ftype (function (t t t) t) resize-display blend-ink))
(declaim (ftype (function (display) display) close-display))

(define-condition renderer-unavailable (display-error) ())

(defun gpu-interface (name)
  "Resolve an explicitly loaded GPU interface. Never load packages implicitly."
  (let* ((package (find-package "LISPTERM.GPU"))
         (symbol (and package (find-symbol name package))))
    (unless (and symbol (fboundp symbol))
      (error 'renderer-unavailable :detail (format nil "GPU interface ~A is unavailable" name)))
    (symbol-function symbol)))

(defvar *gpu-symbols* (make-hash-table :test 'equal :synchronized t)
  "The symbols GPU-CALL found, by name, for as long as they are those of the GPU package.")

(defun gpu-call (name &rest arguments)
  (let ((symbol (gethash name *gpu-symbols*)))
    (if (and symbol (fboundp symbol)
             (eq (symbol-package symbol) (find-package "LISPTERM.GPU")))
        (apply (symbol-function symbol) arguments)
        (let ((function (gpu-interface name)))
          (setf (gethash name *gpu-symbols*) (find-symbol name (find-package "LISPTERM.GPU")))
          (apply function arguments)))))

(defun gpu-unavailable-p (condition)
  "Only initialization unavailability permits auto fallback, never retained resources."
  (let* ((package (find-package "LISPTERM.GPU"))
         (type (and package (find-symbol "GPU-UNAVAILABLE" package)))
         (cleanup (and package (find-symbol "GPU-CLEANUP-ERROR" package))))
    (and (not (and cleanup (find-class cleanup nil) (typep condition cleanup)))
         (or (typep condition 'renderer-unavailable)
             (and type (find-class type nil) (typep condition type))))))

(defun close-display-renderer (display)
  "Keep each resource handle until its own retryable close succeeds."
  (assert-owner display)
  (when (display-renderer-state display)
    (gpu-call "RENDERER-CLOSE" (display-renderer-state display))
    (setf (display-renderer-state display) nil))
  (when (display-renderer-context display)
    (gpu-call "CLOSE-CONTEXT" (display-renderer-context display))
    (setf (display-renderer-context display) nil))
  (setf (display-renderer-pending-p display) nil
        (display-readback-pending-p display) nil))

(defun initialize-display-renderer (display)
  (assert-owner display)
  (unless (eq (display-renderer-request display) :cpu)
    (handler-case
        (progn
          (setf (display-renderer-context display) (gpu-call "OPEN-CONTEXT"))
          (setf (display-renderer-state display)
                (apply #'gpu-call "MAKE-RENDERER" :context (display-renderer-context display)
                       :width (display-width display) :height (display-height display)
                       :cell-width (font-width (display-font display))
                       :cell-height (font-height (display-font display))
                       :owner (lambda (renderer)
                                (setf (display-renderer-state display) renderer))
                       (grid-area-arguments display))
                (display-renderer-kind display) :gpu
                (display-renderer-pending-p display) t
                (display-readback-pending-p display) t)
          (clear-gpu-window display))
      (error (condition)
        ;; Failed shader/program deletion retains construction objects and context.
        ;; Only an explicit owner close may retry it; do not initialize a CPU fallback.
        (let* ((package (find-package "LISPTERM.GPU"))
               (type (and package (find-symbol "GL-OBJECT-CLEANUP-ERROR" package))))
          (when (and type (find-class type nil) (typep condition type))
            (error condition)))
        ;; Construction cleanup failure retains the renderer and its live context.
        ;; Do not retry implicitly or turn this failure into CPU fallback.
        (let* ((package (find-package "LISPTERM.GPU"))
               (type (and package (find-symbol "RENDERER-CONSTRUCTION-CLEANUP-ERROR" package))))
          (when (and type (find-class type nil) (typep condition type))
            (setf (display-renderer-state display)
                  (gpu-call "CONSTRUCTION-ERROR-RENDERER" condition))
            (error condition)))
        ;; OPEN-CONTEXT can fail after acquiring native state. Retain it for
        ;; owner-thread cleanup, including when that cleanup itself fails.
        (let* ((package (find-package "LISPTERM.GPU"))
               (type (and package (find-symbol "GPU-CLEANUP-ERROR" package))))
          (when (and type (find-class type nil) (typep condition type))
            (setf (display-renderer-context display)
                  (gpu-call "CLEANUP-ERROR-CONTEXT" condition))))
        (close-display-renderer display)
        (if (and (eq (display-renderer-request display) :auto)
                 (gpu-unavailable-p condition))
            (setf (display-renderer-kind display) :cpu
                  (display-renderer-fallback-reason display) (princ-to-string condition)
                  (display-framebuffer-storage display)
                  (clear-framebuffer display (display-width display) (display-height display)))
            (error condition)))))
  display)

(defun synchronize-display-renderer (display)
  (assert-owner display)
  (when (display-renderer-pending-p display)
    (gpu-call "RENDERER-DRAW" (display-renderer-state display))
    (setf (display-renderer-pending-p display) nil)))

(defun display-framebuffer (display)
  "Synchronize GPU output lazily for wire presentation and capture on its owner."
  (when (eq (display-renderer-kind display) :gpu)
    (assert-owner display)
    (synchronize-display-renderer display)
    (when (display-readback-pending-p display)
      (let ((pixels (gpu-call "RENDERER-READBACK" (display-renderer-state display))))
        (unless (and (typep pixels '(simple-array (unsigned-byte 32) (*)))
                     (= (length pixels) (* (display-width display) (display-height display))))
          (error 'display-error :detail "GPU readback has invalid dimensions or pixel type"))
        (setf (display-framebuffer-storage display) pixels
              (display-readback-pending-p display) nil))))
  (display-framebuffer-storage display))

(defun (setf display-framebuffer) (pixels display)
  (when (eq (display-renderer-kind display) :gpu)
    (assert-owner display))
  (setf (display-framebuffer-storage display) pixels))

(defun load-display-font (display path size faces fallbacks system-fallback emoji-font shown-size
                          &key font-features (ligatures :cursor))
  (let ((font (apply #'load-font path size
                     :fallbacks fallbacks :system-fallback system-fallback
                     :emoji-font emoji-font
                     :features font-features :ligatures (or ligatures :cursor)
                     :on-open (lambda (font) (record-loaded-font font (display-title display)))
                     faces)))
    (if (or (null shown-size) (eql shown-size (font-size font)))
        font
        (unwind-protect (resized-font font shown-size) (close-font font)))))

(defun base-font (display)
  "The font DISPLAY was given, of which DISPLAY-FONT is the one for the output's scale."
  (or (display-unscaled-font display) (display-font display)))

(defun show-font (display font shown density)
  "Draw with SHOWN, which stands for the base font FONT and takes DENSITY framebuffer
pixels for each logical pixel."
  (setf (display-font display) shown
        (display-unscaled-font display) (unless (eq shown font) font)
        (display-density display) density))

(defun font-suits-window-p (display font &optional (density (display-density display)))
  "Whether the window of DISPLAY holds a grid of FONT no larger than a grid may be."
  (let ((change (/ density (display-density display))))
    (flet ((cells (length cell padding)
             (axis-layout (floor (* change length)) cell (scale-length padding density) nil)))
      (and (<= (cells (display-width display) (font-width font) (display-padding-x display)) 500)
           (<= (cells (display-height display) (font-height font) (display-padding-y display)) 300)))))

(defun close-display-fonts (font shown)
  (unless (eq font shown) (close-font shown))
  (close-font font))

(defun replace-font (display font)
  "Draw with FONT from now on, in the window as it is, and free the font before it.
Return the event of the new grid. On an error the old font stays."
  (let ((old (base-font display)) (old-shown (display-font display))
        (old-density (display-density display)) (shown font) (density 1) (done-p nil))
    (unwind-protect
         (progn
           (multiple-value-setq (shown density) (font-for-scale font (display-scale display)))
           (unless (font-suits-window-p display shown density)
             (error 'display-error :detail "The font is too small for the window"))
           (show-font display font shown density)
           (prog1 (multiple-value-call #'resize-display display
                    (backend-font-changed (display-backend display) display))
             (setf done-p t)))
      (cond (done-p (close-display-fonts old old-shown))
            (t (show-font display old old-shown old-density)
               (backend-font-changed (display-backend display) display)
               (close-display-fonts font shown))))))

(defun change-font (display &key font-path font-size font-faces fallback-fonts system-fallback
                              emoji-font font-features ligatures)
  "Draw with another font, named as OPEN-DISPLAY takes it, as REPLACE-FONT does."
  (assert-owner display)
  (let ((font (load-display-font display font-path font-size font-faces fallback-fonts
                                 system-fallback emoji-font nil
                                 :font-features font-features :ligatures ligatures)))
    (record-loaded-font font (display-title display))
    (replace-font display font)))

(defun change-font-size (display direction)
  "Draw the font a size larger with :UP, a size smaller with :DOWN, or as it was opened
with :RESET. Return the event of the new grid, or NIL when there is no such size or
the window would hold too many cells of it."
  (assert-owner display)
  (let* ((old (base-font display)) (size (next-font-size old direction)))
    (when size
      (let ((font (resized-font old size)) (event nil))
        (unwind-protect
             (multiple-value-bind (shown density) (font-for-scale font (display-scale display))
               (unwind-protect
                    (when (font-suits-window-p display shown density)
                      (record-loaded-font font (display-title display))
                      (setf event t))
                 (unless (eq shown font) (close-font shown))))
          (unless event (close-font font)))
        (when event (replace-font display font))))))

(defun change-chrome (display &key padding center-grid opacity (resize-increments t))
  "Surround and underlay the grid as OPEN-DISPLAY does with these arguments from now on, in
the window as it is. Return the event of the new grid, or NIL when nothing changes.
Whether the window can be translucent was settled when it opened; see BACKEND-OPACITY-P."
  (assert-owner display)
  (multiple-value-bind (padding-x padding-y) (parse-padding padding)
    (let ((new (list padding-x padding-y (and center-grid t)
                     (if (eq t (backend-opacity-p (display-backend display) display))
                         (opacity-alpha opacity) 255)
                     (and resize-increments t))))
      (flet ((adopt (values)
               (setf (values (display-padding-x display) (display-padding-y display)
                             (display-center-grid display) (display-alpha display)
                             (display-resize-increments display))
                     (values-list values))))
        (let ((old (list (display-padding-x display) (display-padding-y display)
                         (display-center-grid display) (display-alpha display)
                         (display-resize-increments display))))
          (unless (equal old new)
            (adopt new)
            (let ((done-p nil))
              (unwind-protect
                   (progn
                     (unless (font-suits-window-p display (display-font display))
                       (error 'display-error :detail "The font is too small for the window"))
                     (prog1 (resize-display display (display-width display) (display-height display))
                       (backend-chrome-changed (display-backend display) display)
                       (setf done-p t)))
                (unless done-p (adopt old))))))))))

(defun open-display (&key (backend :auto) display-name (title "common-term")
                          (window-class "common-term") (decorations :auto)
                          (columns 80) (rows 24) font-path font-size font-faces
                          fallback-fonts system-fallback emoji-font shown-font-size
                          font-features (ligatures :cursor)
                          padding center-grid opacity (resize-increments t)
                          (renderer :auto) (input-method t))
  "FONT-FACES is a plist of the fonts for :BOLD, :ITALIC and :BOLD-ITALIC text.
FALLBACK-FONTS lists the fonts for what the font lacks, and with SYSTEM-FALLBACK
those of the system come last. EMOJI-FONT is the font of coloured emoji. A font is a file or a family. With SHOWN-FONT-SIZE
the window opens in that size, and FONT-SIZE is the one CHANGE-FONT-SIZE returns to.
FONT-FEATURES are strings that turn OpenType features on or off, as \"ss01\" or \"-liga\",
and LIGATURES is :NEVER, :ALWAYS, or :CURSOR to join characters in the ligatures of the
font except under the cursor.
DECORATIONS says who draws the title bar on Wayland: the compositor or else the
window (:AUTO), the window (:CLIENT) or nobody (:NONE). Without INPUT-METHOD the window
takes text from the keyboard alone.
PADDING is how many logical pixels the window has around the grid, or a list of how many
beside it and how many above and below. What the window has beyond whole cells is right of
and below the grid, or with CENTER-GRID on both sides. OPACITY, from 0.0 to 1.0, is that of
the default background. With RESIZE-INCREMENTS an X11 window asks to be resized by whole
cells."
  (unless (member decorations '(:auto :client :none))
    (error 'display-error :detail "Decorations must be :auto, :client, or :none"))
  (unless (member renderer '(:cpu :gpu :auto))
    (error 'display-error :detail "Renderer must be :cpu, :gpu, or :auto"))
  (check-type columns (integer 1 10000))
  (check-type rows (integer 1 10000))
  (let* ((backend (if (eq backend :auto)
                      (if (uiop:getenv "WAYLAND_DISPLAY") :wayland :x11)
                      backend))
         (display
           (make-display
            :backend backend :name display-name :title title :renderer-request renderer
            :window-class window-class :decorations decorations
            :input-method (and input-method t)
            :columns columns :rows rows :owner sb-thread:*current-thread*
            :padding-x (parse-padding padding) :padding-y (nth-value 1 (parse-padding padding))
            :center-grid (and center-grid t) :alpha (opacity-alpha opacity)
            :resize-increments (and resize-increments t)
            :configuration (list :backend backend :display-name display-name
                                 :title title :columns columns :rows rows
                                 :window-class window-class :decorations decorations
                                 :font-path font-path :font-size font-size
                                 :font-faces font-faces :fallback-fonts fallback-fonts
                                 :system-fallback system-fallback :emoji-font emoji-font
                                 :font-features font-features :ligatures ligatures
                                 :input-method (and input-method t)
                                 :padding padding :center-grid center-grid :opacity opacity
                                 :resize-increments resize-increments
                                 :shown-font-size shown-font-size :renderer renderer))))
    (handler-case
        (progn
          (setf (display-font display)
                (load-display-font display font-path font-size font-faces fallback-fonts
                                   system-fallback emoji-font shown-font-size
                                   :font-features font-features :ligatures ligatures))
          (record-loaded-font (display-font display) title)
          (multiple-value-call #'resize-display display (window-size-for display columns rows))
          (setf (display-compose display) (open-compose))
          ;; Retain cleanup responsibility even if opening is interrupted.
          (setf (display-cleanup-pending-p display) t)
          ;; Broken local transports must not hold the caller indefinitely.
          (sb-ext:with-timeout 10 (backend-open backend display))
          ;; GPU initialization is not subject to asynchronous transport timeouts.
          (initialize-display-renderer display)
          (setf (display-open-p display) t
                (display-cleanup-pending-p display) nil)
          display)
      (error (condition)
        (let ((cleanup-error
                (handler-case (progn (close-display display) nil)
                  (error (cleanup-condition) cleanup-condition))))
          (error 'display-open-failed :detail condition :display display
                 :cleanup-error cleanup-error))))))

(defun close-display (display)
  "Close on the owning thread. A failed cleanup leaves DISPLAY unusable and
cleanup pending; retry this function before declaring quiescence or reopening.
Backend cleanup must be retryable and retain unfinished resource ownership."
  (assert-owner display)
  (when (or (display-open-p display) (display-cleanup-pending-p display))
    ;; Do not claim that a partially closed transport can still be used.
    ;; Leave the pending flag set on every nonlocal exit, including a timeout.
    (setf (display-cleanup-pending-p display) t
          (display-open-p display) nil)
    (cancel-size-request display)
    (setf (display-epoch display) (next-display-epoch))
    ;; Disconnect compositor references and release export targets before context.
    (backend-close (display-backend display) display)
    (close-display-renderer display)
    (close-compose (shiftf (display-compose display) nil))
    (setf (display-cleanup-pending-p display) nil))
  display)

(defun reopen-display (display)
  (assert-owner display)
  (close-display display)
  (apply #'open-display (display-configuration display)))

(defgeneric backend-wait-descriptors (backend display)
  (:documentation "The descriptors that have something to read when POLL-EVENTS has work.")
  (:method (backend display) (declare (ignore backend display)) nil))

(defun wait-descriptors (display)
  "The descriptors to wait on for DISPLAY to have events. A caller that waits on them
still polls as often as it did without them: not everything a poll does shows there."
  (assert-owner display)
  (when (display-open-p display)
    (backend-wait-descriptors (display-backend display) display)))

(defun poll-events (display &key (timeout 0))
  (assert-owner display)
  (check-type timeout (real 0))
  (when (display-open-p display)
    ;; The backend owns its readiness timeout and reports transport failures.
    ;; Do not interrupt a healthy read because the owner was descheduled.
    (append (shiftf (display-unavailable-reads display) nil)
            (backend-poll (display-backend display) display timeout))))

(defconstant +selection-limit+ 240000
  "Most octets of text moved in or out of a desktop selection. It fits one X11
property without the BIG-REQUESTS extension.")

(defgeneric backend-set-selection (backend display selection text)
  (:documentation "Claim SELECTION, :clipboard or :primary, with the contents TEXT.
A SELECTION-LOST-EVENT follows when another client takes it over."))
(defmethod backend-set-selection (backend display selection text)
  (declare (ignore backend display selection text))
  nil)
(defgeneric backend-request-selection (backend display selection token)
  (:documentation "Start reading SELECTION. Return true if a SELECTION-EVENT with
TOKEN will follow, or NIL when the selection cannot be read."))
(defmethod backend-request-selection (backend display selection token)
  (declare (ignore backend display selection token))
  nil)

(defun set-selection (display selection text)
  (assert-owner display)
  (when (display-open-p display)
    (backend-set-selection (display-backend display) display selection text)))

(defun request-selection (display selection token)
  "Every request is answered by one SELECTION-EVENT, whose text is NIL when
SELECTION has none."
  (assert-owner display)
  (unless (and (display-open-p display)
               (backend-request-selection (display-backend display) display selection token))
    (setf (display-unavailable-reads display)
          (append (display-unavailable-reads display)
                  (list (make-selection-event :token token))))))

(defun present (display)
  (assert-owner display)
  (when (and (display-open-p display) (display-damage display))
    (when (eq (display-renderer-kind display) :gpu)
      (synchronize-display-renderer display))
    (backend-blit (display-backend display) display
                  ;; Wayland negotiates direct GPU presentation before readback.
                  (unless (and (eq (display-backend display) :wayland)
                               (eq (display-renderer-kind display) :gpu))
                    (display-framebuffer display))
                  (display-damage display))
    (setf (display-damage display) nil))
  display)

(defun set-title (display title)
  (assert-owner display)
  (when (display-cleanup-pending-p display)
    (error 'display-error :detail "Display cleanup is pending"))
  (setf (display-title display) title)
  (backend-set-title (display-backend display) display title))

(defgeneric backend-place-input-method (backend display x y width height)
  (:documentation "Tell the input method that the cursor is in this rectangle of the framebuffer."))
(defmethod backend-place-input-method (backend display x y width height)
  (declare (ignore backend display x y width height))
  nil)
(defgeneric backend-reset-input-method (backend display)
  (:documentation "Have the input method drop the text it is composing."))
(defmethod backend-reset-input-method (backend display)
  (declare (ignore backend display))
  nil)

(defun place-input-method (display row column cell)
  "Have the input method show its windows at CELL, the one at ROW and COLUMN."
  (assert-owner display)
  (when (and (display-open-p display) (display-input-method display))
    (let* ((font (display-font display)) (height (font-height font))
           (width (* (font-width font) (cell-x-scale cell))))
      (backend-place-input-method (display-backend display) display
                                  (+ (display-origin-x display) (* column width))
                                  (+ (display-origin-y display) (* row height))
                                  (* width (max 1 (cell-width cell))) height))))

(defun reset-input-method (display)
  (assert-owner display)
  (when (and (display-open-p display) (display-input-method display))
    (backend-reset-input-method (display-backend display) display)))

(defun set-icon-name (display name)
  (assert-owner display)
  (when (display-open-p display)
    (backend-set-icon-name (display-backend display) display name)))

(defun set-urgent (display urgent-p)
  (assert-owner display)
  (when (display-open-p display)
    (backend-set-urgent (display-backend display) display urgent-p)))

(defun display-metrics (display)
  (when (display-cleanup-pending-p display)
    (error 'display-error :detail "Display cleanup is pending"))
  (append (list :columns (display-columns display) :rows (display-rows display)
                :width (display-width display) :height (display-height display)
                :cell-width (font-width (display-font display))
                :cell-height (font-height (display-font display))
                :backend (display-backend display)
                :renderer-request (display-renderer-request display)
                :renderer (display-renderer-kind display)
                :renderer-fallback-reason (display-renderer-fallback-reason display))
          (when (eq (display-renderer-kind display) :gpu)
            (assert-owner display)
            (gpu-call "RENDERER-METRICS" (display-renderer-state display)))
          (backend-metrics (display-backend display) display)))

;; Immutable request values are replaced, never modified after publication.
(defstruct (geometry-request (:copier nil))
  (id nil :read-only t) (epoch 0 :read-only t) (display-epoch 0 :read-only t)
  (columns 0 :read-only t) (rows 0 :read-only t)
  (width 0 :read-only t) (height 0 :read-only t)
  (cell-width 0 :read-only t) (cell-height 0 :read-only t)
  (deadline 0 :read-only t) (phase :pending :read-only t)
  (reason nil :read-only t) (presentation 0 :read-only t))
(defparameter *geometry-timeout* 2)
(defparameter *geometry-clock* #'get-internal-real-time)
(defun geometry-now () (funcall *geometry-clock*))

(defgeneric configure-authoritative-p (display)
  (:documentation "Whether the native configure, not the requested grid, controls PTY size."))
(defmethod configure-authoritative-p (display)
  (declare (ignore display)) nil)
(defmethod configure-authoritative-p ((display display))
  (eq (display-backend display) :x11))

(define-condition geometry-incomplete (display-error)
  ((request :initarg :request :reader geometry-incomplete-request)))
(defgeneric backend-request-size (backend display request))
(defgeneric backend-cancel-size (backend display request))
(defmethod backend-cancel-size (backend display request)
  (declare (ignore backend display request)) nil)
(defmethod backend-request-size (backend display request)
  (declare (ignore backend))
  (geometry-result display request :refused :unsupported))

(defun geometry-result (display request phase &optional reason)
  "Replace an immutable value; obsolete epochs and terminal successes are ignored."
  (check-type request geometry-request)
  (let ((r (display-geometry-request display)))
    (when (and (geometry-current-p display request)
               (or (not (member phase '(:surface-ready :closing :settled)))
                   (member (geometry-request-phase r) '(:pending :surface-ready :closing))))
      (setf (display-geometry-request display)
            (make-geometry-request
             :id (geometry-request-id r) :epoch (geometry-request-epoch r)
             :display-epoch (geometry-request-display-epoch r)
             :columns (geometry-request-columns r) :rows (geometry-request-rows r)
             :width (geometry-request-width r) :height (geometry-request-height r)
             :cell-width (geometry-request-cell-width r) :cell-height (geometry-request-cell-height r)
             :deadline (geometry-request-deadline r) :phase phase :reason reason
             :presentation (if (eq phase :settled)
                               (display-presentation-generation display)
                               (geometry-request-presentation r)))))))

(defun geometry-current-p (display request)
  (let ((current (display-geometry-request display)))
    (and current (= (geometry-request-display-epoch request) (display-epoch display))
         (= (geometry-request-epoch request) (geometry-request-epoch current))
         (equal (geometry-request-id request) (geometry-request-id current)))))
(defun geometry-active-p (display)
  (let ((r (display-geometry-request display)))
    (and r (member (geometry-request-phase r) '(:pending :surface-ready :closing)))))
(defun cancel-size-request (display &optional (reason :cancelled))
  (assert-owner display)
  (let ((r (display-geometry-request display)))
    (when r
      (backend-cancel-size (display-backend display) display r)
      (geometry-result display r reason reason))))
(defun request-grid-size (display columns rows request-id)
  (assert-owner display)
  (check-type columns (integer 1 500))
  (check-type rows (integer 1 300))
  (cancel-size-request display :superseded)
  (incf (display-geometry-epoch display))
  (let* ((font (display-font display))
         (cw (font-width font)) (ch (font-height font))
         (r (make-geometry-request
             :id request-id :epoch (display-geometry-epoch display) :display-epoch (display-epoch display)
             :columns columns :rows rows
             :width (window-size-for display columns rows)
             :height (nth-value 1 (window-size-for display columns rows))
             :cell-width cw :cell-height ch
              :deadline (+ (geometry-now)
                          (ceiling (* (if (configure-authoritative-p display)
                                          (min 1 *geometry-timeout*) *geometry-timeout*)
                                      internal-time-units-per-second))))))
    (setf (display-geometry-request display) r)
    (backend-request-size (display-backend display) display r)
    r))
(defun geometry-tick (display)
  (let ((r (display-geometry-request display)))
    (when (and (geometry-active-p display)
               (or (/= (geometry-request-cell-width r) (font-width (display-font display)))
                   (/= (geometry-request-cell-height r) (font-height (display-font display)))))
      (incf (display-metric-generation display))
      (request-grid-size display (geometry-request-columns r) (geometry-request-rows r)
                         (geometry-request-id r))
      (return-from geometry-tick nil))
    (when (and (geometry-active-p display)
               (>= (geometry-now) (geometry-request-deadline r)))
      (backend-cancel-size (display-backend display) display r)
      (geometry-result display r :timed-out :deadline))))
(defun geometry-status (display)
  "Owner-produced portable snapshot; callers publish this under their own lock."
  (let ((r (display-geometry-request display)) (font (display-font display)))
    (list :request-id (and r (geometry-request-id r))
          :display-epoch (display-epoch display)
          :epoch (display-geometry-epoch display)
          :metric-generation (display-metric-generation display)
          :cell-width (and font (font-width font))
          :cell-height (and font (font-height font))
          :phase (if r (geometry-request-phase r) :idle)
          :reason (and r (geometry-request-reason r))
          :requested-columns (and r (geometry-request-columns r))
          :requested-rows (and r (geometry-request-rows r))
          :deadline (and r (geometry-request-deadline r))
          :requested-width (and r (geometry-request-width r))
          :requested-height (and r (geometry-request-height r))
          :actual-width (display-width display) :actual-height (display-height display)
          :columns (display-columns display) :rows (display-rows display)
          :presentation (display-presentation-generation display)
          :target-presentation (and r (geometry-request-presentation r)))))
(export '(request-grid-size cancel-size-request geometry-tick geometry-status
          geometry-active-p geometry-current-p geometry-request geometry-request-id geometry-request-width
          geometry-request-height geometry-request-phase geometry-result backend-request-size backend-cancel-size
          display-geometry-request display-presentation-generation resize-event-serial
          resize-event-states resize-event-scale resize-event-interactive-p))

(defun require-geometry-ready (display)
  "Owner-side recoverable check. Observers should inspect the published status."
  (assert-owner display)
  (let ((r (display-geometry-request display)))
    (when (and r (not (eq :settled (geometry-request-phase r))))
      (restart-case
          (error 'geometry-incomplete :request r :detail (geometry-status display))
        (retry () :report "Retry this grid request."
          (request-grid-size display (geometry-request-columns r) (geometry-request-rows r)
                             (geometry-request-id r)))
        (cancel () :report "Release this grid request."
          (cancel-size-request display)))))
  display)
(export '(geometry-incomplete geometry-incomplete-request require-geometry-ready))
