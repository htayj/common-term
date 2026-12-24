(in-package #:nerimux/terminal/actions)

(defparameter +focus-gained-report+
  (format nil "~C[I" #\Escape)
  "VT sequence delivered to a focused application when it gains terminal focus.")

(defparameter +focus-lost-report+
  (format nil "~C[O" #\Escape)
  "VT sequence delivered to a focused application when it loses terminal focus.")

(defun focus-event-report (screen focused-p)
  "Focus-tracking report bytes for SCREEN: ESC[I when FOCUSED-P, ESC[O otherwise.
   Returns NIL unless the screen enabled focus events (?1004h)."
  (when (screen-focus-events screen)
    (if focused-p
        +focus-gained-report+
        +focus-lost-report+)))

(defun set-bell-pending (screen)
  "Mark SCREEN as having a pending BEL (bell event) to be processed by the renderer."
  (setf (screen-bell-pending screen) t))

(defun %printable-title (title)
  "TITLE with control characters replaced, so that neither the window manager nor a
   later title report receives them."
  (substitute-if #\? #'%control-char-p title))

(defun set-screen-title (screen title)
  "Set the window title of SCREEN to TITLE string."
  (setf (screen-title screen) (%printable-title title)))

(defun set-screen-icon-label (screen label)
  "Set the icon label of SCREEN to LABEL string."
  (setf (screen-icon-label screen) (%printable-title label)))

(defun change-titles (screen command text)
  "OSC 0, 1 and 2: COMMAND 1 names the icon, 2 the window and 0 both."
  (when (profile-allow-title-ops (screen-profile screen))
    (unless (eql command 2) (set-screen-icon-label screen text))
    (unless (eql command 1) (set-screen-title screen text))))

(defun change-title-modes (screen features on-p)
  "XTSMTITLE (ON-P true) and XTRMTITLE.  Feature 0 reads titles as hexadecimal and
   1 reports them so.  2 and 3 ask for UTF-8, which is always used.  Without
   FEATURES both return to plain text."
  (cond ((null features)
         (setf (screen-title-hex-input screen) nil
               (screen-title-hex-reports screen) nil))
        (t (when (member 0 features) (setf (screen-title-hex-input screen) on-p))
           (when (member 1 features) (setf (screen-title-hex-reports screen) on-p)))))

(defun set-screen-cwd (screen cwd &optional host)
  "Set the OSC 7 current working directory of SCREEN to CWD string, on HOST."
  (setf (screen-cwd screen) cwd
        (screen-cwd-host screen) host))

(defun set-hyperlink (screen uri &optional id)
  "Link what is written from now on to URI, or to nothing when it is NIL.  The cells
   of one link hold the same string: those written under one OSC 8, or under several
   with the same ID and URI."
  (let ((links (screen-hyperlinks screen)))
    (when (> (hash-table-count links) 1000) (clrhash links))
    (setf (screen-current-hyperlink screen)
          (if (and uri id)
              (let ((key (cons id uri)))
                (or (gethash key links) (setf (gethash key links) uri)))
              uri))))

(defun push-title-stack (screen &optional (which 0))
  "XTWINOPS 22 ; WHICH: save the icon label (1), the window title (2) or both (0).
   The stack is bounded to +title-stack-max-depth+ entries (xterm limit);
   when the limit is exceeded the oldest entry is silently discarded."
  (flet ((bounded-push (name stack)
           (cons name (if (>= (length stack) +title-stack-max-depth+)
                          (butlast stack)
                          stack))))
    (when (<= 0 which 2)
      (setf (screen-title-stack screen)
            (bounded-push (and (/= which 1) (screen-title screen))
                          (screen-title-stack screen))
            (screen-icon-label-stack screen)
            (bounded-push (and (/= which 2) (screen-icon-label screen))
                          (screen-icon-label-stack screen))))))

(defun pop-title-stack (screen &optional (which 0))
  "XTWINOPS 23 ; WHICH: drop the newest entry and restore from it the icon label
   (1), the window title (2) or both (0), where it holds them.
   A pop on an empty stack is a silent no-op, matching xterm behaviour."
  (when (and (<= 0 which 2) (screen-title-stack screen))
    (let ((title (pop (screen-title-stack screen)))
          (label (pop (screen-icon-label-stack screen))))
      (when (profile-allow-title-ops (screen-profile screen))
        (when (and label (/= which 2)) (setf (screen-icon-label screen) label))
        (when (and title (/= which 1)) (setf (screen-title screen) title))))))

(defun reset-osc-default-fg (screen)
  "OSC 110: restore the screen theme's default foreground."
  (set-osc-default-color screen :foreground (screen-base-foreground screen)))

(defun reset-osc-default-bg (screen)
  "OSC 111: restore the screen theme's default background."
  (set-osc-default-color screen :background (screen-base-background screen)))

(defun reset-osc-cursor-color (screen)
  "OSC 112: restore the screen theme's cursor colour."
  (set-osc-cursor-color screen (screen-base-cursor-color screen)))
