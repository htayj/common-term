;;;; Colours, themes, the cursor, the scrollback cap, saving settings and reading
;;;; them again, through real init files and the frames a session draws. No
;;;; display server.
(defpackage #:lispterm.configuration.tests
  (:use #:cl) (:export #:run-tests))
(in-package #:lispterm.configuration.tests)
(defvar *checks* 0)
(defvar *failures* 0)

(defun check (label expected actual)
  (incf *checks*)
  (unless (equalp expected actual)
    (incf *failures*)
    (format t "~&Configuration check failed: ~S~%expected ~S~%  actual ~S~%" label expected actual)))

(defmacro fails-p (&body body) `(handler-case (progn ,@body nil) (error () t)))

;;; Generators. Every property prints its seed when it fails.

(defmacro for-seeds ((seed count) &body body)
  `(dotimes (,seed ,count)
     (let ((*random-state* (sb-ext:seed-random-state ,seed))) ,@body)))

(defun pick (&rest choices) (nth (random (length choices)) choices))
(defun some-color () (random #x1000000))
(defun some-spelling (color)
  "COLOR in one of the ways a user can write it."
  (pick color (format nil "#~6,'0X" color) (lispterm::color-text color)
        (format nil "rgb:~2,'0x/~2,'0x/~2,'0x" (ldb (byte 8 16) color) (ldb (byte 8 8) color)
                (ldb (byte 8 0) color))))
(defun some-palette (length)
  (loop repeat length collect (if (zerop (random 5)) nil (some-spelling (some-color)))))

(defun some-colors ()
  (append (loop for name in (remove :palette lispterm::*color-options*)
                when (zerop (random 2)) append (list name (some-spelling (some-color))))
          (when (zerop (random 2))
            (list :palette (some-palette (pick 0 1 8 16 (random 257) 256))))))

(defun some-setting ()
  (pick (list :scrollback-lines (random 100001)) (list :cursor-shape (pick :block :underline :bar))
        (list :cursor-blink (pick t nil)) (list :cursor-blink-interval (random 60001))
        (list :scroll-on-key (pick t nil)) (list :terminal-id (pick 100 220 420 525))
        (list :disallowed-window-ops (loop repeat (random 4) collect (1+ (random 30))))))

(defun some-text ()
  (coerce (loop repeat (random 12)
                collect (pick #\a #\" #\\ #\( #\) #\; #\Space #\| #\# #\é #\漢 #\Newline #\'))
          'string))

(defun some-options ()
  (append (when (zerop (random 3)) (list :theme (pick :nord :dracula :solarized-light nil)))
          (some-colors)
          (when (zerop (random 3)) (list :font (some-text)))
          (when (zerop (random 3)) (list :font-size (1+ (random 60))))
          (when (zerop (random 3)) (list :title (some-text)))
          (when (zerop (random 3)) (list :rows (1+ (random 300))))
          (when (zerop (random 3)) (list :profile (pick :xterm :vt220)))
          (when (zerop (random 2)) (list :settings (append (some-setting) (some-setting))))
          (when (zerop (random 3)) (list :keys (list (pick "F5" "C-S-c") (pick :copy nil))))))

;;; Init files in a directory of their own

(defvar *directory*)

(defun call-with-directory (function)
  (let ((*directory* (uiop:ensure-directory-pathname
                      (sb-posix:mkdtemp (namestring (merge-pathnames "common-term-XXXXXX"
                                                                     (uiop:temporary-directory))))))
        (saved (uiop:getenv "COMTERM_CONFIG_DIR"))
        (lispterm::*configuration* '()) (lispterm::*key-bindings* '()) (lispterm::*user-themes* '()))
    (unwind-protect
         (progn (setf (uiop:getenv "COMTERM_CONFIG_DIR") (namestring *directory*))
                (funcall function))
      (setf (uiop:getenv "COMTERM_CONFIG_DIR") (or saved ""))
      (uiop:delete-directory-tree *directory* :validate t))))

(defmacro with-directory (() &body body) `(call-with-directory (lambda () ,@body)))
(defun file (name) (merge-pathnames name *directory*))
(defun put (name text)
  (with-open-file (out (file name) :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out)))
(defun text (name) (uiop:read-file-string (file name) :external-format :utf-8))
(defun quietly (function)
  "Call FUNCTION and return what it wrote to the error output."
  (with-output-to-string (*error-output*) (funcall function)))
(defun load-files () (lispterm::load-configuration))
(defun options (&rest arguments) (lispterm::launcher-options arguments))

;;; Sessions

(defvar *session*)
(defun screen () (lispterm::session-screen *session*))
(defun feed (&rest texts)
  (dolist (text texts) (lispterm.engine:feed (screen) (lispterm::utf8 text))))
(defun osc (control &rest arguments) (feed (format nil "~C]~?~C\\" #\Esc control arguments #\Esc)))
(defun csi (control &rest arguments) (feed (format nil "~C[~?" #\Esc control arguments)))
(defun replies ()
  (prog1 (reverse (nerimux/terminal:screen-response-queue (screen)))
    (setf (nerimux/terminal:screen-response-queue (screen)) nil)))
(defun reply (control &rest arguments) (list (format nil "~C~?~C\\" #\Esc control arguments #\Esc)))
(defun color-reply (prefix color)
  (reply "]~A;rgb:~{~4,'0x~^/~}" prefix
         (loop for position in '(16 8 0) collect (* #x101 (ldb (byte 8 position) color)))))

(defmacro with-session ((&key (rows 4) (columns 12) profile colors) &body body)
  `(let ((*session* (lispterm::make-session nil ,rows ,columns
                                            (apply #'lispterm.engine:make-profile :default ,profile))))
     (setf (lispterm::session-cell-width *session*) 8 (lispterm::session-cell-height *session*) 16
           (lispterm::session-last-title *session*) "")
     (lispterm::session-set-colors *session* ,colors)
     ,@body))

(defun shown-colors ()
  "Every colour an application can ask for."
  (append (list (lispterm.engine:default-foreground (screen))
                (lispterm.engine:default-background (screen))
                (lispterm.engine:cursor-color (screen)))
          (loop for index below 256
                collect (nerimux/terminal/types:screen-palette-color (screen) index))))

(defun expected-colors (colors)
  (append (list (getf colors :foreground #xaaaaaa) (getf colors :background 0)
                (getf colors :cursor-color))
          (loop for index below 256
                collect (or (nth index (getf colors :palette)) (lispterm.colors:palette-color index)))))

(defun disturb-colors ()
  "Change some colours as an application does."
  (loop repeat (1+ (random 12))
        do (case (random 4)
             (0 (osc "4;~D;~A" (random 256) (lispterm::color-text (some-color))))
             (t (osc "~D;~A" (pick 10 11 12) (lispterm::color-text (some-color)))))))

(defun reset-colors ()
  (osc (pick "104" "104;")) (osc "110") (osc "111") (osc "112"))

;;; Colours

(defun configured (&rest options)
  (let ((lispterm::*configuration* '()))
    (apply #'lispterm:configure options)
    (lispterm::configured-colors lispterm::*configuration*)))

(defun color-cases ()
  (check :spellings (list #x12abef #x12abef #x12abef #xffffff)
         (mapcar #'lispterm::parse-color '("#12abef" "#12ABEF" "rgb:12/ab/ef" #xffffff)))
  (dolist (bad '("red" "" "#12" #x1000000 -1 :red nil))
    (check (list :not-a-color bad) t (fails-p (lispterm::parse-color bad))))
  (check :palette-too-long t (fails-p (configured :palette (make-list 257 :initial-element 0))))
  (check :palette-is-a-list t (fails-p (configured :palette "#ffffff")))
  (check :no-colors nil (configured :rows 3))
  (check :own-over-theme '(1 #x2e3440)
         (let ((colors (configured :theme :nord :foreground 1)))
           (list (getf colors :foreground) (getf colors :background))))
  (check :palette-over-theme '(#x3b4252 7 #xa3be8c)
         (subseq (getf (configured :theme :nord :palette '(nil 7)) :palette) 0 3))
  (check :theme-names-in-any-case (configured :theme :nord) (configured :theme "Nord"))
  (let ((lispterm::*configuration* '()))
    (lispterm:configure :background 5 :rows 7)
    (lispterm:configure :theme :nord)
    (check :later-theme-replaces-colors '(#x2e3440 7)
           (list (getf (lispterm::configured-colors lispterm::*configuration*) :background)
                 (getf lispterm::*configuration* :rows)))
    (lispterm:configure :background 6)
    (check :later-color-over-theme 6
           (getf (lispterm::configured-colors lispterm::*configuration*) :background)))
  (check :unknown-theme-is-reported t
         (and (search "no theme is named nowhere" (quietly (lambda () (configured :theme :nowhere)))) t))
  (dolist (name (lispterm:theme-names))
    (check (list :palette-size name) (if (string= name "default") 0 16)
           (length (getf (configured :theme name) :palette))))
  (with-directory ()
    (put "init.lisp" "(common-term:configure :theme :mine :cursor-color \"#010203\")
(common-term:define-theme :mine :foreground \"#abcdef\" :palette '(\"#111111\"))")
    (load-files)
    (check :theme-of-the-init-file '(:foreground #xabcdef :cursor-color #x010203 :palette (#x111111))
           (getf (options) :colors))
    (check :theme-is-no-window-option nil (getf (options) :theme))
    (put "init.lisp" "(common-term:configure :rows 9)")
    (load-files)
    (check :loading-again-forgets-themes nil (find "mine" (lispterm:theme-names) :test #'string=))
    (check :no-colors-no-option nil (getf (options) :colors))))

(defun color-replies ()
  (with-session (:colors '(:foreground #x112233 :background #x445566 :palette (nil #x778899)))
    (osc "12;?")
    (check :cursor-color-of-the-text (color-reply "12" #x112233) (replies))
    (osc "12;#010203") (osc "12;?")
    (check :cursor-color-set (color-reply "12" #x010203) (replies))
    (osc "112") (osc "12;?")
    (check :cursor-color-reset (color-reply "12" #x112233) (replies))
    (osc "4;1;?")
    (check :palette (color-reply "4;1" #x778899) (replies)))
  (with-session (:colors '(:cursor-color #xabcdef))
    (osc "12;#010203") (osc "112") (osc "12;?")
    (check :configured-cursor-color (color-reply "12" #xabcdef) (replies))))

(defun reset-properties ()
  "Whatever an application did to the colours, the resets return to the configured ones."
  (for-seeds (seed 300)
    (let ((colors (apply #'configured (append (when (zerop (random 2))
                                                (list :theme (apply #'pick (lispterm:theme-names))))
                                              (some-colors)))))
      (with-session (:colors colors)
        (check (list :configured seed) (expected-colors colors) (shown-colors))
        (disturb-colors)
        (reset-colors)
        (check (list :reset seed) (expected-colors colors) (shown-colors))))))

(defun retheme-properties ()
  "New colours show at once where the application chose none, and after a reset where it did."
  (for-seeds (seed 300)
    (let ((old (configured :foreground 1 :background 2 :cursor-color 3))
          (new (apply #'configured (some-colors))))
      (with-session (:colors old)
        (osc "11;#123456") (osc "4;7;#654321")
        (lispterm::session-set-colors *session* new)
        (let ((expected (expected-colors new)))
          (setf (nth 1 expected) #x123456 (nth (+ 3 7) expected) #x654321)
          (check (list :application-keeps-its-colors seed) expected (shown-colors)))
        (lispterm::session-set-colors *session* new)
        (reset-colors)
        (check (list :then-resets seed) (expected-colors new) (shown-colors))))))

;;; Frames

(defun make-display (&optional (width (* 12 8)) (height (* 4 16)))
  (let ((display (ltd::make-display :renderer-request :cpu :font (ltd::load-font nil 16)
                                    :owner sb-thread:*current-thread*)))
    (ltd::resize-display display width height)
    display))

(defun pixel (display x y)
  (logand #xffffff (aref (ltd:display-framebuffer display) (+ x (* y (ltd:display-width display))))))

(defun draw (display &optional (now 0)) (lispterm::render-session *session* display :now now))

(defun cell-edges (display row column)
  "The colours at the top left and bottom left corner of a cell."
  (list (pixel display (* 8 column) (* 16 row)) (pixel display (* 8 column) (+ 15 (* 16 row)))))

(defun drawn-cursors ()
  (with-session (:colors '(:foreground #x111111 :background #x222222 :cursor-color #xff0000))
    (let ((display (make-display)))
      (draw display)
      (check :block-cursor '(#xff0000 #xff0000) (cell-edges display 0 0))
      (csi "3 q") (draw display)
      (check :underline-cursor '(#x222222 #xff0000) (cell-edges display 0 0))
      (csi "5 q") (draw display)
      (check :bar-cursor '((#xff0000 #xff0000) #x222222)
             (list (cell-edges display 0 0) (pixel display 7 0)))
      (csi "2;2H") (draw display)
      (check :cursor-leaves-nothing '((#x222222 #x222222) (#xff0000 #xff0000))
             (list (cell-edges display 0 0) (cell-edges display 1 1)))
      (osc "12;#00ff00") (draw display)
      (check :cursor-color-changes '(#x00ff00 #x00ff00) (cell-edges display 1 1))))
  (with-session (:colors '(:foreground #x111111 :background #x222222))
    (let ((display (make-display)))
      (draw display)
      (check :cursor-in-the-text-color '(#x111111 #x111111) (cell-edges display 0 0)))))

(defun drawn-text-under-the-cursor ()
  (with-session (:colors '(:foreground #x111111 :background #x222222 :cursor-color #xff0000))
    (feed "H") (csi "1;1H")
    (let ((display (make-display)))
      (draw display)
      (check :text-under-the-cursor '(#x222222 #xff0000)
             (sort (remove-duplicates (loop for x below 8
                                            append (loop for y below 16 collect (pixel display x y))))
                   #'<)))))

(defun drawn-margins ()
  (with-session (:colors '(:background #x222222))
    (let ((display (make-display (+ 5 (* 12 8)) (+ 9 (* 4 16)))))
      (flet ((corner () (list (pixel display 100 0) (pixel display 0 72) (pixel display 100 72))))
        (draw display)
        (check :margins '(#x222222 #x222222 #x222222) (corner))
        (osc "11;#333333") (draw display)
        (check :margins-follow '(#x333333 #x333333 #x333333) (corner))
        (csi "?5h") (draw display)
        (check :margins-reverse '(#xaaaaaa #xaaaaaa #xaaaaaa) (corner))))))

(defun drawn-selection ()
  (with-session (:colors '(:foreground #x111111 :background #x222222 :selection-background #x00ff00))
    (feed "  ab") (csi "?25l")
    (let ((display (make-display)) (view (lispterm::session-view *session*)))
      (lispterm::begin-selection view (screen) '(0 . 0) 0)
      (lispterm::drag-selection view (screen) '(0 . 1))
      (draw display)
      (check :selection-background '(#x00ff00 #x222222) (list (pixel display 0 0) (pixel display 8 0)))
      (csi "?5h") (draw display)
      (check :selection-on-a-reversed-screen '(#x00ff00 #x111111)
             (list (pixel display 0 0) (pixel display 8 0))))))

(defun blinking ()
  (with-session (:profile '(:cursor-blink-interval 500) :colors '(:cursor-color #xff0000))
    (let ((display (make-display)))
      (flet ((lit-at (now) (draw display now) (= #xff0000 (pixel display 0 0))))
        (check :blinks '(t t nil nil t) (mapcar #'lit-at '(10 1049/100 21/2 109/10 11)))
        (check :no-frame-between-blinks (lispterm::session-frames *session*)
               (progn (draw display 111/10) (lispterm::session-frames *session*)))
        (csi "2 q")
        (check :steady '(t t t) (mapcar #'lit-at '(12 25/2 13))))))
  (with-session (:colors '(:cursor-color #xff0000))
    (let ((display (make-display)))
      (check :steady-by-default '(t t t)
             (loop for now in '(0 1/2 1)
                   collect (progn (draw display now) (= #xff0000 (pixel display 0 0))))))))

;;; The cursor's default style

(defun style-reply () (csi "0 q") (feed (format nil "~CP$q q~C\\" #\Esc #\Esc)) (replies))

(defun cursor-styles ()
  (loop for (shape blink style drawn) in '((:block t 1 :block) (:block nil 2 :block)
                                           (:underline t 3 :underline) (:underline nil 4 :underline)
                                           (:bar t 5 :bar) (:bar nil 6 :bar))
        for profile = (list :cursor-shape shape :cursor-blink blink)
        do (with-session (:profile profile)
             (check (list :at-start style) drawn (lispterm.engine:cursor-shape (screen)))
             (csi "~D q" (if (eq drawn :bar) 2 5))
             (csi "0 q")
             (check (list :after-decscusr-0 style) drawn (lispterm.engine:cursor-shape (screen)))
             (check (list :reported style) (reply "P1$r~D q" style) (style-reply))
             (csi "~D q" (if (eq drawn :bar) 2 5))
             (feed (format nil "~Cc" #\Esc))
             (check (list :after-a-reset style) drawn (lispterm.engine:cursor-shape (screen))))
           (with-session ()
             (lispterm::session-change-profile *session*
                                               (apply #'lispterm.engine:make-profile :default profile))
             (check (list :after-a-reload style) drawn (lispterm.engine:cursor-shape (screen))))
           (with-session ()
             (csi "4 q")
             (lispterm::session-change-profile *session*
                                               (apply #'lispterm.engine:make-profile :default profile))
             (check (list :application-keeps-its-style style) :underline
                    (lispterm.engine:cursor-shape (screen))))))

;;; Scrollback

(defun saved-lines ()
  (- (lispterm.engine:top-line (screen)) (lispterm.engine:first-line (screen))))

(defun some-output ()
  (case (random 12)
    (0 (csi "2J")) (1 (csi "3J")) (2 (csi "?1049~C" (pick #\h #\l)))
    (3 (csi "~D;~Dr" (1+ (random 2)) (+ 3 (random 2)))) (4 (csi "r")) (5 (csi "~DS" (random 9)))
    (6 (csi "~D;1H" (1+ (random 4))))
    (t (dotimes (line (random 20)) (feed (format nil "~D~C~C" (random 1000) #\Return #\Newline))))))

(defun scrollback-properties ()
  (for-seeds (seed 400)
    (let ((cap (pick 0 1 2 (random 30) (random 200))))
      (with-session (:profile (list :scrollback-lines cap
                                    :erase-display-saves-screen (pick t nil)))
        (loop repeat 20
              do (some-output)
                 (when (zerop (random 5))
                   (lispterm::session-resize *session* 4 (+ 2 (random 30))))
                 (when (zerop (random 6))
                   (setf cap (pick 0 1 (random 60)))
                   (lispterm::session-change-profile
                    *session* (lispterm.engine:make-profile :default :scrollback-lines cap)))
                 (when (zerop (random 4))
                   (lispterm::session-scroll *session* :half-page 1)
                   (lispterm::view-grid *session*))
              unless (<= 0 (saved-lines) cap)
                do (check (list :cap seed) cap (saved-lines)) (return)
              finally (incf *checks*)))))
  (with-session (:profile '(:scrollback-lines 3))
    (dotimes (line 20) (feed (format nil "~D~C~C" line #\Return #\Newline)))
    (check :keeps-the-latest '(3 #\1)
           (list (saved-lines)
                 (lispterm.engine:cell-character
                  (lispterm.engine:text-line-cell
                   (lispterm.engine:text-line (screen) (lispterm.engine:first-line (screen))) 0)))))
  (with-session (:profile '(:scrollback-lines 0))
    (dotimes (line 20) (feed (format nil "~D~C~C" line #\Return #\Newline)))
    (lispterm::session-scroll *session* :page 1)
    (check :keeps-none '(0 nil) (list (saved-lines) (lispterm::view-top (lispterm::session-view *session*))))))

;;; custom.lisp

(defun loaded ()
  "What the files configure, in an order that does not depend on the calls."
  (flet ((sorted (plist)
           (sort (loop for (name value) on plist by #'cddr collect (list name value))
                 #'string< :key #'first)))
    (check :files-load t (load-files))
    (list (mapcar (lambda (entry)
                    (if (eq :settings (first entry)) (list :settings (sorted (second entry))) entry))
                  (sorted lispterm::*configuration*))
          (sort (copy-list lispterm::*key-bindings*) #'string< :key #'prin1-to-string))))

(defun configured-by (calls)
  "What LOADED gives after CALLS of CONFIGURE."
  (put "custom.lisp" "")
  (put "init.lisp" (with-standard-io-syntax
                     (format nil "~{~S~%~}"
                             (loop for options in calls
                                   collect (cons 'lispterm:configure
                                                 (loop for (name value) on options by #'cddr
                                                       append (list name (list 'quote value))))))))
  (prog1 (loaded) (delete-file (file "init.lisp"))))

(defun save-properties ()
  "Saving is as good as calling CONFIGURE, and saving the same again changes no byte."
  (for-seeds (seed 300)
    (with-directory ()
      (let* ((calls (loop repeat (1+ (random 4)) collect (some-options)))
             (expected (configured-by calls)))
        (delete-file (file "custom.lisp"))
        (dolist (options calls) (apply #'lispterm:save-configuration options))
        (check (list :round-trip seed) expected (loaded))
        (let ((before (text "custom.lisp")))
          (apply #'lispterm:save-configuration (car (last calls)))
          (check (list :stable seed) before (text "custom.lisp")))
        (check (list :nothing-left-behind seed) 1 (length (uiop:directory-files *directory*)))))))

(defun saving ()
  (with-directory ()
    (lispterm:save-configuration :settings '(:scroll-on-key nil :cursor-shape :bar) :theme :nord
                                 :background #x00abcd)
    (check :readable "(common-term:configure
 :theme :nord
 :background \"#00abcd\"
 :settings '(:scroll-on-key nil
             :cursor-shape :bar))
" (text "custom.lisp"))
    (put "custom.lisp" "; (not a form
#| (nor #| this |# ) |#
(common-term:define-theme :mine :foreground \"#ffffff\") ; kept
  (common-term:configure :rows 5) ; and this (too)
(print 1)
")
    (lispterm:save-configuration :columns 9)
    (check :rest-of-the-file-stays "; (not a form
#| (nor #| this |# ) |#
(common-term:define-theme :mine :foreground \"#ffffff\") ; kept
  (common-term:configure
 :rows 5
 :columns 9) ; and this (too)
(print 1)
" (text "custom.lisp"))
    (put "custom.lisp" "(common-term:configure :rows (+ 1 2))")
    (lispterm:save-configuration :columns 9)
    (check :form-to-evaluate-stays "(common-term:configure :rows (+ 1 2))
(common-term:configure
 :columns 9)
" (text "custom.lisp"))
    (dolist (broken '("(common-term:configure :rows 5" "(common-term:no-such 1)" ")"))
      (put "custom.lisp" broken)
      (check (list :broken-file broken) '(t t)
             (list (fails-p (lispterm:save-configuration :columns 9))
                   (string= broken (text "custom.lisp")))))
    (put "custom.lisp" "")
    (dolist (bad (list '(:no-such 1) '(:foreground "red") '(:settings (:scrollback-lines -1))
                       '(:settings (:no-such 1)) '(:keys ("C-S-c" :no-such))
                       (list :title (make-hash-table))))
      (check (list :refuses bad) '(t "")
             (list (fails-p (apply #'lispterm:save-configuration bad)) (text "custom.lisp"))))
    (check :only-custom-lisp 1 (length (uiop:directory-files *directory*)))
    (put "real.lisp" "")
    (delete-file (file "custom.lisp"))
    (sb-posix:symlink "real.lisp" (namestring (file "custom.lisp")))
    (sb-posix:chmod (namestring (file "real.lisp")) #o600)
    (lispterm:save-configuration :rows 5)
    (check :through-a-link '(t t #o600)
           (list (sb-posix:s-islnk (sb-posix:stat-mode (sb-posix:lstat (namestring (file "custom.lisp")))))
                 (and (search ":rows 5" (text "real.lisp")) t)
                 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring (file "real.lisp")))))))))

;;; Reading the files again

(defun make-host (&rest arguments)
  "A host without a window or an owner, started as the launcher starts one."
  (load-files)
  (setf lispterm::*reload-function* (lispterm::configuration-reader arguments))
  (let* ((options (apply #'options arguments))
         (host (lispterm::%make-host :session (lispterm::make-session nil 4 12 (getf options :profile))
                                     :settings lispterm::*settings*)))
    (lispterm::session-set-colors (lispterm::host-session host) (getf options :colors))
    host))

(defmacro with-reloading (() &body body)
  `(with-directory ()
     (let ((lispterm::*reload-function* nil) (lispterm::*reload-requested-p* nil)
           (lispterm::*settings* nil) (lispterm::*settings-hooks* '())
           (lispterm::*window-options* '()))
       ,@body)))

(defun state (host)
  "Everything a reload can change."
  (let* ((*session* (lispterm::host-session host)) (profile (lispterm.engine:profile (screen))))
    (list (shown-colors) (lispterm::session-colors *session*)
          (loop for setting in (lispterm.engine:profile-setting-names)
                collect (lispterm.engine:profile-setting profile setting))
          (lispterm.engine:cursor-shape (screen)) (saved-lines) (lispterm:key-bindings)
          lispterm::*window-options* (nerimux/terminal/types:screen-alternate-scroll (screen)))))

(defun reload (host)
  (lispterm:reload-configuration)
  (lispterm::follow-configuration host))

(defun reloading ()
  (with-reloading ()
    (put "init.lisp" "(common-term:configure :background \"#111111\" :settings '(:scrollback-lines 50))")
    (let* ((host (make-host "--set" "scroll-on-key=false")) (calls '())
           (*session* (lispterm::host-session host)))
      (flet ((setting (name) (lispterm.engine:profile-setting (lispterm.engine:profile (screen)) name)))
        (dotimes (line 40) (feed (format nil "~D~C~C" line #\Return #\Newline)))
        (push (lambda (host settings) (declare (ignore host)) (push (getf settings :colors) calls))
              lispterm::*settings-hooks*)
        (lispterm::follow-configuration host)
        (check :nothing-asked-nothing-done nil calls)
        (put "init.lisp" "(common-term:configure :background \"#222222\" :keys '(\"F5\" :copy)
 :link-command '(\"browser\" \"--new\") :link-schemes '(\"gemini\")
 :settings '(:alternate-scroll t :scrollback-lines 7 :scroll-on-key t :scroll-on-output nil :terminal-id 100 :cursor-shape :bar))")
        (reload host)
        (check :reloaded '(#x222222 7 7 nil :bar)
               (list (lispterm.engine:default-background (screen)) (setting :scrollback-lines)
                     (saved-lines) (setting :scroll-on-output) (lispterm.engine:cursor-shape (screen))))
        (check :programs-reloaded '(("browser" "--new") ("gemini"))
               (mapcar #'lispterm::window-option '(:link-command :link-schemes)))
        (check :mode-1007-follows t (nerimux/terminal/types:screen-alternate-scroll (screen)))
        (check :command-line-has-the-last-word nil (setting :scroll-on-key))
        (check :terminal-stays-what-it-was 420 (setting :terminal-id))
        (check :keys-reloaded '("F5" :copy) (assoc "F5" (lispterm:key-bindings) :test #'string=))
        (check :hook-called '((:background #x222222)) calls)
        (let ((before (state host)))
          (dolist (broken '("(common-term:configure :background \"#333333\") (error \"oops\")" "(" 
                            "(common-term:configure :link-command '(\"other\") :link-schemes \"http\")"
                            "(common-term:configure :settings '(:no-such 1))"
                            "(common-term:configure :profile :no-such)"))
            (put "init.lisp" broken)
            (check (list :reported broken) t (plusp (length (quietly (lambda () (reload host))))))
            (check (list :broken-file-changes-nothing broken) before (state host))))
        (flet ((view-options ()
                 (let ((view (lispterm::session-view *session*)))
                   (list (lispterm::view-scrollbar-p view) (lispterm::view-regexp-p view)))))
          (put "init.lisp" "(common-term:configure :scrollbar t :search-regexp t)")
          (reload host)
          (check :scrollbar-and-regexps '(t t) (view-options))
          (put "init.lisp" "")
          (reload host)
          (check :default-programs-again '("xdg-open") (lispterm::window-option :link-command))
          (check :and-without-them '(nil nil) (view-options)))
        (check :empty-file-returns-to-the-defaults '(0 10000 :block nil)
               (list (lispterm.engine:default-background (screen)) (setting :scrollback-lines)
                     (lispterm.engine:cursor-shape (screen))
                     (assoc "F5" (lispterm:key-bindings) :test #'string=)))
        (let ((other (make-host)))
          (put "init.lisp" "(common-term:configure :background \"#444444\")")
          (reload host)
          (lispterm::follow-configuration other)
          (check :every-window-follows '(#x444444 #x444444)
                 (loop for host in (list host other)
                       collect (lispterm.engine:default-background
                                (lispterm::session-screen (lispterm::host-session host)))))))))
  (with-reloading ()
    (let* ((host (make-host)) (*session* (lispterm::host-session host)))
      (put "init.lisp" "(common-term:configure :background \"#555555\")")
      (flet ((key (action)
               (lispterm::session-event *session*
                 (ltd:make-key-event :key :f5 :modifiers '(:control :shift) :action action))))
        (key :press) (key :release)
        (check :key-is-kept nil (lispterm::session-input-head *session*))
        (lispterm::follow-configuration host)
        (check :key-reloads #x555555 (lispterm.engine:default-background (screen))))
      (lispterm::reload-on-signal)
      (put "init.lisp" "(common-term:configure :background \"#666666\")")
      ;; The handler runs in some thread of this process, and sets the global flag.
      (let ((seen nil))
        (sb-posix:kill (sb-posix:getpid) sb-posix:sigusr1)
        (loop repeat 200 until (setf seen (or lispterm::*reload-requested-p*
                                              (sb-ext:symbol-global-value 'lispterm::*reload-requested-p*)))
              do (sleep .01))
        (check :signal-asks-for-a-reload t seen)
        (setf (sb-ext:symbol-global-value 'lispterm::*reload-requested-p*) nil
              lispterm::*reload-requested-p* seen)
        (lispterm::follow-configuration host)
        (check :signal-reloads #x666666 (lispterm.engine:default-background (screen)))))))

(defun saving-programs ()
  (with-reloading ()
    (let ((command '("notify" "a \"quoted\" word")))
      (lispterm:save-configuration :notification-command command :bell-command nil)
      (check :saving-changes-nothing-yet :auto (lispterm::window-option :notification-command))
      (quietly #'lispterm::load-configuration)
      (check :saved-program command (lispterm::window-option :notification-command)))))

(defun reload-properties ()
  "A reload gives the window what a new one has, and another reload changes nothing."
  (for-seeds (seed 250)
    (with-reloading ()
      (apply #'lispterm:save-configuration (some-options))
      (let* ((host (make-host)) (*session* (lispterm::host-session host)))
        (dotimes (line (random 30)) (feed (format nil "~D~C~C" line #\Return #\Newline)))
        (apply #'lispterm:save-configuration (some-options))
        (reload host)
        (let ((once (state host)))
          (check (list :as-a-new-window seed)
                 (let ((*session* (lispterm::host-session (make-host))))
                   (list (shown-colors) (lispterm::session-colors *session*)
                         (lispterm.engine:cursor-shape (screen))))
                 (list (first once) (second once) (fourth once)))
          (reload host)
          (check (list :idempotent seed) once (state host)))))))

(defun run-tests ()
  (setf *checks* 0 *failures* 0)
  (color-cases)
  (color-replies)
  (reset-properties)
  (retheme-properties)
  (drawn-cursors)
  (drawn-text-under-the-cursor)
  (drawn-margins)
  (drawn-selection)
  (blinking)
  (cursor-styles)
  (scrollback-properties)
  (saving)
  (save-properties)
  (saving-programs)
  (reloading)
  (reload-properties)
  (unless (zerop *failures*)
    (error "~D of ~D configuration checks failed" *failures* *checks*))
  (format t "~&(:configuration-checks ~D :passed T)~%" *checks*))
