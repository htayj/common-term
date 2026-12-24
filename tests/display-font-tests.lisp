;;;; Fallback fonts, families and sizes, with no display connection. fontconfig sees
;;;; only the pinned fonts, through a configuration file of these tests.
(in-package #:lispterm.display)

(defun font-test-file (name)
  "The pinned font NAME, from the runtime or the test tools."
  (or (loop for root in (list (uiop:getenv "LISPTERM_GPU_RUNTIME")
                              (namestring (asdf:system-relative-pathname
                                           "lispterm" ".build/test-tools")))
            for file = (format nil "~A/share/fonts/~A" root name)
            when (probe-file file) return file)
      (error "The test font ~A is missing" name)))

(defun call-with-test-fontconfig (function)
  (let* ((directory (uiop:ensure-directory-pathname
                     (uiop:run-program '("mktemp" "-d") :output '(:string :stripped t))))
         (file (namestring (merge-pathnames "fonts.conf" directory)))
         (saved (uiop:getenv "FONTCONFIG_FILE")))
    (unwind-protect
         (progn
           (with-open-file (out file :direction :output)
             (format out "<?xml version=\"1.0\"?><!DOCTYPE fontconfig SYSTEM \"fonts.dtd\">~%<fontconfig>~{<dir>~A</dir>~}<cachedir>~Acache</cachedir>~%<alias binding=\"same\"><family>Test Alias</family><prefer><family>Terminus</family></prefer></alias>~%<alias><family>monospace</family><prefer><family>DejaVu Sans Mono</family></prefer></alias></fontconfig>"
                     (mapcar (lambda (name)
                               (uiop:native-namestring
                                (uiop:pathname-directory-pathname (font-test-file name))))
                             '("terminus/ter-u16n.otb" "misc/unscii-16-full.pcf.gz"
                               "truetype/DejaVuSansMono.ttf"))
                     (namestring directory)))
           (setf (uiop:getenv "FONTCONFIG_FILE") file)
           (funcall function))
      (if saved
          (setf (uiop:getenv "FONTCONFIG_FILE") saved)
          (sb-posix:unsetenv "FONTCONFIG_FILE"))
      (uiop:delete-directory-tree directory :validate t))))

(defun drawn (font char &rest fields)
  (map 'vector #'identity
       (let ((glyph (cell-bitmap font (apply #'make-cell :char char fields))))
         (loop for index below (length glyph) collect (coverage glyph index)))))

(defun font-file-name (font) (native-file-name (uiop:parse-native-namestring (font-path font))))

(defun counting-font (fallbacks &rest arguments)
  "A Terminus font with FALLBACKS, and a function giving the files opened since."
  (let ((opened '()))
    (values (apply #'load-font (font-test-file "terminus/ter-u16n.otb") 16
                   :fallbacks fallbacks
                   :on-open (lambda (font) (push (font-file-name font) opened))
                   arguments)
            (lambda () (reverse opened)))))

;;; A fallback is opened by the first character that needs it and by none before.
(let ((dejavu (font-test-file "truetype/DejaVuSansMono.ttf"))
      (unscii (font-test-file "opentype/unscii-16-full.otf"))
      (snowman (code-char #x2603)) (han (code-char #x4e2d)))
  (multiple-value-bind (font opened) (counting-font (list dejavu unscii))
    (dolist (char (coerce "The quick (brown) fox" 'list))
      (drawn font char) (drawn font char :bold t :italic t))
    (dolist (code '(#x0 #x7 #xa0 #x200b #x3000 #xfe0f #xe0101)) (drawn font (code-char code)))
    (drawn font #\e :combining (list (code-char #x301)))
    (assert (null (funcall opened)) () "Ordinary text opened ~S" (funcall opened))
    (assert (equalp (drawn font #\A) (drawn (counting-font '()) #\A)))
    (assert (some #'plusp (drawn font snowman)))
    (assert (equal '("DejaVuSansMono.ttf") (funcall opened)))
    (assert (some #'plusp (drawn font han :width 2)))
    (assert (equal '("DejaVuSansMono.ttf" "unscii-16-full.otf") (funcall opened)))
    (drawn font snowman) (drawn font han :width 2) (drawn font (code-char #x3042) :width 2)
    (assert (= 2 (length (funcall opened))))
    (assert (not (equalp (drawn font snowman) (drawn font snowman :bold t))))
    (close-font font))
  ;; Without a fallback nothing else is opened, whatever is drawn.
  (multiple-value-bind (font opened) (counting-font '())
    (dolist (char (list snowman han (code-char #x1f600))) (drawn font char))
    (assert (null (funcall opened))))
  ;; A cluster comes whole from the first font with its character and marks.
  (multiple-value-bind (font opened) (counting-font (list dejavu unscii))
    (let ((mark (code-char #x20d7)))
      (assert (not (font-draws-p font mark)))
      (assert (some #'plusp (drawn font #\v :combining (list mark))))
      (assert (funcall opened))))
  ;; One that cannot be read is reported once, passed over, and not tried again
  ;; in another size.
  (let* ((*error-output* (make-string-output-stream)))
    (multiple-value-bind (font opened) (counting-font (list "/dev/null" "/nowhere/at/all.ttf" dejavu))
      (assert (some #'plusp (drawn font snowman)))
      (assert (equal '("DejaVuSansMono.ttf") (funcall opened)))
      (let ((larger (resized-font font 20)))
        (assert (some #'plusp (drawn larger snowman))))
      (assert (= 2 (count #\Newline (get-output-stream-string *error-output*)))))))
(format t "DISPLAY LAZY FALLBACK FONTS PASS~%")

;;; Every fallback draws whole glyphs in the cells of the font it stands in for.
(let ((characters (map 'list #'code-char '(#x41 #x67 #x6a #x57 #xc5 #x3b1 #x2603 #x2588 #x2500 #x4e2d))))
  (dolist (primary (list (load-font (font-test-file "terminus/ter-u12n.otb") 12)
                         (load-font (font-test-file "terminus/ter-u16n.otb") 16)
                         (load-font (font-test-file "truetype/DejaVuSansMono.ttf") 23)))
    (dolist (name '("truetype/DejaVuSerif.ttf" "opentype/unscii-16-full.otf" "terminus/ter-u32n.otb"
                    "terminus/ter-u12n.otb" "misc/unscii-8.pcf.gz" "misc/unscii-16-full.pcf.gz"))
      (let ((fallback (fit-font (open-font-source (make-font-source (font-test-file name))
                                                  (font-size primary))
                                primary)))
        (assert (and (= (font-width fallback) (font-width primary))
                     (= (font-height fallback) (font-height primary))
                     (= (font-ascent fallback) (font-ascent primary))))
        (dolist (char characters)
          (when (font-draws-p fallback char)
            (dolist (span '(1 2))
              (let ((glyph (glyph-bitmap fallback char span)))
                (assert (= (length glyph) (* span (font-width primary) (font-height primary))))
                (assert (some #'plusp glyph) () "~A draws nothing for ~S" name char)))))
        ;; A full block still fills the cell, and an E stands on the baseline.
        (when (font-draws-p fallback (code-char #x2588))
          (assert (>= (count-if (lambda (ink) (> ink 128)) (glyph-bitmap fallback (code-char #x2588)))
                      (floor (* 9 (font-width primary) (font-height primary)) 10))
              () "~A leaves gaps around a full block" name))
        (let* ((glyph (glyph-bitmap fallback #\E)) (width (font-width primary))
               (last (floor (position-if (lambda (ink) (> ink 128)) glyph :from-end t) width)))
          (assert (<= -2 (- last (1- (font-ascent primary))) 1) ()
                  "~A puts an E on row ~D of ~D" name last (font-ascent primary))))))
  ;; At its own size a bitmap font is copied dot for dot.
  (let* ((primary (load-font (font-test-file "terminus/ter-u16n.otb") 16))
         (same (fit-font (open-font-source (make-font-source (font-test-file "terminus/ter-u16n.otb")) 16)
                         primary)))
    (dolist (char (coerce "Aghj@W" 'list))
      (assert (equalp (map 'vector #'identity (glyph-bitmap same char))
                      (drawn primary char))))))
(format t "DISPLAY FALLBACK GLYPHS FIT PASS~%")

;;; Property: the font of a character is the first that has it, whatever was drawn
;;; before, and only the fonts up to that one are opened.
(let* ((files (mapcar #'font-test-file
                      '("truetype/DejaVuSansMono.ttf" "truetype/DejaVuSerif.ttf"
                        "truetype/DejaVuMathTeXGyre.ttf" "opentype/unscii-16-full.otf"
                        "misc/unscii-8.pcf.gz" "terminus/ter-u20n.otb")))
       (references (mapcar (lambda (file) (read-font-source (make-font-source file) 16)) files))
       (regular (load-font (font-test-file "terminus/ter-u16n.otb") 16))
       (blocks '((#x20 95) (#xa0 96) (#x370 144) (#x400 256) (#x590 112) (#x2000 112) (#x2190 112)
                 (#x2200 256) (#x2500 160) (#x2600 256) (#x2800 256) (#x4e00 500) (#xac00 500)
                 (#xe0a0 48) (#x1d400 200) (#x1f300 500) (#x30000 100) (#x10fff0 16)))
       (total 0))
  (dotimes (seed 400)
    (let* ((state (sb-ext:seed-random-state seed))
           (order (loop with left = (loop for index below (length files) collect index)
                        repeat (random 5 state)
                        for index = (nth (random (length left) state) left)
                        do (setf left (remove index left)) collect index))
           (text (loop repeat (1+ (random 12 state))
                       collect (destructuring-bind (start count) (nth (random (length blocks) state) blocks)
                                 (code-char (+ start (random count state))))))
           (choices (loop for char in text
                          collect (cond ((or (inkless-p char) (font-draws-p regular char)) :regular)
                                        ((position-if (lambda (index)
                                                        (font-draws-p (nth index references) char))
                                                      order))
                                        (t :none))))
           (needed (loop for choice in choices
                         maximize (case choice (:regular 0) (:none (length order)) (t (1+ choice)))))
           (expected (loop for index in order repeat needed
                           collect (native-file-name (uiop:parse-native-namestring (nth index files)))))
           (names (loop for index in order collect (nth index files))))
      (flet ((draw-all (text)
               (multiple-value-bind (font opened) (counting-font names)
                 (let ((glyphs (loop for char in text
                                     collect (cons char (drawn font char :width (max 1 (char-cell-width char))
                                                                         :bold (evenp seed))))))
                   (assert (equal expected (funcall opened)) ()
                           "Seed ~D: ~S opened ~S, not ~S" seed text (funcall opened) expected)
                   (close-font font)
                   glyphs))))
        (let ((forward (draw-all text)) (backward (draw-all (reverse text))))
          (incf total (length expected))
          (loop for (char . glyph) in forward
                do (assert (equalp glyph (cdr (assoc char backward))) ()
                           "Seed ~D: ~S depends on what was drawn before it" seed char))))
      ;; The very font chosen, not only the ones opened.
      (let ((font (counting-font names)))
        (loop for char in text for choice in choices
              for used = (drawing-font font (list char))
              do (assert (if (integerp choice)
                             (equal (font-path used) (nth choice names))
                             (eq used font))
                         () "Seed ~D: ~S is drawn from ~A" seed char (font-path used)))
        (close-font font))))
  (assert (plusp total))
  (format t "DISPLAY 400 GENERATED TEXTS OPEN ONLY THE ~D FONTS THEY NEED PASS~%" total))

;;; Families.
(call-with-test-fontconfig
 (lambda ()
   (flet ((name (source) (and source (native-file-name (uiop:parse-native-namestring
                                                        (font-source-path source))))))
     (assert (equal "DejaVuSansMono.ttf" (name (locate-font "DejaVu Sans Mono" 16))))
     (assert (equal "DejaVuSansMono.ttf" (name (locate-font "dejavusansmono" 16))))
     (assert (equal "ter-u20n.otb" (name (locate-font "Terminus" 20))))
     (assert (equal "ter-u16n.otb" (name (locate-font "Test Alias" 16))))
     (assert (equal "DejaVuSansMono.ttf" (name (locate-font "monospace" 16))))
     (assert (typep (nth-value 1 (ignore-errors (locate-font "No Such Font" 16))) 'font-not-found))
     (assert (typep (nth-value 1 (ignore-errors (load-font "No Such Font" 16))) 'font-not-found))
     (assert (equal "/fonts/a.ttf" (font-source-path (locate-font "/fonts/a.ttf" 16)))))
   ;; The faces of a family are found by themselves, each when it is first needed.
   (let* ((opened '())
          (font (load-font "DejaVu Sans Mono" 16
                           :on-open (lambda (font) (push (font-file-name font) opened))))
          (files (loop for name in '("DejaVuSansMono-Bold.ttf" "DejaVuSansMono-Oblique.ttf"
                                     "DejaVuSansMono-BoldOblique.ttf")
                       collect (font-test-file (format nil "truetype/~A" name))))
          (by-hand (load-font (font-test-file "truetype/DejaVuSansMono.ttf") 16
                              :bold (first files) :italic (second files) :bold-italic (third files))))
     (drawn font #\E)
     (assert (null opened))
     (loop for fields in '((:bold t) (:italic t) (:bold t :italic t))
           for file in files
           do (assert (equalp (apply #'drawn font #\g fields) (apply #'drawn by-hand #\g fields)))
              (assert (string= (font-file-name font) "DejaVuSansMono.ttf"))
              (assert (uiop:string-suffix-p file (first opened))))
     (assert (= 3 (length opened))))
   ;; Terminus has no italic; its bold is slanted instead. A file has no family.
   (let ((font (load-font "Terminus" 16)) (file (load-font (font-test-file "terminus/ter-u16n.otb") 16)))
     (assert (null (named-face font :italic)))
     (assert (equal "ter-u16b.otb" (font-file-name (named-face font :bold))))
     (assert (null (font-faces file))))
   ;; The fonts of the system come last, and only when asked for.
   (multiple-value-bind (font opened)
       (counting-font (list (font-test-file "truetype/DejaVuSansMono.ttf")) :system-fallback t)
     (drawn font #\A) (drawn font (code-char #x2603))
     (assert (= 1 (length (funcall opened))))
     (assert (some #'plusp (drawn font (code-char #x4e2d) :width 2)))
     (assert (= 2 (length (funcall opened))))
     (assert (uiop:string-prefix-p "unscii" (second (funcall opened))))
     (drawn font (code-char #x10fff0))
     (assert (= 2 (length (funcall opened)))))
   (format t "DISPLAY FONT FAMILIES PASS~%")
   ;; Property: any name at all is a font or a FONT-NOT-FOUND.
   (let ((pieces (vector "DejaVu" "Sans" "Mono" " " "Terminus" "-" ":" "," "\\" "=" "%{" "[" "*" "?"
                         "~" "\"" "'" ";" "$(x)" "#" "." (string (code-char 0)) (string #\Newline)
                         (string (code-char 9)) (string (code-char #x4e2d)) (string (code-char #x1f600))
                         (string (code-char #x301)) ":bold" ":size=-1" "pixelsize=" "-s" "--help" "16"))
         (found 0))
     (dotimes (seed 300)
       (let* ((state (sb-ext:seed-random-state seed))
              (family (nth (random 4 state) '("DejaVu Sans Mono" "Terminus" "unscii" "DejaVu Serif")))
              (name (apply #'concatenate 'string
                           (if (zerop (random 3 state))
                               (map 'string (lambda (char) (if (zerop (random 2 state))
                                                               (char-upcase char) (char-downcase char)))
                                    (if (zerop (random 2 state)) (remove #\Space family) family))
                               "")
                           (loop repeat (max 0 (- (random 8 state) 2))
                                 collect (if (zerop (random 4 state))
                                             (string (code-char (random #xd800 state)))
                                             (aref pieces (random (length pieces) state)))))))
         (unless (find #\/ name)
           (handler-case
               (let ((source (locate-font name (1+ (random 40 state)))))
                 (assert (probe-file (font-source-path source)))
                 (incf found))
             (font-not-found (condition) (assert (plusp (length (princ-to-string condition)))))
             (error (condition) (error "Seed ~D: ~S gives ~A" seed name condition))))))
     (assert (< 20 found 280))
     (format t "DISPLAY 300 GENERATED FAMILY NAMES PASS (~D found)~%" found))))

;; Without fontconfig, a family is an error that says so and a fallback is passed over.
(let ((saved (uiop:getenv "LISPTERM_FC_MATCH")) (path (uiop:getenv "PATH"))
      (*error-output* (make-string-output-stream)))
  (unwind-protect
       (progn
         (setf (uiop:getenv "LISPTERM_FC_MATCH") "/nowhere/fc-match" (uiop:getenv "PATH") "/nowhere")
         (assert (handler-case (progn (load-font "DejaVu Sans Mono" 16) nil) (error () t)))
         (let ((font (counting-font '("DejaVu Sans Mono") :system-fallback t)))
           (drawn font (code-char #x2603))
           (assert (= 2 (count #\Newline (get-output-stream-string *error-output*))))))
    (setf (uiop:getenv "PATH") path)
    (when saved (setf (uiop:getenv "LISPTERM_FC_MATCH") saved))))

;;; Sizes.
(defun font-measures (font)
  (list (font-path font) (font-index font) (font-size font) (font-width font) (font-height font)
        (font-ascent font)))

(let ((font (load-font (font-test-file "terminus/ter-u16n.otb") 16
                       :bold (font-test-file "terminus/ter-u16b.otb"))))
  (assert (equal '(12 14 16 18 20 22 24 28 32) (font-sizes font)))
  (let ((larger (resized-font font (next-font-size font :up))))
    (assert (equal "ter-u18n.otb" (font-file-name larger)))
    (assert (equal "ter-u18b.otb" (font-file-name (named-face larger :bold))))
    (assert (= 16 (next-font-size larger :reset)))
    (assert (null (next-font-size font :reset)))))
(assert (null (next-font-size (load-font (font-test-file "terminus/ter-u32n.otb") 32) :up)))
(assert (null (next-font-size (load-font (font-test-file "terminus/ter-u12n.otb") 12) :down)))
(assert (= 17 (next-font-size (load-font (font-test-file "truetype/DejaVuSansMono.ttf") 16) :up)))
(assert (equal '("ter-u" "n.otb") (multiple-value-list (size-in-name "ter-u16n.otb" 16))))
(assert (equal '("a16x" ".pcf") (multiple-value-list (size-in-name "a16x8.pcf" 8))))
(assert (null (size-in-name "ter-u16n.otb" 6)))

;;; Property: every change of size is undone by its opposite, and any walk through
;;; the sizes ends, on a reset, with the font as it was.
(dotimes (seed 200)
  (let* ((state (sb-ext:seed-random-state seed))
         (pick (lambda (list) (nth (random (length list) state) list)))
         (file (funcall pick '("terminus/ter-u12n.otb" "terminus/ter-u18n.otb" "terminus/ter-u32n.otb"
                               "terminus/ter-x20n.pcf.gz" "misc/unscii-16.pcf.gz"
                               "truetype/DejaVuSansMono.ttf" "opentype/unscii-16-full.otf")))
         (first (load-font (font-test-file file) (+ 5 (random 30 state))
                           :bold (when (zerop (random 3 state)) (font-test-file "terminus/ter-u18b.otb"))
                           :fallbacks (when (zerop (random 2 state))
                                        (list (font-test-file "truetype/DejaVuSerif.ttf")))))
         (font first) (made (list first)) (char (code-char (funcall pick '(#x41 #x67 #x3b1 #x2603))))
         (look (lambda (font) (list (font-measures font) (drawn font char) (drawn font char :bold t))))
         (original (funcall look first)))
    (flet ((resize (direction)
             (let ((size (next-font-size font direction)))
               (when size (first (push (resized-font font size) made))))))
      (dotimes (step (1+ (random 6 state)))
        (let* ((direction (funcall pick '(:up :down))) (next (resize direction)))
          (when next
            (assert (if (eq direction :up) (> (font-size next) (font-size font))
                        (< (font-size next) (font-size font))))
            (let* ((before (funcall look font)) (current font))
              (setf font next)
              (let ((back (resize (if (eq direction :up) :down :up))))
                (assert (and back (equalp before (funcall look back))) ()
                        "Seed ~D: ~A of ~A at ~D is not undone" seed direction file (font-size current)))))))
      (let ((reset (resize :reset)))
        (assert (equalp original (funcall look (or reset font))) ()
                "Seed ~D: ~A is not what it was after a reset" seed file)))
    (mapc #'close-font made)))
(format t "DISPLAY 200 GENERATED WALKS THROUGH SIZES PASS~%")

;;; A font given explicitly, without fallbacks, is the only file loaded and recorded.
(defmethod backend-open ((backend (eql :font-test)) display) (declare (ignore backend display)))
(defmethod backend-close ((backend (eql :font-test)) display) (declare (ignore backend display)))
(let ((directory (uiop:ensure-directory-pathname
                  (uiop:run-program '("mktemp" "-d") :output '(:string :stripped t))))
      (saved (uiop:getenv "LISPTERM_FONT_EVIDENCE")))
  (flet ((records ()
           (sort (mapcar #'native-file-name (uiop:directory-files directory)) #'string<))
         (draw-everything (display)
           (draw-cells display 0 0 (loop for code in '(#x41 #x2603 #x4e2d #x1f600)
                                         collect (make-cell :char (code-char code) :bold t)))))
    (unwind-protect
         (progn
           (setf (uiop:getenv "LISPTERM_FONT_EVIDENCE") (namestring directory))
           (let* ((*loaded-font-sequence* 0)
                  (display (open-display :backend :font-test :renderer :cpu
                                         :font-path (font-test-file "terminus/ter-u16n.otb"))))
             (draw-everything display)
             (close-display display)
             (assert (equal '("load-1.octets" "load-1.sexp") (records)) () "Recorded ~S" (records)))
           (let* ((*loaded-font-sequence* 1)
                  (display (open-display :backend :font-test :renderer :cpu
                                         :font-path (font-test-file "terminus/ter-u16n.otb")
                                         :fallback-fonts (list (font-test-file "truetype/DejaVuSansMono.ttf")))))
             (assert (= 4 (length (records))))
             (draw-everything display)
             (assert (= 6 (length (records))) () "Recorded ~S" (records))
             (close-display display)))
      (if saved
          (setf (uiop:getenv "LISPTERM_FONT_EVIDENCE") saved)
          (sb-posix:unsetenv "LISPTERM_FONT_EVIDENCE"))
      (uiop:delete-directory-tree directory :validate t))))
(format t "DISPLAY FONT EVIDENCE PASS~%")
