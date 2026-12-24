;;;; Text being composed, drawn over generated screens by both renderers and compared on
;;;; hardware, and the screen without it afterwards.
(in-package #:lispterm.gpu.tests)

(defun preedit-screen (columns rows state)
  (let ((screen (lispterm.engine:make-screen :rows rows :columns columns)))
    (loop repeat 40
          do (let ((text (case (random 7 state)
                           (0 (format nil "~C[~D;~DH" #\Esc (1+ (random rows state)) (1+ (random columns state))))
                           (1 (format nil "~C[~Dm" #\Esc (nth (random 7 state) '(0 1 3 4 7 32 45))))
                           (2 (format nil "~C#~D" #\Esc (+ 3 (random 4 state))))
                           (3 "漢") (t (string (char "ab-> =" (random 6 state)))))))
               (lispterm.engine:feed screen (babel:string-to-octets text :encoding :utf-8))))
    screen))

(defun random-preedit (state)
  (let* ((text (map-into (make-string (random 12 state)) (lambda () (char "かんじxyz é" (random 8 state)))))
         (length (length text)) (start (random (1+ length) state)))
    (lispterm.display:make-preedit-event
     :text text :caret (when (plusp (random 4 state)) (random (1+ length) state))
     :start (when (zerop (random 2 state)) start) :end (+ start (random (1+ (- length start)) state)))))

(defun check-preedit (context)
  (let ((frames 0) (columns 12) (rows 4))
    (dolist (name '("terminus/ter-u16n.otb" "truetype/FiraCode-Regular.ttf" "opentype/unscii-16-full.otf"))
      (let* ((font (lispterm.display::load-font (test-font-file name) 16))
             (cw (lispterm.display::font-width font)) (ch (lispterm.display::font-height font))
             (width (+ 3 (* cw columns))) (height (* ch rows))
             (cpu (parity-display width height font))
             (renderer (lispterm.gpu:make-renderer :context context :width width :height height
                                                   :cell-width cw :cell-height ch)))
        (unwind-protect
             (let ((displays (list cpu (parity-gpu-display cpu renderer))) (*standard-output* (make-broadcast-stream)))
               (dotimes (seed 60)
                 (let* ((state (sb-ext:seed-random-state seed)) (screen (preedit-screen columns rows state))
                        (grid (lispterm::screen-grid screen)) (before nil)
                        (cursor (lispterm::screen-cursor-state screen))
                        (reverse-p (zerop (random 3 state))))
                   (flet ((draw (preedit label)
                            (multiple-value-bind (grid cursor) (lispterm::draw-preedit screen grid cursor preedit)
                              (destructuring-bind (row column visible shape) cursor
                                (dolist (display displays)
                                  (lispterm.display:draw-frame display grid
                                    :cursor-row row :cursor-col column :cursor-visible visible
                                    :cursor-shape shape :reverse-screen reverse-p)))
                              (incf frames)
                              (copy-seq (assert-parity cpu renderer (format nil "PREEDIT ~A ~A seed ~D"
                                                                            name label seed))))))
                     (setf before (draw nil "without"))
                     (dotimes (step 4) (draw (random-preedit state) step))
                     (assert (equalp before (draw nil "again")))))))
          (lispterm.gpu:renderer-close renderer))))
    (format t "PREEDIT ~D generated hardware frames~%" frames)))
