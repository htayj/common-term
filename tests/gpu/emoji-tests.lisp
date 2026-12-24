;;;; Coloured glyphs, drawn by both renderers and compared on hardware.
(in-package #:lispterm.gpu.tests)

(defun emoji-screen-text (state rows)
  "What a program might send: clusters in every rendition, on lines of every size."
  (flet ((csi (final &rest arguments) (format nil "~c[~{~d~^;~}~a" #\Escape arguments final)))
    (with-output-to-string (out)
      (when (zerop (random 2 state)) (write-string (csi "h" "?2027") out))
      (dotimes (row rows)
        (write-string (csi "H" (1+ row) 1) out)
        (format out "~c#~d" #\Escape (nth (random 6 state) '(5 5 5 3 4 6)))
        (loop repeat (random 9 state)
              do (write-string (csi "m" 0 (nth (random 12 state) '(0 0 0 1 2 3 4 5 7 8 9 53))
                                    38 5 (random 256 state) 48 5 (random 256 state))
                               out)
                 (write-string (if (zerop (random 5 state))
                                   "a"
                                   (coerce (lispterm.display::generated-emoji-cluster state) 'string))
                               out))))))

(defun emoji-grid (columns rows seed)
  "The cells the terminal shows of generated text, some with pictures of a program."
  (let* ((state (sb-ext:seed-random-state seed))
         (screen (lispterm.engine:make-screen :columns columns :rows rows)))
    (lispterm.engine:feed screen (babel:string-to-octets (emoji-screen-text state rows)
                                                         :encoding :utf-8))
    (let ((grid (lispterm::screen-grid screen)))
      (when (zerop (random 3 state))
        (destructuring-bind (pixels width height) (noise-picture 40 40 seed)
          (loop repeat (random 8 state)
                do (setf (lispterm.display:cell-image
                          (aref grid (random rows state) (random columns state)))
                         (lispterm.display:make-cell-image
                          :pixels pixels :width width :height height
                          :x (- (random 40 state) 8) :y (- (random 40 state) 8)
                          :below-text (zerop (random 2 state)))))))
      grid)))

(defun coloured-cells (font grid)
  (loop for index below (array-total-size grid) for cell = (row-major-aref grid index)
        count (and (plusp (lispterm.display:cell-width cell))
                   (lispterm.display::cell-color-glyph font cell))))

(defun check-emoji (context)
  (let ((frames 0) (coloured 0))
    (loop for (name size emoji limit)
            in '(("terminus/ter-u16n.otb" 16 "noto/NotoColorEmoji.ttf" nil)
                 ("terminus/ter-u16n.otb" 16 "common-term/CommonTermColour.ttf" nil)
                 ("truetype/DejaVuSansMono.ttf" 13 "common-term/CommonTermColour.ttf" nil)
                 ;; So little room that glyphs still shown are forgotten and drawn again.
                 ("truetype/DejaVuSansMono.ttf" 27 "noto/NotoColorEmoji.ttf" 30000))
          for index from 0
          do (let* ((lispterm.display::*color-glyph-octets*
                      (or limit lispterm.display::*color-glyph-octets*))
                    (columns 9) (rows 4))
               (flet ((open-font ()
                        (lispterm.display::load-font (test-font-file name) size
                                                     :emoji-font (test-font-file emoji))))
                 (let* ((font (open-font)) (cw (lispterm.display::font-width font))
                        (ch (lispterm.display::font-height font))
                        (width (+ 3 (* cw columns))) (height (* ch rows))
                        (cpu (parity-display width height font))
                        (renderer (lispterm.gpu:make-renderer :context context :width width :height height
                                                              :cell-width cw :cell-height ch)))
                   (unwind-protect
                        (let* ((gpu (parity-gpu-display cpu renderer)) (displays (list cpu gpu)))
                          (setf (lispterm.display::display-font gpu) (open-font))
                          (dotimes (iteration 90)
                            (let* ((seed (+ iteration (* 1000 index)))
                                   (columns (lispterm.display::display-columns cpu))
                                   (rows (lispterm.display::display-rows cpu))
                                   (grid (emoji-grid columns rows seed)))
                              (incf coloured (coloured-cells (lispterm.display::display-font cpu) grid))
                              (dolist (display displays)
                                (apply #'lispterm.display:draw-frame display grid
                                       (rendition-frame-arguments columns rows seed)))
                              (let ((*standard-output* (make-broadcast-stream)))
                                (assert-parity cpu renderer (format nil "EMOJI ~A ~A seed ~D" name emoji seed)))
                              (incf frames)
                              (when (= 14 (mod iteration 15))
                                (dolist (display displays)
                                  (lispterm.display:change-font-size
                                   display (nth (mod (floor iteration 15) 3) '(:up :up :reset))))))))
                     (lispterm.gpu:renderer-close renderer))))))
    (assert (> coloured frames))
    (format t "EMOJI ~D generated hardware frames, ~D coloured glyphs~%" frames coloured)))
