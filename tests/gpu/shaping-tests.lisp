;;;; Shaped cells, drawn by both renderers and compared on hardware.
(in-package #:lispterm.gpu.tests)

(defun shaping-grid (columns rows seed)
  "Generated rows of ligatures, marks and joined scripts, some on lines of double size."
  (let ((state (sb-ext:seed-random-state seed)) (grid (make-array (list rows columns))))
    (dotimes (row rows grid)
      (let ((size (nth (random 8 state) '(:single :single :single :single :single
                                          :double-width :double-height-top :double-height-bottom))))
        (loop for cell in (lispterm.display::generated-shaping-row
                           state columns :plain (zerop (random 3 state)))
              for column from 0
              do (setf (lispterm.display::cell-line-size cell) size
                       (aref grid row column) cell))))))

(defun shaped-cells (display)
  (let ((grid (lispterm.display::display-grid display)))
    (loop for index below (array-total-size grid) for cell = (row-major-aref grid index)
          count (and cell (lispterm.display::cell-shape cell)))))

(defun check-shaping (context)
  "Ligatures, marks placed by the font and joined letters in generated grids, with the
cursor moved over them between frames, and caches too small for a screen."
  (let ((frames 0) (shaped 0))
    (loop for (name size limit . arguments)
            in `(("common-term/CommonTermShape.ttf" 16 nil)
                 ("truetype/FiraCode-Regular.ttf" 15 nil
                  :fallbacks ,(mapcar #'test-font-file '("truetype/DejaVuSansMono.ttf"
                                                         "truetype/Lohit-Devanagari.ttf")))
                 ("truetype/FiraCode-Regular.ttf" 21 nil
                  :bold ,(test-font-file "truetype/FiraCode-Bold.ttf") :ligatures :always)
                 ("truetype/DejaVuSansMono.ttf" 14 6
                  :fallbacks ,(list (test-font-file "truetype/Lohit-Devanagari.ttf")))
                 ("terminus/ter-u16n.otb" 16 nil
                  :fallbacks ,(mapcar #'test-font-file '("truetype/FiraCode-Regular.ttf"
                                                         "truetype/Lohit-Devanagari.ttf")))
                 ("truetype/FiraCode-Regular.ttf" 13 nil :ligatures :never :features ("ss02" "-calt")))
          for index from 0
          do (let ((lispterm.display::*shaped-runs-kept*
                     (or limit lispterm.display::*shaped-runs-kept*))
                   (lispterm.display::*shaped-groups-kept*
                     (or limit lispterm.display::*shaped-groups-kept*))
                   (columns 14) (rows 4))
               (flet ((open-font ()
                        (apply #'lispterm.display::load-font (test-font-file name) size arguments)))
                 (let* ((font (open-font)) (cw (lispterm.display::font-width font))
                        (ch (lispterm.display::font-height font))
                        (width (+ 3 (* cw columns))) (height (* ch rows))
                        (cpu (parity-display width height font))
                        (renderer (lispterm.gpu:make-renderer :context context :width width :height height
                                                              :cell-width cw :cell-height ch)))
                   (unwind-protect
                        (let* ((gpu (parity-gpu-display cpu renderer)) (displays (list cpu gpu)))
                          (setf (lispterm.display::display-font gpu) (open-font))
                          (dotimes (iteration 60)
                            (let* ((seed (+ iteration (* 1000 index)))
                                   (state (sb-ext:seed-random-state (+ 31 seed)))
                                   (grid (shaping-grid columns rows seed))
                                   (label (format nil "SHAPING ~A ~D seed ~D" name size seed)))
                              (dolist (display displays)
                                (apply #'lispterm.display:draw-frame display grid
                                       (rendition-frame-arguments columns rows seed)))
                              (let ((*standard-output* (make-broadcast-stream)))
                                (assert-parity cpu renderer label)
                                (incf frames)
                                (incf shaped (shaped-cells cpu))
                                (assert (= (shaped-cells cpu) (shaped-cells gpu)))
                                (dotimes (move 3)
                                  (let ((row (random rows state)) (column (random columns state))
                                        (shape (nth (random 3 state) '(:block :underline :bar))))
                                    (dolist (display displays)
                                      (lispterm.display:set-cursor display row column :shape shape)))
                                  (assert-parity cpu renderer (format nil "~A move ~D" label move))
                                  (incf frames))))))
                     (lispterm.gpu:renderer-close renderer))))))
    (assert (> shaped frames))
    (format t "SHAPING ~D generated hardware frames, ~D shaped cells~%" frames shaped)))
