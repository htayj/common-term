;;;; Time one frame of the real renderer: a full redraw and one changed row.
;;;; Run in a private display, from an image or after loading common-term/launcher:
;;;;   scripts/sbcl --core .build/common-term.core --non-interactive \
;;;;     --load tests/perf-frame-time.lisp --end-toplevel-options wayland gpu 50 200
;;;; Prints milliseconds for the whole of RENDER-SESSION and for its parts.
(defpackage #:lispterm.perf-frame (:use #:cl))
(in-package #:lispterm.perf-frame)

(defvar *stages* nil)

(defun milliseconds (from to)
  (/ (- to from) 1d6))

(defun stage-time (stage)
  (cdr (assoc stage *stages*)))

(defun line-text (columns seed)
  "COLUMNS printable characters that differ from line to line and frame to frame."
  (let ((text (make-string columns)))
    (dotimes (column columns text)
      (setf (char text column)
            (code-char (+ 33 (mod (+ (* seed 31) (* column 7) (floor column 3)) 94)))))))

(defun feed-text (session text)
  (lispterm.engine:feed (lispterm::session-screen session) (lispterm::utf8 text)))

(defun settle (display session seconds)
  "Take the events of SECONDS, giving the session the size the window is given."
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        while (< (get-internal-real-time) deadline)
        do (dolist (event (ltd:poll-events display :timeout .01))
             (when (typep event 'ltd:resize-event)
               (lispterm::session-resize session (ltd:resize-event-rows event)
                                         (ltd:resize-event-columns event))))))

(defun timed-frame (display session)
  "Draw the frame that is due. Return the milliseconds of the whole, of the projection,
of drawing the cells and of presenting them."
  (setf *stages* nil)
  (let ((start (lispterm.trace::monotonic-ns)))
    (lispterm::render-session session display)
    (let ((end (lispterm.trace::monotonic-ns))
          (draw-start (stage-time :draw-start)) (draw-end (stage-time :draw-end)))
      (unless (and draw-start draw-end) (error "No frame was drawn"))
      (list (milliseconds start end)
            (milliseconds (stage-time :render-start) draw-start)
            (milliseconds draw-start draw-end)
            (milliseconds draw-end (stage-time :present-return))))))

(defun report (name samples)
  (flet ((column (index)
           (let ((values (sort (mapcar (lambda (sample) (nth index sample)) samples) #'<)))
             (list (nth (floor (length values) 2) values)
                   (nth (floor (* 9 (length values)) 10) values)))))
    (format t "~A: frames ~D~%" name (length samples))
    (loop for part in '("whole frame" "projection" "draw cells" "present") for index from 0
          do (destructuring-bind (median high) (column index)
               (format t "  ~12A median ~8,3F ms   p90 ~8,3F ms~%" part median high)))))

(defun run (backend renderer rows columns &key (frames 40))
  (let* ((display (ltd:open-display :backend backend :renderer renderer
                                    :rows rows :columns columns :title "common-term frame time"))
         (session (lispterm::make-session nil rows columns))
         (full nil) (row nil))
    (unwind-protect
         (progn
           (settle display session 1)
           (let ((rows (ltd:display-rows display)) (columns (ltd:display-columns display)))
             (format t "backend ~(~A~) renderer ~(~A~) grid ~Dx~D pixels ~Dx~D~%"
                     backend (getf (ltd:display-metrics display) :renderer) columns rows
                     (ltd:display-width display) (ltd:display-height display))
             (setf lispterm.trace:*trace*
                   (lambda (stage time &rest rest)
                     (declare (ignore rest))
                     (push (cons stage time) *stages*)))
             ;; Warm the glyph caches with every character the frames use.
             (dotimes (frame 3)
               (feed-text session (format nil "~C[H" #\Escape))
               (dotimes (line rows) (feed-text session (line-text columns (+ frame line))))
               (lispterm::render-session session display)
               (settle display session .05))
             (dotimes (frame frames)
               (feed-text session (format nil "~C[H" #\Escape))
               (dotimes (line rows)
                 (feed-text session (line-text columns (+ 100 (* 53 frame) line))))
               (push (timed-frame display session) full)
               (settle display session .03))
             (dotimes (frame frames)
               (feed-text session (format nil "~C[~D;1H~A" #\Escape (1+ (floor rows 2))
                                          (line-text columns (+ 7000 frame))))
               (push (timed-frame display session) row)
               (settle display session .03))
             (lispterm.trace::retire-trace-boundary)
             (report "full redraw" full)
             (report "one changed row" row)))
      (setf lispterm.trace:*trace* nil)
      (ltd:close-display display))))

(let ((arguments (uiop:command-line-arguments)))
  (run (intern (string-upcase (or (first arguments) "wayland")) :keyword)
       (intern (string-upcase (or (second arguments) "gpu")) :keyword)
       (parse-integer (or (third arguments) "50"))
       (parse-integer (or (fourth arguments) "200"))))
