(in-package #:nerimux/terminal/types)

(defun %copy-overlapping-cells (screen old-cells old-width copy-cols copy-rows)
  "Copy the top-left COPY-COLS x COPY-ROWS rectangle from OLD-CELLS (a raw
   vector with OLD-WIDTH stride) into SCREEN's freshly installed grid."
  (dotimes (y copy-rows)
    (dotimes (x copy-cols)
      (setf (screen-cell screen x y) (aref old-cells (+ (* y old-width) x))))
    (repair-wide-cells (screen-grid screen) (row-start screen y)
                       (+ (row-start screen y) (screen-width screen)))))

(defun screen-resize (screen new-width new-height)
  "Resize SCREEN to NEW-WIDTH x NEW-HEIGHT in place, preserving the
   overlapping top-left rectangle of content.  Resets the scroll region to
   the full new height and clamps the cursor into bounds.  This is what a page
   size chosen by the application does; for the window see RESIZE-SCREEN-WINDOW.

   Saved alternate cells use the same stride and are resized with the active grid.

   Callers that share the screen with a reader thread must hold SCREEN's
   lock; this function does no locking of its own."
  (when (and (= new-width  (screen-width  screen))
             (= new-height (screen-height screen)))
    (return-from screen-resize screen))
  (let* ((old-width  (screen-width  screen))
         (old-height (screen-height screen))
         (old-cells  (screen-cells  screen)))
    (when (screen-alt-cells screen)
      (let ((saved (%make-blank-cells (* new-width new-height))))
        (dotimes (y (min old-height new-height))
          (dotimes (x (min old-width new-width))
            (setf (aref saved (+ (* y new-width) x))
                  (aref (screen-alt-cells screen) (+ (* y old-width) x))))
          (repair-wide-cells saved (* y new-width) (* (1+ y) new-width)))
        (setf (screen-alt-cells screen) saved
              (screen-alt-cursor-x screen) (min (screen-alt-cursor-x screen) (1- new-width))
              (screen-alt-cursor-y screen) (min (screen-alt-cursor-y screen) (1- new-height)))))
    (setf (screen-cells  screen) (%make-blank-cells (* new-width new-height))
          (screen-width  screen) new-width
          (screen-height screen) new-height)
    (%copy-overlapping-cells screen old-cells old-width
                             (min old-width new-width) (min old-height new-height))
    ;; Keep the physical overlap, including hidden cells on doubled rows.
    ;; Row designations outside the new height have no surviving content.
    (dolist (sizes (list (screen-line-sizes screen) (screen-alt-line-sizes screen)))
      (maphash (lambda (row size)
                 (declare (ignore size))
                 (when (>= row new-height)
                   (remhash row sizes)))
               sizes))
    (reset-left-right-margins screen)
    (setf (screen-scroll-top    screen) 0
          (screen-scroll-bottom screen) (1- new-height)
          (screen-cursor-y      screen) (clamp (screen-cursor-y screen) 0 (1- new-height))
          (screen-cursor-x screen)
          (clamp (screen-cursor-x screen) 0
                 (1- (if (gethash (screen-cursor-y screen) (screen-line-sizes screen))
                         (max 1 (floor new-width 2)) new-width)))
          (screen-pending-wrap screen) nil
          (screen-dirty-p       screen) t)
    (%clear-all-line-wrapped screen)
    (setf (screen-alt-wrapped-rows screen) nil
          (screen-rows-below screen) nil)
    (note-text-blocks screen)
    (repair-text-blocks screen)
    screen))

(defun %screen-size-parameters (screen)
  "Rows, columns, and the text area's pixel height and width, which are 0 while
   the cell size is unknown."
  (list (screen-height screen)
        (screen-width screen)
        (* (screen-height screen) (screen-cell-pixel-height screen))
        (* (screen-width screen) (screen-cell-pixel-width screen))))

(defun report-screen-size (screen)
  "Queue the in-band size report of mode 2048."
  (let ((size (%screen-size-parameters screen)))
    (setf (screen-reported-size screen) size)
    (screen-enqueue-reply screen (format nil "~C[48~{;~D~}t" #\Escape size))))

(defun report-screen-size-change (screen)
  "Queue a size report when mode 2048 is set and the size differs from the one
   last reported.  The host calls this once a resize is complete, after the PTY
   has its new window size."
  (when (and (screen-resize-notifications screen)
             (not (equal (screen-reported-size screen) (%screen-size-parameters screen))))
    (report-screen-size screen)))
