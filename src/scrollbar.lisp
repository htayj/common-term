;;;; Where the scrollbar is and how the mouse moves it. Call everything here under the
;;;; session lock.
(in-package #:lispterm)

(defun view-scrollbar (view screen)
  "The lines above those shown, those shown and all there are, or NIL without a
scrollback to scroll through."
  (let ((saved (- (lispterm.engine:top-line screen) (lispterm.engine:first-line screen)))
        (rows (lispterm.engine:rows screen)))
    (when (and (view-scrollbar-p view) (plusp saved))
      (list (- saved (view-offset view screen)) rows (+ saved rows)))))

(defun scroll-to-thumb (view screen top height)
  "Scroll to where the top of the thumb is TOP on a bar HEIGHT pixels high."
  (destructuring-bind (above shown total) (view-scrollbar view screen)
    (let* ((room (- height (nth-value 1 (ltd:scrollbar-thumb above shown total height))))
           (wanted (if (plusp room)
                       (round (* (max 0 (min top room)) (- total shown)) room)
                       0)))
      (scroll-view-and-cursor view screen (- above wanted)))))

(defun drag-scrollbar (view screen event cell-width cell-height)
  "Move the scrollbar with the left button, and return whether EVENT did. A press
beside the thumb brings its middle there first."
  (let ((bar (view-scrollbar view screen)) (y (ltd:mouse-event-y event))
        (height (* cell-height (lispterm.engine:rows screen)))
        (left (- (* cell-width (lispterm.engine:columns screen)) (ltd:scrollbar-width cell-width))))
    (case (ltd:mouse-event-action event)
      (:press
       (when (and bar (eql 1 (ltd:mouse-event-button event)) (>= (ltd:mouse-event-x event) left))
         (multiple-value-bind (top size)
             (ltd:scrollbar-thumb (first bar) (second bar) (third bar) height)
           (let ((on-thumb-p (< -1 (- y top) size)))
             (setf (view-scrollbar-grip view) (if on-thumb-p (- y top) (floor size 2)))
             (unless on-thumb-p
               (scroll-to-thumb view screen (- y (view-scrollbar-grip view)) height))))
         t))
      (:motion
       (when (view-scrollbar-grip view)
         (when bar (scroll-to-thumb view screen (- y (view-scrollbar-grip view)) height))
         t))
      (:release
       (when (and (view-scrollbar-grip view) (eql 1 (ltd:mouse-event-button event)))
         (setf (view-scrollbar-grip view) nil)
         t)))))
