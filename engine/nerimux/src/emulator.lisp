(in-package #:nerimux/terminal/emulator)

(defun screen-process-bytes (screen bytes &key (start 0) (end (length bytes)) defer-geometry)
  "Feed BYTES[START..END). With DEFER-GEOMETRY, stop after the byte requesting
   a grid without resizing. Return the next byte index and whether we stopped."
  (let ((nerimux/terminal/actions::*defer-column-resize* defer-geometry)
        (generation (screen-geometry-generation screen)))
    (when (and (< start end) (screen-rows-below screen))
      (setf (screen-rows-below screen) nil)
      (note-text-blocks screen)
      (repair-text-blocks screen))
    (if (typep bytes '(simple-array (unsigned-byte 8) (*)))
        (loop with i of-type fixnum = start
              while (< i end)
              do (let ((byte (aref bytes i))
                       (next nil))
                   (cond ((not (and (eq (screen-parser screen)
                                        #'nerimux/terminal/parser:ground-state)
                                    (not (screen-vt52-mode screen))))
                          (setf (screen-parser screen)
                                (funcall (screen-parser screen) screen byte))
                          (incf i)
                          (when (and defer-geometry
                                     (/= generation (screen-geometry-generation screen)))
                            (return-from screen-process-bytes (values i t))))
                         ((<= #x20 byte #x7E)
                          (setf i (nerimux/terminal/actions:write-ascii-run screen bytes i end)))
                         ((and (= byte #x1B)
                               (setf next (nerimux/terminal/csi:direct-csi screen bytes i end)))
                          (setf i next))
                         (t
                          (setf (screen-parser screen)
                                (funcall (screen-parser screen) screen byte))
                          (incf i)
                          (when (and defer-geometry
                                     (/= generation (screen-geometry-generation screen)))
                            (return-from screen-process-bytes (values i t)))))))
        (loop for i from start below end
              do (setf (screen-parser screen) (funcall (screen-parser screen) screen (aref bytes i)))
              when (and defer-geometry (/= generation (screen-geometry-generation screen)))
                do (return-from screen-process-bytes (values (1+ i) t)))))
  (values end nil))
