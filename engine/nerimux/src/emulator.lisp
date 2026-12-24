(in-package #:nerimux/terminal/emulator)

(defun screen-process-bytes (screen bytes &key (start 0) (end (length bytes)) defer-geometry)
  "Feed BYTES[START..END). With DEFER-GEOMETRY, stop after the byte requesting
   a grid without resizing. Return the next byte index and whether we stopped."
  (let ((nerimux/terminal/actions::*defer-column-resize* defer-geometry)
        (generation (screen-geometry-generation screen))
        (left-p nil))
   ;; Whatever is signalled while the octets are read, the parser is not left in the
   ;; middle of a sequence, where it would take the next output for the rest of it.
   (unwind-protect
    (multiple-value-prog1
     (block process
    (when (and (< start end) (screen-rows-below screen))
      (setf (screen-rows-below screen) nil)
      (note-text-blocks screen)
      (repair-text-blocks screen))
    ;; What reads the octets directly trusts START and END; indices that are not in
    ;; BYTES go the way that checks each one.
    (if (and (typep bytes '(simple-array (unsigned-byte 8) (*)))
             (typep start 'fixnum) (typep end 'fixnum)
             (<= 0 start) (<= end (length bytes)))
        (flet ((parse (i)
                 (nerimux/terminal/actions:settle-run screen)
                 (setf (screen-parser screen)
                       (funcall (screen-parser screen) screen (aref bytes i)))
                 (when (and defer-geometry
                            (/= generation (screen-geometry-generation screen)))
                   (return-from process (values (1+ i) t)))))
          (declare (inline parse))
          (macrolet ((text (index)
                       ;; The general run; an octet it cannot take goes to the parser.
                       `(let ((after (nerimux/terminal/actions:write-text-run
                                      screen bytes ,index end)))
                          (declare (type fixnum after))
                          (cond ((> after ,index) (setf ,index after))
                                (t (parse ,index)
                                   (incf ,index))))))
            (nerimux/terminal/actions:forget-run screen)
            (loop with i of-type fixnum = start
                  while (< i end)
                  do (let ((byte (aref bytes i))
                           (next nil))
                       (cond ((not (and (eq (screen-parser screen)
                                            #'nerimux/terminal/parser:ground-state)
                                        (not (screen-vt52-mode screen))))
                              (parse i)
                              (incf i))
                             ((<= #x20 byte #x7E)
                              (setf i (nerimux/terminal/actions:write-ascii-stretch screen bytes i end))
                              (when (and (< i end)
                                         (let ((byte (aref bytes i)))
                                           (or (<= #x20 byte #x7E) (>= byte #x80))))
                                (text i)))
                             ((>= byte #x80)
                              (text i))
                             ((= byte #x0D)
                              (nerimux/terminal/actions:forget-run screen)
                              (nerimux/terminal/actions:cursor-cr screen)
                              (incf i))
                             ((<= #x0A byte #x0C)
                              (nerimux/terminal/actions:forget-run screen)
                              (nerimux/terminal/actions:cursor-nl screen)
                              (incf i))
                             ((and (= byte #x1B)
                                   (setf next (nerimux/terminal/csi:direct-csi screen bytes i end)))
                              (setf i next))
                             (t
                              (parse i)
                              (incf i)))))
            (nerimux/terminal/actions:settle-run screen)))
        (loop for i from start below end
              do (setf (screen-parser screen) (funcall (screen-parser screen) screen (aref bytes i)))
              when (and defer-geometry (/= generation (screen-geometry-generation screen)))
                do (return-from process (values (1+ i) t))))
      (values end nil))
     (setf left-p t))
    (unless left-p
      (nerimux/terminal/actions:forget-run screen)
      (setf (screen-parser screen) #'nerimux/terminal/parser:ground-state)))))
