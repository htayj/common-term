(in-package #:nerimux/terminal/actions)

(defun %update-area (screen rectangle update &key stream-p)
  "Replace each cell of RECTANGLE, four 1-based DEC parameters, by what UPDATE
   returns for it.  With STREAM-P the area is instead the run of text from the
   first corner to the second.  A wide character partly inside is wholly updated."
  (multiple-value-bind (top left bottom right) (apply #'%rect-bounds screen rectangle)
    (loop with last-column = (1- (screen-width screen))
          for row from top to bottom
          for first = (if (and stream-p (/= row top)) 0 left)
          for last = (if (and stream-p (/= row bottom)) last-column right)
          do (when (and (plusp first) (wide-tail-p (screen-cell screen first row)))
               (decf first))
             (when (and (< last last-column) (= 2 (cell-width (screen-cell screen last row))))
               (incf last))
             (loop for column from first to last
                   do (setf (screen-cell screen column row)
                            (funcall update (screen-cell screen column row)))))
    (when (<= top bottom)
      (repair-text-blocks screen)
      (setf (screen-dirty-p screen) t))))

(defun decsera (screen top left bottom right)
  "DECSERA, CSI Pt;Pl;Pb;Pr $ {: replace the characters DECSCA does not protect by
   spaces, keeping their rendition."
  (%update-area screen (list top left bottom right)
                (lambda (cell)
                  (if (logtest +mark-protected+ (cell-marks cell))
                      cell
                      (%wiped-cell cell)))))

(defun decsace (screen parameter)
  "DECSACE, CSI Ps * x: 0 and 1 make DECCARA and DECRARA affect a stream of
   characters, 2 a rectangle."
  (when (<= 0 parameter 2)
    (setf (screen-attribute-extent screen) parameter)))

(defun %attribute-bits (code)
  "The attributes the DECCARA or DECRARA parameter CODE names, however it is used."
  (case code
    (0 (logior +attr-bold+ +attr-underline+ +attr-blink+ +attr-reverse+))
    ((1 22) +attr-bold+)
    ((4 24) +attr-underline+)
    ((5 25) +attr-blink+)
    ((7 27) +attr-reverse+)
    ((8 28) +attr-conceal+)
    (t 0)))

(defun %change-attributes (cell code)
  (setf (cell-attrs cell)
        (if (<= 1 code 8)
            (logior (cell-attrs cell) (%attribute-bits code))
            (logandc2 (cell-attrs cell) (%attribute-bits code)))))

(defun %reverse-attributes (cell code)
  (when (<= 0 code 8)
    (setf (cell-attrs cell) (logxor (cell-attrs cell) (%attribute-bits code)))))

(defun %make-underline-single (cell)
  (when (logtest +attr2-double-underline+ (cell-attrs2 cell))
    (setf (cell-attrs cell) (logior (cell-attrs cell) +attr-underline+)
          (cell-attrs2 cell) (logandc2 (cell-attrs2 cell) +attr2-double-underline+))))

(defun %update-area-attributes (screen rectangle codes operation)
  "Apply OPERATION to the cells of the area for each of CODES in turn.  Stream
   extent skips unoccupied positions and rectangle extent makes them spaces."
  (let ((stream-p (/= 2 (screen-attribute-extent screen)))
        (codes (or codes '(0))))
    (%update-area
     screen rectangle
     (lambda (cell)
       (if (and stream-p (not (logtest +mark-occupied+ (cell-marks cell))))
           cell
           (let ((changed (copy-cell cell)))
             (setf (cell-marks changed) (logior +mark-occupied+ (cell-marks cell)))
             (dolist (code codes changed)
               (when (logtest +attr-underline+ (%attribute-bits code))
                 (%make-underline-single changed))
               (funcall operation changed code)))))
     :stream-p stream-p)))

(defun deccara (screen rectangle codes)
  "DECCARA, CSI Pt;Pl;Pb;Pr;Ps... $ r: change the attributes of an area."
  (%update-area-attributes screen rectangle codes #'%change-attributes))

(defun decrara (screen rectangle codes)
  "DECRARA, CSI Pt;Pl;Pb;Pr;Ps... $ t: reverse the attributes of an area."
  (%update-area-attributes screen rectangle codes #'%reverse-attributes))

(defun area-common-rendition (screen rectangle)
  "The foreground, background and attributes that every cell of RECTANGLE, four
   1-based DEC parameters, shares.  A colour they do not share is the default."
  (multiple-value-bind (top left bottom right) (apply #'%rect-bounds screen rectangle)
    (if (> top bottom)
        (values +default-color+ +default-color+ 0 0)
        (loop with first = (screen-cell screen left top)
              with fg = (cell-fg first) and bg = (cell-bg first)
              with attrs = (cell-attrs first) and attrs2 = (cell-attrs2 first)
              for row from top to bottom
              do (loop for column from left to right
                       for cell = (screen-cell screen column row)
                       do (unless (= fg (cell-fg cell)) (setf fg +default-color+))
                          (unless (= bg (cell-bg cell)) (setf bg +default-color+))
                          (setf attrs (logand attrs (cell-attrs cell))
                                attrs2 (logand attrs2 (cell-attrs2 cell))))
              finally (return (values fg bg attrs attrs2))))))

(defconstant +checksum-positive+ #b000001 "Do not negate the result.")
(defconstant +checksum-no-attributes+ #b000010 "Do not add the video attributes.")
(defconstant +checksum-all-blanks+ #b000100 "Count every unoccupied position as a space.")
(defconstant +checksum-drawn+ #b001000
  "Count an unoccupied position as a space when it comes first or has a background.")
(defconstant +checksum-characters+ #b010000
  "Add whole Unicode characters, combining ones too, in place of 8-bit DEC codes.")

(defun xtchecksum (screen extension)
  "XTCHECKSUM, CSI Ps # y: select the checksum recipe by the bits of EXTENSION."
  (when (profile-allow-checksum-report (screen-profile screen))
    (setf (screen-checksum-extension screen) (ldb (byte 6 0) extension))))

(defun %dec-character-code (ch)
  "The 8-bit code of CH in a DEC character set, or that of ESC when it has none."
  (if (<= (char-code ch) #xFF)
      (char-code ch)
      (or (%dec-graphics-code ch) #x1B)))

(defun %attribute-checksum (cell)
  (let ((attrs (cell-attrs cell)))
    (+ (if (logtest (logior +mark-protected+ +mark-guarded+) (cell-marks cell)) #x04 0)
       (if (logtest +attr-conceal+ attrs) #x08 0)
       (if (or (logtest +attr-underline+ attrs)
               (logtest +attr2-double-underline+ (cell-attrs2 cell)))
           #x10
           0)
       (if (logtest +attr-reverse+ attrs) #x20 0)
       (if (logtest +attr-blink+ attrs) #x40 0)
       (if (logtest +attr-bold+ attrs) #x80 0))))

(defun %cell-checksum (cell extension)
  (+ (if (logtest +checksum-characters+ extension)
         (reduce #'+ (cell-combining cell) :key #'char-code
                                           :initial-value (char-code (cell-char cell)))
         (%dec-character-code (cell-char cell)))
     (if (logtest +checksum-no-attributes+ extension) 0 (%attribute-checksum cell))))

(defun %counted-in-checksum-p (cell extension first-p)
  (cond ((= 0 (cell-width cell)) nil)
        ((logtest +mark-occupied+ (cell-marks cell)) t)
        ((logtest +checksum-all-blanks+ extension) t)
        ((logtest +checksum-drawn+ extension)
         (or first-p (/= +default-color+ (cell-bg cell))))))

(defun area-checksum (screen page rectangle)
  "The 16-bit DECRQCRA checksum of RECTANGLE, four 1-based DEC parameters, or NIL
   when the profile leaves the request unanswered."
  (let* ((profile (screen-profile screen))
         (extension (screen-checksum-extension screen))
         (dec-p (eq (profile-checksum-request profile) :dec))
         (total 0))
    (multiple-value-bind (top left bottom right)
        (if (and dec-p (zerop page))
            (values 0 0 (1- (screen-height screen)) (1- (screen-width screen)))
            (apply #'%rect-bounds screen rectangle))
      (when (and (profile-allow-checksum-report profile)
                 (or (<= top bottom) (not dec-p)))
        (loop for row from top to bottom
              do (loop for column from left to right
                       for cell = (screen-cell screen column row)
                       when (%counted-in-checksum-p cell extension
                                                    (and (= row top) (= column left)))
                         do (incf total (%cell-checksum cell extension))))
        (ldb (byte 16 0) (if (logtest +checksum-positive+ extension) total (- total)))))))
