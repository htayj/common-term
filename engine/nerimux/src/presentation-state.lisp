(in-package #:nerimux/terminal/actions)

;;; DECRQPSR asks for the cursor state (DECCIR) or the tab stops (DECTABSR) as a
;;; string, and DECRSPS sends such a string back to restore them.

(defconstant +encoded-flags-base+ #x40
  "The bits always set in a DECCIR character that carries flags.")

(defun %encode-flags (&rest flags)
  "The DECCIR character for FLAGS, generalized booleans from bit 0 upwards."
  (code-char (loop with code = +encoded-flags-base+
                   for flag in flags
                   for bit from 0
                   when flag do (setf code (logior code (ash 1 bit)))
                   finally (return code))))

(defun %decode-flags (field count)
  "The COUNT flags FIELD encodes, as an integer, or NIL when it is not one
   character with only those bits set."
  (when (= (length field) 1)
    (let ((bits (- (char-code (char field 0)) +encoded-flags-base+)))
      (when (<= 0 bits (1- (ash 1 count))) bits))))

(defun charset-designator (charset)
  "The intermediate and final characters that designate CHARSET with SCS."
  (cond ((soft-charset-p charset) (soft-charset-designator charset))
        ((eq charset :dec-graphics) "0")
        ((eq charset :norwegian-danish-vt320) (national-charset-designator :norwegian-danish))
        ((national-charset-designator charset))
        (t "B")))

(defun %charset-96-p (charset)
  (and (soft-charset-p charset) (= 96 (soft-charset-size charset))))

(defparameter *charset-slots* '(:g0 :g1 :g2 :g3))

(defun %rendition-flags (screen)
  (let ((attrs (screen-cur-attrs screen)))
    (%encode-flags (logtest +attr-bold+ attrs)
                   (or (logtest +attr-underline+ attrs)
                       (logtest +attr2-double-underline+ (screen-cur-attrs2 screen)))
                   (logtest +attr-blink+ attrs)
                   (logtest +attr-reverse+ attrs))))

(defun cursor-information (screen)
  "The DECCIR data string.  The position is that on the page, whatever the origin
   mode, as DECSC saves it.  GR always holds G2: nothing can invoke another set."
  (let ((charsets (loop for g in *charset-slots* collect (screen-invoked-charset screen g))))
    (format nil "~D;~D;1;~C;~C;~C;~D;2;~C;~{~A~}"
            (1+ (screen-cursor-y screen))
            (1+ (screen-cursor-x screen))
            (%rendition-flags screen)
            (%encode-flags (screen-protected-p screen))
            (%encode-flags (screen-origin-mode screen)
                           (eq (screen-single-shift screen) :g2)
                           (eq (screen-single-shift screen) :g3)
                           (screen-pending-wrap screen))
            (position (screen-active-g screen) *charset-slots*)
            (apply #'%encode-flags (mapcar #'%charset-96-p charsets))
            (mapcar #'charset-designator charsets))))

(defun tab-stop-information (screen)
  "The DECTABSR data string: the 1-based columns of the tab stops."
  (format nil "~{~D~^/~}"
          (loop for column in (%materialize-tab-stops screen)
                when (< column (screen-width screen)) collect (1+ column))))

(defun enqueue-presentation-state-reply (screen request)
  "DECRQPSR, CSI Ps $ w."
  (let ((data (case request
                (1 (cursor-information screen))
                (2 (tab-stop-information screen)))))
    (when data
      (screen-enqueue-reply screen (format nil "~CP~D$u~A~C\\" #\Escape request data #\Escape)))))

(defun %split-fields (string separator limit)
  "Split STRING at SEPARATOR into at most LIMIT fields, the last keeping the rest."
  (loop with start = 0
        for count from 1
        for end = (and (or (null limit) (< count limit))
                       (position separator string :start start))
        collect (subseq string start end)
        while end
        do (setf start (1+ end))))

(defun %number-within (field low high)
  (let ((number (and (plusp (length field)) (every #'digit-char-p field)
                     (parse-integer field))))
    (and number (<= low number high) number)))

(defun %restore-rendition (screen bits)
  (setf (screen-cur-attrs screen)
        (logior (logandc2 (screen-cur-attrs screen)
                          (logior +attr-bold+ +attr-underline+ +attr-blink+ +attr-reverse+))
                (if (logbitp 0 bits) +attr-bold+ 0)
                (if (logbitp 1 bits) +attr-underline+ 0)
                (if (logbitp 2 bits) +attr-blink+ 0)
                (if (logbitp 3 bits) +attr-reverse+ 0))
        (screen-cur-attrs2 screen)
        (logandc2 (screen-cur-attrs2 screen) +attr2-double-underline+)))

(defun %restore-cursor-flags (screen bits)
  (setf (screen-origin-mode screen) (logbitp 0 bits)
        (screen-single-shift screen) (cond ((logbitp 2 bits) :g3)
                                           ((logbitp 1 bits) :g2))
        (screen-pending-wrap screen) (logbitp 3 bits)))

(defun %restore-charsets (screen sizes designators)
  "Designate G0 to G3 from the run of SCS DESIGNATORS, bit N of SIZES telling
   whether set N has 96 characters."
  (loop with start = 0
        for g in *charset-slots*
        for bit from 0
        for final = (position-if (lambda (ch) (char<= #\0 ch #\~)) designators :start start)
        while final
        do (select-charset screen g (subseq designators start (1+ final))
                           (if (logbitp bit sizes) 96 94))
           (setf start (1+ final))))

(defun restore-cursor-information (screen data)
  "DECRSPS 1.  DATA is a DECCIR data string.  The first invalid field ends the
   restoration, leaving in force what came before it."
  (destructuring-bind (&optional row column page rendition protection flags gl gr sizes
                         (designators ""))
      (%split-fields data #\; 10)
    (let (value invoked)
      (and (setf value (%number-within row 1 (screen-height screen)))
           (progn (set-cursor screen (screen-cursor-x screen) (1- value)) t)
           (setf value (%number-within column 1 (screen-width screen)))
           (progn (set-cursor screen (1- value) (screen-cursor-y screen)) t)
           (%number-within page 1 1)
           (setf value (%decode-flags rendition 4))
           (progn (%restore-rendition screen value) t)
           (setf value (%decode-flags protection 1))
           (progn (decsca screen value) t)
           (setf value (%decode-flags flags 4))
           (progn (%restore-cursor-flags screen value) t)
           (setf invoked (%number-within gl 0 3))
           (progn (invoke-charset screen (nth invoked *charset-slots*)) t)
           (%number-within gr 0 3)
           (setf value (%decode-flags sizes 4))
           (%restore-charsets screen value designators)))
    (setf (screen-dirty-p screen) t)))

(defun restore-tab-stop-information (screen data)
  "DECRSPS 2.  The tab stops become the columns listed in DATA, a DECTABSR data
   string, up to the first field that is not a number.  Columns off the page are
   left out."
  (setf (screen-tab-stops screen)
        (sort (remove-duplicates
               (loop for field in (%split-fields data #\/ nil)
                     while (and (plusp (length field)) (every #'digit-char-p field))
                     when (%number-within field 1 (screen-width screen))
                       collect (1- (parse-integer field))))
              #'<)))

(defun restore-presentation-state (screen format data)
  "DECRSPS, DCS Ps $ t data ST."
  (case format
    (1 (restore-cursor-information screen data))
    (2 (restore-tab-stop-information screen data))))

(defparameter *supplemental-sets* '((:dec-supplemental 0 "%5") (:latin-1 1 "A"))
  "The sets DECAUPSS may assign, as (NAME SIZE-PARAMETER DESIGNATOR).")

(defun assign-supplemental-set (screen size designator)
  "DECAUPSS, DCS Ps ! u designator ST.  Any other set is ignored."
  (loop for (name set-size set-designator) in *supplemental-sets*
        when (and (eql size set-size) (string= designator set-designator))
          do (setf (screen-supplemental-set screen) name)))

(defun enqueue-supplemental-set-reply (screen)
  "Answer DECRQUPSS with the DECAUPSS that would assign the set in force."
  (destructuring-bind (size designator)
      (rest (assoc (screen-supplemental-set screen) *supplemental-sets*))
    (screen-enqueue-reply screen (format nil "~CP~D!u~A~C\\" #\Escape size designator #\Escape))))
