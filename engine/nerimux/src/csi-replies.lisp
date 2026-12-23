(in-package #:nerimux/terminal/csi)

(declaim (inline %enqueue-reply))

(defun %enqueue-reply (screen reply)
  "Push REPLY string onto SCREEN's response queue."
  (screen-enqueue-reply screen reply))

(defun enqueue-terminal-parameters-reply (screen request)
  "DECREPTPARM for a validated DECREQTPARM 0/1 request.
   Virtual serial profile: no parity, 8 bits, 9600 baud transmit/receive,
   clock multiplier 16, no STP flags. No unsolicited SET-UP reports are emitted.
   VT100 User Guide chapter 3, DECREQTPARM: speed code 112 is 9600 baud.
   https://vt100.net/docs/vt100-ug/chapter3.html#DECREQTPARM"
  (%enqueue-reply screen
                  (format nil "~C[~D;1;1;112;112;1;0x" #\Escape (+ request 2))))

(define-fixed-reply-enqueuers
 (enqueue-dsr-reply (format nil "~C[0n" #\Escape)
                    "Push Device Status Report OK (ESC[0n) onto SCREEN's response queue.")
 (enqueue-xtversion-reply
  (format nil
          "~CP>|nerimux ~A~C\\"
          #\Escape
          (lispterm.engine.compat:version-string)
          #\Escape)
  "Push XTVERSION reply (DCS>|nerimux VERSION ST) onto SCREEN's response queue."))

(defun primary-device-attributes (profile)
  "The DA1 parameters for PROFILE.  Every terminal-id answers 1;2, a VT100 with
   the advanced video option."
  (declare (ignore profile))
  '(1 2))

(defun secondary-device-attributes (profile)
  "The DA2 parameters for PROFILE: Pp=0 identifies a VT100-class terminal with
   selected DEC/xterm extensions, Pv=10 is the firmware version and Pc=0 the
   ROM cartridge number."
  (declare (ignore profile))
  '(0 10 0))

(defun tertiary-unit-id (profile)
  "The DA3 unit identifier for PROFILE, eight hexadecimal digits."
  (declare (ignore profile))
  "00000000")

(defun enqueue-da1-reply (screen)
  "Push Primary Device Attributes (ESC [ ? Ps ; ... c) onto SCREEN's response queue."
  (%enqueue-reply screen
                  (format nil "~C[?~{~D~^;~}c" #\Escape
                          (primary-device-attributes (screen-profile screen)))))

(defun enqueue-da2-reply (screen)
  "Push Secondary Device Attributes (ESC [ > Pp ; Pv ; Pc c) onto SCREEN's response queue."
  (%enqueue-reply screen
                  (format nil "~C[>~{~D~^;~}c" #\Escape
                          (secondary-device-attributes (screen-profile screen)))))

(defun enqueue-da3-reply (screen)
  "Push Tertiary Device Attributes (DCS ! | unit-id ST) onto SCREEN's response queue."
  (%enqueue-reply screen
                  (format nil "~CP!|~A~C\\" #\Escape
                          (tertiary-unit-id (screen-profile screen)) #\Escape)))

(defun enqueue-cpr-reply (screen)
  "Push a Cursor Position Report (ESC [ row ; col R, 1-based) onto SCREEN's
   response queue.  In DECOM origin mode (?6) the row is relative to the scroll
   region top margin (row 1 = top margin) and the column to the left margin;
   otherwise both are absolute."
  (%enqueue-reply screen
                  (format nil
                          "~C[~D;~DR"
                          #\Escape
                          (if (screen-origin-mode screen)
                              (1+
                               (- (screen-cursor-y screen)
                                  (screen-scroll-top screen)))
                              (1+ (screen-cursor-y screen)))
                          (1+ (- (screen-cursor-x screen) (origin-column screen))))))

(defun enqueue-displayed-extent-reply (screen)
  "DECRPDE, CSI lines ; columns ; 1 ; 1 ; 1 \" w: the whole of page 1 is shown."
  (when (sequence-honoured-p screen :decrqde)
    (%enqueue-reply screen
                    (format nil "~C[~D;~D;1;1;1\"w" #\Escape
                            (screen-height screen) (screen-width screen)))))

(defun %decrqm-flag-code (x)
  "Encode a flag for a DECRQM reply: T → 1 (set, wire code), NIL → 2 (reset).
   The wire protocol uses 1/2, not 0/1, to distinguish 'set' from 'not recognised' (0)."
  (if x
      1
      2))

(defun %decrqm-mode-state (screen mode)
  "DECRQM reply value for DEC private MODE, from the mode registry: 0 not
   recognised, 1 set, 2 reset, 3 permanently set, 4 permanently reset."
  (mode-report-code screen :dec mode))

(defun enqueue-decrqm-reply (screen mode)
  "Push the DECRQM report (ESC [ ? MODE ; Pm $ y) onto SCREEN's response queue,
   where Pm is %decrqm-mode-state for MODE."
  (%enqueue-reply screen
                  (format nil
                          "~C[?~D;~D$y"
                          #\Escape
                          mode
                          (%decrqm-mode-state screen mode))))

(defun %decrqm-ansi-mode-state (screen mode)
  "DECRQM reply value for an ANSI (non-private) MODE, from the mode registry:
   0 not recognised, 1 set, 2 reset, 3 permanently set, 4 permanently reset."
  (mode-report-code screen :ansi mode))

(defun enqueue-decrqm-ansi-reply (screen mode)
  "Push the ANSI-mode DECRQM report (ESC [ MODE ; Pm $ y, NO ? marker) onto the
   response queue, where Pm is %decrqm-ansi-mode-state for MODE."
  (%enqueue-reply screen
                  (format nil
                          "~C[~D;~D$y"
                          #\Escape
                          mode
                          (%decrqm-ansi-mode-state screen mode))))

(defun enqueue-checksum-reply (screen id page rectangle)
  "Answer DECRQCRA with DECCKSR, ESC P ID ! ~ four hexadecimal digits ST, unless
   the profile refuses the request."
  (let ((checksum (area-checksum screen page rectangle)))
    (when checksum
      (%enqueue-reply screen (format nil "~CP~D!~~~4,'0X~C\\" #\Escape id checksum #\Escape)))))

(defun %title-report (screen letter title)
  "OSC LETTER TITLE ST, with the title in hexadecimal while XTSMTITLE 1 is set."
  (format nil "~C]~A~A~C\\" #\Escape letter
          (if (screen-title-hex-reports screen)
              (format nil "~(~{~2,'0X~}~)"
                      (coerce (lispterm.engine.compat:string-to-octets title :encoding :utf-8)
                              'list))
              title)
          #\Escape))

(defun %pixel-size-report (screen code rows columns)
  "The pixel size of ROWS by COLUMNS cells, or NIL while the cell size is unknown."
  (let ((width (screen-cell-pixel-width screen))
        (height (screen-cell-pixel-height screen)))
    (when (and (plusp width) (plusp height))
      (format nil "~C[~D;~D;~Dt" #\Escape code (* rows height) (* columns width)))))

(defun %window-report (screen op)
  "What XTWINOPS OP reports, or NIL when it reports nothing or the engine does not
   know the answer: a wrong one would mislead callers more than none."
  (let ((rows (screen-height screen)) (columns (screen-width screen)))
    (case op
      (11 (case (screen-window-state screen)
            (:open (format nil "~C[1t" #\Escape))
            (:iconified (format nil "~C[2t" #\Escape))))
      (14 (%pixel-size-report screen 4 rows columns))
      (16 (%pixel-size-report screen 6 1 1))
      (#.+xtwinops-text-area-query+
       (format nil "~C[~D;~D;~Dt" #\Escape +xtwinops-text-area-reply+ rows columns))
      (#.+xtwinops-screen-query+
       (format nil "~C[~D;~D;~Dt" #\Escape +xtwinops-screen-reply+ rows columns))
      (20 (%title-report screen "L" (screen-icon-label screen)))
      (21 (%title-report screen "l" (screen-title screen))))))

(defun enqueue-xtwinops-reply (screen op)
  "Push the report XTWINOPS OP asks for, if the profile allows it, onto SCREEN's
   response queue."
  (let ((report (and (window-op-allowed-p screen op) (%window-report screen op))))
    (when report
      (%enqueue-reply screen report))))

(defun execute-window-op (screen op argument)
  "XTWINOPS (CSI OP ; ARGUMENT t).  Reports and the title stack are honoured;
   moving, resizing and iconifying the window are ignored."
  (case op
    ((22 23)
     (when (window-op-allowed-p screen op)
       (if (= op 22)
           (push-title-stack screen argument)
           (pop-title-stack screen argument))))
    ;; 14 ; 2 asks for the whole window, which the engine does not know.
    (14 (when (/= argument 2) (enqueue-xtwinops-reply screen op)))
    (t (enqueue-xtwinops-reply screen op))))
