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
   region top margin (row 1 = top margin); otherwise it is absolute."
  (%enqueue-reply screen
                  (format nil
                          "~C[~D;~DR"
                          #\Escape
                          (if (screen-origin-mode screen)
                              (1+
                               (- (screen-cursor-y screen)
                                  (screen-scroll-top screen)))
                              (1+ (screen-cursor-y screen)))
                          (1+ (screen-cursor-x screen)))))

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

(defun enqueue-xtwinops-reply (screen op)
  "Push the XTWINOPS size REPORT for operation OP onto SCREEN's response queue:
     +xtwinops-text-area-query+ (18) → ESC [ 8 ; rows ; cols t
     +xtwinops-screen-query+    (19) → ESC [ 9 ; rows ; cols t
   Only ops 18/19 (grid-size queries) produce a reply; other XTWINOPS operations
   (resize/move/iconify) are silently ignored, a multiplexer cannot resize the
   outer window and a wrong pixel size would mislead callers more than no reply."
  (let ((code
         (case op
           (#.+xtwinops-text-area-query+ +xtwinops-text-area-reply+)
           (#.+xtwinops-screen-query+ +xtwinops-screen-reply+))))
    (when (and code (window-op-allowed-p screen op))
      (%enqueue-reply screen
                      (format nil
                              "~C[~D;~D;~Dt"
                              #\Escape
                              code
                              (screen-height screen)
                              (screen-width screen))))))
