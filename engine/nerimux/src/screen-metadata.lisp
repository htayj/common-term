(in-package #:nerimux/terminal/types)

(defparameter +xterm-base16+
  #(#x000000 #x800000
             #x008000
             #x808000
             #x000080
             #x800080
             #x008080
             #xC0C0C0
             #x808080
             #xFF0000
             #x00FF00
             #xFFFF00
             #x0000FF
             #xFF00FF
             #x00FFFF
             #xFFFFFF))

(defun %xterm-palette-rgb (index)
  "Return the RGB colour for xterm palette INDEX as 0xRRGGBB, or NIL."
  (cond
    ((and (<= 0 index) (< index 16)) (aref +xterm-base16+ index))
    ((and (<= 16 index) (< index 232))
     (let* ((i (- index 16))
            (r (floor i 36))
            (g (floor (mod i 36) 6))
            (b (mod i 6))
            (levels #(0 95 135 175 215 255)))
       (logior (ash (aref levels r) 16) (ash (aref levels g) 8) (aref levels b))))
    ((and (<= 232 index) (<= index 255))
     (let ((gray (+ 8 (* (- index 232) 10))))
       (logior (ash gray 16) (ash gray 8) gray)))
    (t nil)))


(defun make-wrap-flags (rows)
  (make-array rows :element-type 'bit :initial-element 0))

(defun wrap-flags-table (flags)
  "The rows FLAGS marks as the keys of a new table, or NIL when FLAGS is."
  (when flags
    (let ((table (make-hash-table :test #'eql)))
      (dotimes (row (length flags) table)
        (when (plusp (sbit flags row))
          (setf (gethash row table) t))))))

(defun screen-wrapped-rows (screen)
  "A new table with the rows that wrap as its keys, or NIL when no line has wrapped
   since the screen was made or changed."
  (wrap-flags-table (screen-wrap-flags screen)))

(defun screen-alt-wrapped-rows (screen)
  (wrap-flags-table (screen-alt-wrap-flags screen)))

(defun %mark-line-wrapped (screen row)
  "Mark that ROW's line wraps (continues onto ROW+1), set when an autowrap
   actually carries content to the next row."
  (declare (type (and fixnum unsigned-byte) row))
  (let ((flags (screen-wrap-flags screen)))
    (when (or (null flags) (>= row (length flags)))
      (let ((grown (make-wrap-flags (max (1+ row) (screen-height screen)))))
        (when flags (replace grown flags))
        (setf flags grown
              (screen-wrap-flags screen) grown)))
    (setf (sbit flags row) 1)))

(declaim (inline %line-wrapped-p))

(defun %line-wrapped-p (screen row)
  "T when ROW's line wraps onto ROW+1 (capture-pane -J join boundary)."
  (let ((flags (screen-wrap-flags screen)))
    (and flags (< -1 row (length flags)) (plusp (sbit flags row)))))

(defun %clear-line-wrapped (screen row)
  "Clear ROW's wrap flag, its content no longer continues (repositioned/erased)."
  (let ((flags (screen-wrap-flags screen)))
    (when (and flags (< -1 row (length flags)))
      (setf (sbit flags row) 0))))

(defun %clear-all-line-wrapped (screen)
  "Drop all wrap flags, a coarse reset for RIS, DECALN and a resize that cuts lines."
  (let ((flags (screen-wrap-flags screen)))
    (when flags
      (fill flags 0))))

(defun %end-line-above (screen row)
  "The line above ROW no longer continues on it.  Above the primary grid that is
   the newest line of the scrollback."
  (declare (type screen screen) (type fixnum row))
  (cond ((plusp row) (%clear-line-wrapped screen (1- row)))
        ((null (screen-alt-cells screen))
         (setf (history-wrapped-p (screen-history screen) 0) nil))))

(defun %shift-line-wrapped (screen top bottom count)
  "Move the wrap flags of the rows TOP to BOTTOM up by COUNT rows, or down by a
   negative COUNT.  The row left last by a move down has lost what it wrapped onto."
  (let ((flags (loop for row from top to bottom collect (%line-wrapped-p screen row))))
    (loop for row from top to bottom do (%clear-line-wrapped screen row))
    (loop for flag in flags
          for row from (- top count)
          when (and flag (<= top row) (if (plusp count) (<= row bottom) (< row bottom)))
            do (%mark-line-wrapped screen row))))

(declaim (inline %shift-line-wrapped-up))

(defun %shift-line-wrapped-up (screen top bottom)
  "Shift wrap flags to track a scroll-up of region [TOP,BOTTOM]: a flag at row Y in
   (TOP,BOTTOM] moves to Y-1; the flag at TOP scrolls off; BOTTOM's flag is cleared."
  (declare (type fixnum top bottom))
  (let ((flags (screen-wrap-flags screen)))
    (when flags
      (let ((end (min (1+ bottom) (length flags))))
        (declare (type fixnum end))
        (cond ((not (< -1 top end)))
              ((<= (length flags) sb-vm:n-word-bits)
               ;; All the flags are in one word, the flag of row 0 lowest.
               (let* ((word (sb-kernel:%vector-raw-bits flags 0))
                      (size (- end top))
                      (ones (if (= size sb-vm:n-word-bits)
                                sb-ext:most-positive-word
                                (1- (ash 1 (the (integer 1 (#.sb-vm:n-word-bits)) size)))))
                      (rows (ldb (byte sb-vm:n-word-bits 0)
                                 (ash ones (the (integer 0 (#.sb-vm:n-word-bits)) top))))
                      (last (ash 1 (the (integer 0 (#.sb-vm:n-word-bits)) (1- end)))))
                 (declare (type sb-vm:word word ones rows last))
                 (setf (sb-kernel:%vector-raw-bits flags 0)
                       (logior (logandc2 word rows)
                               (logandc2 (logand (ash word -1) rows) last)))))
              (t
               ;; The bits move towards the start, which SBCL's REPLACE does in place.
               (replace flags flags :start1 top :start2 (1+ top) :end2 end)
               (setf (sbit flags (1- end)) 0)))))))

(defun screen-palette-color (screen index)
  "Resolve INDEX against the OSC override, screen theme, and stock palette."
  (when (<= 0 index 255)
    (let ((base (screen-base-palette screen)))
      (or (%palette-override-get screen index)
          (and (< index (length base)) (svref base index))
          (%xterm-palette-rgb index)))))

(defun set-osc-default-color (screen role rgb)
  "Set an effective default colour and invalidate already drawn cells."
  (case role
    (:foreground
     (unless (= rgb (screen-osc-default-fg screen))
       (setf (screen-osc-default-fg screen) rgb (screen-dirty-p screen) t)))
    (:background
     (unless (= rgb (screen-osc-default-bg screen))
       (setf (screen-osc-default-bg screen) rgb (screen-dirty-p screen) t)))))

(defun set-osc-cursor-color (screen rgb)
  "Draw the cursor in RGB, or in the colours of the text it is on when RGB is NIL."
  (setf (screen-osc-cursor-color screen) rgb))

(defun reported-cursor-color (screen)
  (or (screen-osc-cursor-color screen) (screen-osc-default-fg screen)))

(defun set-base-colors (screen foreground background cursor-color palette)
  "Change the colours the OSC resets return to.  A colour the application has set
   stays until it is reset."
  (flet ((follow (current old new) (if (eql current old) new current)))
    (setf (screen-osc-default-fg screen)
          (follow (screen-osc-default-fg screen) (screen-base-foreground screen) foreground)
          (screen-osc-default-bg screen)
          (follow (screen-osc-default-bg screen) (screen-base-background screen) background)
          (screen-osc-cursor-color screen)
          (follow (screen-osc-cursor-color screen) (screen-base-cursor-color screen) cursor-color)
          (screen-base-foreground screen) foreground
          (screen-base-background screen) background
          (screen-base-cursor-color screen) cursor-color
          (screen-base-palette screen) (coerce palette 'simple-vector)
          (screen-dirty-p screen) t)))

(defun %palette-override-get (screen index)
  "Return the custom 0xRRGGBB override for palette INDEX, or NIL when INDEX has no
   override (caller falls back to the themed or stock palette).  INDEX out of the
   0..255 range returns NIL."
  (let ((overrides (screen-palette-overrides screen)))
    (and overrides (<= 0 index 255) (svref overrides index))))

(defun %palette-override-set (screen index rgb)
  "Set the custom 0xRRGGBB override for palette INDEX (0..255), allocating the
   256-entry override vector on first use.  Out-of-range INDEX is ignored."
  (when (<= 0 index 255)
    (let ((overrides
           (or (screen-palette-overrides screen)
               (setf (screen-palette-overrides screen) (make-array 256
                                                                   :initial-element
                                                                   nil)))))
      (unless (eql rgb (svref overrides index))
        (setf (svref overrides index) rgb (screen-dirty-p screen) t)))))

(defun %palette-override-clear (screen index)
  "Clear the custom override for palette INDEX (0..255), reverting it to the
   themed or stock palette.  No-op when no overrides exist or INDEX is out of range."
  (let ((overrides (screen-palette-overrides screen)))
    (when (and overrides (<= 0 index 255) (svref overrides index))
      (setf (svref overrides index) nil (screen-dirty-p screen) t))))

(defun %palette-override-clear-all (screen)
  "Drop all custom palette overrides (OSC 104 with an empty body), reverting every
   index to the themed or stock palette."
  (let ((overrides (screen-palette-overrides screen)))
    (when (and overrides (some #'identity overrides))
      (setf (screen-dirty-p screen) t))
    (setf (screen-palette-overrides screen) nil)))
