(in-package #:nerimux/terminal/actions)

;; VT100 User Guide 3.3.5 (ESC F): VT52-compatible mode uses the VT100
;; special graphics repertoire in Table 3-9, not the original VT52 ROM.
(defun %vt52-graphics-char (ch)
  (%dec-graphics-char ch))

(defun %soft-charset-char (charset ch)
  "CH and its glyph in the downloaded CHARSET.  A graphic character the program did
   not download is shown as an error."
  (let ((glyph (soft-charset-glyph charset ch)))
    (if (or glyph (char= ch #\Space) (char> ch #\~))
        (values ch glyph)
        +error-character+)))

(defun %british-set-shown-p (screen)
  "Whether the British set differs from ASCII now.  At level 1 it is a VT100 set."
  (or (screen-national-charsets screen)
      (not (level-at-least-p screen 2))
      (not (profile-british-set-needs-national-mode (screen-profile screen)))))

(defun %charset-char (screen charset ch)
  "The character CH stands for in CHARSET and, from a downloaded set, its glyph."
  (cond ((soft-charset-p charset) (%soft-charset-char charset ch))
        ((eq charset :dec-graphics) (%dec-graphics-char ch))
        ((and (eq charset :british) (not (%british-set-shown-p screen))) ch)
        (t (%national-char charset ch))))

(defun %remap-charset-char (screen ch)
  "Map CH through VT52 graphics or the ANSI invoked charset/single shift, with its
   glyph as a second value when that set was downloaded."
  (if (screen-vt52-mode screen)
      (if (screen-vt52-graphics screen) (%vt52-graphics-char ch) ch)
      (let* ((shift (screen-single-shift screen))
             (charset (if shift (screen-invoked-charset screen shift)
                          (screen-charset screen))))
        (when shift (setf (screen-single-shift screen) nil))
        (%charset-char screen charset ch))))

(defun %consume-pending-wrap (screen)
  "Perform the deferred VT100 wrap before the next printable character."
  (when (and (screen-pending-wrap screen) (not (screen-vt52-mode screen)))
    (%mark-line-wrapped screen (screen-cursor-y screen))
    (setf (screen-pending-wrap screen) nil
          (screen-cursor-x screen) 0)
    (cursor-down/scroll screen)))

(defun write-char-at-cursor (screen ch)
  "Write CH at the cursor according to cluster, width, charset, wrap, and insert
   modes."
  (cond
    ((%join-open-cluster screen ch))
    ((combining-char-p ch) (%append-combining-char screen ch))
    (t
     (%consume-pending-wrap screen)
     (multiple-value-bind (remapped-ch glyph) (%remap-charset-char screen ch)
       (setf (screen-last-char screen) remapped-ch)
       (%write-new-cluster screen remapped-ch glyph)))))

(defun write-codepoint (screen codepoint)
  "Write CODEPOINT at the cursor after converting it with SAFE-CODE-CHAR."
  (write-char-at-cursor screen (safe-code-char codepoint)))
