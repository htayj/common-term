(in-package #:nerimux/terminal/csi)

(declaim (inline %csi-leading-int))

(defun %csi-leading-int (param)
  "Return the leading integer of CSI PARAM for scalar P1/P2 bindings.
   A param carrying colon sub-parameters arrives as a list (sub0 sub1 ...);
   non-SGR handlers want only its leading value.  A plain integer is returned
   as-is, and NIL maps to 0.  APPLY-SGR keeps the raw list so it can apply
   colon-form extended colour."
  (cond
    ((consp param) (or (first param) 0))
    ((integerp param) param)
    (t 0)))

(defun %csi-rectangle (params)
  "The first four PARAMS as a list of integers: top, left, bottom and right."
  (loop for index below 4 collect (%csi-leading-int (nth index params))))

(declaim (inline %csi-decstbm-params))

(defun %csi-decstbm-params (screen p1 p2)
  "Convert 1-based DECSTBM CSI parameters P1 and P2 to the 0-based inclusive
   (top bottom) pair expected by ACTIONS:DECSTBM.
   P2 = 0 means full screen: the bottom margin defaults to height-1.
   Invalid margins pass through unchanged; ACTIONS:DECSTBM ignores them."
  (values (1- (max 1 p1))
          (if (zerop p2)
              (1- (screen-height screen))
              (1- p2))))

(declaim (inline %cup-row %cup-column))

(defun %cup-row (screen p1)
  "Translate a 1-based CUP/HVP row P1 to a 0-based screen row, honoring DECOM
   origin mode (?6): when set, the row is relative to the scroll-region top and
   clamped to the scroll region; otherwise it is absolute."
  (addressed-row screen (1- p1)))

(defun %cup-column (screen p2)
  "Translate a 1-based CUP/HVP/HPA column P2 to a 0-based screen column: in origin
   mode it is relative to the left margin and cannot pass the right one."
  (addressed-column screen (1- p2)))
