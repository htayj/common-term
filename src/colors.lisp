(in-package #:lispterm.colors)

(defconstant +default-foreground+ #xaaaaaa)
(defconstant +default-background+ #x000000)

(defun palette-color (index)
  "Return the stock RGB value at INDEX, or NIL outside the 256-color palette."
  (cond ((<= 0 index 15)
         (aref #(#x000000 #xaa0000 #x00aa00 #xaa5500 #x0000aa #xaa00aa #x00aaaa #xaaaaaa
                 #x555555 #xff5555 #x55ff55 #xffff55 #x5555ff #xff55ff #x55ffff #xffffff) index))
        ((<= 16 index 231)
         (let ((n (- index 16)) (levels #(0 95 135 175 215 255)))
           (logior (ash (aref levels (floor n 36)) 16)
                   (ash (aref levels (mod (floor n 6) 6)) 8)
                   (aref levels (mod n 6)))))
        ((<= 232 index 255) (* #x010101 (+ 8 (* 10 (- index 232)))))))
