(in-package #:nerimux/terminal/csi)

(define-csi-rule-set csi-screen-rules

  ((and (null intermed) (char= final #\A))
   (cursor-up screen p1*))

  ((and (null intermed) (char= final #\B))
   (cursor-down screen p1*))

  ((and (null intermed) (char= final #\C))
   (cursor-forward screen p1*))

  ((and (null intermed) (char= final #\D))
   (cursor-back screen p1*))

  ((and (null intermed) (char= final #\E))
   (cursor-down screen p1*)
   (cursor-cr screen))

  ((and (null intermed) (char= final #\F))
   (cursor-up screen p1*)
   (cursor-cr screen))

  ((and (null intermed) (char= final #\G))
   (set-cursor screen (%cup-column screen p1*) (screen-cursor-y screen)))

  ((and (null intermed) (char= final #\`))
   (set-cursor screen (%cup-column screen p1*) (screen-cursor-y screen)))

  ((and (null intermed) (char= final #\a))
   (cursor-forward screen p1*))

  ((and (null intermed) (char= final #\e))
   (cursor-down screen p1*))

  ((and (null intermed) (null private) (char= final #\s)
        (screen-left-right-margin-mode screen)
        (sequence-honoured-p screen :declrmm))
   (decslrm screen p1 p2))

  ((and (null intermed) (null private) (char= final #\s))
   (unless (or (rest params) (plusp p1))
     (save-cursor screen)))

  ((and (null intermed) (null private) (char= final #\u))
   (restore-cursor screen))

  ((and (null intermed) (char= final #\H))
   (set-cursor screen (%cup-column screen p2*) (%cup-row screen p1*)))

  ((and (null intermed) (char= final #\@))
   (insert-chars screen p1*))

  ((and (null intermed) (eql private #\?) (char= final #\J))
   (when (and (sequence-honoured-p screen :decsca) (<= p1 2))
     (erase-display screen p1 (logior +mark-protected+ +mark-guarded+))))

  ((and (null intermed) (eql private #\?) (char= final #\K))
   (when (sequence-honoured-p screen :decsca)
     (erase-line screen p1 (logior +mark-protected+ +mark-guarded+))))

  ((and (null intermed) (char= final #\J))
   (erase-display screen p1 +mark-guarded+))

  ((and (null intermed) (char= final #\K))
   (erase-line screen p1 +mark-guarded+))

  ((and (null intermed) (char= final #\L))
   (insert-lines screen p1*))

  ((and (null intermed) (char= final #\M))
   (delete-lines screen p1*))

  ((and (null intermed) (char= final #\P))
   (delete-chars screen p1*))

  ((and (null intermed) (null private) (char= final #\S))
   (dotimes (_ p1*) (scroll-up-one screen)))

  ((and (null intermed) (null private) (char= final #\T)
        (or (rest params)
            (and (equal params '(0)) (screen-mouse-highlight screen))))
   (highlight-tracking-reply screen p1 p2
                             (%csi-leading-int (third params))
                             (%csi-leading-int (fourth params))
                             (%csi-leading-int (fifth params))))

  ((and (null intermed) (null private) (char= final #\T))
   (dotimes (_ p1*) (scroll-down-one screen)))

  ((and (null intermed) (char= final #\X))
   (erase-region screen
                 (screen-cursor-x screen) (screen-cursor-y screen)
                 (min (+ (screen-cursor-x screen) p1* -1)
                      (1- (screen-width screen)))
                 (screen-cursor-y screen)
                 +mark-guarded+))

  ((and (null intermed) (char= final #\b))
   (let ((preceding-char (screen-last-char screen))
         (count          (if params (%csi-leading-int (first params)) 1)))
     (when preceding-char
       (dotimes (_ count) (write-char-at-cursor screen preceding-char)))))

  ((and (null intermed) (char= final #\d))
   (set-cursor screen (screen-cursor-x screen) (%cup-row screen p1*)))

  ((and (null intermed) (null private) (char= final #\f))
   (set-cursor screen (%cup-column screen p2*) (%cup-row screen p1*)))

  ((and (null intermed) (null private) (char= final #\m))
   (apply-sgr screen params)))
