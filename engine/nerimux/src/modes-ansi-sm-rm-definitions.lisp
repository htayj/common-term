(in-package #:nerimux/terminal/actions)

(define-terminal-mode irm (:ansi 4)
  "Insert mode: printed characters shift the rest of the line right."
  :flag screen-insert-mode)

(define-terminal-mode lnm (:ansi 20)
  "Newline mode: LF, VT and FF also return the carriage."
  :flag screen-newline-mode)
