;;;; Save the loaded common-term as the core file named on the command line.
;;;; The hooks make the restored image read its environment, not the builder's.
(uiop:call-image-dump-hook)
(push 'uiop:call-image-restore-hook sb-ext:*init-hooks*)
(sb-ext:save-lisp-and-die (first (uiop:command-line-arguments)))
