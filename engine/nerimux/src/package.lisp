(defpackage #:nerimux/terminal/actions
  (:use #:cl #:nerimux/terminal/profile #:nerimux/terminal/cluster
        #:nerimux/terminal/soft-charset #:nerimux/terminal/types)
  (:documentation
   "DOMAIN layer, the BEHAVIOUR half of the terminal emulator.  Every mutation of a
    SCREEN lands here: cursor motion and tab stops, character writing, scrolling and
    the scrollback ring, erase and DEC rectangle operations, line and character
    insert/delete, scroll regions, alternate screen, charset designation, and the
    RIS/DECSTR/DECALN resets.  Callers above state what happened; this package
    decides what that does to the grid.")
  (:export
   #:write-sized-text
   #:write-text-run
   #:write-ascii-stretch
   #:settle-run
   #:forget-run
   #:cursor-up
   #:cursor-down
   #:cursor-right
   #:cursor-left
   #:set-cursor
   #:cursor-lf
   #:change-bidi-marks
   #:select-character-path
   #:cursor-nl
   #:cursor-ht
   #:cursor-cht
   #:cursor-cbt
   #:set-tab-stop
   #:clear-tab-stops
   #:reset-tab-stops
   #:cursor-bs
   #:cursor-back
   #:cursor-ri
   #:cursor-cr
   #:cursor-nel
   #:cursor-down/scroll
   #:write-char-at-cursor
   #:write-codepoint
   #:combining-char-p
   #:scroll-up-one
   #:scroll-down-one
   #:scroll-screen-to-history
   #:trim-scroll-history
   #:change-profile
   #:clear-scrollback
   #:trim-below-cursor
   #:+max-scrollback-lines+
   #:focus-event-report
   #:erase-region
   #:erase-display
   #:erase-line
   #:decsca
   #:set-guarded-area
   #:decera
   #:decfra
   #:deccra
   #:decsera
   #:deccara
   #:decrara
   #:decsace
   #:xtchecksum
   #:area-checksum
   #:area-common-rendition
   #:enqueue-presentation-state-reply
   #:restore-presentation-state
   #:assign-supplemental-set
   #:enqueue-supplemental-set-reply
   #:execute-graphics-command
   #:begin-sixel-picture
   #:feed-sixel
   #:finish-sixel-picture
   #:graphics-attribute
   #:show-inline-file
   #:reset-graphics
   #:delete-chars
   #:insert-chars
   #:insert-lines
   #:delete-lines
   #:decstbm
   #:decslrm
   #:right-margin
   #:column-in-margins-p
   #:row-in-margins-p
   #:cursor-in-margins-p
   #:origin-column
   #:origin-row
   #:addressed-column
   #:addressed-row
   #:home-cursor
   #:set-left-right-margin-mode
   #:cursor-forward
   #:forward-index
   #:back-index
   #:insert-columns
   #:delete-columns
   #:dec-pm-set
   #:dec-pm-reset
   #:define-terminal-mode
   #:define-fixed-terminal-mode
   #:terminal-mode
   #:terminal-mode-name
   #:terminal-mode-space
   #:terminal-mode-number
   #:terminal-mode-documentation
   #:terminal-mode-level
   #:terminal-mode-fixed
   #:register-terminal-mode
   #:find-terminal-mode
   #:list-terminal-modes
   #:mode-honoured-p
   #:mode-report-code
   #:mode-set-p
   #:change-mode
   #:change-modes
   #:save-private-modes
   #:restore-private-modes
   #:report-mouse-event
   #:encode-mouse-report
   #:highlight-tracking-reply
   #:reset-mouse-state
   #:set-kitty-keyboard-flags
   #:push-kitty-keyboard-flags
   #:pop-kitty-keyboard-flags
   #:enqueue-kitty-keyboard-flags-reply
   #:swap-kitty-keyboard-screens
   #:set-key-modifier-option
   #:set-key-format-option
   #:key-modifier-option-report
   #:enqueue-key-modifier-option-reply
   #:load-user-defined-keys
   #:user-defined-key-string
   #:enqueue-user-defined-key-status-reply
   #:enqueue-keyboard-language-reply
   #:encode-key-event
   #:encode-text
   #:enter-alt-screen
   #:exit-alt-screen
   #:reset-terminal-modes
   #:ris-action
   #:decstr-action
   #:decscl-action
   #:dectid-action
   #:decaln-action
   #:set-columns-per-page
   #:set-lines-per-page
   #:set-lines-per-screen
   #:save-cursor
   #:restore-cursor
   #:screen-display-cell
   #:screen-first-line
   #:screen-top-line
   #:screen-text-line
   #:screen-text-lines
   #:text-line-cells
   #:text-line-size
   #:text-line-wrapped-p
   #:text-line-cell
   #:text-line-last-column
   #:resize-screen-window
   #:set-cursor-shape
   #:set-bell-pending
   #:%control-char-p
   #:set-ansi-mode
   #:reset-ansi-mode
   #:designate-charset
   #:select-charset
   #:download-soft-charset
   #:reset-charsets
   #:change-national-charsets
   #:invoke-charset
   #:screen-invoked-charset
   #:set-screen-title
   #:set-screen-icon-label
   #:change-titles
   #:change-title-modes
   #:push-title-stack
   #:pop-title-stack
   #:reset-osc-default-fg
   #:reset-osc-default-bg
   #:reset-osc-cursor-color
   #:set-screen-cwd
   #:set-hyperlink
   #:screen-prompt-lines
   #:screen-last-output))

(defpackage #:nerimux/terminal/sgr
  (:use #:cl)
  (:import-from #:nerimux/terminal/types
                #:+attr-bold+
                #:+attr-dim+
                #:+attr-italic+
                #:+attr-underline+
                #:+attr-blink+
                #:+attr-reverse+
                #:+attr-conceal+
                #:+attr-strikethrough+
                #:+attr2-double-underline+
                #:+attr2-overline+
                #:+attr2-curly-underline+
                #:+attr2-dotted-underline+
                #:+attr2-dashed-underline+
                #:+attr2-underline-styles+
                #:+true-color-flag+
                #:+default-color+
                #:screen
                #:screen-cur-fg
                #:screen-cur-bg
                #:screen-cur-attrs
                #:screen-cur-attrs2
                #:screen-cur-ul-color
                #:screen-sgr-stack
                #:screen-sgr-stack-overflow
                #:reset-sgr-pen
                #:clamp)
  (:documentation
   "DOMAIN layer: SGR (Select Graphic Rendition) parameter interpretation, kept apart
    from the rest of CSI because it is the one sequence whose parameters form a
    stream rather than a fixed arity.  APPLY-SGR folds a parameter list into the
    screen's pen; %PEN-TO-SGR-PARAMS runs the mapping backwards so DECRQSS can
    report the pen as the parameters that would reproduce it.")
  (:export
   #:%dispatch-sgr-code
   #:apply-sgr
   #:apply-sgr-direct
   #:push-sgr
   #:pop-sgr
   #:%pen-to-sgr-params))

(defpackage #:nerimux/terminal/csi
            (:use #:cl
                  #:nerimux/terminal/profile
                  #:nerimux/terminal/types
                  #:nerimux/terminal/actions
                  #:nerimux/terminal/sgr)
            (:documentation
             "DOMAIN layer: the CSI rule table.  Maps a parsed control sequence, final byte,
    private-marker, and parameters, onto the nerimux/terminal/actions call it means,
    and generates the replies the host expects back (DSR/CPR cursor reports, DA1/DA2
    device attributes, DECRQM mode state, XTWINOPS size reports).  Declarative on
    purpose: the sequence set is a specification, not an algorithm.")
            (:export #:execute-csi #:direct-csi))

(defpackage #:nerimux/terminal/parser
  (:use #:cl
        #:nerimux/terminal/profile
        #:nerimux/terminal/types
        #:nerimux/terminal/actions
        #:nerimux/terminal/csi)
  (:documentation
   "DOMAIN layer: the byte-level VT100 state machine, written in continuation-passing
    style.  Each state, ground, escape, CSI, OSC, DCS, UTF-8 continuation, charset
    designator, is a closure that takes the next byte and returns the next state,
    and the only place that state is stored is the screen's PARSER slot.  That is
    what lets a pane be fed one octet at a time from a PTY and resume mid-sequence
    across reads.")
  (:export
   #:ground-state
   #:escape-state
   #:make-csi-k
   #:make-utf8-k
   #:osc-state
   #:make-charset-designator-k
   #:*osc52-handler*
   #:osc52-clipboard-sequence
   #:own-selection
   #:release-selection
   #:take-selection-requests
   #:discard-selection-reads
   #:answer-selection-read
   #:take-desktop-notifications
   #:report-notification-activated
   #:report-notification-closed
   #:*terminal-name*
   #:csi-final-byte-before-p
   #:csi-final-byte-p))

(defpackage #:nerimux/terminal/emulator
            (:use #:cl #:nerimux/terminal/types)
            (:documentation
             "DOMAIN layer: the emulator's entry point, and nothing else.  SCREEN-PROCESS-BYTES
    drives a run of raw PTY octets through the CPS parser loop.  It is a package of
    its own so the layers above depend on the act of feeding bytes rather than on the
    state machine that consumes them.")
            (:export #:screen-process-bytes))

(defpackage #:nerimux/terminal
  (:use #:cl
        #:nerimux/terminal/profile
        #:nerimux/terminal/types
        #:nerimux/terminal/actions
        #:nerimux/terminal/sgr
        #:nerimux/terminal/csi
        #:nerimux/terminal/parser
        #:nerimux/terminal/emulator)
  (:documentation
   "DOMAIN layer: the terminal facade.  The six sub-packages above split the emulator
    by mechanism, which is the right seam for the emulator's own authors and the
    wrong one for its callers.  This package re-exports the subset the model, the
    renderer, and the command layer are meant to reach, construction, geometry,
    cursor, grid and viewport access, copy-mode scrollback, and the mode flags the
    renderer must honour, so that no caller outside src/domain/terminal/ needs to
    know which sub-package a name came from.  Adding a name here is a deliberate
    widening of the emulator's public surface.")
  (:export
   #:make-screen
   #:screen-width
   #:screen-height
   #:screen-cursor-x
   #:screen-cursor-y
   #:screen-dirty-p
   #:screen-clear-dirty
   #:screen-cursor-visible
   #:screen-cursor-shape
   #:screen-insert-mode
   #:screen-origin-mode
   #:screen-alt-cells
   #:screen-scroll-top
   #:screen-left-right-margin-mode
   #:screen-left-margin
   #:screen-right-margin
   #:screen-scroll-bottom
   #:screen-newline-mode
   #:screen-reverse-screen
   #:screen-bracketed-paste
   #:screen-app-cursor-keys
   #:screen-app-keypad
   #:screen-vt52-mode
   #:screen-title
   #:screen-icon-label
   #:screen-window-state
   #:set-screen-title
   #:set-screen-icon-label
   #:screen-cwd
   #:screen-cwd-host
   #:screen-alternate-scroll
   #:screen-prompt-lines
   #:screen-last-output
   #:take-desktop-notifications
   #:screen-live-notifications
   #:screen-notification-reports-p
   #:report-notification-activated
   #:report-notification-closed
   #:screen-lock
   #:screen-resize
   #:screen-process-bytes
   #:screen-cell
   #:screen-display-cell
   #:screen-first-line
   #:screen-top-line
   #:screen-text-line
   #:screen-text-lines
   #:text-line-cells
   #:text-line-size
   #:text-line-wrapped-p
   #:text-line-cell
   #:text-line-last-column
   #:resize-screen-window
   #:screen-copy-mode-p
   #:screen-copy-hide-position
   #:screen-copy-offset
   #:screen-scrollback
   #:screen-scrollback-wrapped
   #:screen-prompt-marks
   #:screen-history-trimmed
   #:screen-line-sizes
   #:screen-copy-mark
   #:screen-copy-mark-offset
   #:screen-copy-cursor
   #:screen-copy-selecting
   #:screen-copy-exit-on-bottom
   #:screen-copy-mode-entered-by-mouse-p
   #:cell-char
   #:cell-fg
   #:cell-bg
   #:cell-attrs
   #:cell-attrs2
   #:cell-ul-color
   #:cell-combining
   #:cell-glyph
   #:cell-image
   #:rgba-pixels
   #:graphics-image #:make-graphics-image #:graphics-image-p
   #:graphics-image-id #:graphics-image-number
   #:graphics-image-width #:graphics-image-height #:graphics-image-pixels
   #:graphics-placement #:make-graphics-placement #:graphics-placement-p
   #:graphics-placement-image #:graphics-placement-id
   #:graphics-placement-width #:graphics-placement-height
   #:graphics-placement-pixels #:graphics-placement-below-text-p
   #:image-slice #:make-image-slice #:image-slice-p
   #:image-slice-placement #:image-slice-x #:image-slice-y
   #:cell-width
   #:cell-hyperlink
   #:cell-marks
   #:screen-protected-p
   #:screen-autowrap
   #:screen-pending-wrap
   #:screen-charset
   #:screen-cur-attrs2
   #:screen-cur-ul-color
   #:screen-response-queue
   #:screen-passthrough-queue
   #:screen-clipboard-queue
   #:screen-synchronized-output
   #:screen-synchronize-hook
   #:screen-resize-notifications
   #:screen-cell-pixel-width
   #:screen-cell-pixel-height
   #:report-screen-size
   #:report-screen-size-change
   #:screen-selections
   #:screen-selection-requests
   #:own-selection
   #:release-selection
   #:take-selection-requests
   #:discard-selection-reads
   #:answer-selection-read
   #:*terminal-name*
   #:screen-notification-queue
   #:screen-record-notification
   #:screen-drain-notification-queue
   #:combining-char-p
   #:screen-bell-pending
   #:screen-consume-bell
   #:screen-drain-queue
   #:screen-copy-search-term
   #:screen-copy-search-index
   #:screen-copy-search-total
   #:screen-copy-search-direction
   #:screen-copy-line-selection-p
   #:screen-copy-rect-select-p
   #:+max-scrollback-lines+
   #:terminal-profile
   #:make-profile
   #:profile-name
   #:profile-setting
   #:profile-setting-names
   #:describe-profile-settings
   #:parse-profile-setting
   #:invalid-profile-setting
   #:terminal-profile-names
   #:screen-profile
   #:screen-setting
   #:screen-operating-level
   #:screen-maximum-level
   #:set-operating-level
   #:screen-c1-transmission
   #:screen-reported-terminal-id
   #:level-at-least-p
   #:sequence-honoured-p
   #:window-op-allowed-p
   #:screen-enqueue-reply
   #:mode-report-code
   #:mode-set-p
   #:change-mode
   #:find-terminal-mode
   #:list-terminal-modes
   #:screen-mouse-tracking
   #:screen-mouse-encoding
   #:report-mouse-event
   #:screen-kitty-keyboard-flags
   #:screen-modify-other-keys
   #:screen-format-other-keys
   #:screen-backarrow-sends-backspace
   #:user-defined-key-string
   #:encode-key-event
   #:encode-text))
