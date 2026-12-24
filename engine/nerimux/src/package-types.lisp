(defpackage #:nerimux/terminal/types
  (:use #:cl #:nerimux/terminal/profile #:nerimux/terminal/cluster
        #:nerimux/terminal/soft-charset)
  (:import-from #:lispterm.engine.compat #:make-lock)
  (:documentation
   "DOMAIN layer, the DATA half of the terminal emulator.  Defines the two structs
    the whole emulator is written against, CELL (character, colours, attribute
    bits, width) and SCREEN (the grid, the cursor, the SGR pen, scrollback, and the
    dozens of DEC/ANSI mode flags), together with their attribute-bit constants and
    pure grid access.  Owns no behaviour beyond allocation and slot access; every
    mutation lives in nerimux/terminal/actions.")
  (:export
   #:screen-geometry-generation
   #:screen-reset-generation
   #:screen-geometry-columns
   #:screen-geometry-rows
   #:screen-column-mode
   #:screen-keep-screen-on-column-change
   #:+attr-bold+
   #:+attr-dim+
   #:+attr-reverse+
   #:+attr-underline+
   #:+attr-blink+
   #:+attr-italic+
   #:+attr-conceal+
   #:+attr-strikethrough+
   #:+attr2-double-underline+
   #:+attr2-overline+
   #:+attr2-curly-underline+
   #:+attr2-dotted-underline+
   #:+attr2-dashed-underline+
   #:+attr2-underline-styles+
   #:+mark-occupied+
   #:+mark-protected+
   #:+mark-guarded+
   #:+mark-wrap-padding+
   #:+mark-bidi-explicit+
   #:+mark-bidi-rtl+
   #:+mark-bidi-autodetect+
   #:+mark-bidi+
   #:screen-bidi-marks
   #:screen-arrow-key-swap
   #:+mark-prompt+
   #:+mark-command+
   #:+mark-output+
   #:+mark-zone-start+
   #:+true-color-flag+
   #:+default-color+
   #:+unicode-replacement-char+
   #:+error-character+
   #:+title-stack-max-depth+
   #:+default-screen-width+
   #:+default-screen-height+
   #:%make-blank-cells
   #:cell
   #:make-cell
   #:%make-pen-cell
   #:cell-p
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
   #:graphics-placement-z
   #:graphics-upload #:make-graphics-upload #:graphics-upload-keys
   #:graphics-upload-chunks #:graphics-upload-size #:graphics-upload-failure
   #:graphics-store #:make-graphics-store
   #:graphics-store-images #:graphics-store-placements #:graphics-store-upload
   #:graphics-store-next-id #:graphics-store-prune-at
   #:+first-allocated-image-id+ #:+graphics-prune-threshold+
   #:screen-graphics
   #:screen-sixel-display-mode #:screen-sixel-scrolls-right
   #:screen-sixel-color-registers #:reset-sixel-color-registers
   #:copy-cell
   #:cell-block #:wide-tail-p
   #:text-block #:make-text-block #:text-block-p
   #:text-block-scale #:text-block-columns #:text-block-clusters
   #:text-block-numerator #:text-block-denominator
   #:text-block-vertical #:text-block-horizontal #:text-block-explicit-width-p
   #:block-part #:make-block-part #:block-part-block #:block-part-column #:block-part-row
   #:screen-text-blocks-used #:screen-text-blocks-near
   #:note-text-blocks #:repair-text-blocks #:repair-block-cells #:text-block-text
   #:cell-width
   #:cell-hyperlink
   #:cell-marks
   #:blank-cell
   #:clamp
   #:safe-code-char
   #:+surrogate-first+
   #:+surrogate-last+
   #:surrogate-code-point-p
   #:char-width
   #:screen
   #:%make-screen
   #:make-screen
   #:screen-p
   #:screen-width
   #:screen-height
   #:screen-cells
   #:screen-rows
   #:screen-row
   #:%make-blank-rows
   #:screen-row-blank
   #:screen-ascii-cells
   #:screen-run-row
   #:plain-lines-p
   #:screen-text-cells
   #:screen-text-cells-lost
   #:screen-protection-written
   #:screen-run-x
   #:screen-run-y
   #:screen-row-base
   #:rotate-rows
   #:screen-cursor-x
   #:screen-cursor-y
   #:screen-cur-fg
   #:screen-cur-bg
   #:screen-cur-attrs
   #:screen-cur-attrs2
   #:screen-cur-ul-color
   #:screen-cur-protection
   #:screen-protected-p
   #:screen-attribute-extent
   #:screen-checksum-extension
   #:reset-checksum-extension
   #:screen-scroll-top
   #:screen-left-right-margin-mode
   #:screen-left-margin
   #:screen-set-right-margin
   #:screen-right-margin
   #:reset-left-right-margins
   #:screen-scroll-bottom
   #:screen-parser
   #:screen-dirty-p
   #:screen-mark-rows-dirty
   #:screen-look-stamp
   #:screen-lock
   #:screen-alt-cells
   #:screen-alt-cursor-x
   #:screen-alt-cursor-y
   #:screen-alt-line-sizes
   #:screen-alt-wrapped-rows
   #:screen-saved-cursor
   #:screen-cursor-visible
   #:screen-copy-mode-p
   #:screen-copy-hide-position
   #:screen-copy-offset
   #:screen-scrollback
   #:screen-scrollback-wrapped
   #:screen-scrollback-sizes
   #:screen-history
   #:screen-spare-line
   #:history
   #:history-count
   #:history-line
   #:history-size
   #:history-wrapped-p
   #:history-push
   #:history-pop
   #:history-drop-oldest
   #:history-clear
   #:do-history
   #:screen-rows-below
   #:screen-prompt-marks
   #:screen-history-trimmed
   #:screen-line-sizes
   #:screen-copy-mark
   #:screen-copy-mark-offset
   #:screen-copy-cursor
   #:screen-copy-selecting
   #:screen-copy-exit-on-bottom
   #:screen-copy-mode-entered-by-mouse-p
   #:screen-last-char
   #:screen-cursor-shape
   #:screen-bell-pending
   #:screen-copy-search-term
   #:screen-copy-search-index
   #:screen-copy-search-total
   #:screen-copy-search-direction
   #:screen-copy-line-selection-p
   #:screen-copy-rect-select-p
   #:screen-insert-mode
   #:screen-newline-mode
   #:screen-reverse-screen
   #:screen-bracketed-paste
   #:screen-app-cursor-keys
   #:screen-app-keypad
   #:screen-vt52-mode
   #:screen-vt52-graphics
   #:screen-title
   #:screen-title-stack
   #:screen-icon-label
   #:screen-icon-label-stack
   #:screen-title-hex-input
   #:screen-title-hex-reports
   #:screen-window-state
   #:screen-saved-modes
   #:screen-sgr-stack
   #:screen-sgr-stack-overflow
   #:screen-cwd
   #:screen-cwd-host
   #:screen-zone-marks
   #:screen-hyperlinks
   #:screen-alternate-scroll
   #:screen-desktop-notifications
   #:screen-partial-notifications
   #:screen-live-notifications
   #:screen-notification-reports-p
   #:screen-autowrap
   #:screen-reverse-wrap
   #:screen-extended-reverse-wrap
   #:screen-pending-wrap
   #:screen-grapheme-clusters
   #:set-grapheme-clusters
   #:reset-width-policy
   #:screen-cluster
   #:repair-wide-cells
   #:screen-origin-mode
   #:screen-focus-events
   #:screen-mouse-tracking
   #:screen-mouse-encoding
   #:screen-mouse-buttons
   #:screen-mouse-position
   #:screen-mouse-highlight
   #:screen-kitty-keyboard-flags
   #:screen-kitty-keyboard-stack
   #:screen-other-kitty-keyboard
   #:screen-modify-other-keys
   #:screen-format-other-keys
   #:screen-backarrow-sends-backspace
   #:screen-user-defined-keys
   #:screen-user-defined-keys-locked
   #:screen-synchronized-output
   #:screen-synchronize-hook
   #:screen-resize-notifications
   #:screen-cell-pixel-width
   #:screen-cell-pixel-height
   #:report-screen-size
   #:report-screen-size-change
   #:screen-selections
   #:screen-selection-requests
   #:screen-charset
   #:screen-g0-charset
   #:screen-g1-charset
   #:screen-g2-charset
   #:screen-g3-charset
   #:screen-national-charsets
   #:screen-soft-charsets
   #:screen-active-g
   #:screen-single-shift
   #:screen-supplemental-set
   #:screen-tab-stops
   #:screen-response-queue
   #:screen-passthrough-queue
   #:screen-clipboard-queue
   #:screen-notification-queue
   #:screen-record-notification
   #:screen-drain-notification-queue
   #:+osc-default-fg+
   #:+osc-default-bg+
   #:screen-base-foreground
   #:screen-base-background
   #:screen-palette-color
   #:set-osc-default-color
   #:screen-osc-default-fg
   #:screen-osc-default-bg
   #:screen-osc-cursor-color
   #:screen-base-cursor-color
   #:set-osc-cursor-color
   #:reported-cursor-color
   #:set-base-colors
   #:screen-current-hyperlink
   #:screen-palette-overrides
   #:%palette-override-get
   #:%palette-override-set
   #:%palette-override-clear
   #:%palette-override-clear-all
   #:screen-wrapped-rows
   #:screen-wrap-flags
   #:screen-alt-wrap-flags
   #:make-wrap-flags
   #:%mark-line-wrapped
   #:%line-wrapped-p
   #:%clear-line-wrapped
   #:%clear-all-line-wrapped
   #:%shift-line-wrapped-up
   #:%shift-line-wrapped
   #:%end-line-above
   #:screen-cell
   #:screen-clear-dirty
   #:screen-resize
   #:screen-consume-bell
   #:screen-drain-queue
   #:reset-sgr-pen
   #:screen-profile
   #:screen-operating-level
   #:screen-c1-transmission
   #:screen-reported-terminal-id
   #:select-c1-transmission
   #:screen-decscl-setting
   #:reset-profile-state
   #:reset-keyboard-state
   #:initial-kitty-keyboard-flags
   #:initial-modify-other-keys
   #:screen-setting
   #:screen-maximum-level
   #:set-operating-level
   #:level-at-least-p
   #:sequence-honoured-p
   #:window-op-allowed-p
   #:*feature-categories*
   #:refused-features
   #:feature-category-allowed-p
   #:reported-cursor-style
   #:default-cursor-style
   #:screen-cursor-style
   #:decrqss-validity-digit
   #:screen-enqueue-reply))
