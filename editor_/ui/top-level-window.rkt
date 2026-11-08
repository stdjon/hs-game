#lang racket/gui

(require racket/class)

(provide top-level-window%)

(define top-level-window%
  [class frame%
    (init-field on-close-callback)
    (super-new)

    (define command-field# #f)

    (define/augment (on-close)
      ; This whole and clause is needed to stop the callback firing twice.
      ; (Don't understand why…)
      (when (and (on-close-callback)
                 (eventspace-shutdown? (current-eventspace)))
        (on-close-callback))
      (set! on-close-callback #f))

    (define (handle-command-field-event down? up? return?)
      [when command-field#
        (when down? (send command-field# down-event))
        (when up? (send command-field# up-event))
        (when return? (send command-field# return-event))])

    ; TODO: This is annoyingly written
    (define/override (on-subwindow-char rcvr evt)
      [if (eq? command-field# rcvr)
          (let* ([code (send evt get-key-code)]
                 [down? (eq? code 'down)]
                 [up? (eq? code 'up)]
                 [return? (eq? code #\return)]
                 [should-handle-event? (or down? up? return?)])
            (if should-handle-event?
                (handle-command-field-event down? up? return?)
                (super on-subwindow-char rcvr evt)))
          (super on-subwindow-char rcvr evt)])

    (define/public (set-command-field! cf)
      (set! command-field# cf))

    ])
