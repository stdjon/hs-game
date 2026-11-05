#lang racket/gui

(require racket/class)

(provide top-level-window%)

(define top-level-window%
  [class frame%
    (super-new)
    (define text-field# #f)

    (define/override (on-subwindow-char rcvr evt)
      (when (eq? text-field# rcvr)
        (let ([code (send evt get-key-code)])
          (when (or (eq? code 'down)
                    (eq? code 'up))
            (printf "Textfield: ~a\n" code))))
      (super on-subwindow-char rcvr evt))

    (define/public (select-text-field tf)
      (set! text-field# tf))

    ])
