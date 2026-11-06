#lang racket/gui

(require data/double-linked-ring
         racket/string
         "../configuration.rkt")

(provide command-field%)

(define command-field%
  [class text-field%
    (init-field cmd-callback)
    (super-new)

    (define *command-history-length* 20)

    (define editor# (send this get-editor))
    (define commands# (ring '()))

    (set-command-history (state-cmd-history))

    (define/public (down-event)
      (send editor# erase)
      (when (> (ring-size commands#) 0)
        (send editor# insert (ring-next! commands#))))

    (define/public (up-event)
      (send editor# erase)
      (when (> (ring-size commands#) 0)
        (send editor# insert (ring-current commands#))
        (ring-prev! commands#)))

    (define/public (return-event)
      [let ([cmd (string-normalize-spaces (send editor# get-text))])
        (when (> (string-length cmd) 0)
          (when cmd-callback
            (cmd-callback cmd))
          (if (< (ring-size commands#) *command-history-length*)
              (ring-add-next! commands# cmd)
              (begin
                (ring-next! commands#)
                (ring-set-current! commands# cmd)))
          (write-history))]
      (send editor# erase))

    (define/public (command-history)
      (ring-next! commands#)
      (let ([result (ring->list commands#)])
        (ring-prev! commands#)
        result))

    (define/public (set-command-history lst)
      (set! commands# (ring '()))
      (map (lambda (l) (ring-add-next! commands# l)) lst))

    (define/public (write-history)
      (state-cmd-history (command-history)))

    ])


