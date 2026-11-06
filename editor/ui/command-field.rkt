#lang racket/gui

(require data/double-linked-ring
         racket/string)

(provide command-field%)

(define command-field%
  [class text-field%
    (init-field cmd-callback)
    (super-new)

    (define *command-history-length* 20)

    (define editor# (send this get-editor))
    (define commands# (ring '()))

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
                (ring-set-current! commands# cmd))))]
      (send editor# erase))

    ])


