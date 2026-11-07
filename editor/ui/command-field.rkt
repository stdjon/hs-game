#lang racket/gui

(require racket/string
         "../configuration.rkt")

(provide command-field%)

(define command-field%
  [class text-field%
    (init-field cmd-callback)
    (super-new)

    (define *command-history-length* 20)

    (define editor# (send this get-editor))
    (define commands# (make-vector *command-history-length* ""))
    (define command-count# 0)
    (define command-pos# 0)

    (set-command-history (state-cmd-history))

    (define/public (up-event)
      (send editor# erase)
      (when (> command-pos# 0)
        (set! command-pos# (- command-pos# 1)))
      (send editor# insert (vector-ref commands# command-pos#)))

    (define/public (down-event)
      (send editor# erase)
      [when (<= command-pos# command-count#)
        (send editor# insert
              (if (< command-pos# command-count#)
                  (begin
                    (when (< command-pos# *command-history-length*)
                      (set! command-pos# (+ command-pos# 1))
                      (if (< command-pos# *command-history-length*)
                          (vector-ref commands# command-pos#)
                          "")))
                  ""))])

    (define/public (return-event)
      [let ([cmd (string-normalize-spaces (send editor# get-text))])
        (when (> (string-length cmd) 0)
          (when cmd-callback
            (cmd-callback cmd))
          (if (< command-count# *command-history-length*)
              (begin
                (vector-set! commands# command-count# cmd)
                (set! command-pos# (+ command-count# 1))
                (set! command-count# (+ command-count# 1)))
              (begin
                (vector-copy! commands# 0 commands# 1 *command-history-length*)
                (vector-set! commands# (- *command-history-length* 1) cmd)
                (set! command-pos# *command-history-length*)
                (set! command-count# *command-history-length*)))
          (write-history))]
      (send editor# erase))

    (define/public (command-history)
      (let ([tmp/vec (make-vector command-count#)])
        (vector-copy! tmp/vec 0 commands# 0 command-count#)
        (vector->list tmp/vec)))

    (define/public (set-command-history lst)
      (let* ([tmp/vec (list->vector lst)]
             [tmp/length (min (vector-length tmp/vec) *command-history-length*)])
        (vector-copy! commands# 0 tmp/vec 0 tmp/length)
        (set! command-pos# (vector-length tmp/vec))
        (set! command-count# command-pos#)))

    (define/public (write-history)
      (state-cmd-history (command-history)))

    ])

