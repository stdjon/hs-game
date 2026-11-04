#lang racket

(require racket/tcp)

(provide handle-packet)

(define (handle-packet header payload out output send-packet)
  [case header
    [(#"bye!") (begin (output "bye!\n") #f)]
    [(#"pong")
     (begin
       (let ([value (integer-bytes->integer payload #f #t)])
         (output (format "~a ~a\n" (bytes->string/locale header) value))
         (send-packet out output)
         #t))]
    ])
