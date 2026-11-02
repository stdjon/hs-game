#lang racket

(require racket/cmdline)

(provide parse-options
         option-maximized)

(define option-maximized (make-parameter #f))

(define (parse-options)
  (command-line
    #:program "Game Editor"
    #:once-each
    [("-m" "--maximized") "Launch with maximized window"
                          (option-maximized #t)]))
