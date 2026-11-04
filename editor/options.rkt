#lang racket

(require racket/cmdline)

(provide parse-options
         option-cfgpath
         option-maximized)

(define option-cfgpath (make-parameter "config.yaml"))
(define option-maximized (make-parameter #f))

(define (parse-options)
  (command-line
    #:program "Game Editor"
    #:once-each
    [("-m" "--maximized") "Launch with maximized window"
                          (option-maximized #t)]
    [("-c" "--cfgpath") p "Path to configuration file"
                          (option-cfgpath p)]
    ))
