#lang racket

(require racket/cmdline)

(provide parse-options
         option-config
         option-state
         option-maximized)

(define option-config (make-parameter "config.yaml"))
(define option-state (make-parameter "editorstate.yaml"))
(define option-maximized (make-parameter #f))

(define (parse-options)
  (command-line
    #:program "Game Editor"
    #:once-each
    [("-m" "--maximized") "Launch with maximized window"
                          (option-maximized #t)]
    [("-c" "--config") p "Path to configuration file"
                        (option-config p)]
    [("-s" "--state") p "Path to state file"
                         (option-state p)]
    ))
