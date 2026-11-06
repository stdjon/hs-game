#lang racket

(require yaml
         "options.rkt")

(provide read-configuration
         write-configuration
         config-dbpath
         read-state
         write-state
         state-cmd-history)

(define config-dbpath (make-parameter ""))

(define state-cmd-history (make-parameter '()))

(define (read-configuration)
  [let ([yaml (read-yaml-file (option-config))])
    (when yaml
      (config-dbpath (hash-ref yaml "database-path" config-dbpath)))])

(define (write-configuration)
  [let ([yaml (make-hash)])
    (hash-set! yaml "database-path" (config-dbpath))
    (write-yaml-file (option-config) yaml)])

(define (read-state)
  [let ([yaml (read-yaml-file (option-state))])
    (when yaml
      (state-cmd-history (hash-ref yaml "command-history" state-cmd-history)))])

(define (write-state)
  [let ([yaml (make-hash)])
    (hash-set! yaml "command-history" (state-cmd-history))
    (write-yaml-file (option-state) yaml)])

(define (read-yaml-file path)
  [if (file-exists? path)
      (let* ([port (open-input-file path)]
             [yaml (read-yaml port)])
        (close-input-port port)
        (if (yaml? yaml) yaml #f))
      #f])

(define (write-yaml-file path yaml)
  [let ([port (open-output-file path #:exists 'replace)])
    (write-yaml yaml port #:style 'block)
    (close-output-port port)])

