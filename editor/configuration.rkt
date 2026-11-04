#lang racket

(require yaml
         "options.rkt")

(provide read-configuration
         write-configuration
         config-dbpath)

(define config-dbpath (make-parameter ""))

(define (read-configuration)
  [let* ([port (open-input-file (option-cfgpath))]
         [yaml (read-yaml port)])
    (when (yaml? yaml)
      (config-dbpath (hash-ref yaml "database-path" config-dbpath)))
    (close-input-port port)])

(define (write-configuration)
  [let* ([port (open-output-file (option-cfgpath) #:exists 'replace)]
         [yaml (format "database-path: ~a\n" (config-dbpath))])
    (write-yaml (string->yaml yaml) port #:style 'block)
    (close-output-port port)])
