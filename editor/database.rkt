#lang racket

(require db/base
         db/sqlite3)

(provide sqlite3-pool
         sqlite3-pool-lease
         db-pool)

(define db-pool (make-parameter #f))

(define (sqlite3-pool path)
  [if (sqlite3-available?)
      (connection-pool
       [lambda ()
         (sqlite3-connect #:database path
                          #:mode 'create
                          #:use-place 'os-thread)]
       #:max-connections 8)
      #f])

(define (sqlite3-pool-lease pool)
  (define (pred? x) #t)
  (define (handler v) #f)
  (with-handlers [(pred? handler)]
    (connection-pool-lease pool)))
