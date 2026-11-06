#lang racket

(require db/base
         db/sqlite3)

(provide sqlite3-pool
         sqlite3-pool-lease
         sql-result/s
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
  (define (handler e) (printf "EX: ~a\n" e))
  (with-handlers [(exn:fail? handler)]
    (connection-pool-lease pool)))

(define (sql-result/s sql)
  (if (simple-result? sql)
      (simple-result-info sql)
      (when (rows-result? sql)
        (rows-result-rows sql))))
