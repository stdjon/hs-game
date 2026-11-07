#lang racket

(require db/base
         db/sqlite3)

(provide sqlite3-pool
         sqlite3-pool-lease
         with-sqlite3-pool
         sql-result/s)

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

(define (with-sqlite3-pool pool fn)
  (if pool
      (let ([db (sqlite3-pool-lease pool)])
        (if db
            (begin
              (let ([result (call-with-transaction db (lambda () (fn db)))])
                (when (connected? db)
                  (disconnect db))
                result))
            (raise exn:fail "Missing DB connection")))
      (raise exn:fail "Missing DB pool")))

(define (sql-result/s sql)
  (if (simple-result? sql)
      (simple-result-info sql)
      (when (rows-result? sql)
        (rows-result-rows sql))))
