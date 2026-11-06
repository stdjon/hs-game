#lang racket

(require db/base
         "configuration.rkt"
         "database.rkt")

(provide init-gamedb
         with-gamedb)

(define (init-gamedb)
  (db-pool (sqlite3-pool (config-dbpath)))
  [with-gamedb
    (lambda (db)
      ; TODO temporary/example table/data...
      (query-exec
        db "create table if not exists \"users\" (\"name\" varchar);")
      (let ([rowcount (query-row db "select count(*) from \"users\";")])
        (when (equal? rowcount #(0))
          (query-exec
            db "insert into \"users\" (\"name\") values (\"jon\");")
          (query-exec
            db "insert into \"users\" (\"name\") values (\"bob\");"))))])

(define (with-gamedb fn)
  [if (db-pool)
      (let ([db (sqlite3-pool-lease (db-pool))])
        (if db
            (begin
              (let ([result (call-with-transaction db (lambda () (fn db)))])
                (when (connected? db)
                  (disconnect db))
                result))
            (raise exn:fail:user "Missing GameDB connection")))
      (raise exn:fail:user "Missing GameDB pool")])

