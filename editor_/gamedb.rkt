#lang racket

(require db/base
         "configuration.rkt"
         "database.rkt")

(provide init-gamedb
         with-gamedb
         gamedb-pool)

(define gamedb-pool (make-parameter #f))

(define (init-gamedb)
  (gamedb-pool (sqlite3-pool (config-dbpath)))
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
  (with-sqlite3-pool (gamedb-pool) fn))

