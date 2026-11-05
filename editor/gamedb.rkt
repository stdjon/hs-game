#lang racket

(require db/base
         "configuration.rkt"
         "database.rkt")

(provide init-gamedb)

(define (init-gamedb)
  (db-pool (sqlite3-pool (config-dbpath)))
  (printf "DB: ~a\n" (db-pool))
  [when (db-pool)
    (let ([db (sqlite3-pool-lease (db-pool))])
      (when db
        (call-with-transaction
          db
          (lambda ()
            (query-exec db "create table if not exists \"users\" (\"name\" varchar);"))))
      )])

