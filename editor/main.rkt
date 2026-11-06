#lang racket

(require db/base
         "configuration.rkt"
         "database.rkt"
         "editor.rkt"
         "gamedb.rkt"
         "options.rkt")

(module+ main
  (parse-options)
  (printf "Configuration: ~a\n" (option-cfgpath))
  (read-configuration)
  (init-gamedb)
  (printf "~a\n"
          (with-gamedb
            (lambda (db)
              (sql-result/s
                (query db "select \"name\" from \"users\";")))))
  (launch-gui))
