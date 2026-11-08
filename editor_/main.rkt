#lang racket

(require db/base
         "configuration.rkt"
         "database.rkt"
         "editor.rkt"
         "gamedb.rkt"
         "options.rkt")

(module+ main
  (parse-options)
  (printf "Configuration: ~a\n" (option-config))
  (read-configuration)
  (read-state)
  (init-gamedb)
  (printf "~a\n"
          (with-gamedb
            (lambda (db)
              (sql-result/s
                (query db "select \"name\" from \"users\";")))))
  (launch-gui
    (lambda ()
      (printf "Shutting down…\n")
      (write-state)
      (write-configuration))))
