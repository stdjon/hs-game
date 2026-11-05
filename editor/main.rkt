#lang racket

(require db/base
         "configuration.rkt"
         "database.rkt"
         "editor.rkt"
         "gamedb.rkt"
         "options.rkt")

(module+ main
  (printf "Hello world!\n")
  (parse-options)
  (printf "Configuration: ~a\n" (option-cfgpath))
  (read-configuration)
  (printf "DB: ~a\n" (config-dbpath))
  (init-gamedb)
  (launch-gui))
