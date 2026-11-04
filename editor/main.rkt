#lang racket

(require "configuration.rkt"
         "editor.rkt"
         "options.rkt")

(module+ main
  (printf "Hello world!\n")
  (parse-options)
  (printf "Options: ~a\n" (option-cfgpath))
  (read-configuration)
  (printf "DB: ~a\n" (config-dbpath))
  (launch-gui))
