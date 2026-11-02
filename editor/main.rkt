#lang racket

(require "editor.rkt"
         "options.rkt")

(module+ main
  (printf "Hello world!\n")
  (parse-options)
  (launch-gui))
