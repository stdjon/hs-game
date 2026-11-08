#lang racket

(require db/base
         racket/case
         "database.rkt"
         "gamedb.rkt")

(provide command-handler)

(define *scheme-handler-ns* (make-base-namespace))

(define (command-handler cmd output)
  [when (> (string-length cmd) 4)
    (let ([prefix (substring cmd 0 4)]
          [body (substring cmd 4)])
      (case/equal prefix
                  [("scm:") (scheme-handler body output)]
                  [("sql:") (sql-handler body output)]
                  [else #f]))])

(define (scheme-handler cmd output)
  (let* ([handler (lambda (e) (~a "EX: " e "\n"))]
         [result (with-handlers [(exn:fail:sql? handler)]
                   (~a (eval (call-with-input-string cmd read)
                             *scheme-handler-ns*) "\n"))])
    (output result)))

(define (sql-handler cmd output)
  (let* ([handler (lambda (e) (~a "EX: " e "\n"))]
         [rows (with-gamedb
                 (lambda (db)
                   (with-handlers [(exn:fail:sql? handler)]
                     (~a (sql-result/s (query db cmd)) "\n"))))])
    (output rows)))
