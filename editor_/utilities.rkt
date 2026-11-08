#lang racket

(provide build-game
         launch-game)

(define (build-game output)
  [let-values ([(sp out in err)
                (subprocess #f #f #f (find-executable-path "make") "all")])
    (let loop ([o (read-line out)]
               [e (read-line err)])
      (let ([out/eof (eof-object? o)]
            [err/eof (eof-object? e)])
        (when (not out/eof)
          (output (format "stdout:~a" o)))
        (when (not err/eof)
          (output (format "stderr:~a" e)))
        (when (not (and out/eof err/eof))
          (loop (read-line out) (read-line err)))))
    (subprocess-wait sp)
    (close-input-port out)
    (close-output-port in)
    (close-input-port err)])

(define (launch-game output)
  [if (system "make run _=-t")
      (output "Ran successfully\n")
      (output "Launch error (check TTY)\n")])

