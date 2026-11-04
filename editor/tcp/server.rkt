#lang racket

(require racket/gui)
(require racket/tcp)

(provide run-server)

(define *packet-count* 0)

(define (recv-packet in-port output)
  [let ([hdr (read-bytes 4 in-port)])
    (when (equal? hdr #"PCKT")
      (let ([size (integer-bytes->integer (read-bytes 4 in-port) #f #t)])
        (let ([pckt (read-bytes 4 in-port)])
          (if (equal? pckt #"bye!")
              (begin
                (output "bye!\n")
                #f)
              (let* ([data (read-bytes (- size 4) in-port)]
                     [value (integer-bytes->integer data #f #t)])
                (output (format "~a ~a\n" (bytes->string/locale pckt) value))
                #t)))))])

(define (send-packet out-port output)
  (write-bytes #"PCKT" out-port)
  (write-bytes (integer->integer-bytes 8 4 #f #t) out-port)
  (write-bytes #"ping" out-port)
  (write-bytes (integer->integer-bytes *packet-count* 4 #f #t) out-port)
  (set! *packet-count* (+ *packet-count* 1))
  (flush-output out-port))

(define (accept-ready-listener)
  [let ([listener (tcp-listen 4202 4 #t "localhost")])
    (let loop ([ready (tcp-accept-ready? listener)])
      (if ready
          listener
          (begin
            (sleep/yield 1)
            (loop (tcp-accept-ready? listener)))))])

(define (run-server output)
  (set! *packet-count* 0)
  (output "ok\n")
  [let ([listener (accept-ready-listener)])
    (let-values ([(in out) (tcp-accept listener)])
      (file-stream-buffer-mode out 'none)
      (let loop ()
        (yield)
        (send-packet out output)
        (if (recv-packet in output)
            (begin
              (sleep/yield 1)
              (loop))
            (begin
              (close-input-port in)
              (close-output-port out)
              (tcp-close listener)))))])
