#lang racket

(require racket/gui
         racket/tcp
         "packet.rkt")

(provide run-tcp-server)

(define *packet-count* 0)

(define (recv-packet in-port out-port output)
  [let ([hdr (read-bytes 4 in-port)])
    (if (equal? hdr #"PCKT")
        (let* ([size (integer-bytes->integer (read-bytes 4 in-port) #f #t)]
               [header (read-bytes 4 in-port)]
               [payload-size (- size 4)]
               [payload (if (> payload-size 0)
                            (read-bytes payload-size in-port)
                            #"")])
          (handle-packet header payload out-port output send-packet))
        #f)])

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

(define (run-tcp-server output)
  (set! *packet-count* 0)
  (output "ok\n")
  [let ([listener (accept-ready-listener)])
    (let-values ([(in out) (tcp-accept listener)])
      (file-stream-buffer-mode out 'none)
      (send-packet out output)
      (let loop ()
        (if (recv-packet in out output)
            (begin
              (sleep/yield 1)
              (loop))
            (begin
              (close-input-port in)
              (close-output-port out)
              (tcp-close listener)))))])
