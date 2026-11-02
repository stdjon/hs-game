#lang racket/gui

(require "options.rkt"
         "tcp-server.rkt")

(provide launch-gui)

(define (launch-gui)

  (define frame (new frame%
                     [label "Game Editor"]
                     [width 960]
                     [height 540]))
  (when (option-maximized) (send frame maximize #t))

  (define hpane (new horizontal-pane%
                     [parent frame]
                     [stretchable-height #f]))

  (define text (new text%))
  (send text lock #t)

  (define (with-unlock-text cb)
    (send text lock #f)
    (cb)
    (send text lock #t))

  (define (insert-text msg)
    (with-unlock-text
      (lambda () (send text insert msg))))

  (define e/cvs (new editor-canvas%
                     [parent frame]
                     [label #f]
                     [style '(auto-hscroll auto-vscroll)]))
  (send e/cvs allow-tab-exit #t)
  (send e/cvs set-editor text)

  (define btn-clear (new button%
                         [parent hpane]
                         [label "Clear Display"]
                         [callback
                           (lambda (button event)
                             (with-unlock-text
                               (lambda ()
                                 (send text select-all)
                                 (send text clear))))]))

  (define (on-build)
    (define (sp/thr)
      (send frame set-status-text "Building…")
      (enable-build-launch #f)
      [let-values ([(sp out in err)
                    (subprocess #f #f #f (find-executable-path "make") "all")])
        (let loop ([o (read-line out)]
                   [e (read-line err)])
          (let ([out/eof (eof-object? o)]
                [err/eof (eof-object? e)])
            (when (not out/eof)
              (insert-text (format "stdout:~a" o)))
            (when (not err/eof)
              (insert-text (format "stderr:~a" e)))
            (when (not (and out/eof err/eof))
              (loop (read-line out) (read-line err)))))
        (subprocess-wait sp)
        (enable-build-launch #t)
        (send frame set-status-text "Ready")
        (close-input-port out)
        (close-output-port in)
        (close-input-port err)])
    (thread sp/thr))
  (define btn-build (new button%
                         [parent hpane]
                         [label "Build"]
                         [callback (lambda (button event)
                                     (queue-callback on-build) (yield))]))

  (define (on-launch)
    (enable-build-launch #f)
    (thread (lambda () (run-server insert-text)))
    (thread (lambda ()
              (system "make run _=-cn")
              (enable-build-launch #t))))
  (define btn-launch (new button%
                          [parent hpane]
                          [label "Launch!"]
                          [callback (lambda (button event)
                                      (queue-callback on-launch) (yield))]))

  (define (enable-build-launch on)
    (send btn-build enable on)
    (send btn-launch enable on))

  (send frame create-status-line)
  (send frame set-status-text "Ready")


  (send frame show #t))
