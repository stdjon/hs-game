#lang racket/gui

(require db/base
         "database.rkt"
         "gamedb.rkt"
         "options.rkt"
         "tcp/server.rkt"
         "ui/command-field.rkt"
         "ui/top-level-window.rkt"
         "utilities.rkt")

(provide launch-gui)

(define (launch-gui)

  (define tl/win (new top-level-window%
                      [label "Game Editor"]
                      [x 240] [y 135]
                      [width 960]
                      [height 540]))
  (when (option-maximized) (send tl/win maximize #t))

  (define hpane (new horizontal-pane%
                     [parent tl/win]
                     [stretchable-height #f]))

  (define vpane (new vertical-pane%
                     [parent tl/win]
                     [stretchable-width #t]))

  (define text (new text%))
  (send text lock #t)

  (define (with-unlock-text cb)
    (send text lock #f)
    (cb)
    (send text lock #t))

  (define (insert-text msg)
    (with-unlock-text
      (lambda () (send text insert msg))))

  (define *callback-ns* (make-base-namespace))
  (define (command-callback cmd)
    (printf "Command: \"~a\"\n" cmd)
    (when (> (string-length cmd) 4)
      (if (equal? "sql:" (substring cmd 0 4))
          (let* ([handler (lambda (e) (~a "EX: " e "\n"))]
                 [rows (with-gamedb
                         (lambda (db)
                           (with-handlers [(exn:fail:sql? handler)]
                             (~a (sql-result/s (query db (substring cmd 4))) "\n"))))])
            (send (send tmp get-editor) insert rows))
          (if (equal? "scm:" (substring cmd 0 4))
              (let* ([handler (lambda (e) (~a "EX: " e "\n"))]
                     [result (~a (eval (call-with-input-string (substring cmd 4) read)
                                   *callback-ns*) "\n")])
                (send (send tmp get-editor) insert result))
              #f))))

  (define command (new command-field%
                       [parent vpane]
                       [label #f]
                       [cmd-callback command-callback]))
  (send tl/win set-command-field! command)
  (send command focus)

  (define hpanel (new horizontal-panel%
                      [parent vpane]
                      [border 0]
                      [stretchable-height #t]))

  (define e/cvs (new editor-canvas%
                     [parent hpanel]
                     [label #f]
                     [style '(auto-hscroll auto-vscroll)]))
  (send e/cvs allow-tab-exit #t)
  (send e/cvs set-editor text)
  (send e/cvs set-canvas-background (make-object color% 223 223 223))

  (define tmptxt (new text%))
  (define tmp (new editor-canvas%
                   [parent hpanel]
                   [label #f]))
  (send tmp allow-tab-exit #t)
  (send tmp set-editor tmptxt)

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
      (send tl/win set-status-text "Building…")
      (enable-build-launch #f)
      (build-game insert-text)
      (enable-build-launch #t)
      (send tl/win set-status-text "Ready"))
    (thread sp/thr))
  (define btn-build (new button%
                         [parent hpane]
                         [label "Build"]
                         [callback (lambda (button event)
                                     (queue-callback on-build) (yield))]))

  (define (on-launch)
    (enable-build-launch #f)
    (thread (lambda () (run-tcp-server insert-text)))
    (thread (lambda ()
              (launch-game insert-text)
              (enable-build-launch #t))))
  (define btn-launch (new button%
                          [parent hpane]
                          [label "Launch!"]
                          [callback (lambda (button event)
                                      (queue-callback on-launch) (yield))]))

  (define (enable-build-launch on)
    (send btn-build enable on)
    (send btn-launch enable on))

  (send tl/win create-status-line)
  (send tl/win set-status-text "Ready")

  (send tl/win show #t))
