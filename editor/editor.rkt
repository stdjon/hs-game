#lang racket/gui

(require "options.rkt"
         "tcp/server.rkt"
         "utilities.rkt")

(provide launch-gui)

(define (launch-gui)

  (define frame (new frame%
                     [label "Game Editor"]
                     [x 240] [y 135]
                     [width 960]
                     [height 540]))
  (when (option-maximized) (send frame maximize #t))

  (define hpane (new horizontal-pane%
                     [parent frame]
                     [stretchable-height #f]))

  (define vpane (new vertical-pane%
                     [parent frame]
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

  (define textinput (new text-field%
                         [parent vpane]
                         [label #f]
                         [callback (lambda (tf event)
                                     (let ([ev/type (send event get-event-type)])
                                       (when (eq? ev/type 'text-field-enter)
                                         (let ([ed (send tf get-editor)])
                                           (text-command (send ed get-text))
                                           (send ed erase)))))]))
  (define (text-command cmd)
    (printf "Command: ~a\n" cmd))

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

  (define tmp (new editor-canvas%
                   [parent hpanel]
                   [label #f]))
  (send tmp allow-tab-exit #t)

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
      (build-game insert-text)
      (enable-build-launch #t)
      (send frame set-status-text "Ready"))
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

  (send frame create-status-line)
  (send frame set-status-text "Ready")

  (send frame show #t))
