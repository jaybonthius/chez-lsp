(library (lsp-client)
  (export
    ;; starting and stopping
    start-server client? client-pid client-stderr close-client-input! await-exit stop-server!
    kill-server!
    ;; sending
    send-bytes! send-json! notify send-request request initialize! respond-to!
    ;; receiving
    client-received await-message await-response await-diagnostics await-quiet publications sync
    analyses-sent analyses-after-polls
    response-result response-error-code
    ;; documents
    open-document! change-document! close-document! full-change range-change
    ;; values
    field)
  (import (chezscheme) (lsp json) (lsp framing) (analysis threads)
          (analysis posix))

  (define server-program "build/bin/czlsp.so")
  (define default-wait 10)

  (define-record-type client
    (nongenerative) (sealed #t)
    (fields pid input messages exits stderr-lock stderr-text
            (mutable log) (mutable next-id) (mutable status)))

  (define (fork-daemon thunk)
    (fork-thread
      (lambda ()
        (guard (c [#t (display-condition c (console-error-port)) (newline (console-error-port))])
          (thunk)))))

  (define start-server
    (case-lambda
      [() (start-server '("--test"))]
      [(arguments) (start-server arguments server-program)]
      [(arguments program) (start-server arguments program '())]
      [(arguments program launcher)
       (let-values ([(in-ours in-theirs) (make-socket-pair)]
                    [(out-ours out-theirs) (make-socket-pair)]
                    [(err-ours err-theirs) (make-socket-pair)])
         (let ([pid (spawn-process (if (null? launcher) (self-executable-path) (car launcher))
                      (append launcher (list (self-executable-path) "-q" "--program" program) arguments)
                      (list (cons 0 in-theirs) (cons 1 out-theirs) (cons 2 err-theirs))
                      (current-directory))])
           (for-each close-fd (list in-theirs out-theirs err-theirs))
           (let ([c (make-client pid (open-fd-output-port in-ours) (make-mailbox) (make-mailbox)
                      (make-mutex) (open-output-string) '() 1 #f)])
             (fork-daemon
               (lambda ()
                 (let ([port (open-fd-input-port out-ours)])
                   (let loop ()
                     (let ([frame (guard (e [(framing-error? e) (vector 'framing-error (condition-message e))])
                                    (read-frame port))])
                       (cond
                         [(eof-object? frame) (mailbox-post! (client-messages c) 'end)]
                         [(vector? frame) (mailbox-post! (client-messages c) frame)]
                         [else
                          (mailbox-post! (client-messages c) (json-read-bytevector frame))
                          (loop)]))))))
             (fork-daemon
               (lambda ()
                 (let ([port (open-fd-input-port err-ours)])
                   (let loop ()
                     (let ([bv (get-bytevector-some port)])
                       (unless (eof-object? bv)
                         (with-mutex (client-stderr-lock c)
                           (put-string (client-stderr-text c) (utf8->string bv)))
                         (loop)))))))
             (fork-daemon
               (lambda ()
                 (let ([status (process-wait-exit pid)])
                   (process-reap! pid)
                   (mailbox-post! (client-exits c) status))))
             c)))]))

  ;; Reading the string port empties it, so its text is put back.
  (define (client-stderr c)
    (with-mutex (client-stderr-lock c)
      (let ([s (get-output-string (client-stderr-text c))])
        (put-string (client-stderr-text c) s)
        s)))

  (define (send-bytes! c bv)
    (put-bytevector (client-input c) bv)
    (flush-output-port (client-input c)))

  (define (send-json! c json)
    (write-frame (client-input c) (json->bytevector json)))

  (define (close-client-input! c) (close-port (client-input c)))

  (define (notify c method params)
    (send-json! c (list (cons 'jsonrpc "2.0") (cons 'method method) (cons 'params params))))

  (define (send-request c method params)
    (let ([id (client-next-id c)])
      (client-next-id-set! c (+ id 1))
      (send-json! c (list (cons 'jsonrpc "2.0") (cons 'id id) (cons 'method method) (cons 'params params)))
      id))

  (define (field json . keys)
    (fold-left (lambda (x key) (and (pair? x) (cond [(assq key x) => cdr] [else #f]))) json keys))

  (define (client-received c) (reverse (client-log c)))

  (define (pump! c deadline)
    (let ([m (mailbox-take! (client-messages c) deadline)])
      (cond
        [(mailbox-timeout? m) #f]
        [else (client-log-set! c (cons m (client-log c))) #t])))

  (define await-message
    (case-lambda
      [(c ok?) (await-message c ok? default-wait)]
      [(c ok? seconds)
       (let ([deadline (deadline-after seconds)])
         (let loop ()
           (cond
             [(find ok? (client-received c)) => (lambda (m) m)]
             [(pump! c deadline) (loop)]
             [else (errorf 'await-message "no matching message within ~a s; received ~s" seconds
                     (client-received c))])))]))

  (define (await-quiet c seconds)
    (let loop ()
      (when (pump! c (deadline-after seconds)) (loop))))

  (define (await-response c id)
    (await-message c (lambda (m) (and (pair? m) (assq 'id m) (equal? (field m 'id) id)
                                      (or (assq 'result m) (assq 'error m))))))

  (define (request c method params)
    (await-response c (send-request c method params)))

  (define (response-result r) (field r 'result))
  (define (response-error-code r) (field r 'error 'code))

  (define (publications c uri)
    (map (lambda (m) (field m 'params))
         (filter (lambda (m) (and (pair? m) (equal? (field m 'method) "textDocument/publishDiagnostics")
                                  (equal? (field m 'params 'uri) uri)))
                 (client-received c))))

  (define (await-diagnostics c uri version)
    (field
      (await-message c
        (lambda (m)
          (and (pair? m) (equal? (field m 'method) "textDocument/publishDiagnostics")
               (equal? (field m 'params 'uri) uri)
               (equal? (field m 'params 'version) version))))
      'params))

  (define (sync c) (request c "czlsp/sync" '()))

  (define (analyses-sent c) (field (response-result (request c "czlsp/test/index" '())) 'analyses))

  ;; A report of a file that is in no project makes the server look for
  ;; changes at once.
  (define (analyses-after-polls c n)
    (unless (= n 0)
      (notify c "workspace/didChangeWatchedFiles"
        (list (cons 'changes (vector (list (cons 'uri "file:///nonexistent/polled.ss") (cons 'type 2))))))
      (sync c)
      (analyses-after-polls c (- n 1)))
    (analyses-sent c))

  (define initialize!
    (case-lambda
      [(c) (initialize! c '())]
      [(c capabilities) (initialize! c capabilities '())]
      [(c capabilities folders)
       (let ([r (request c "initialize"
                  (append
                    (list (cons 'processId 'null) (cons 'rootUri 'null) (cons 'capabilities capabilities))
                    (if (null? folders)
                        '()
                        (list (cons 'workspaceFolders
                                (list->vector (map (lambda (uri) (list (cons 'uri uri) (cons 'name uri))) folders)))))))])
         (notify c "initialized" '())
         r)]))

  (define (respond-to! c id result)
    (send-json! c (list (cons 'jsonrpc "2.0") (cons 'id id) (cons 'result result))))

  (define (open-document! c uri version text)
    (notify c "textDocument/didOpen"
      (list (cons 'textDocument
              (list (cons 'uri uri) (cons 'languageId "scheme") (cons 'version version) (cons 'text text))))))

  (define (change-document! c uri version . changes)
    (notify c "textDocument/didChange"
      (list (cons 'textDocument (list (cons 'uri uri) (cons 'version version)))
            (cons 'contentChanges (list->vector changes)))))

  (define (close-document! c uri)
    (notify c "textDocument/didClose" (list (cons 'textDocument (list (cons 'uri uri))))))

  (define (full-change text) (list (cons 'text text)))

  (define (range-change start-line start-character end-line end-character text)
    (list (cons 'range (list (cons 'start (list (cons 'line start-line) (cons 'character start-character)))
                             (cons 'end (list (cons 'line end-line) (cons 'character end-character)))))
          (cons 'text text)))

  (define (poll-exit! c seconds)
    (or (client-status c)
        (let ([status (mailbox-take! (client-exits c) (deadline-after seconds))])
          (and (not (mailbox-timeout? status))
               (begin (client-status-set! c status) status)))))

  (define await-exit
    (case-lambda
      [(c) (await-exit c default-wait)]
      [(c seconds)
       (or (poll-exit! c seconds)
           (errorf 'await-exit "the server did not exit within ~a s" seconds))]))

  (define (kill-server! c)
    (unless (client-status c)
      (guard (e [(posix-error? e) #f]) (process-group-signal! (client-pid c) signal-kill))
      (await-exit c)))

  ;; Ends the server however the test left it, so no test leaves a process
  ;; behind.
  (define (stop-server! c)
    (unless (poll-exit! c 0)
      (guard (e [#t (kill-server! c)])
        (send-request c "shutdown" 'null)
        (notify c "exit" 'null)
        (await-exit c 5)))
    (kill-server! c)))
