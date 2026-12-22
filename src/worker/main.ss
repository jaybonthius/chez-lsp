(define protocol-version 1)
(define output-bytes-per-analysis 65536)
(define exit-status-after-exit 71)
(define exit-status-after-reset 70)
(define exit-status-undecodable 65)

(define channel-out #f)
(define channel-mutex (make-mutex))

;; Every message to the server goes through this one writer, because the
;; analysis thread and threads that project code forks all send output.
(define (send-message! json)
  (with-mutex channel-mutex
    (write-frame channel-out (json->bytevector json))))

(define output-mutex (make-mutex))
(define output-id 'null)
(define output-left output-bytes-per-analysis)

(define (begin-output! id)
  (with-mutex output-mutex
    (set! output-id id)
    (set! output-left output-bytes-per-analysis)))

(define (send-output! line)
  (with-mutex output-mutex
    (when (fx> output-left 0)
      (let* ([bv (string->utf8 line)]
             [n (if (fx> (bytevector-length bv) output-left) (utf8-character-start bv output-left) (bytevector-length bv))]
             [line (if (fx= n (bytevector-length bv))
                       line
                       (let ([head (make-bytevector n)])
                         (bytevector-copy! bv 0 head 0 n)
                         (utf8->string head)))])
        (set! output-left (fxmax 0 (fx- output-left (fxmax n 1))))
        (send-message! (list (cons 'type "output") (cons 'id output-id) (cons 'text line)))))))

(define (utf8-character-start bv i)
  (if (and (fx> i 0) (fx= (fxand (bytevector-u8-ref bv i) #xC0) #x80))
      (utf8-character-start bv (fx- i 1))
      i))

(define posters-mutex (make-mutex))
(define pending-posters '())

;; A port's own lock is always taken before the output and channel locks,
;; never after, so they cannot deadlock.
(define (worker-port-maker name)
  (make-line-output-port name send-output!
    (lambda (post!)
      (with-mutex posters-mutex (set! pending-posters (cons post! pending-posters))))))

(define (post-pending-output!)
  (for-each (lambda (post!) (post!)) (with-mutex posters-mutex pending-posters)))

(define (self-test-json outcome) (if (eq? outcome 'ok) "ok" (list (cons 'failed outcome))))

(define (hello-message warning-table library-loading adapter failure)
  (list (cons 'type "hello")
        (cons 'protocol protocol-version)
        (cons 'chezVersion (call-with-values scheme-version-number (lambda (a b c) (format "~a.~a.~a" a b c))))
        (cons 'pid (process-id))
        (cons 'warningTable (self-test-json warning-table))
        (cons 'libraryLoading (self-test-json library-loading))
        (cons 'adapter (self-test-json adapter))
        (cons 'verification (self-test-json (or verification-failure 'ok)))
        (cons 'failure (or failure 'null))))

;; The server compares the canonical texts of two workers as they arrive; a
;; worker that writes faster than the other waits once the server holds
;; this many of its chunks unread, so the server's memory stays bounded.
(define canonical-window 2)
(define canonical-mutex (make-mutex))
(define canonical-readable (make-condition))
(define canonical-id #f)
(define canonical-credit 0)

(define (canonical-sender id)
  (with-mutex canonical-mutex
    (set! canonical-id id)
    (set! canonical-credit canonical-window))
  (lambda (text)
    (with-mutex canonical-mutex
      (let loop ()
        (when (fx= canonical-credit 0)
          (condition-wait canonical-readable canonical-mutex)
          (loop)))
      (set! canonical-credit (fx- canonical-credit 1)))
    (send-message! (list (cons 'type "canonical") (cons 'id id) (cons 'text text)))))

(define (canonical-consumed! id)
  (with-mutex canonical-mutex
    (when (eqv? id canonical-id)
      (set! canonical-credit (fx+ canonical-credit 1))
      (condition-signal canonical-readable))))

(define (failed-result id failure)
  (list (cons 'type "result") (cons 'id id) (cons 'status "failed") (cons 'failure failure)
        (cons 'conditions (vector)) (cons 'files (vector)) (cons 'includes (vector))
        (cons 'absent (vector)) (cons 'recycle #f) (cons 'heapBytes 0)))

;; Only the analysis thread reads or writes it.
(define phase #f)

(define (escape-description call args)
  (case call
    [(exit) (if (null? args) "called exit" (format "called exit with ~{~s~^ ~}" args))]
    [else (format "called ~a" call)]))

;; exit, reset and abort raise nothing, so a catch-all guard in project code
;; cannot stop them, and _exit cannot be intercepted; the report goes out
;; first, so the server learns why at once instead of at its timeout.
(define (escaping call status)
  (lambda args
    (post-pending-output!)
    (let ([what (escape-description call args)])
      (cond
        [(and (pair? phase) (eq? (car phase) 'configure))
         (send-message! (hello-message 'ok 'ok 'ok (format "preload ~a ~a" (cdr phase) what)))]
        [(and (pair? phase) (eq? (car phase) 'analyze))
         (send-message! (failed-result (cdr phase) (format "the analysed code ~a" what)))]))
    (exit-immediately status)))

(define (with-worker-handlers thunk)
  (parameterize ([exit-handler (escaping 'exit exit-status-after-exit)]
                 [reset-handler (escaping 'reset exit-status-after-reset)]
                 [abort-handler (escaping 'abort exit-status-after-reset)])
    (thunk)))

(define (printed-condition c)
  (if (condition? c)
      (call-with-string-output-port (lambda (p) (display-condition c p)))
      (format "~s" c)))

(define (load-preload! settings)
  (for-each
    (lambda (file)
      (set! phase (cons 'configure file))
      (guard (c [#t
                 (post-pending-output!)
                 (send-message! (hello-message 'ok 'ok 'ok (format "preload ~a failed: ~a" file (printed-condition c))))
                 (exit-immediately exit-status-after-reset)])
        (with-worker-handlers
          (lambda ()
            (with-dependency-loading settings (lambda (src name) (void)) (lambda (p) (void)) (lambda (name) (void))
              (lambda ()
                (parameterize ([source-directories
                                (cons (worker-settings-root settings) (worker-settings-library-directories settings))])
                  (observing-preload file (lambda () (load file))))))))))
    (worker-settings-preload settings))
  (set! phase #f))

(define (expander-message outcome)
  (list (cons 'type "expander")
        (cons 'expander (if (symbol? outcome) (symbol->string outcome) (list (cons 'failed outcome))))))

;; A process the loading of a damaged object may have changed is never used,
;; so after any failure the worker reports it and ends.
(define (swap-expander! dir)
  (if dir
      (let ([problem (guard (c [#t (format "loading the patched expander failed: ~a" (printed-condition c))])
                       (install-patched-expander dir))])
        (if problem
            (begin
              (send-message! (expander-message problem))
              (exit-immediately exit-status-after-reset))
            (begin
              (set! expander-patched? #t)
              (send-message! (expander-message 'patched)))))
      (send-message! (expander-message 'stock))))

(define (analysis-loop requests expander-dir)
  (with-worker-handlers
    (lambda ()
      (swap-expander! expander-dir)
      (console-output-port (worker-port-maker 'console))
      (console-error-port (console-output-port))
      (let ([settings (mailbox-take! requests)])
        (load-preload! settings)
        (let* ([saved (save-compiler-parameters)] [warning-table (warning-table-self-test saved)]
               [library-loading (library-loading-self-test)] [adapter (adapter-self-test saved)] [fingerprint (process-fingerprint)])
          (send-message! (hello-message warning-table library-loading adapter #f))
          (let loop ()
            (let ([request (mailbox-take! requests)])
              (set! phase (cons 'analyze (analyze-request-id request)))
              (begin-output! (analyze-request-id request))
              (let ([result (guard (c [#t (post-pending-output!)
                                          (send-message! (failed-result (analyze-request-id request)
                                                           (format "internal error in the worker: ~a" (printed-condition c))))
                                          (exit-immediately exit-status-after-reset)])
                              (if (and (analyze-request-verify? request) (not verification-shapes))
                                  (failed-result (analyze-request-id request)
                                    (format "verification is unavailable: ~a" verification-failure))
                                  (with-worker-handlers (lambda () (run-analysis request settings saved fingerprint)))))])
                (post-pending-output!)
                (send-message! result))
              (set! phase #f)
              (loop))))))))

(define (message-field m key ok?)
  (let ([entry (and (json-object? m) (assq key m))])
    (unless (and entry (ok? (cdr entry))) (exit-immediately exit-status-undecodable))
    (cdr entry)))

(define (string-list? x) (and (vector? x) (for-all string? (vector->list x))))

(define (library-names-field m key)
  (map (lambda (name) (map string->symbol (vector->list name)))
       (vector->list (message-field m key (lambda (x) (and (vector? x) (for-all string-list? (vector->list x))))))))

(define (decode-settings m)
  (unless (eqv? (message-field m 'protocol fixnum?) protocol-version) (exit-immediately exit-status-undecodable))
  (make-worker-settings
    (message-field m 'root string?)
    (vector->list (message-field m 'libraryDirectories string-list?))
    (vector->list (message-field m 'libraryExtensions string-list?))
    (library-names-field m 'ambiguousLibraries)
    (message-field m 'caseSensitive boolean?)
    (message-field m 'undefinedVariableWarnings boolean?)
    (vector->list (message-field m 'preload string-list?))
    (library-names-field m 'documentedLibraries)))

(define (decode-form x)
  (unless (and (vector? x) (fx= (vector-length x) 4)
               (fixnum? (vector-ref x 0)) (fixnum? (vector-ref x 1))
               (fx<= 0 (vector-ref x 0) (vector-ref x 1))
               (member (vector-ref x 2) '("r6rs" "chezscheme"))
               (member (vector-ref x 3) '("fold" "no-fold")))
    (exit-immediately exit-status-undecodable))
  (make-form-span (vector-ref x 0) (vector-ref x 1)
    (string=? (vector-ref x 2) "r6rs") (string=? (vector-ref x 3) "fold")))

(define (decode-rename x)
  (cond
    [(eq? x 'null) #f]
    [(and (vector? x) (fx= (vector-length x) 3) (string? (vector-ref x 1)) (string? (vector-ref x 2))
          (or (eq? (vector-ref x 0) 'null) (string-list? (vector-ref x 0))))
     (list (if (eq? (vector-ref x 0) 'null) #f (map string->symbol (vector->list (vector-ref x 0))))
           (string->symbol (vector-ref x 1))
           (string->symbol (vector-ref x 2)))]
    [else (exit-immediately exit-status-undecodable)]))

(define (decode-analyze m verify?)
  (let ([text (message-field m 'text string?)])
    (let ([forms (map decode-form (vector->list (message-field m 'forms vector?)))])
      (unless (for-all (lambda (f) (fx<= (form-span-end f) (string-length text))) forms)
        (exit-immediately exit-status-undecodable))
      (make-analyze-request
        (message-field m 'id fixnum?)
        (message-field m 'path string?)
        text
        (message-field m 'kind (lambda (k) (member k '("library" "program" "script"))))
        (let ([name (message-field m 'language (lambda (x) (or (eq? x 'null) (string-list? x))))])
          (and (vector? name) (map string->symbol (vector->list name))))
        forms
        (if (assq 'overlays m)
            (map (lambda (o) (cons (vector-ref o 0) (vector-ref o 1)))
                 (vector->list
                   (message-field m 'overlays
                     (lambda (x) (and (vector? x)
                                      (for-all (lambda (o) (and (vector? o) (fx= (vector-length o) 2)
                                                                (string? (vector-ref o 0)) (string? (vector-ref o 1))))
                                               (vector->list x)))))))
            '())
        verify?
        (and verify? (decode-rename (message-field m 'rename (lambda (x) #t))))
        (and (assq 'importedNames m) (message-field m 'importedNames boolean?))))))

;; The message thread only reads, so a preload or an analysis that never
;; returns cannot stop it from seeing the end of its channel. The server's
;; end of the channel exists only in the server, so end of file means the
;; server has gone, however it ended; killing the process group then also
;; ends helpers that project code started.
(define (read-messages in requests)
  (let loop ([configured? #f])
    (let ([frame (guard (c [#t #f]) (read-frame in))])
      (if (or (not frame) (eof-object? frame))
          (process-group-signal! (process-id) signal-kill)
          (let* ([m (guard (c [#t (exit-immediately exit-status-undecodable)]) (json-read-bytevector frame))]
                 [type (message-field m 'type string?)])
            (cond
              [(and (string=? type "configure") (not configured?))
               (mailbox-post! requests (decode-settings m))
               (loop #t)]
              [(and (string=? type "analyze") configured?)
               (mailbox-post! requests (decode-analyze m #f))
               (loop #t)]
              [(and (string=? type "verify") configured?)
               (mailbox-post! requests (decode-analyze m #t))
               (loop #t)]
              [(and (string=? type "consumed") configured?)
               (canonical-consumed! (message-field m 'id fixnum?))
               (loop #t)]
              [(string=? type "exit") (exit-immediately 0)]
              [else (exit-immediately exit-status-undecodable)]))))))

(define (worker-arguments arguments)
  (let loop ([arguments arguments] [memory #f] [expander #f])
    (cond
      [(null? arguments)
       (unless worker-directory (exit-immediately exit-status-undecodable))
       (values memory expander)]
      [(and (string=? (car arguments) "--directory") (pair? (cdr arguments)) (path-absolute? (cadr arguments)))
       (set! worker-directory (cadr arguments))
       (loop (cddr arguments) memory expander)]
      [(string=? (car arguments) "--test-uninstalled-libraries")
       (set! install-library! (lambda (src found) (void)))
       (loop (cdr arguments) memory expander)]
      [(string=? (car arguments) "--test-doctored-shapes")
       (set! expected-shapes (doctored-shapes expected-shapes))
       (loop (cdr arguments) memory expander)]
      [(string=? (car arguments) "--test-doctored-wrap-shapes")
       (set! expected-wrap-shapes (doctored-wrap-shapes expected-wrap-shapes))
       (loop (cdr arguments) memory expander)]
      [(string=? (car arguments) "--test-doctored-code-layout")
       (set! code-layout (doctored-code-layout code-layout))
       (loop (cdr arguments) memory expander)]
      [(string=? (car arguments) "--test-stale-expand")
       (set! stale-expand (current-expand))
       (loop (cdr arguments) memory expander)]
      [(and (string=? (car arguments) "--memory") (pair? (cdr arguments))
            (let ([n (string->number (cadr arguments) 10)]) (and n (exact? n) (integer? n) (> n 0) n)))
       => (lambda (n) (loop (cddr arguments) n expander))]
      [(and (string=? (car arguments) "--expander") (pair? (cdr arguments)))
       (loop (cddr arguments) memory (cadr arguments))]
      [else (exit-immediately exit-status-undecodable)])))

;; The limits come first, through the foreign interface alone, so that an
;; object that loops or allocates while it loads is bounded; the message
;; thread starts before the swap, so such a worker still dies with its
;; server. The swap itself runs on the analysis thread, whose expander it
;; replaces, before anything reads a parameter the swap resets.
(define (run-worker arguments)
  (unless (and (equal? (call-with-values scheme-version-number list) '(10 4 1)) (threaded?))
    (let ([err (transcoded-port (standard-error-port) (native-transcoder))])
      (fprintf err "czlsp-worker needs threaded Chez Scheme 10.4.1, not ~a\n" (scheme-version))
      (flush-output-port err)
      (exit-immediately 2)))
  (let-values ([(memory expander-dir) (worker-arguments arguments)])
    (when memory (set-address-space-limit! memory))
    (disable-core-dumps!)
    (set-oom-score-adjust! 1000)
    ;; A process that project code starts must not inherit the channel.
    (set-close-on-exec! 3)
    (set-close-on-exec! 4)
    (set! channel-out (open-fd-output-port 4))
    (thread-port-maker worker-port-maker)
    (let ([requests (make-mailbox)] [in (open-fd-input-port 3)])
      (fork-guarded-thread 'analysis (lambda () (analysis-loop requests expander-dir))
        (lambda (name c) (exit-immediately exit-status-after-reset)))
      (read-messages in requests))))
