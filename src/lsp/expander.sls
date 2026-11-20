(library (lsp expander)
  (export
    ;; finding or building the patched expander
    look-up-expander build-expander!
    expander-ready? expander-ready-directory
    expander-build? expander-build-key expander-build-after-failure?
    expander-refused? expander-refused-reason
    ;; checking an entry before it is loaded
    expander-path-problem
    ;; failure accounting
    set-expander-entry-aside! remove-failed-expander-entries! write-expander-marker!)
  (import (chezscheme) (analysis posix) (analysis text) (analysis threads))

  (include "include/expander-cache.ss")

  (define-record-type expander-ready (nongenerative) (sealed #t) (fields directory))
  (define-record-type expander-build (nongenerative) (sealed #t) (fields source cache key after-failure?))
  (define-record-type expander-refused (nongenerative) (sealed #t) (fields reason))

  (define (beside program name) (join-path (path-parent program) name))

  (define (marker-path cache key) (join-path cache (string-append key ".does-not-work")))

  (define (failed-entries cache key)
    (let ([prefix (string-append key ".failed-")])
      (map (lambda (name) (join-path cache name))
           (filter (lambda (name)
                     (and (fx> (string-length name) (string-length prefix))
                          (string=? (substring name 0 (string-length prefix)) prefix)))
                   (guard (c [(i/o-error? c) '()]) (directory-list cache))))))

  (define (marker-reason path)
    (let ([d (guard (c [#t #f]) (call-with-input-file path get-datum))])
      (if (and (list? d) (assq 'reason d) (assq 'date d))
          (format "~a (~a)" (cadr (assq 'reason d)) (cadr (assq 'date d)))
          "an earlier session recorded that it failed")))

  ;; Runs on a pool thread: it reads the cache and hashes the executable,
  ;; the boot files and the expander's sources.
  (define (look-up-expander program)
    (let ([src (beside program "expander-src")] [cache (expander-cache-directory)])
      (cond
        [(not cache) (make-expander-refused "no cache directory: neither XDG_CACHE_HOME nor HOME is set")]
        [(not (expander-architecture))
         (make-expander-refused (format "machine type ~a is not supported" (machine-type)))]
        [(pair? (missing-expander-sources src))
         (make-expander-refused (format "the expander's sources are incomplete; missing ~a"
                                  (car (missing-expander-sources src))))]
        [else
         (guard (c [(or (i/o-error? c) (posix-error? c))
                    (make-expander-refused
                      (format "the expander cache ~a cannot be used: ~a" cache
                        (call-with-string-output-port (lambda (p) (display-condition c p)))))])
           (ensure-directory! cache)
           (let ([problem (expander-path-problem cache #f (effective-user-id))])
             (if problem
                 (make-expander-refused (format "the expander cache is not safe to load from: ~a" problem))
                 (let* ([key (expander-key src (self-executable-path))]
                        [entry (join-path cache key)]
                        [marker (marker-path cache key)])
                   (cond
                     [(file-exists? marker)
                      (make-expander-refused
                        (format "the patched expander does not work with this Chez: ~a; delete ~a to try again"
                          (marker-reason marker) marker))]
                     [(file-exists? entry)
                      (let ([problem (expander-path-problem cache entry (effective-user-id))])
                        (if problem
                            (make-expander-refused (format "the expander entry is not safe to load: ~a" problem))
                            (make-expander-ready entry)))]
                     [else (make-expander-build src cache key (pair? (failed-entries cache key)))])))))])))

  (define build-timeout 60)
  (define build-output-limit 65536)

  (define (read-output-later fd)
    (let ([result (make-mailbox)])
      (fork-thread
        (lambda ()
          (let ([port (open-fd-input-port fd)] [out (open-output-string)])
            (let loop ([left build-output-limit])
              (let ([bv (guard (c [(i/o-error? c) (eof-object)]) (get-bytevector-some port))])
                (unless (eof-object? bv)
                  (when (fx> left 0) (put-string out (utf8->string bv)))
                  (loop (fx- left (bytevector-length bv))))))
            (close-port port)
            (mailbox-post! result (get-output-string out)))))
      result))

  ;; Runs on a pool thread. The build loads Chez's build preamble into the
  ;; process that compiles, so it is a process of its own, limited and killed
  ;; like a worker.
  (define (build-expander! program build memory directory)
    (let-values ([(ours theirs) (make-socket-pair)])
      (let* ([null (open-null-fd)]
             [pid (dynamic-wind
                    void
                    (lambda ()
                      (spawn-process (self-executable-path)
                        (list "scheme" "-q" "--program" (beside program "chez-lsp-build-expander.so")
                              "--memory" (number->string memory)
                              (expander-build-source build) (expander-build-cache build))
                        (list (cons 0 null) (cons 1 theirs) (cons 2 theirs))
                        directory))
                    (lambda () (close-fd null) (close-fd theirs)))]
             [output (read-output-later ours)]
             [deadline (deadline-after build-timeout)])
        (let loop ()
          (let ([status (process-poll-exit pid)])
            (cond
              [status
               (guard (c [(posix-error? c) (void)]) (process-group-signal! pid signal-kill))
               (process-reap! pid)
               (let ([text (mailbox-take! output)])
                 (and (not (eqv? (exit-status-code status) 0))
                      (format "building the patched expander failed~a: ~a"
                        (if (exit-status-signal status) (format " (signal ~a)" (exit-status-signal status)) "")
                        text)))]
              [(deadline-passed? deadline)
               (guard (c [(posix-error? c) (void)]) (process-group-signal! pid signal-kill))
               (loop)]
              [else (sleep (make-time 'time-duration 20000000 0)) (loop)]))))))

  ;; The next session builds the entry once more; the name keeps the
  ;; failed entry beside the key so a later failure of the rebuilt one can
  ;; be told apart from a first failure.
  (define (set-expander-entry-aside! entry)
    (let ([aside (format "~a.failed-~a" entry (process-id))])
      (delete-tree! aside)
      (guard (c [(posix-error? c) (delete-tree! entry)])
        (unless (rename-path! entry aside) (delete-tree! entry)))))

  (define (remove-failed-expander-entries! entry)
    (for-each delete-tree! (failed-entries (path-parent entry) (path-last entry))))

  (define (write-expander-marker! entry reason)
    (let ([marker (marker-path (path-parent entry) (path-last entry))])
      (call-with-output-file marker
        (lambda (out)
          (write (list (list 'reason reason) (list 'date (date-and-time))) out)
          (newline out))
        'replace))))
