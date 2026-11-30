(library (lsp worker)
  (export
    ;; starting, using and stopping a worker
    worker-program-beside start-worker worker-analyze! worker-verify! worker-consumed! worker-begin-check! worker-end-check!
    worker-recycle! worker-kill! remove-stale-worker-directories! remove-worker-directories! worker-directory
    ;; what its owner reads
    worker? worker-id worker-pid worker-config worker-layout worker-expander worker-expander-outcome worker-state
    worker-deadline worker-runs worker-loaded-files worker-absent-files worker-exit-status worker-configured-for?
    ;; events and what they mean to the owner
    worker-event? worker-event-worker worker-event-kind worker-event-payload worker-event-field
    event-kind event-kind-set
    worker-handle-event! worker-handle-deadline!
    worker-outcome? worker-outcome-kind worker-outcome-result worker-outcome-reason worker-outcome-crash?
    outcome-kind outcome-kind-set)
  (import (chezscheme) (analysis posix) (lsp framing) (lsp json)
          (analysis threads) (analysis config) (analysis project) (lsp docs))

  (define-enumeration event-kind (expander hello output canonical result closed exited protocol-error)
    event-kind-set)

  (define-record-type worker-event
    (nongenerative) (sealed #t)
    (fields worker kind payload))

  ;; A patched expander that fails to load or to report in time, and a
  ;; fault under it, are no certain crash of the project's code, so each is
  ;; an outcome of its own for the owner to judge.
  (define-enumeration outcome-kind (ready finished retry failed expander-failed expander-timed-out patched-fault)
    outcome-kind-set)

  (define-record-type worker-outcome
    (nongenerative) (sealed #t)
    (fields kind result reason crash?))

  ;; The worker runs project code, so no field of its messages can be relied
  ;; on to be there.
  (define (worker-event-field e key default)
    (let ([payload (worker-event-payload e)])
      (cond
        [(and (pair? payload) (assq key payload)) => cdr]
        [else default])))

  ;; The descriptors of the server's ends. Each is closed by the one thread
  ;; that uses it, and shut down by the owner only while it is still open,
  ;; under the lock, so a shutdown can never reach a descriptor number that
  ;; was closed and reused.
  (define-record-type channel
    (nongenerative) (sealed #t)
    (fields mutex (mutable to-worker) (mutable from-worker) (mutable errors)))

  ;; Only a worker with a duty, waiting while it starts or is checked for an
  ;; analysis and analysing while one runs, reports its death as a failed
  ;; analysis; a worker its owner expects nothing of dies quietly.
  (define-record-type worker
    (nongenerative) (sealed #t)
    (fields id pid config layout expander configuration log writer-mailbox channel error-budget
            (mutable state) (mutable deadline) (mutable duty) (mutable request-id) (mutable file-changes)
            (mutable timeout) (mutable runs) (mutable heap-bytes) (mutable loaded-files) (mutable absent-files)
            (mutable exit-status) (mutable reaped?) (mutable closed?) (mutable expander-outcome) (mutable killed?)
            directory))

  (define next-worker-id 0)

  (define worker-frame-limit (* 64 1024 1024))
  (define worker-string-limit (* 1024 1024))
  (define error-bytes-per-analysis 65536)

  (define expander-timeout 5)
  (define hello-timeout 10)
  (define stop-grace 2)

  ;; A worker's death and the end of its channel are seen by two threads, in
  ;; either order; a channel that ends while the worker still runs is blamed
  ;; on the worker only if the worker has not died within this time.
  (define closing-grace 0.2)

  ;; A file that changes again while the retry reads it is changing all the
  ;; time, or is changed by the analysis itself.
  (define file-change-retries 1)

  ;; A worker writes its temporary files only in a directory its owner
  ;; makes for it and removes when it reaps it, so a worker killed at any
  ;; point leaves nothing behind. Those directories are in one the owning
  ;; process keeps locked while it has workers, so one that a process killed
  ;; before its cleanup left behind is unlocked and is removed by the next.
  (define scratch-prefix "cz-scratch-")
  (define scratch-mutex (make-mutex))

  (define-record-type scratch
    (nongenerative) (sealed #t)
    (fields path fd (mutable workers)))

  (define current-scratch #f)

  (define (scratch-base)
    (let ([t (getenv "TMPDIR")]) (if (and t (path-absolute? t)) t "/tmp")))

  ;; Another process's removal of stale directories can take a directory
  ;; between its making and its locking, so it is made again.
  (define (new-scratch)
    (let loop ()
      (let* ([dir (make-temporary-directory (string-append (scratch-base) "/" scratch-prefix))]
             [fd (lock-directory dir #t)])
        (if (and fd (file-status dir))
            (make-scratch dir fd 0)
            (begin (when fd (close-fd fd)) (loop))))))

  (define (make-worker-directory!)
    (with-mutex scratch-mutex
      (let ([sc (or current-scratch (let ([sc (new-scratch)]) (set! current-scratch sc) sc))])
        (let ([dir (make-temporary-directory (string-append (scratch-path sc) "/worker-"))])
          (scratch-workers-set! sc (fx+ (scratch-workers sc) 1))
          dir))))

  (define (close-scratch!)
    (guard (c [(or (posix-error? c) (i/o-error? c)) (void)]) (delete-tree! (scratch-path current-scratch)))
    (close-fd (scratch-fd current-scratch))
    (set! current-scratch #f))

  ;; The owner's own directory goes with its last worker, so a process that
  ;; reaps its workers leaves nothing however it then ends.
  (define (remove-worker-directory! dir)
    (with-mutex scratch-mutex
      (guard (c [(or (posix-error? c) (i/o-error? c)) (void)]) (delete-tree! dir))
      (when (and current-scratch (string=? (path-parent dir) (scratch-path current-scratch)))
        (let ([n (fx- (scratch-workers current-scratch) 1)])
          (if (fx= n 0)
              (close-scratch!)
              (scratch-workers-set! current-scratch n))))))

  ;; Only a name mkdtemp could have made with the prefix is taken for one,
  ;; so an unrelated directory is never removed.
  (define (scratch-name? name)
    (let ([n (string-length scratch-prefix)])
      (and (fx= (string-length name) (fx+ n 6))
           (string=? scratch-prefix (substring name 0 n))
           (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c)))
                    (string->list (substring name n (string-length name)))))))

  (define (remove-stale-worker-directories!)
    (let ([base (scratch-base)] [me (effective-user-id)])
      (for-each
        (lambda (name)
          (let ([p (string-append base "/" name)])
            (when (scratch-name? name)
              (guard (c [(or (posix-error? c) (i/o-error? c)) (void)])
                (let ([st (file-status p)])
                  (when (and st (eq? (file-status-type st) 'directory) (eqv? (file-status-owner st) me))
                    (let ([fd (lock-directory p #f)])
                      (when fd
                        (dynamic-wind void (lambda () (delete-tree! p)) (lambda () (close-fd fd)))))))))))
        (guard (c [(i/o-error? c) '()]) (directory-list base)))))

  ;; An owner that ends with workers it has killed but not yet reaped
  ;; calls this, so their directories go too.
  (define (remove-worker-directories!)
    (with-mutex scratch-mutex
      (when current-scratch (close-scratch!))))

  (define (worker-program-beside program)
    (unless (string? program) (assertion-violationf 'worker-program-beside "~s is not a path" program))
    (let ([dir (path-parent program)])
      (string-append (if (or (string=? dir "") (not (path-absolute? dir)))
                         (let ([cwd (current-directory)])
                           (if (string=? dir "") cwd (string-append cwd "/" dir)))
                         dir)
                     "/czlsp-worker.so")))

  (define (configure-message config layout)
    (let ([lint (config-lint config)])
      (list (cons 'type "configure")
            (cons 'protocol 1)
            (cons 'root (config-root config))
            (cons 'libraryDirectories (list->vector (project-layout-library-directories layout)))
            (cons 'libraryExtensions (list->vector (project-layout-library-extensions layout)))
            (cons 'ambiguousLibraries
              (list->vector (map (lambda (entry) (list->vector (car entry))) (project-layout-ambiguous layout))))
            (cons 'caseSensitive (config-case-sensitive? config))
            (cons 'undefinedVariableWarnings (lint-settings-undefined-variable-warnings? lint))
            (cons 'preload (list->vector (config-preload config)))
            (cons 'documentedLibraries
              (list->vector (map (lambda (name) (list->vector (map symbol->string name))) (documented-libraries))))
            (cons 'limits (list (cons 'memory (worker-limits-memory (config-worker-limits config)))
                                (cons 'outputBytes 65536))))))

  (define (worker-configured-for? w config layout)
    (check-worker 'worker-configured-for? w)
    (equal? (worker-configuration w) (configure-message config layout)))

  (define (close-channel-port! ch get set port)
    (with-mutex (channel-mutex ch)
      (when (get ch)
        (guard (c [(i/o-error? c) (void)]) (close-port port))
        (set ch #f))))

  (define (start-thread! name thunk on-failure)
    (fork-guarded-thread name thunk (lambda (name c) (on-failure c))))

  (define (condition-text c)
    (if (condition? c)
        (call-with-string-output-port (lambda (p) (display-condition c p)))
        (format "~s" c)))

  (define start-worker
    (case-lambda
      [(program config layout expander events log)
       (start-worker program config layout expander events log '())]
      [(program config layout expander events log arguments)
       (spawn-worker program config layout expander events log arguments)]))

  (define (spawn-worker program config layout expander events log arguments)
    (unless (config? config) (assertion-violationf 'start-worker "~s is not a configuration" config))
    (unless (project-layout? layout) (assertion-violationf 'start-worker "~s is not a project layout" layout))
    (unless (or (not expander) (string? expander)) (assertion-violationf 'start-worker "~s is not a directory" expander))
    (unless (mailbox? events) (assertion-violationf 'start-worker "~s is not a mailbox" events))
    (unless (procedure? log) (assertion-violationf 'start-worker "~s is not a procedure" log))
    (unless (and (list? arguments) (andmap string? arguments))
      (assertion-violationf 'start-worker "~s is not a list of arguments" arguments))
    (let-values ([(to-ours to-theirs) (make-socket-pair)]
                 [(from-ours from-theirs) (make-socket-pair)]
                 [(errors-ours errors-theirs) (make-socket-pair)])
      (let* ([directory (make-worker-directory!)]
             [pid (guard (c [#t (for-each close-fd (list to-ours from-ours errors-ours)) (remove-worker-directory! directory) (raise c)])
                    (dynamic-wind
                      void
                      (lambda ()
                        (let ([null (open-null-fd)])
                          (dynamic-wind
                            void
                            (lambda ()
                              (spawn-process (self-executable-path)
                                (append (list "scheme" "-q" "--program" program
                                              "--memory" (number->string (worker-limits-memory (config-worker-limits config)))
                                              "--directory" directory)
                                        (if expander (list "--expander" expander) '())
                                        arguments)
                                (list (cons 0 null) (cons 1 null) (cons 2 errors-theirs) (cons 3 to-theirs) (cons 4 from-theirs))
                                (config-root config)))
                            (lambda () (close-fd null)))))
                      (lambda () (for-each close-fd (list to-theirs from-theirs errors-theirs)))))]
             [ch (make-channel (make-mutex) to-ours from-ours errors-ours)]
             [w (begin
                  (set! next-worker-id (+ next-worker-id 1))
                  (make-worker next-worker-id pid config layout expander (configure-message config layout) log
                    (make-mailbox) ch (box error-bytes-per-analysis)
                    'starting (deadline-after (if expander expander-timeout hello-timeout)) 'waiting 0 0 #f 0 0 '() '() #f #f #f #f #f
                    directory))])
        (define (post! kind payload) (mailbox-post! events (make-worker-event w kind payload)))
        (define (protocol-error! c) (post! (event-kind protocol-error) (condition-text c)))
        (start-thread! 'worker-writer
          (lambda ()
            (let ([port (open-fd-output-port to-ours)])
              (guard (c [(i/o-error? c) (void)])
                (let loop ()
                  (let ([m (mailbox-take! (worker-writer-mailbox w))])
                    (unless (mailbox-timeout? m)
                      (write-frame port (json->bytevector m))
                      (loop)))))
              (close-channel-port! ch channel-to-worker channel-to-worker-set! port)))
          protocol-error!)
        (start-thread! 'worker-reader
          (lambda ()
            (let ([port (open-fd-input-port from-ours)])
              (parameterize ([frame-max-length worker-frame-limit] [json-max-string-length worker-string-limit])
                (let loop ()
                  (let ([m (guard (c [(or (framing-error? c) (json-error? c) (i/o-error? c)) c])
                             (let ([frame (read-frame port)])
                               (if (eof-object? frame) frame (json-read-bytevector frame))))])
                    (cond
                      [(eof-object? m) (post! (event-kind closed) #f)]
                      [(condition? m) (protocol-error! m)]
                      [(and (json-object? m) (assq 'type m) (member (cdr (assq 'type m)) '("expander" "hello" "output" "canonical" "result")))
                       (post! (string->symbol (cdr (assq 'type m))) m)
                       (loop)]
                      [else
                       (post! (event-kind protocol-error)
                         (let ([s (format "~s" m)]) (if (fx> (string-length s) 200) (substring s 0 200) s)))]))))
              (close-channel-port! ch channel-from-worker channel-from-worker-set! port)))
          protocol-error!)
        (start-thread! 'worker-errors
          (lambda ()
            (let ([port (open-fd-input-port errors-ours)] [budget (worker-error-budget w)])
              (define (log-line! bv start end)
                (let ([line (make-bytevector (fx- end start))])
                  (bytevector-copy! bv start line 0 (fx- end start))
                  (log (format "worker ~a: ~a" pid (utf8->string line)))))
              ;; A chunk can end inside a character, so bytes are split into
              ;; lines before they are decoded.
              (let loop ([partial (make-bytevector 0)] [warned? #f])
                (let ([chunk (guard (c [(i/o-error? c) (eof-object)]) (get-bytevector-some port))])
                  (if (eof-object? chunk)
                      (unless (fx= (bytevector-length partial) 0) (log-line! partial 0 (bytevector-length partial)))
                      (let ([left (unbox budget)])
                        (set-box! budget (- left (bytevector-length chunk)))
                        (if (<= left 0)
                            (begin
                              (unless warned? (log (format "worker ~a: further standard error output of this analysis is discarded" pid)))
                              (loop (make-bytevector 0) #t))
                            (let ([bv (let ([bv (make-bytevector (fx+ (bytevector-length partial) (bytevector-length chunk)))])
                                        (bytevector-copy! partial 0 bv 0 (bytevector-length partial))
                                        (bytevector-copy! chunk 0 bv (bytevector-length partial) (bytevector-length chunk))
                                        bv)])
                              (let split ([start 0] [i 0])
                                (cond
                                  [(fx= i (bytevector-length bv))
                                   (let ([rest (make-bytevector (fx- i start))])
                                     (bytevector-copy! bv start rest 0 (fx- i start))
                                     (loop rest #f))]
                                  [(fx= (bytevector-u8-ref bv i) 10)
                                   (log-line! bv start i)
                                   (split (fx+ i 1) (fx+ i 1))]
                                  [else (split start (fx+ i 1))]))))))))
              (close-channel-port! ch channel-errors channel-errors-set! port)))
          protocol-error!)
        (start-thread! 'worker-waiter
          (lambda () (post! (event-kind exited) (process-wait-exit pid)))
          protocol-error!)
        (mailbox-post! (worker-writer-mailbox w) (worker-configuration w))
        w)))

  (define (check-worker who w)
    (unless (worker? w) (assertion-violationf who "~s is not a worker" w)))

  (define (limits-of w) (config-worker-limits (worker-config w)))

  (define worker-analyze!
    (case-lambda
      [(w request file-changes) (worker-analyze! w request file-changes #f)]
      [(w request file-changes timeout) (analyze! 'worker-analyze! "analyze" w request file-changes timeout)]))

  ;; The worker waits for worker-consumed! once two of its canonical chunks
  ;; are unconsumed, so the owner never holds more.
  (define (worker-verify! w request)
    (analyze! 'worker-verify! "verify" w request 0 #f))

  (define (worker-consumed! w)
    (check-worker 'worker-consumed! w)
    (mailbox-post! (worker-writer-mailbox w) (list (cons 'type "consumed") (cons 'id (worker-request-id w)))))

  (define (analyze! who type w request file-changes timeout)
    (check-worker who w)
    (unless (memq (worker-state w) '(ready checking))
      (assertion-violationf who "worker ~a is ~a, not ready" (worker-id w) (worker-state w)))
    (unless (and (list? request) (for-all pair? request))
      (assertion-violationf who "~s is not an analysis request" request))
    (unless (and (fixnum? file-changes) (fx>= file-changes 0))
      (assertion-violationf who "~s is not a count" file-changes))
    (unless (or (not timeout) (and (real? timeout) (> timeout 0)))
      (assertion-violationf who "~s is not a timeout" timeout))
    (let ([id (+ (worker-request-id w) 1)] [timeout (or timeout (worker-limits-timeout (limits-of w)))])
      (worker-request-id-set! w id)
      (worker-file-changes-set! w file-changes)
      (worker-timeout-set! w timeout)
      (worker-duty-set! w 'analysing)
      (worker-state-set! w 'busy)
      (worker-deadline-set! w (deadline-after timeout))
      (set-box! (worker-error-budget w) error-bytes-per-analysis)
      (mailbox-post! (worker-writer-mailbox w) (cons* (cons 'type type) (cons 'id id) request))))

  (define (worker-begin-check! w)
    (check-worker 'worker-begin-check! w)
    (unless (eq? (worker-state w) 'ready)
      (assertion-violationf 'worker-begin-check! "worker ~a is ~a, not ready" (worker-id w) (worker-state w)))
    (worker-state-set! w 'checking)
    (worker-duty-set! w 'waiting))

  (define (worker-end-check! w)
    (check-worker 'worker-end-check! w)
    (when (eq? (worker-state w) 'checking)
      (worker-state-set! w 'ready)
      (worker-duty-set! w #f)))

  (define (stop! w)
    (worker-state-set! w 'stopping)
    (worker-deadline-set! w (deadline-after stop-grace))
    (mailbox-post! (worker-writer-mailbox w) (list (cons 'type "exit"))))

  ;; A busy worker cannot be stopped cooperatively: its run may be inside a
  ;; dependency's load, so it is killed with its process group.
  (define (worker-recycle! w)
    (check-worker 'worker-recycle! w)
    (case (worker-state w)
      [(busy starting) (worker-kill! w)]
      [(ready checking) (worker-duty-set! w #f) (stop! w)]
      [else (void)]))

  ;; A reaped pid may already belong to another process, and so may one
  ;; whose status is unknown because the kernel reaped it.
  (define (kill! w)
    (unless (eq? (worker-state w) 'dead)
      (unless (or (worker-reaped? w) (and (worker-exit-status w) (not (exit-status? (worker-exit-status w)))))
        (guard (c [(posix-error? c) (void)])
          (process-group-signal! (worker-pid w) signal-kill)))
      (worker-killed?-set! w #t)
      (worker-state-set! w 'killed)
      (worker-deadline-set! w #f)))

  ;; Only the thread that handles the worker's events may call this, because
  ;; it alone knows whether the worker was reaped. The owner gives up the
  ;; analysis, so the worker's death is no failure.
  (define (worker-kill! w)
    (check-worker 'worker-kill! w)
    (kill! w)
    (worker-duty-set! w #f))

  (define (release! w)
    (let ([ch (worker-channel w)])
      (with-mutex (channel-mutex ch)
        (for-each (lambda (fd) (when fd (guard (c [(posix-error? c) (void)]) (shutdown-fd fd))))
          (list (channel-to-worker ch) (channel-from-worker ch) (channel-errors ch)))))
    (mailbox-close! (worker-writer-mailbox w)))

  ;; The group is killed before the leader is reaped, so helpers that
  ;; project code left behind die and no signal can reach a reused pid.
  (define (exited! w status)
    (worker-exit-status-set! w (or status 'unknown))
    (worker-state-set! w 'dead)
    (worker-deadline-set! w #f)
    (release! w)
    (when status
      (guard (c [(posix-error? c) (void)]) (process-group-signal! (worker-pid w) signal-kill))
      (process-reap! (worker-pid w)))
    (worker-reaped?-set! w #t)
    (remove-worker-directory! (worker-directory w)))

  (define (signal-name n)
    (case n
      [(1) "SIGHUP"] [(2) "SIGINT"] [(6) "SIGABRT"] [(9) "SIGKILL"] [(11) "SIGSEGV"] [(13) "SIGPIPE"]
      [(15) "SIGTERM"] [else (format "signal ~a" n)]))

  (define (death-reason w)
    (let ([status (worker-exit-status w)])
      (cond
        [(not (exit-status? status)) "the worker ended with an unknown status"]
        [(eqv? (exit-status-signal status) 6)
         (format "the worker ran out of memory (limit ~a MiB)"
           (quotient (worker-limits-memory (limits-of w)) (* 1024 1024)))]
        [(exit-status-signal status) (format "the worker was killed by ~a" (signal-name (exit-status-signal status)))]
        [(eqv? (exit-status-code status) 65) "the worker could not decode a message"]
        [else (format "the worker exited with status ~a" (exit-status-code status))])))

  (define (failed reason crash?) (make-worker-outcome (outcome-kind failed) #f reason crash?))

  (define (died! w reason)
    (and (worker-duty w)
         (begin
           (worker-duty-set! w #f)
           (failed reason #t))))

  ;; A death the owner did not cause, by a signal other than the kill it
  ;; sends and the abort of an exhausted heap, or Chez's status 255, is
  ;; what damaged code gives.
  (define (fault? status)
    (and (exit-status? status)
         (or (and (exit-status-signal status) (not (memv (exit-status-signal status) '(6 9))))
             (eqv? (exit-status-code status) 255))))

  ;; A patched worker's death is the expander's beyond doubt before it
  ;; reports its expander, when only tool code has run, unless it was
  ;; killed; after the report, a fault during a duty may be the expander's
  ;; or the project's, which only running the duty again without it tells.
  (define (ended! w reason)
    (let ([reported (worker-expander-outcome w)])
      (cond
        [(and (worker-expander w) (not reported) (not (worker-killed? w)))
         (worker-duty-set! w #f)
         (make-worker-outcome (outcome-kind expander-failed)
           #f (format "a worker died while loading the patched expander: ~a" reason) #f)]
        [(and (eq? reported 'patched) (worker-duty w) (not (worker-killed? w)) (fault? (worker-exit-status w)))
         (worker-duty-set! w #f)
         (make-worker-outcome (outcome-kind patched-fault) #f reason #t)]
        [else (died! w reason)])))

  ;; The worker ends itself after a failed swap, as a process that loading
  ;; a damaged object may have changed is never used.
  (define (expander-reported! w e)
    (let ([reported (worker-event-field e 'expander #f)])
      (cond
        [(member reported '("patched" "stock"))
         (worker-expander-outcome-set! w (string->symbol reported))
         (when (eq? (worker-state w) 'starting) (worker-deadline-set! w (deadline-after hello-timeout)))
         #f]
        [else
         (worker-expander-outcome-set! w 'failed)
         (when (eq? (worker-state w) 'starting)
           (worker-state-set! w 'ending)
           (worker-deadline-set! w (deadline-after stop-grace)))
         (worker-duty-set! w #f)
         (make-worker-outcome (outcome-kind expander-failed)
           #f
           (let ([m (and (pair? reported) (assq 'failed reported))])
             (if (and m (string? (cdr m))) (cdr m) "the worker reported an unreadable expander failure"))
           #f)])))

  (define (record-files! w e)
    (let ([files (worker-event-field e 'files #f)] [absent (worker-event-field e 'absent #f)])
      (when (vector? files)
        (worker-loaded-files-set! w
          (append
            (filter values
              (map (lambda (f)
                     (and (vector? f) (fx>= (vector-length f) 3) (string? (vector-ref f 0)) (vector? (vector-ref f 2))
                          (cons (vector-ref f 0) (vector->list (vector-ref f 2)))))
                   (vector->list files)))
            (worker-loaded-files w))))
      ;; A missing library is searched for again by every analysis that
      ;; imports it, and each place listed is checked before every
      ;; analysis, so a place is listed once.
      (when (vector? absent)
        (let ([known (make-hashtable string-hash string=?)])
          (for-each (lambda (p) (hashtable-set! known p #t)) (worker-absent-files w))
          (worker-absent-files-set! w
            (fold-left (lambda (acc p)
                         (if (and (string? p) (not (hashtable-contains? known p)))
                             (begin (hashtable-set! known p #t) (cons p acc))
                             acc))
                       (worker-absent-files w)
                       (vector->list absent)))))))

  (define (recycle-after? w e failure)
    (or (string? failure)
        (eq? #t (worker-event-field e 'recycle #f))
        (>= (worker-runs w) (worker-limits-analyses (limits-of w)))
        (> (worker-heap-bytes w) (quotient (worker-limits-memory (limits-of w)) 4))))

  (define (result! w e)
    (and (eq? (worker-duty w) 'analysing)
         (eqv? (worker-event-field e 'id #f) (worker-request-id w))
         (let ([heap (worker-event-field e 'heapBytes #f)] [failure (worker-event-field e 'failure #f)])
           (worker-duty-set! w #f)
           (worker-runs-set! w (+ (worker-runs w) 1))
           (when (and (integer? heap) (exact? heap)) (worker-heap-bytes-set! w heap))
           (record-files! w e)
           (when (eq? (worker-state w) 'busy)
             (if (recycle-after? w e failure)
                 (stop! w)
                 (begin (worker-state-set! w 'ready) (worker-deadline-set! w #f))))
           (cond
             [(not (equal? failure "file-changed"))
              (make-worker-outcome (outcome-kind finished) (worker-event-payload e) #f #f)]
             [(< (worker-file-changes w) file-change-retries)
              (make-worker-outcome (outcome-kind retry) #f #f #f)]
             [else (failed "a file changed while it was being analysed" #f)]))))

  (define (worker-handle-event! e)
    (unless (worker-event? e) (assertion-violationf 'worker-handle-event! "~s is not a worker event" e))
    (let ([w (worker-event-worker e)] [log (worker-log (worker-event-worker e))])
      (case (worker-event-kind e)
        [(expander) (expander-reported! w e)]
        [(hello)
         (let ([failure (worker-event-field e 'failure #f)] [table (worker-event-field e 'warningTable #f)])
           (unless (equal? table "ok")
             (log (format "worker ~a: the warning table's self-test failed: ~s" (worker-pid w) table)))
           (cond
             [(string? failure)
              (log (format "worker ~a: ~a" (worker-pid w) failure))
              ;; The worker's exit can be handled before its hello, and a
              ;; dead worker has no event left to end it again.
              (when (eq? (worker-state w) 'starting)
                (worker-state-set! w 'ending)
                (worker-deadline-set! w (deadline-after stop-grace)))
              (died! w failure)]
             [(eq? (worker-state w) 'starting)
              (worker-state-set! w 'ready)
              (worker-deadline-set! w #f)
              (worker-duty-set! w #f)
              (make-worker-outcome (outcome-kind ready) #f #f #f)]
             [else #f]))]
        [(output)
         (log (format "worker ~a output: ~a" (worker-pid w) (worker-event-field e 'text #f)))
         #f]
        [(canonical) #f]
        [(result) (result! w e)]
        [(closed)
         (worker-closed?-set! w #t)
         (if (eq? (worker-state w) 'dead)
             (ended! w (death-reason w))
             (begin
               (worker-state-set! w 'closing)
               (worker-deadline-set! w (deadline-after closing-grace))
               #f))]
        [(exited)
         (let ([closed-by-worker? (eq? (worker-state w) 'closed-killed)])
           (exited! w (worker-event-payload e))
           (and (worker-closed? w)
                (ended! w (if closed-by-worker? "the worker closed its channel" (death-reason w)))))]
        [(protocol-error)
         (log (format "worker ~a sent an invalid message: ~a" (worker-pid w) (worker-event-payload e)))
         (let ([o (died! w "internal error: the worker sent an invalid message")])
           (kill! w)
           o)])))

  (define (worker-handle-deadline! w)
    (check-worker 'worker-handle-deadline! w)
    (let ([d (worker-deadline w)])
      (and d (deadline-passed? d)
           (begin
             (worker-deadline-set! w #f)
             (case (worker-state w)
               [(starting)
                (cond
                  [(and (worker-expander w) (not (worker-expander-outcome w)))
                   (worker-duty-set! w #f)
                   (kill! w)
                   (make-worker-outcome (outcome-kind expander-timed-out)
                     #f (format "the patched expander did not load within ~a s" expander-timeout) #f)]
                  [else
                   (let ([o (died! w (format "the worker did not start within ~a s" hello-timeout))])
                     (kill! w)
                     o)])]
               [(busy)
                (let ([o (died! w (format "analysis did not finish within ~a s" (worker-timeout w)))])
                  (kill! w)
                  o)]
               [(closing) (kill! w) (worker-state-set! w 'closed-killed) #f]
               [else (kill! w) #f]))))))
