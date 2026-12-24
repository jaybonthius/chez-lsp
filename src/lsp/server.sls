(library (lsp server)
  (export run-language-server)
  (import (chezscheme) (lsp json) (lsp framing) (analysis threads)
          (analysis posix) (analysis text) (analysis reader) (analysis diagnostic)
          (analysis path) (analysis config) (lsp analysis) (analysis document) (lsp lint)
          (lsp worker) (analysis project) (analysis library-commands) (lsp protocol) (lsp state)
          (lsp scheduler) (lsp code-actions) (lsp outline)
          (lsp definition) (lsp hover) (lsp highlight)
          (lsp completion) (lsp index) (lsp indexing) (lsp references)
          (lsp symbols) (lsp signature) (lsp rename) (lsp formatting)
          (lsp facts))

  (define-enumeration log-level (error warning info debug) log-level-set)

  ;; End of input is a record of its own, so nothing a thread posts can be
  ;; mistaken for a mailbox timeout.
  (define-record-type client-message (nongenerative) (sealed #t) (fields json))
  (define-record-type client-parse-error (nongenerative) (sealed #t) (fields message))
  (define-record-type input-ended (nongenerative) (sealed #t))
  (define-record-type input-failed (nongenerative) (sealed #t) (fields condition))
  (define-record-type task-done (nongenerative) (sealed #t) (fields key result condition))
  (define-record-type thread-failed (nongenerative) (sealed #t) (fields name condition))

  (define-record-type flush-request (nongenerative) (sealed #t) (fields reply))

  ;; The pool thread that takes a task and the state thread that cancels it
  ;; both change its state with box-change!, so exactly one of them wins.
  (define-record-type task (nongenerative) (sealed #t) (fields key thunk state))

  (define-record-type pending (nongenerative) (sealed #t) (fields id method state))

  ;; A request that needs facts for a document that has never had them
  ;; waits for its first analysis, at most first-analysis-wait seconds.
  (define-record-type parked-request
    (nongenerative) (sealed #t)
    (fields pending entry version analysed? answer))

  (define (parked? p) (not (pending-state p)))

  (define-record-type diagnostics-task (nongenerative) (sealed #t) (fields entry document analysis contributions drops))

  (define-record-type drop-state (nongenerative) (sealed #t) (fields version (mutable spans)))
  (define-record-type drop-task (nongenerative) (sealed #t) (fields entry state step))
  (define-record-type config-task (nongenerative) (sealed #t) (fields entry))
  (define-record-type configured (nongenerative) (sealed #t) (fields config error analysable? layout))
  (define-record-type include-task (nongenerative) (sealed #t) (fields path contributions))
  (define-record-type poll-task (nongenerative) (sealed #t) (fields configs layouts))
  (define-record-type enumeration-task (nongenerative) (sealed #t) (fields roots))

  ;; A rename is answered in steps: its plan in a pool task, its
  ;; verification in a throwaway worker, its verdict in a pool task; the
  ;; request stays pending throughout, so a cancel reaches whichever step
  ;; runs.
  (define-record-type rename-step (nongenerative) (sealed #t) (fields pending kind plan))
  (define-record-type watched-task (nongenerative) (sealed #t) (fields paths))

  (define-record-type contribution (nongenerative) (sealed #t) (fields hash text diagnostics lint?))

  (define-record-type timer (nongenerative) (sealed #t) (fields deadline action))

  (define-record-type server
    (nongenerative) (sealed #t)
    (fields state-mailbox writer-mailbox log-mailbox pools log-level test?
            documents pending
            (mutable lifecycle) (mutable client-capabilities) (mutable encoding) (mutable timers)
            (mutable client-watch) (mutable holding?) (mutable held-tasks)
            (mutable running-diagnostics) (mutable exit-status) (mutable stray-output-port)
            (mutable scheduler) (mutable workspace-folders) contributions contribution-paths layouts
            (mutable parked) (mutable poll)
            index (mutable index-projects) (mutable index-stamps) outgoing (mutable next-outgoing) (mutable watching?)
            (mutable progress) request-tokens renames drops repeats
            (mutable client-directories)))

  (define-record-type settings-wanted (nongenerative) (sealed #t) (fields root answer))

  (define-record-type progress
    (nongenerative) (sealed #t)
    (fields token (mutable ready?) (mutable total) (mutable done) (mutable reported)))

  (define pool-size 2)
  (define analysis-debounce 0.25)
  (define log-capacity 10000)
  (define client-watch-interval 3)
  (define flush-wait 2)
  (define first-analysis-wait 2)
  (define poll-interval 2)
  (define outgoing-wait 30)
  (define progress-step 50)

  (define (condition->string c)
    (call-with-string-output-port (lambda (p) (display-condition c p))))

  (define (level-rank level)
    (case level [(error) 0] [(warning) 1] [(info) 2] [else 3]))

  (define (log! s level fmt . args)
    (when (fx<= (level-rank level) (level-rank (server-log-level s)))
      (mailbox-post! (server-log-mailbox s)
        (format "czlsp ~a: ~?\n" level fmt args))))

  (define (post-state! s m) (mailbox-post! (server-state-mailbox s) m))

  (define (send! s json) (mailbox-post! (server-writer-mailbox s) json))

  (define (respond! s id result)
    (end-request-progress! s id)
    (send! s (lsp-response id result)))

  (define (respond-error! s id e message)
    (end-request-progress! s id)
    (send! s (lsp-error-response id e message)))

  (define (ignoring-cancel answer)
    (lambda (snap uri offset cancelled?) (answer snap uri offset)))

  ;; Every answer goes through respond! or respond-error!, so ending a
  ;; request's progress there ends it however the request is answered.
  (define (begin-request-progress! s id params title)
    (let ([token (json-ref params 'workDoneToken #f)])
      (when (or (string? token) (json-integer? token))
        (hashtable-set! (server-request-tokens s) id token)
        (send! s (lsp-notification "$/progress"
                   (list (cons 'token token)
                         (cons 'value (list (cons 'kind "begin") (cons 'title title) (cons 'cancellable #t)))))))))

  (define (end-request-progress! s id)
    (let ([token (hashtable-ref (server-request-tokens s) id #f)])
      (when token
        (hashtable-delete! (server-request-tokens s) id)
        (send! s (lsp-notification "$/progress" (list (cons 'token token) (cons 'value (list (cons 'kind "end")))))))))

  ;; At most one publication per URI waits for the writer, so a client that
  ;; does not read cannot make the queue grow with every edit.
  (define (publish-diagnostics! s uri version diagnostics)
    (mailbox-post! (server-writer-mailbox s)
      (lsp-notification "textDocument/publishDiagnostics"
        (append (list (cons 'uri uri))
                (if version (list (cons 'version version)) '())
                (list (cons 'diagnostics diagnostics))))
      uri))

  (define (flushing-writer write-item! flush!)
    (lambda (mailbox)
      (let loop ()
        (let ([items (mailbox-take-all! mailbox)])
          (unless (null? items)
            (for-each
              (lambda (item)
                (if (flush-request? item)
                    (begin
                      (flush!)
                      (mailbox-post! (flush-request-reply item) 'flushed))
                    (write-item! item)))
              items)
            (flush!)
            (loop))))))

  ;; Standard error may be closed by the client; logging then stops, and
  ;; the server goes on.
  (define (write-log s)
    (let ([port (standard-error-port (buffer-mode block))] [mailbox (server-log-mailbox s)] [reported 0])
      (define (put! line)
        (guard (c [(i/o-error? c) (void)])
          (put-bytevector port (string->utf8 line))))
      ((flushing-writer
         (lambda (line)
           (let ([dropped (mailbox-dropped-count mailbox)])
             (when (> dropped reported)
               (put! (format "czlsp warning: ~a log entries were dropped\n" (- dropped reported)))
               (set! reported dropped)))
           (put! line))
         (lambda () (guard (c [(i/o-error? c) (void)]) (flush-output-port port))))
       mailbox)))

  (define (write-client-messages s port)
    ((flushing-writer
       (lambda (json) (write-frame port (json->bytevector json)))
       (lambda () (flush-output-port port)))
     (server-writer-mailbox s)))

  (define (read-client-messages s)
    (let ([port (standard-input-port)])
      (let loop ()
        (let ([frame (guard (c [(or (framing-error? c) (i/o-error? c)) c]) (read-frame port))])
          (cond
            [(eof-object? frame) (post-state! s (make-input-ended))]
            [(condition? frame) (post-state! s (make-input-failed frame))]
            [else
             (post-state! s
               (guard (c [(json-error? c)
                          (make-client-parse-error
                            (format "~a at byte ~a" (condition-message c) (json-error-offset c)))])
                 (make-client-message (json-read-bytevector frame))))
             (loop)])))))

  (define (cancellation-check t)
    (lambda ()
      (when (eq? (unbox (task-state t)) 'cancel-requested)
        (raise (condition (make-request-cancelled) (make-message-condition "the request was cancelled"))))))

  ;; On a machine with a weak memory model box-cas! can fail although the
  ;; box holds the expected value; a lost change would drop a task or a
  ;; cancellation.
  (define (box-change! b old new)
    (let retry ()
      (cond
        [(box-cas! b old new) #t]
        [(eq? (unbox b) old) (retry)]
        [else #f])))

  ;; A request's result is checked here, not left to the writer, so a
  ;; handler that returns a value with no JSON form fails its request, not
  ;; the server.
  (define (run-tasks s mailbox)
    (let loop ()
      (let ([t (mailbox-take! mailbox)])
        (unless (mailbox-timeout? t)
          (when (box-change! (task-state t) 'queued 'running)
            (post-state! s
              (guard (c [#t (make-task-done (task-key t) #f c)])
                (let ([result ((task-thunk t) (cancellation-check t))])
                  (unless (or (not (pending? (task-key t))) (json-value? result))
                    (error #f "the result has no JSON representation"))
                  (make-task-done (task-key t) result #f)))))
          (loop)))))

  (define (start-thread! s name body)
    (fork-guarded-thread name body
      (lambda (name c) (post-state! s (make-thread-failed name c)))))

  (define (add-timer! s seconds action)
    (server-timers-set! s (cons (make-timer (deadline-after seconds) action) (server-timers s))))

  (define (next-deadline s)
    (fold-left
      (lambda (earliest t)
        (if (or (not earliest) (time<? (timer-deadline t) earliest)) (timer-deadline t) earliest))
      #f
      (server-timers s)))

  (define (run-due-timers! s)
    (let-values ([(due waiting) (partition (lambda (t) (deadline-passed? (timer-deadline t))) (server-timers s))])
      (server-timers-set! s waiting)
      (for-each (lambda (t) ((timer-action t))) due)))

  (define (await-flush mailbox deadline)
    (let ([reply (make-mailbox)])
      (mailbox-post! mailbox (make-flush-request reply))
      (mailbox-take! reply deadline)))

  ;; The writers are given a bounded time, together, to write everything
  ;; queued before the process ends, so a final response is not lost unless
  ;; the client has stopped reading.
  (define (finish! s status)
    (unless (server-exit-status s)
      (log! s (log-level info) "exiting with status ~a" status)
      (scheduler-stop-all! (server-scheduler s))
      (let ([deadline (deadline-after flush-wait)])
        (await-flush (server-writer-mailbox s) deadline)
        (await-flush (server-log-mailbox s) deadline))
      (server-exit-status-set! s status)))

  (define (exit-status-on-request s) (if (eq? (server-lifecycle s) 'shut-down) 0 1))

  (define (watch-client! s pid origin)
    (if (not (process-id? pid))
        (log! s (log-level warning) "~a ~s is not a process id; only end of input ends the server" origin pid)
        (let ([w (guard (c [(posix-error? c) (log! s (log-level warning) "cannot watch process ~a: ~a" pid (condition->string c)) #f])
                   (open-process-watch pid))])
          (cond
            [(not w)
             (log! s (log-level info) "process ~a from ~a is not alive in this namespace; only end of input ends the server" pid origin)]
            [else
             (server-client-watch-set! s w)
             (let check ()
               (add-timer! s client-watch-interval
                 (lambda ()
                   (if (process-watch-ended? w)
                       (begin
                         (log! s (log-level info) "the client process ~a has ended" pid)
                         (finish! s 1))
                       (check)))))]))))

  ;; Working out a project's layout can wait for a command the project
  ;; names, which must hold up neither requests nor other projects' open
  ;; documents. An analysis works one out only when its document's is out
  ;; of date.
  (define (pool-of key)
    (cond
      [(or (pending? key) (rename-step? key)) 'request-pool]
      [(or (config-task? key) (poll-task? key) (enumeration-task? key) (watched-task? key)) 'layout-pool]
      [else 'document-pool]))

  (define (pool-mailbox s name) (cdr (assq name (server-pools s))))

  (define (post-task! s t) (mailbox-post! (pool-mailbox s (pool-of (task-key t))) t))

  (define (start-pool-thread! s name)
    (start-thread! s name (lambda () (run-tasks s (pool-mailbox s name)))))

  (define (submit-task! s t)
    (if (server-holding? s)
        (server-held-tasks-set! s (cons t (server-held-tasks s)))
        (post-task! s t)))

  (define (submit-request! s id method thunk)
    (let* ([state (box 'queued)] [p (make-pending id method state)])
      (hashtable-set! (server-pending s) id p)
      (submit-task! s (make-task p thunk state))))

  ;; Related information in another file is placed in that file's text on
  ;; disk, which the edits to this document do not move.
  (define (mapped-diagnostics diagnostics m path)
    (filter values
      (map (lambda (d)
             (let-values ([(start end) (offset-map-span m (diagnostic-start d) (diagnostic-end d))])
               (and start
                    (make-diagnostic (diagnostic-rule d) (diagnostic-severity d) start end (diagnostic-message d)
                      (filter values
                        (map (lambda (r)
                               (if (equal? (related-path r) path)
                                   (let-values ([(rs re) (offset-map-span m (related-start r) (related-end r))])
                                     (and rs (make-related (related-path r) rs re (related-message r))))
                                   r))
                             (diagnostic-related d)))
                      (diagnostic-tags d)))))
           diagnostics)))

  (define (disk-text path)
    (make-text (decode-source-bytes
                 (let ([bv (call-with-port (open-file-input-port path) get-bytevector-all)])
                   (if (eof-object? bv) (make-bytevector 0) bv)))))

  (define (open-uris s)
    (let ([table (make-hashtable string-hash string=?)])
      (for-each
        (lambda (entry)
          (let ([doc (document-entry-document entry)])
            (when (document-path doc) (hashtable-set! table (document-path doc) (document-uri doc)))))
        (document-table-entries (server-documents s)))
      (hashtable-copy table #f)))

  ;; Reads files, so only a pool thread may call it.
  (define (related-locator path uri t uris)
    (let ([texts (make-hashtable string-hash string=?)])
      (lambda (related-path)
        (if (equal? related-path path)
            (values uri t)
            (let ([text (or (hashtable-ref texts related-path #f)
                            (let ([read (guard (c [(i/o-error? c) #f]) (disk-text related-path))])
                              (hashtable-set! texts related-path read)
                              read))])
              (if text
                  (values (hashtable-ref uris related-path (path->uri related-path)) text)
                  (values #f #f)))))))

  (define (contributions-of s path)
    (if path (map cdr (hashtable-ref (server-contributions s) path '())) '()))

  (define (document-diagnostics-json doc analysis analysis-map settled? contributions encoding capabilities uris drops)
    (let* ([t (document-text doc)] [c (document-cst doc)] [path (document-path doc)]
           [config (or (document-config doc) (default-project-config "/"))]
           [own (if (and (analysis? analysis) analysis-map)
                    (mapped-diagnostics (analysis-diagnostics-for analysis path) analysis-map path)
                    '())]
           [failure (and (analysis? analysis) analysis-map (analysis-failure analysis))]
           [current (filter (lambda (k) (string=? (contribution-hash k) (text-hash t))) contributions)]
           [linted (apply append (map contribution-diagnostics (filter contribution-lint? current)))]
           [plain (apply append (map contribution-diagnostics (filter (lambda (k) (not (contribution-lint? k))) current)))]
           ;; Facts are of the analysed text, so the rules that need them
           ;; run only while the document still holds it.
           [facts (and (analysis? analysis) (analysis-facts analysis)
                       (string=? (analysis-text-hash analysis) (text-hash t)) (analysis-facts analysis))]
           [diagnostics (append (document-diagnostics c (append own linted) failure config path
                                  facts (and facts (file-kind-of config path c '())) (and facts drops))
                                plain)])
      (cons settled?
            (let ([related-location (related-locator path (document-uri doc) t uris)])
              (list->vector (map (lambda (d) (diagnostic->json d t encoding capabilities related-location)) diagnostics))))))

  (define (settled? s entry)
    (let ([doc (document-entry-document entry)])
      (and (document-config doc)
           (or (not (document-entry-analysable? entry))
               (and (eqv? (document-entry-analysis-version entry) (document-version doc))
                    (let ([state (hashtable-ref (server-drops s) entry #f)])
                      (not (and state (eqv? (drop-state-version state) (document-version doc))
                                (eq? (drop-state-spans state) 'pending)))))))))

  (define (drops-of s entry)
    (let ([state (hashtable-ref (server-drops s) entry #f)] [doc (document-entry-document entry)])
      (and state (eqv? (drop-state-version state) (document-version doc)) (list? (drop-state-spans state))
           (drop-state-spans state))))

  (define drop-wait 2)

  (define (start-drop-test! s entry analysis)
    (let ([doc (document-entry-document entry)])
      (when (and (analysis? analysis) (eq? (analysis-status analysis) 'complete) (analysis-facts analysis)
                 (document-config doc) (document-layout doc)
                 (string=? (analysis-text-hash analysis) (text-hash (document-text doc))))
        (let ([state (make-drop-state (document-version doc) 'pending)])
          (hashtable-set! (server-drops s) entry state)
          (submit-task! s
            (make-task (make-drop-task entry state 'candidates)
              (lambda (cancelled?)
                (let* ([config (document-config doc)] [path (document-path doc)] [c (document-cst doc)]
                       [kind (file-kind-of config path c '())])
                  (if (unused-import-on? config path)
                      (unused-import-candidates
                        (make-lint-input path c (analysis-diagnostics-for analysis path) (fact-source-set reader compiler expansion) config
                          (analysis-facts analysis) kind #f))
                      '())))
              (box 'queued)))))))

  (define (unused-import-on? config path)
    (let ([settings (config-lint config)])
      (and (cond [(assq 'unused-import (lint-settings-switches settings)) => cdr] [else #t])
           (not (exists (lambda (ignore) (and (memq 'unused-import (lint-ignore-rules ignore)) (glob-match? (lint-ignore-glob ignore) path)))
                        (lint-settings-ignores settings))))))

  (define (current-drop? s entry state)
    (and (live-entry? s entry) (eq? state (hashtable-ref (server-drops s) entry #f))
         (eqv? (drop-state-version state) (document-version (document-entry-document entry)))))

  (define (drop-finished! s entry state spans)
    (drop-state-spans-set! state spans)
    (schedule-diagnostics! s entry))

  (define (drop-task-done! s key result c)
    (let ([entry (drop-task-entry key)] [state (drop-task-state key)])
      (when (current-drop? s entry state)
        (cond
          [c (log! s (log-level error) "the import-drop test failed: ~a" (condition->string c))
             (drop-finished! s entry state '())]
          [(eq? (drop-task-step key) 'candidates)
           (if (null? result)
               (drop-finished! s entry state '())
               (add-timer! s (if (server-test? s) 0 drop-wait)
                 (lambda () (when (current-drop? s entry state) (prepare-drops! s entry state result)))))]
          [else (run-drops! s entry state (car result) (cdr result))]))))

  (define (prepare-drops! s entry state spans)
    (let ([doc (document-entry-document entry)] [overlays-of (overlay-candidates s entry)])
      (submit-task! s
        (make-task (make-drop-task entry state 'requests)
          (lambda (cancelled?)
            (let* ([config (document-config doc)] [path (document-path doc)] [layout (document-layout doc)]
                   [overlays (overlays-of doc)]
                   [kind (file-kind-of config path (document-cst doc) '())]
                   [kind-guessed? (file-kind-guessed? config path (document-cst doc) '())])
              (cons spans
                    (map (lambda (span)
                           (let* ([t (blanked-text (document-text doc) span)] [c (read-document config path t)])
                             (make-analysis-request path t c kind kind-guessed? layout overlays)))
                         spans))))
          (box 'queued)))))

  (define (run-drops! s entry state spans requests)
    (let ([doc (document-entry-document entry)] [original (document-entry-analysis entry)])
      (if (memq #f requests)
          (drop-finished! s entry state '())
          (scheduler-run-throwaway! (server-scheduler s) (document-config doc) (document-layout doc)
            requests
            (lambda (outcome)
              (when (current-drop? s entry state)
                (drop-finished! s entry state
                  (if (string? outcome)
                      '()
                      (filter values
                        (map (lambda (span dropped)
                               (and (import-dropped-unused? original dropped (document-path doc) span) span))
                             spans outcome))))))))))

  (define (schedule-diagnostics! s entry)
    (unless (or (document-entry-diagnostics-pending? entry) (document-entry-out-of-sync? entry)
                (not (document-config (document-entry-document entry))))
      (let* ([doc (document-entry-document entry)] [encoding (server-encoding s)]
             [capabilities (server-client-capabilities s)]
             [analysis (document-entry-analysis entry)] [m (document-entry-analysis-map entry)]
             [settled (settled? s entry)]
             [drops (drops-of s entry)]
             [contributions (contributions-of s (document-path doc))]
             [uris (open-uris s)])
        (document-entry-diagnostics-scheduled! entry)
        (server-running-diagnostics-set! s (fx+ (server-running-diagnostics s) 1))
        (submit-task! s
          (make-task (make-diagnostics-task entry doc analysis contributions drops)
            (lambda (cancelled?)
              (document-diagnostics-json doc analysis m settled contributions encoding capabilities uris drops))
            (box 'queued))))))

  (define (live-entry? s entry)
    (eq? entry (document-entry-for (server-documents s) (document-uri (document-entry-document entry)))))

  ;; Each open makes a new entry, so a result of an earlier open, whose
  ;; versions started again from the client's first, is dropped with its
  ;; entry. Only the current version is published, so a publication never
  ;; goes back. A settled set is published for its version even when it
  ;; equals the last one, because a client may have dropped that one as out
  ;; of date; an unsettled set only when it differs.
  (define (diagnostics-done! s key result c)
    (let ([entry (diagnostics-task-entry key)] [doc (diagnostics-task-document key)])
      (server-running-diagnostics-set! s (fx- (server-running-diagnostics s) 1))
      (document-entry-diagnostics-finished! entry)
      (when (and (live-entry? s entry) (not (document-entry-out-of-sync? entry)))
        (cond
          [(not (and (eq? doc (document-entry-document entry))
                     (eq? (diagnostics-task-analysis key) (document-entry-analysis entry))
                     (equal? (diagnostics-task-drops key) (drops-of s entry))
                     (equal? (diagnostics-task-contributions key) (contributions-of s (document-path doc)))))
           (when (and (not c) (eq? doc (document-entry-document entry))) (publish-if-new! s entry doc result))
           (schedule-diagnostics! s entry)]
          [c (log! s (log-level error) "diagnosing ~a failed: ~a" (document-uri doc) (condition->string c))]
          [else (publish-if-new! s entry doc result)]))))

  (define (publish-if-new! s entry doc result)
    (let ([settled (car result)] [set (cdr result)])
      (unless (or (and (eqv? (document-entry-published-version entry) (document-version doc))
                       (equal? (document-entry-published-diagnostics entry) set))
                  (and (not settled) (equal? (document-entry-published-diagnostics entry) set)))
        (publish-diagnostics! s (document-uri doc) (document-version doc) set)
        (document-entry-published! entry (document-version doc) set))))

  (define (open-entry-for-path s path)
    (find (lambda (entry) (equal? (document-path (document-entry-document entry)) path))
          (document-table-entries (server-documents s))))

  ;; [] is published once no contribution remains, so a closed file's
  ;; diagnostics do not linger.
  (define (publish-closed! s path)
    (let ([contributions (contributions-of s path)] [encoding (server-encoding s)]
          [capabilities (server-client-capabilities s)] [root (fallback-root s path)] [uris (open-uris s)])
      (server-running-diagnostics-set! s (fx+ (server-running-diagnostics s) 1))
      (submit-task! s
        (make-task (make-include-task path contributions)
          (lambda (cancelled?)
            (if (null? contributions)
                (vector)
                (let* ([t (contribution-text (car contributions))]
                       [current (filter (lambda (k) (string=? (contribution-hash k) (text-hash t))) contributions)]
                       [plain (apply append (map contribution-diagnostics (filter (lambda (k) (not (contribution-lint? k))) current)))]
                       [linted (apply append (map contribution-diagnostics (filter contribution-lint? current)))]
                       [config (guard (c [(config-error? c) (default-project-config root)]) (find-project-config path root))]
                       [diagnostics (append (if (null? linted)
                                                '()
                                                (document-diagnostics (read-document config path t) linted #f config path))
                                            plain)])
                  (let ([related-location (related-locator path (path->uri path) t uris)])
                    (list->vector (map (lambda (d) (diagnostic->json d t encoding capabilities related-location)) diagnostics))))))
          (box 'queued)))))

  (define (include-done! s key result c)
    (server-running-diagnostics-set! s (fx- (server-running-diagnostics s) 1))
    (let ([path (include-task-path key)])
      (cond
        [c (log! s (log-level error) "diagnosing ~a failed: ~a" path (condition->string c))]
        [(open-entry-for-path s path) (void)]
        [(equal? (include-task-contributions key) (contributions-of s path))
         (publish-diagnostics! s (path->uri path) #f result)])))

  (define (contributions-changed! s path)
    (let ([entry (open-entry-for-path s path)])
      (if entry (schedule-diagnostics! s entry) (publish-closed! s path))))

  (define (set-contributions! s source entries)
    (let ([old (hashtable-ref (server-contribution-paths s) source '())])
      (for-each
        (lambda (path)
          (hashtable-update! (server-contributions s) path
            (lambda (sources) (filter (lambda (x) (not (equal? (car x) source))) sources))
            '())
          (when (null? (hashtable-ref (server-contributions s) path '()))
            (hashtable-delete! (server-contributions s) path)))
        old)
      (for-each
        (lambda (e)
          (hashtable-update! (server-contributions s) (car e) (lambda (sources) (cons (cons source (cdr e)) sources)) '()))
        entries)
      (if (null? entries)
          (hashtable-delete! (server-contribution-paths s) source)
          (hashtable-set! (server-contribution-paths s) source (map car entries)))
      (for-each (lambda (path) (contributions-changed! s path))
        (let loop ([paths (append old (map car entries))] [acc '()])
          (cond
            [(null? paths) acc]
            [(member (car paths) acc) (loop (cdr paths) acc)]
            [else (loop (cdr paths) (cons (car paths) acc))])))))

  (define (includers-of s path)
    (filter document-entry?
      (map car (hashtable-ref (server-contributions s) path '()))))

  (define (fallback-root s path) (folder-root (server-workspace-folders s) path))

  (define (folder-root folders path)
    (or (find (lambda (folder) (path-relative-to path folder))
              (list-sort (lambda (a b) (> (string-length a) (string-length b))) folders))
        (path-parent path)))

  (define (schedule-config! s entry)
    (let* ([doc (document-entry-document entry)] [path (document-path doc)] [root (fallback-root s path)]
           [directories (server-client-directories s)]
           [layouts (vector->list (hashtable-values (server-layouts s)))])
      (server-running-diagnostics-set! s (fx+ (server-running-diagnostics s) 1))
      (submit-task! s
        (make-task (make-config-task entry)
          (lambda (cancelled?)
            (let-values ([(config error)
                          (guard (c [(config-error? c) (values (default-project-config root c) c)])
                            (let ([config (find-project-config path root)])
                              (check-lint-settings config)
                              (values config #f)))])
              (let ([previous (find (lambda (l) (string=? (project-layout-root l) (config-root config))) layouts)])
                (make-configured config error (file-directory? (config-root config))
                  (if (and previous (project-layout-current? previous directories))
                      previous
                      (compute-project-layout config previous directories))))))
          (box 'queued)))))

  ;; The layout in force is shown once per project and again whenever it
  ;; changes, so the user can see where libraries are looked for. A change
  ;; other than to the notes can resolve or break imports in any open
  ;; document of the project, so each of them is analysed again.
  (define (layout-computed! s entry layout)
    (let* ([root (project-layout-root layout)] [known (hashtable-ref (server-layouts s) root #f)])
      (hashtable-set! (server-layouts s) root layout)
      (unless (and known (eq? (project-layout-command-error known) (project-layout-command-error layout)))
        (set-command-error! s root (project-layout-command-error layout)))
      (unless (project-layout-same? known layout)
        (send! s (lsp-notification "window/logMessage"
                   (list (cons 'type 3)
                         (cons 'message (format "czlsp: ~{~a~^\n~}" (project-layout->lines layout)))))))
      (when (and known (not (project-layout-same-for-analysis? known layout)))
        (for-each
          (lambda (other)
            (let ([doc (document-entry-document other)])
              (when (and (not (eq? other entry)) (document-entry-analysable? other) (document-layout doc)
                         (string=? (project-layout-root (document-layout doc)) root))
                (scheduler-document-changed! (server-scheduler s) other doc))))
          (document-table-entries (server-documents s))))))

  (define (set-command-error! s root error)
    (set-contributions! s (cons 'library-command root) (if error (list (config-error-contribution error)) '())))

  ;; A layout and a configuration are otherwise checked only before an
  ;; analysis, and a client need not report file changes, so a library
  ;; installed or created outside the editor would reach an open importer
  ;; only at its next edit.
  (define (start-polling! s)
    (unless (server-poll s)
      (server-poll-set! s 'waiting)
      (add-timer! s poll-interval (lambda () (when (eq? (server-poll s) 'waiting) (poll! s))))))

  ;; A project's layout is kept while one of its documents is open or the
  ;; index covers it, so a poll or a changed file brings it up to date
  ;; instead of computing it from nothing.
  (define (kept-project? s root)
    (or (open-project? s root) (and (member root (server-index-projects s)) #t)))

  (define (open-project? s root)
    (exists (lambda (entry)
              (let ([config (document-config (document-entry-document entry))])
                (and config (string=? (config-root config) root))))
            (document-table-entries (server-documents s))))

  (define (poll! s)
    (let ([entries (document-table-entries (server-documents s))] [roots (index-roots s)])
      (if (and (null? entries) (null? roots))
          (server-poll-set! s #f)
          (let ([configs (let loop ([docs (map document-entry-document entries)] [acc '()])
                           (cond
                             [(null? docs) acc]
                             [(and (document-config (car docs)) (not (memq (document-config (car docs)) acc)))
                              (loop (cdr docs) (cons (document-config (car docs)) acc))]
                             [else (loop (cdr docs) acc)]))]
                [layouts (vector->list (hashtable-values (server-layouts s)))]
                [watching? (server-watching? s)]
                [directories (server-client-directories s)]
                [view (index-view (server-index s))]
                [seen (server-index-stamps s)])
            (server-poll-set! s 'running)
            (submit-task! s
              (make-task (make-poll-task configs layouts)
                (lambda (cancelled?)
                  (let ([cache (make-layout-cache layouts directories)])
                    (for-each
                      (lambda (layout)
                        (when (config-current? (project-layout-config layout))
                          (cached-layout cache (project-layout-config layout))))
                      layouts)
                    (let ([changes
                           ;; A client that watches files reports each file,
                           ;; but not that a .gitignore now leaves one out.
                           (and (pair? roots) (or (not watching?) (pair? (layout-cache-computed cache)))
                                (find-index-changes roots view cache seen))])
                      (list (filter (lambda (config) (not (config-current? config))) configs)
                            (layout-cache-computed cache)
                            changes))))
                (box 'queued)))))))

  (define (poll-done! s result c)
    (if c
        (log! s (log-level error) "checking the projects for changes failed: ~a" (condition->string c))
        (begin
          (for-each
            (lambda (entry)
              (when (memq (document-config (document-entry-document entry)) (car result))
                (schedule-config! s entry)))
            (document-table-entries (server-documents s)))
          (let ([changes (caddr result)])
            (when changes
              (server-index-projects-set! s (index-changes-projects changes))
              (server-index-stamps-set! s (index-changes-stamps changes)))
            (layouts-computed! s (cadr result))
            (when changes (index-changes-found! s changes)))))
    (server-poll-set! s 'waiting)
    (add-timer! s poll-interval (lambda () (when (eq? (server-poll s) 'waiting) (poll! s)))))

  (define (config-error-contribution c)
    (let* ([path (config-error-path c)]
           [t (guard (e [(i/o-error? e) (make-text "")]) (disk-text path))]
           [start (min (config-error-start c) (text-length t))]
           [end (max start (min (config-error-end c) (text-length t)))])
      (cons path
        (make-contribution (text-hash t) t
          (list (make-diagnostic 'configuration-error (severity error) start end (condition-message c) '() (diagnostic-tag-set)))
          #f))))

  ;; A document whose project root does not exist, such as a new file not
  ;; yet saved, cannot be analysed, so its reader diagnostics are already
  ;; its settled set.
  (define (configured! s entry config error analysable? layout)
    (when (live-entry? s entry)
      (install-configuration! s entry config error analysable? layout)
      (when analysable?
        (scheduler-document-changed! (server-scheduler s) entry (document-entry-document entry)))))

  (define (install-configuration! s entry config error analysable? layout)
    (when layout (layout-computed! s entry layout))
    (document-entry-config-set! entry config)
    (document-entry-analysable?-set! entry analysable?)
    (document-entry-update! entry (document-with-project (document-entry-document entry) config layout))
    (for-each (lambda (f) (set-contributions! s (cons 'config (car f)) '())) (config-files config))
    (when error
      (let ([e (config-error-contribution error)])
        (set-contributions! s (cons 'config (car e)) (list e))))
    (schedule-diagnostics! s entry))

  (define (config-done! s key result c)
    (server-running-diagnostics-set! s (fx- (server-running-diagnostics s) 1))
    (let ([entry (config-task-entry key)])
      (if c
          (log! s (log-level error) "reading the configuration failed: ~a" (condition->string c))
          (configured! s entry (configured-config result) (configured-error result) (configured-analysable? result)
            (configured-layout result)))))

  ;; An analysis is given the open documents its file is known to depend on,
  ;; and only the analysis itself finds what a language or a library not yet
  ;; indexed brings in, so it is repeated with the open texts it lacked. A
  ;; text given can still go unread, as Chez reads an include from disk; so
  ;; each text is asked for once in each version of the file, whatever the
  ;; repeated analysis then reads.
  (define (repeat-with-open-texts! s entry doc analysis)
    (let* ([version (document-version doc)]
           [asked (let ([r (hashtable-ref (server-repeats s) entry #f)]) (if (and r (eqv? (car r) version)) (cdr r) '()))]
           [lacked (if (and (analysis? analysis) (document-entry-analysable? entry)
                            (eqv? version (document-version (document-entry-document entry))))
                       (filter (lambda (text) (not (or (member text asked) (member text (analysis-overlays analysis)))))
                               (open-texts-read-otherwise s entry analysis))
                       '())])
      (unless (null? lacked)
        (hashtable-set! (server-repeats s) entry (cons version (append lacked asked)))
        (scheduler-document-changed! (server-scheduler s) entry (document-entry-document entry)))))

  (define (open-texts-read-otherwise s entry analysis)
    (filter values
      (map (lambda (other)
             (let* ([doc (document-entry-document other)] [path (document-path doc)]
                    [f (and (not (eq? other entry)) path (not (document-entry-out-of-sync? other))
                            (not (member path (analysis-includes analysis)))
                            (find (lambda (f) (string=? (source-file-path f) path)) (analysis-files analysis)))])
               (and f (not (string=? (source-file-hash f) (text-hash (document-text doc))))
                    (cons path (text-hash (document-text doc))))))
           (document-table-entries (server-documents s)))))

  ;; An analysis is installed only for a version no older than the
  ;; installed one, and only for the open it was made for; a version is
  ;; analysed again after a failure, and one document has one analysis in
  ;; flight at a time, so the later of two for one version is the newer.
  (define (analysis-delivered! s entry doc analysis)
    (when (and (live-entry? s entry)
               (eqv? (document-generation doc) (document-generation (document-entry-document entry)))
               (let ([installed (document-entry-analysis-version entry)])
                 (or (not installed) (>= (document-version doc) installed))))
      (document-entry-install-analysis! entry (document-version doc) analysis)
      (repeat-with-open-texts! s entry doc analysis)
      (start-drop-test! s entry analysis)
      (when (document-entry-good-analysis entry)
        (release-parked! s (lambda (r) (eq? (parked-request-entry r) entry))))
      (set-contributions! s entry
        (if (analysis? analysis)
            (map (lambda (fd)
                   (cons (car fd) (make-contribution (text-hash (cadr fd)) (cadr fd) (cddr fd) #t)))
                 (filter (lambda (fd) (member (car fd) (analysis-includes analysis)))
                         (analysis-file-diagnostics analysis)))
            '()))
      (schedule-diagnostics! s entry)))

  ;; An analysis of a repaired copy serves completion and signature help
  ;; only: its diagnostics are of a text the user did not write.
  (define (repaired-delivered! s entry doc analysis copy-map)
    (when (and (live-entry? s entry)
               (eqv? (document-generation doc) (document-generation (document-entry-document entry)))
               (analysis? analysis) (eq? (analysis-status analysis) 'complete) (analysis-facts analysis))
      (document-entry-install-repaired! entry (document-version doc) analysis copy-map)
      (release-parked! s (lambda (r) (and (eq? (parked-request-entry r) entry) ((parked-request-analysed? r) entry))))))

  (define (request-done! s p result c)
    (when (eq? p (hashtable-ref (server-pending s) (pending-id p) #f))
      (hashtable-delete! (server-pending s) (pending-id p))
      (if c
          (let ([e (condition->lsp-error c)])
            (when (eq? e (lsp-error internal-error))
              (log! s (log-level error) "~a failed: ~a" (pending-method p) (condition->string c)))
            (respond-error! s (pending-id p) e
              (if (and (request-failed? c) (message-condition? c)) (condition-message c) (condition->string c))))
          (respond! s (pending-id p) result))))

  (define (outstanding-work? s)
    (or (fx> (server-running-diagnostics s) 0) (pair? (server-held-tasks s)) (pair? (server-parked s))
        (exists (lambda (entry)
                  (let ([state (hashtable-ref (server-drops s) entry #f)])
                    (and state (eq? (drop-state-spans state) 'pending) (current-drop? s entry state))))
                (vector->list (hashtable-keys (server-drops s))))
        (eq? (server-poll s) 'running)
        (not (scheduler-idle? (server-scheduler s)))))

  (define (answer-parked-syncs! s)
    (unless (outstanding-work? s)
      (vector-for-each
        (lambda (p)
          (when (and (parked? p) (equal? (pending-method p) "czlsp/sync"))
            (hashtable-delete! (server-pending s) (pending-id p))
            (respond! s (pending-id p) 'null)))
        (hashtable-values (server-pending s)))))

  (define (out-of-sync! s entry reason)
    (let ([doc (document-entry-document entry)])
      (log! s (log-level error) "~a is out of sync: ~a" (document-uri doc) reason)
      (document-entry-mark-out-of-sync! entry)
      (document-entry-published! entry #f #f)
      (publish-diagnostics! s (document-uri doc) #f
        (vector
          (diagnostic->json
            (make-diagnostic 'out-of-sync (severity error) 0 0
              "the server's copy of this document is out of sync; close and reopen it"
              '() (diagnostic-tag-set))
            (document-text doc) (server-encoding s) (server-client-capabilities s)
            (lambda (path) (values #f #f)))))))

  (define (document-uri-of params)
    (json-check string? (json-ref (json-ref params 'textDocument) 'uri) "a document URI"))

  (define (path-of-uri s uri)
    (let ([file (uri->path uri)])
      (and file
           (guard (c [(posix-error? c)
                      (log! s (log-level warning) "cannot resolve ~a: ~a" file (condition->string c))
                      file])
             (canonical-path file)))))

  (define (send-request! s method params on-response)
    (let ([id (format "czlsp-~a" (server-next-outgoing s))])
      (server-next-outgoing-set! s (+ (server-next-outgoing s) 1))
      (hashtable-set! (server-outgoing s) id on-response)
      (send! s (lsp-request id method params))
      (add-timer! s outgoing-wait
        (lambda ()
          (when (hashtable-contains? (server-outgoing s) id)
            (hashtable-delete! (server-outgoing s) id)
            (on-response #f (format "no response to ~a within ~a s" method outgoing-wait)))))))

  (define (response-received! s id json)
    (let ([on-response (and (string? id) (hashtable-ref (server-outgoing s) id #f))])
      (if on-response
          (begin
            (hashtable-delete! (server-outgoing s) id)
            (let ([e (and (assq 'error json) (cdr (assq 'error json)))])
              (on-response (and (not e) (assq 'result json) (cdr (assq 'result json)))
                           (and e (format "~a" (or (and (json-object? e) (assq 'message e) (cdr (assq 'message e))) e))))))
          (log! s (log-level warning) "ignored a response to request ~s, which the server did not send" id))))

  (define (register-watchers! s)
    (when (client-watch-registration? (server-client-capabilities s))
      (send-request! s "client/registerCapability"
        (list (cons 'registrations
                (vector
                  (list (cons 'id "czlsp-watched-files")
                        (cons 'method "workspace/didChangeWatchedFiles")
                        (cons 'registerOptions
                          (list (cons 'watchers
                                  (list->vector
                                    (map (lambda (pattern) (list (cons 'globPattern pattern)))
                                         (cons (string-append "**/" config-file-name)
                                               (map (lambda (ext) (string-append "**/*" ext))
                                                    (config-source-extensions (default-project-config "/")))))))))))))
        (lambda (result error)
          (if error
              (log! s (log-level warning) "the client did not register file watchers, so files are polled: ~a" error)
              (server-watching?-set! s #t))))))

  (define (index-roots s) (server-workspace-folders s))

  (define (index-file! s f)
    (let ([path (indexed-file-path f)])
      (index-expect! (server-index s) path #t)
      (scheduler-index! (server-scheduler s) path (indexed-file-config f) (indexed-file-layout f)
        (index-includers (server-index s) path))
      (let ([p (server-progress s)])
        (when p (progress-total-set! p (+ (progress-total p) 1))))))

  (define (start-indexing! s)
    (let ([roots (index-roots s)])
      (unless (null? roots)
        (server-running-diagnostics-set! s (fx+ (server-running-diagnostics s) 1))
        (submit-task! s
          (make-task (make-enumeration-task roots)
            (let ([layouts (vector->list (hashtable-values (server-layouts s)))] [directories (server-client-directories s)])
              (lambda (cancelled?) (enumerate-workspace roots (make-layout-cache layouts directories))))
            (box 'queued))))))

  (define (enumeration-done! s result c)
    (server-running-diagnostics-set! s (fx- (server-running-diagnostics s) 1))
    (if c
        (log! s (log-level error) "listing the workspace's files failed: ~a" (condition->string c))
        (begin
          (server-index-projects-set! s (index-changes-projects result))
          (layouts-computed! s (index-changes-layouts result))
          (begin-progress! s)
          (for-each (lambda (f) (index-file! s f)) (index-changes-created result))
          (index-progressed! s)
          (start-polling! s))))

  ;; Each layout comes with the one it replaced. The last document of a
  ;; project can close while the task runs, and another task can install a
  ;; newer layout meanwhile.
  (define (layouts-computed! s computed)
    (for-each
      (lambda (entry)
        (let ([root (project-layout-root (car entry))])
          (when (and (kept-project? s root) (eq? (cdr entry) (hashtable-ref (server-layouts s) root #f)))
            (layout-computed! s #f (car entry)))))
      computed))

  (define (index-changes-found! s changes)
    (files-changed! s (append (index-changes-changed changes) (index-changes-created changes))
      (index-changes-deleted changes)))

  ;; The specification forbids reporting on a token the client has not
  ;; accepted.
  (define (begin-progress! s)
    (when (and (client-work-done-progress? (server-client-capabilities s)) (not (server-progress s)))
      (let ([p (make-progress (format "czlsp-indexing-~a" (server-next-outgoing s)) #f 0 0 0)])
        (server-progress-set! s p)
        (send-request! s "window/workDoneProgress/create" (list (cons 'token (progress-token p)))
          (lambda (result error)
            (cond
              [error
               (log! s (log-level warning) "the client refused a progress token: ~a" error)
               (when (eq? p (server-progress s)) (server-progress-set! s #f))]
              [(eq? p (server-progress s))
               (progress-ready?-set! p #t)
               (send-progress! s (progress-token p)
                 (list (cons 'kind "begin") (cons 'title "Indexing") (cons 'cancellable #t)
                       (cons 'message (format "~a of ~a files" (progress-done p) (progress-total p)))
                       (cons 'percentage 0)))
               (index-progressed! s)]))))))

  (define (send-progress! s token value)
    (send! s (lsp-notification "$/progress" (list (cons 'token token) (cons 'value value)))))

  (define (index-progressed! s)
    (let ([p (server-progress s)])
      (when (and p (progress-ready? p))
        (cond
          [(not (scheduler-indexing? (server-scheduler s)))
           (send-progress! s (progress-token p) (list (cons 'kind "end") (cons 'message (format "~a files" (progress-done p)))))
           (server-progress-set! s #f)]
          [(>= (progress-done p) (+ (progress-reported p) progress-step))
           (progress-reported-set! p (progress-done p))
           (send-progress! s (progress-token p)
             (list (cons 'kind "report") (cons 'message (format "~a of ~a files" (progress-done p) (progress-total p)))
                   (cons 'percentage (quotient (* 100 (progress-done p)) (max 1 (progress-total p))))))]))))

  ;; An include is summarised by its includer's analysis, so its own
  ;; analysis as a file of its own is not kept once an includer is known.
  (define (summaries-delivered! s path outcome)
    (let ([ix (server-index s)])
      (for-each
        (lambda (sm)
          (unless (and (not (eq? (file-summary-kind sm) 'include))
                       (exists (lambda (p) (not (string=? p (file-summary-path sm))))
                               (index-includers ix (file-summary-path sm))))
            (index-update! ix sm)))
        outcome)
      (index-expect! ix path #f)
      (let ([p (server-progress s)])
        (when p (progress-done-set! p (+ (progress-done p) 1))))
      (index-progressed! s)))

  (define (cancel-indexing! s token)
    (let ([p (server-progress s)])
      (when (and p (equal? token (progress-token p)))
        (for-each (lambda (path) (index-expect! (server-index s) path #f)) (scheduler-index-pending (server-scheduler s)))
        (scheduler-index-cancel! (server-scheduler s))
        (send-progress! s (progress-token p) (list (cons 'kind "end") (cons 'message "cancelled")))
        (server-progress-set! s #f))))

  (define (files-changed! s changed deleted)
    (let* ([ix (server-index s)]
           [paths (append (map indexed-file-path changed) deleted)])
      (for-each (lambda (p) (index-remove! ix p)) deleted)
      (for-each (lambda (f) (index-file! s f)) changed)
      (for-each
        (lambda (entry)
          (let ([a (document-entry-analysis entry)] [doc (document-entry-document entry)])
            (when (and (analysis? a) (document-entry-analysable? entry)
                       (exists (lambda (f) (member (source-file-path f) paths)) (analysis-files a)))
              (scheduler-document-changed! (server-scheduler s) entry doc))))
        (document-table-entries (server-documents s)))
      (unless (null? paths) (index-progressed! s))))

  (define (did-change-watched-files! s params)
    (paths-changed! s
      (filter values
        (map (lambda (change) (and (json-object? change) (string? (json-ref change 'uri #f))
                                   (uri->path (json-ref change 'uri))))
             (vector->list (json-check vector? (json-ref params 'changes) "a list of changes"))))))

  ;; A save writes the file, which is then read again as any change to it
  ;; on disk is, whether or not the client also reports it as a watched
  ;; file.
  (define (did-save! s params)
    (let ([entry (document-entry-for (server-documents s) (document-uri-of params))])
      (when entry
        (let ([path (document-path (document-entry-document entry))])
          (when path (paths-changed! s (list path)))))))

  (define (paths-changed! s paths)
    (unless (null? paths)
      (submit-index-paths! s paths)
      (when (eq? (server-poll s) 'waiting) (poll! s))))

  (define (submit-index-paths! s paths)
    (let ([roots (index-roots s)] [projects (server-index-projects s)] [view (index-view (server-index s))]
          [layouts (vector->list (hashtable-values (server-layouts s)))] [directories (server-client-directories s)])
      (server-running-diagnostics-set! s (fx+ (server-running-diagnostics s) 1))
      (submit-task! s
        (make-task (make-watched-task paths)
          (lambda (cancelled?) (index-paths roots projects view (make-layout-cache layouts directories) paths))
          (box 'queued)))))

  (define (watched-done! s result c)
    (server-running-diagnostics-set! s (fx- (server-running-diagnostics s) 1))
    (if c
        (log! s (log-level error) "reading changed files failed: ~a" (condition->string c))
        (begin
          (layouts-computed! s (index-changes-layouts result))
          (files-changed! s (index-changes-changed result) (index-changes-deleted result)))))

  (define (did-open! s params)
    (let* ([item (json-ref params 'textDocument)]
           [uri (json-check string? (json-ref item 'uri) "a document URI")]
           [version (json-check json-integer? (json-ref item 'version) "a version")]
           [text (json-check string? (json-ref item 'text) "the document's text")])
      (let-values ([(entry previous) (open-document! (server-documents s) uri (path-of-uri s uri) text version)])
        (when previous
          (let ([previous-uri (document-uri (document-entry-document previous))])
            (log! s (log-level info) "~a was opened again~a" uri
              (if (string=? uri previous-uri) "" (format " as the same file as ~a" previous-uri)))
            (forget-entry! s previous)
            (unless (string=? uri previous-uri)
              (publish-diagnostics! s previous-uri #f (vector)))))
        (if (document-path (document-entry-document entry))
            (schedule-config! s entry)
            (configured! s entry (default-project-config "/") #f #f #f))
        (start-polling! s))))

  ;; The analyses of other open documents read this document's text in
  ;; place of its file, so each that read it is analysed again.
  (define (readers-changed! s entry)
    (let ([path (document-path (document-entry-document entry))])
      (when path
        (for-each
          (lambda (other)
            (let ([a (document-entry-analysis other)])
              (when (and (not (eq? other entry)) (analysis? a) (document-entry-analysable? other)
                         (exists (lambda (f) (string=? (source-file-path f) path)) (analysis-files a)))
                (scheduler-document-changed! (server-scheduler s) other (document-entry-document other)))))
          (document-table-entries (server-documents s))))))

  (define (forget-entry! s entry)
    (hashtable-delete! (server-drops s) entry)
    (hashtable-delete! (server-repeats s) entry)
    (scheduler-document-closed! (server-scheduler s) entry)
    (set-contributions! s entry '()))

  (define (did-change! s params)
    (let* ([uri (document-uri-of params)] [entry (document-entry-for (server-documents s) uri)])
      (cond
        [(not entry) (log! s (log-level warning) "a change to ~a, which is not open" uri)]
        [(document-entry-out-of-sync? entry) (void)]
        [else
         (let ([doc (document-entry-document entry)])
           (guard (c [(invalid-params? c) (out-of-sync! s entry (condition->string c))])
             (let ([version (json-check json-integer? (json-ref (json-ref params 'textDocument) 'version) "a version")]
                   [changes (json-check vector? (json-ref params 'contentChanges) "a list of changes")])
               (cond
                 [(<= version (document-version doc))
                  (out-of-sync! s entry (format "version ~a follows version ~a" version (document-version doc)))]
                 [else
                  (let-values ([(new edits) (document-with-changes doc (vector->list changes) (server-encoding s) version)])
                    (if new
                        (begin
                          (document-entry-update! entry new edits)
                          (schedule-diagnostics! s entry)
                          (when (and (document-entry-analysable? entry) (document-config new))
                            (scheduler-document-changed! (server-scheduler s) entry new))
                          (readers-changed! s entry))
                        (out-of-sync! s entry (format "a change of version ~a lies outside the text" version))))]))))])))

  ;; Each project is asked about when its layout is computed, on the thread
  ;; computing it. A layout is out of date once this makes another procedure.
  (define (ask-client-for-directories! s)
    (when (client-configuration? (server-client-capabilities s))
      (let ([directories (lambda (root)
                           (let ([answer (make-mailbox)])
                             (post-state! s (make-settings-wanted root answer))
                             (mailbox-take! answer)))])
        (server-client-directories-set! s directories)
        (scheduler-other-directories-set! (server-scheduler s) directories))))

  (define (ask-settings! s root answer)
    (send-request! s "workspace/configuration"
      (list (cons 'items (vector (list (cons 'scopeUri (path->uri root)) (cons 'section "czlsp")))))
      (lambda (result error)
        (let* ([settings (and (vector? result) (fx= (vector-length result) 1) (vector-ref result 0))]
               [directories (lambda (key)
                              (let ([given (if (json-object? settings) (json-ref settings key 'null) 'null)])
                                (cond
                                  [(eq? given 'null) '()]
                                  [(and (vector? given) (for-all (lambda (d) (and (string? d) (path-absolute? d))) (vector->list given)))
                                   (map normalise-path (vector->list given))]
                                  [else (log! s (log-level warning) "~a for ~a is not a list of absolute paths" key root) '()])))])
          (when error (log! s (log-level warning) "the client did not give its settings for ~a: ~a" root error))
          (mailbox-post! answer
            (cons (directories 'libraryDirectories) (directories 'languageLibraryDirectories)))))))

  (define (did-change-configuration! s)
    (ask-client-for-directories! s)
    (when (eq? (server-poll s) 'waiting) (poll! s)))

  (define (did-close! s params)
    (let* ([uri (document-uri-of params)] [entry (close-document! (server-documents s) uri)])
      (if entry
          (let ([path (document-path (document-entry-document entry))]
                [config (document-config (document-entry-document entry))])
            (forget-entry! s entry)
            (readers-changed! s entry)
            (when (and config (not (kept-project? s (config-root config))))
              (hashtable-delete! (server-layouts s) (config-root config))
              (set-command-error! s (config-root config) #f))
            (if (and path (pair? (contributions-of s path)))
                (publish-closed! s path)
                (publish-diagnostics! s uri #f (vector))))
          (log! s (log-level info) "~a was closed, but is not open under that URI" uri))))

  (define (workspace-folders-of s params)
    (let ([folders (json-ref params 'workspaceFolders 'null)])
      (filter values
        (map (lambda (uri) (and (string? uri) (path-of-uri s uri)))
             (cond
               [(vector? folders) (map (lambda (f) (and (json-object? f) (json-ref f 'uri #f))) (vector->list folders))]
               [(string? (json-ref params 'rootUri 'null)) (list (json-ref params 'rootUri))]
               [else '()])))))

  (define (initialize! s id params)
    (let ([capabilities (parse-client-capabilities (json-ref params 'capabilities '()))]
          [process-id (json-ref params 'processId 'null)])
      (server-client-capabilities-set! s capabilities)
      (server-workspace-folders-set! s (workspace-folders-of s params))
      (server-encoding-set! s (negotiated-position-encoding capabilities))
      (unless (or (eq? process-id 'null) (server-client-watch s))
        (watch-client! s process-id "initialize"))
      (server-lifecycle-set! s 'running)
      (ask-client-for-directories! s)
      (respond! s id
        (list (cons 'capabilities (server-capabilities (server-encoding s) capabilities))
              (cons 'serverInfo (list (cons 'name "czlsp")))))))

  (define (code-action! s id params)
    (let* ([uri (document-uri-of params)] [entry (document-entry-for (server-documents s) uri)])
      (if (not entry)
          (respond! s id (vector))
          (let* ([doc (document-entry-document entry)]
                 [layout (document-layout doc)]
                 [path (and layout (string-append (project-layout-root layout) "/" config-file-name))]
                 [open (and path (open-entry-for-path s path))]
                 [open-doc (and open (document-entry-document open))]
                 [range (json-ref params 'range)]
                 [context (json-check vector? (json-ref (json-ref params 'context '()) 'diagnostics '#()) "a list of diagnostics")]
                 [encoding (server-encoding s)] [capabilities (server-client-capabilities s)])
            (submit-request! s id "textDocument/codeAction"
              (lambda (cancelled?)
                (let-values ([(start end) (json-range->span (document-text doc) encoding range)])
                  (if (not path)
                      (vector)
                      (list->vector
                        (ambiguous-library-actions doc start end
                          (if open-doc
                              (make-config-file path (document-uri open-doc) (document-version open-doc) (document-text open-doc))
                              (make-config-file path (path->uri path) #f (guard (c [(i/o-error? c) #f]) (disk-text path))))
                          (vector->list context) encoding capabilities))))))))))

  (define (snapshot s)
    (take-snapshot (server-documents s) (server-encoding s) (server-client-capabilities s)
      (scheduler-macro-navigation-refusal (server-scheduler s)) (index-view (server-index s)) (index-roots s)))

  ;; An analysis gets as overlays only the open documents its file may
  ;; depend on, since every overlay is part of the identity that keeps a
  ;; worker bound to the file, and an edit of an unrelated document would
  ;; send the next analysis to a fresh worker. The procedure is called
  ;; on a task thread, where reading the documents is allowed.
  (define (overlay-candidates s entry)
    (let ([others (filter values
                    (map (lambda (other)
                           (let ([doc (document-entry-document other)])
                             (and (not (eq? other entry)) (document-path doc) (not (document-entry-out-of-sync? other)) doc)))
                         (document-table-entries (server-documents s))))]
          [files (let ([a (document-entry-analysis entry)]) (if (analysis? a) (map source-file-path (analysis-files a)) '()))]
          [view (index-view (server-index s))])
      (lambda (doc) (dependency-overlays doc others files view))))

  ;; A library the text has only just come to import is in no earlier
  ;; analysis, so the text's own imports count as well as the files the
  ;; last analysis read.
  (define (dependency-overlays doc others files view)
    (let ([paths (make-hashtable string-hash string=?)] [names (make-hashtable equal-hash equal?)]
          [taken (make-eq-hashtable)])
      (define (add-path! p)
        (unless (hashtable-contains? paths p)
          (hashtable-set! paths p #t)
          (let ([sm (index-view-summary view p)])
            (when sm
              (for-each (lambda (i) (if (cdr i) (add-path! (cdr i)) (add-name! (map symbol->string (car i)))))
                (file-summary-imports sm))))))
      (define (add-name! name)
        (hashtable-set! names name #t))
      (define (add-imports! d) (for-each add-name! (cst-imported-libraries (document-cst d))))
      (define (wanted? d)
        (or (hashtable-contains? paths (document-path d))
            (let ([name (document-library-name d)]) (and name (hashtable-contains? names name)))))
      (for-each add-path! files)
      (add-imports! doc)
      (let loop ()
        (let ([added (filter (lambda (d) (and (not (hashtable-contains? taken d)) (wanted? d))) others)])
          (unless (null? added)
            (for-each (lambda (d) (hashtable-set! taken d #t) (add-path! (document-path d)) (add-imports! d)) added)
            (loop))))
      (map (lambda (d) (cons (document-path d) (document-text d))) (filter (lambda (d) (hashtable-contains? taken d)) others))))

  (define (document-library-name d)
    (let*-values ([(c) (document-cst d)] [(header specs) (cst-file-header c)])
      (cond
        [header (library-header-name header)]
        [(and (cst-language-line c) (document-layout d)) (language-file-library-name (document-layout d) (document-path d))]
        [else #f])))

  (define (position-request params)
    (values (document-uri-of params) (json-ref params 'position)))

  (define (offset-in doc encoding position) (json->offset (document-text doc) encoding position))

  ;; A request may name a file that is not open: it is answered from the
  ;; file on disk and the index's summary of that same text, read in the
  ;; request's task, as resolving and reading the file can block.
  (define (closed-snapshot snap folders uri)
    (let ([file (uri->path uri)])
      (and file
           (let* ([path (guard (c [(posix-error? c) file]) (canonical-path file))]
                  [t (and (file-regular? path) (read-disk-text path))])
             (and t
                  (let* ([root (folder-root folders path)]
                         [config (guard (c [(config-error? c) (default-project-config root)])
                                   (find-project-config path root))])
                    (snapshot-with-closed-document snap (make-closed-document uri path t config))))))))

  (define (submit-on-closed-file! s id method uri answer)
    (let ([snap (snapshot s)] [folders (server-workspace-folders s)])
      (submit-request! s id method
        (lambda (cancelled?)
          (let ([snap (closed-snapshot snap folders uri)])
            (if snap (answer snap cancelled?) 'null))))))

  (define (answer-at-position! s id method params answer analysed?)
    (let-values ([(uri position) (position-request params)])
      (let ([entry (document-entry-for (server-documents s) uri)])
        (cond
          [(not entry)
           (submit-on-closed-file! s id method uri
             (lambda (snap cancelled?)
               (answer snap uri (offset-in (snapshot-document snap uri) (server-encoding s) position) cancelled?)))]
          [(and (scheduler-semantic-refusal (server-scheduler s)) (not (analysed? entry)))
           (respond-error! s id (lsp-error request-failed) (scheduler-semantic-refusal (server-scheduler s)))]
          [(and (not (analysed? entry)) (not (document-entry-out-of-sync? entry))
                (or (document-entry-analysable? entry) (not (document-config (document-entry-document entry)))))
           (let ([p (make-pending id method #f)])
             (hashtable-set! (server-pending s) id p)
             (document-entry-retain-version! entry (document-version (document-entry-document entry)))
             (server-parked-set! s
               (cons (make-parked-request p entry (document-version (document-entry-document entry)) analysed?
                       (lambda (snap cancelled?)
                         (answer snap uri (offset-in (snapshot-document snap uri) (server-encoding s) position) cancelled?)))
                     (server-parked s)))
             (add-timer! s first-analysis-wait (lambda () (release-parked! s (lambda (r) (eq? (parked-request-pending r) p))))))]
          [else
           (let ([snap (snapshot s)])
             (submit-request! s id method
               (lambda (cancelled?)
                 (answer snap uri (offset-in (snapshot-document snap uri) (server-encoding s) position) cancelled?))))]))))

  ;; A parked request is answered for the version it was sent for: with the
  ;; analysis that arrived when the document is still at that version, and
  ;; from what existed when it was parked otherwise.
  (define (release-parked! s which?)
    (let-values ([(released kept) (partition which? (server-parked s))])
      (server-parked-set! s kept)
      (for-each
        (lambda (r)
          (let ([p (parked-request-pending r)])
            (when (eq? p (hashtable-ref (server-pending s) (pending-id p) #f))
              (hashtable-delete! (server-pending s) (pending-id p))
              (let ([state (box 'queued)] [entry (parked-request-entry r)])
                (let ([p (make-pending (pending-id p) (pending-method p) state)])
                  (hashtable-set! (server-pending s) (pending-id p) p)
                  (let ([snap (snapshot s)])
                    (submit-task! s
                      (make-task p
                        (if (and (live-entry? s entry)
                                 (eqv? (document-version (document-entry-document entry)) (parked-request-version r)))
                            (lambda (cancelled?) ((parked-request-answer r) snap cancelled?))
                            (lambda (cancelled?) 'null))
                        state))))))))
        released)))

  ;; FormattingOptions are hints the protocol lets a server ignore: the
  ;; style is the project's, so every editor produces the same text.
  (define (formatting! s id method params answer)
    (let ([entry (document-entry-for (server-documents s) (document-uri-of params))])
      (if (not entry)
          (respond! s id 'null)
          (let* ([doc (document-entry-document entry)]
                 [root (if (document-path doc) (fallback-root s (document-path doc)) "/")]
                 [encoding (server-encoding s)])
            (submit-request! s id method
              (lambda (cancelled?) (answer doc (document-format-style doc root) encoding)))))))

  (define (document-symbols! s id params)
    (let ([uri (document-uri-of params)])
      (if (document-entry-for (server-documents s) uri)
          (let ([snap (snapshot s)])
            (submit-request! s id "textDocument/documentSymbol" (lambda (cancelled?) (document-symbols snap uri))))
          (submit-on-closed-file! s id "textDocument/documentSymbol" uri
            (lambda (snap cancelled?) (document-symbols snap uri))))))

  (define (shutdown! s id)
    (vector-for-each
      (lambda (p)
        (when (parked? p)
          (hashtable-delete! (server-pending s) (pending-id p))
          (respond-error! s (pending-id p) (lsp-error request-cancelled) "the server is shutting down")))
      (hashtable-values (server-pending s)))
    (scheduler-stop-all! (server-scheduler s))
    (server-lifecycle-set! s 'shut-down)
    (respond! s id 'null))

  ;; A rename under verification is cancelled by killing its throwaway
  ;; worker, which no cancel box reaches.
  (define (cancel-request! s params)
    (let* ([id (json-ref params 'id)] [p (hashtable-ref (server-pending s) id #f)])
      (when p
        (let ([state (pending-state p)] [run (hashtable-ref (server-renames s) id #f)])
          (if (or (parked? p) run (box-change! state 'queued 'cancelled))
              (begin
                (hashtable-delete! (server-pending s) id)
                (when run
                  (hashtable-delete! (server-renames s) id)
                  (scheduler-cancel-verification! (server-scheduler s) run))
                (respond-error! s id (lsp-error request-cancelled) "the request was cancelled"))
              (box-change! state 'running 'cancel-requested))))))

  (define (rename! s id params)
    (let* ([uri (document-uri-of params)] [position (json-ref params 'position)]
           [new-name (json-check string? (json-ref params 'newName) "a new name")]
           [entry (document-entry-for (server-documents s) uri)])
      (begin-request-progress! s id params "Renaming")
      (cond
        [(json-lone-surrogate? new-name)
         (respond-error! s id (lsp-error invalid-params) "the new name holds a lone UTF-16 surrogate, which is not a character")]
        [(not entry)
         (respond-error! s id (lsp-error request-failed) "no variable or macro here")]
        [else
          (let* ([snap (snapshot s)] [state (box 'queued)] [p (make-pending id "textDocument/rename" state)])
            (hashtable-set! (server-pending s) id p)
            (submit-task! s
              (make-task (make-rename-step p 'plan #f)
                (lambda (cancelled?)
                  (rename-plan snap uri (offset-in (snapshot-document snap uri) (server-encoding s) position) new-name cancelled?))
                state)))])))

  (define (rename-step-done! s step result c)
    (let ([p (rename-step-pending step)])
      (when (eq? p (hashtable-ref (server-pending s) (pending-id p) #f))
        (cond
          [c (request-done! s p #f c)]
          [(eq? (rename-step-kind step) 'plan)
           (if (rename-plan? result)
               (verify-rename! s p result (rename-plan-pairs result) '())
               (request-done! s p result #f))]
          [(and (pair? result) (verification-pair? (car result)))
           (verify-rename! s p (car (rename-step-plan step)) result (cdr (rename-step-plan step)))]
          [else
           ;; A text the plan read changed while the rename was verified, so
           ;; the edits may no longer apply to the client's text, or the
           ;; verification analysed another program than the client's.
           (let ([plan (car (rename-step-plan step))] [documents (server-documents s)])
             (if (or (exists (lambda (v)
                               (let ([entry (document-entry-for documents (car v))])
                                 (not (and entry (eqv? (document-version (document-entry-document entry)) (cdr v))))))
                             (rename-plan-versions plan))
                     (exists (lambda (d)
                               (let ([entry (document-entry-for documents (car d))])
                                 (and entry (not (string=? (text-hash (document-text (document-entry-document entry))) (cdr d))))))
                             (rename-plan-disk-texts plan)))
                 (request-done! s p #f (condition (make-content-modified) (make-message-condition "a file the rename edits or reads has changed")))
                 (request-done! s p result #f)))]))))

  ;; The verdict either answers or names more files to verify, the
  ;; importers of a library whose run-time code quotes syntax, and is then
  ;; given every file verified.
  (define (verify-rename! s p plan pairs verified)
    (let ([id (pending-id p)])
      (hashtable-set! (server-renames s) id
        (scheduler-run-verification! (server-scheduler s) (rename-plan-config plan) (rename-plan-layout plan) pairs
          (lambda (outcome)
            (when (hashtable-contains? (server-renames s) id)
              (hashtable-delete! (server-renames s) id)
              (cond
                [(string? outcome)
                 (request-done! s p #f (condition (make-request-failed)
                                         (make-message-condition (format "renaming could not be verified: ~a" outcome))))]
                [(eq? outcome 'modified)
                 (request-done! s p #f (condition (make-content-modified)
                                         (make-message-condition "a file the rename edits or reads has changed")))]
                [else
                 (let ([capabilities (server-client-capabilities s)] [encoding (server-encoding s)]
                       [verified (append verified outcome)])
                   (submit-task! s
                     (make-task (make-rename-step p 'verdict (cons plan verified))
                       (lambda (cancelled?)
                         (let ([more (rename-verdict plan verified)])
                           (if (null? more) (rename-edit plan capabilities encoding) more)))
                       (box 'queued))))])))))))

  (define (test-run params)
    (let ([milliseconds (json-check fixnum? (json-ref params 'milliseconds) "milliseconds")]
          [fail? (eq? #t (json-ref params 'fail #f))]
          [unencodable? (eq? #t (json-ref params 'unencodable #f))])
      (lambda (cancelled?)
        (let loop ([left milliseconds])
          (cancelled?)
          (when (fx> left 0)
            (sleep (make-time 'time-duration 1000000 0))
            (loop (fx- left 1))))
        (when fail? (error 'czlsp/test/run "the test asked for a failure"))
        (if unencodable? 1/2 'null))))

  (define (release-held-tasks! s)
    (for-each (lambda (t) (post-task! s t)) (reverse (server-held-tasks s)))
    (server-held-tasks-set! s '()))

  ;; Tests wait on these instead of sleeping, and use them to hold work back
  ;; in ways no client can.
  (define (handle-test-request! s id method params)
    (cond
      [(string=? method "czlsp/sync")
       (hashtable-set! (server-pending s) id (make-pending id method #f))
       #t]
      [(string=? method "czlsp/test/run")
       (submit-request! s id method (test-run params))
       #t]
      [(string=? method "czlsp/test/hold")
       (server-holding?-set! s (eq? #t (json-ref params 'held)))
       (unless (server-holding? s) (release-held-tasks! s))
       (respond! s id 'null)
       #t]
      [(string=? method "czlsp/test/index")
       (let ([view (index-view (server-index s))] [library (json-ref params 'library #f)])
         (respond! s id
           (list (cons 'complete (index-view-complete? view))
                 (cons 'files (list->vector (list-sort string<? (index-view-files view))))
                 (cons 'importers (if (string? library) (list->vector (index-view-importers view library)) (vector)))
                 (cons 'workers (scheduler-live-workers (server-scheduler s)))
                 (cons 'analyses (scheduler-analyses-sent (server-scheduler s))))))
       #t]
      [(string=? method "czlsp/test/facts")
       (let* ([uri (document-uri-of params)] [entry (document-entry-for (server-documents s) uri)]
              [a (and entry (document-entry-good-analysis entry))] [f (and a (analysis-facts a))]
              [path (and entry (document-path (document-entry-document entry)))]
              ;; A macro can copy one identifier into several local
              ;; bindings, which share an identity; within one analysis a
              ;; binding's id tells them apart.
              [copies (let ([t (make-hashtable equal-hash equal?)])
                        (when f
                          (for-each (lambda (b) (hashtable-update! t (target-identity b) (lambda (n) (fx+ n 1)) 0))
                            (append (facts-binders f) (facts-keyword-binders f))))
                        t)]
              [identity (lambda (t)
                          (and (or (definition-key? t) (binder? t) (keyword-binder? t))
                               (let ([i (target-identity t)])
                                 (if (and (eq? (car i) 'local) (fx> (hashtable-ref copies i 0) 1))
                                     (format "~s ~s" i (if (binder? t) (binder-id t) (keyword-binder-id t)))
                                     (format "~s" i)))))])
         (respond! s id
           (if f
               (list (cons 'references
                       (list->vector
                         (filter values
                           (append
                             (map (lambda (r)
                                    (let ([i (identity (reference-target r))])
                                      (and i (vector (reference-path r) (reference-start r) (reference-end r) i))))
                                  (facts-references f))
                             (map (lambda (a)
                                    (let ([i (identity (assignment-target a))])
                                      (and i (assignment-target-start a)
                                           (vector (assignment-path a) (assignment-target-start a) (assignment-target-end a) i))))
                                  (facts-assignments f))))))
                     (cons 'definitions
                       (list->vector
                         (append
                           (filter values
                             (map (lambda (b)
                                    (and (binder-start b) (string=? (binder-path b) path)
                                         (vector (binder-start b) (binder-end b) (identity b))))
                                  (facts-binders f)))
                           (filter values
                             (map (lambda (b)
                                    (and (keyword-binder-start b) (string=? (keyword-binder-path b) path)
                                         (vector (keyword-binder-start b) (keyword-binder-end b) (identity b))))
                                  (facts-keyword-binders f)))))))
               'null)))
       #t]
      [(string=? method "czlsp/test/documentText")
       (let ([uri (document-uri-of params)]
             [snap (snapshot s)])
         (submit-request! s id method
           (lambda (cancelled?)
             (let ([doc (snapshot-document snap uri)])
               (if doc
                   (list (cons 'version (document-version doc)) (cons 'text (text-string (document-text doc))))
                   'null)))))
       #t]
      [(string=? method "czlsp/test/writeStandardOutput")
       ;; Chez closes the descriptor of a file port it collects, and this
       ;; port's descriptor is 1, so the port is kept.
       (unless (server-stray-output-port s) (server-stray-output-port-set! s (standard-output-port)))
       (let ([port (server-stray-output-port s)])
         (put-bytevector port (string->utf8 "stray output through a port\n"))
         (flush-output-port port))
       (write-fd 1 (string->utf8 "stray output through the C library\n"))
       (respond! s id 'null)
       #t]
      [else #f]))

  (define (handle-request! s id method params)
    (case (server-lifecycle s)
      [(uninitialized)
       (if (string=? method "initialize")
           (initialize! s id params)
           (respond-error! s id (lsp-error server-not-initialized) "the server has not been initialized"))]
      [(shut-down) (respond-error! s id (lsp-error invalid-request) "the server has been shut down")]
      [else
       (cond
         [(hashtable-contains? (server-pending s) id)
          (respond-error! s id (lsp-error invalid-request) (format "request ~s is still pending" id))]
         [(string=? method "initialize") (respond-error! s id (lsp-error invalid-request) "the server is already initialized")]
         [(string=? method "shutdown") (shutdown! s id)]
         [(string=? method "textDocument/codeAction") (code-action! s id params)]
         [(string=? method "textDocument/documentSymbol") (document-symbols! s id params)]
         [(string=? method "textDocument/definition")
          (answer-at-position! s id method params (ignoring-cancel definition) document-entry-good-analysis)]
         [(string=? method "textDocument/hover")
          (answer-at-position! s id method params (ignoring-cancel hover) document-entry-good-analysis)]
         [(string=? method "textDocument/signatureHelp")
          (answer-at-position! s id method params (ignoring-cancel signature-help) document-entry-names-analysis)]
         [(string=? method "textDocument/prepareRename")
          (answer-at-position! s id method params (ignoring-cancel prepare-rename) document-entry-good-analysis)]
         [(string=? method "textDocument/rename") (rename! s id params)]
         [(string=? method "textDocument/references")
          (let ([include-declaration? (eq? #t (json-ref (json-ref params 'context '()) 'includeDeclaration #f))])
            (begin-request-progress! s id params "Finding references")
            (answer-at-position! s id method params
              (lambda (snap uri offset cancelled?) (references snap uri offset include-declaration? cancelled?))
              document-entry-good-analysis))]
         [(string=? method "workspace/symbol")
          (let ([query (json-check string? (json-ref params 'query) "a query")] [snap (snapshot s)])
            (begin-request-progress! s id params "Finding symbols")
            (if (json-lone-surrogate? query)
                (respond! s id (vector))
                (submit-request! s id method (lambda (cancelled?) (workspace-symbols snap query cancelled?)))))]
         [(string=? method "textDocument/documentHighlight")
          (answer-at-position! s id method params (ignoring-cancel document-highlights) document-entry-good-analysis)]
         [(string=? method "textDocument/completion")
          (answer-at-position! s id method params (ignoring-cancel completion) document-entry-names-analysis)]
         [(string=? method "textDocument/formatting") (formatting! s id method params document-formatting)]
         [(string=? method "textDocument/rangeFormatting")
          (let ([range (json-ref params 'range)])
            (formatting! s id method params
              (lambda (doc style encoding) (range-formatting doc style encoding range))))]
         [(string=? method "textDocument/onTypeFormatting")
          (let ([position (json-ref params 'position)])
            (formatting! s id method params
              (lambda (doc style encoding) (on-type-formatting doc style encoding position))))]
         [(and (server-test? s) (handle-test-request! s id method params)) (void)]
         [else (respond-error! s id (lsp-error method-not-found) (format "unknown method ~a" method))])]))

  (define (handle-notification! s method params)
    (cond
      [(string=? method "exit") (finish! s (exit-status-on-request s))]
      [(not (eq? (server-lifecycle s) 'running)) (void)]
      [(string=? method "textDocument/didOpen") (did-open! s params)]
      [(string=? method "textDocument/didChange") (did-change! s params)]
      [(string=? method "textDocument/didClose") (did-close! s params)]
      [(string=? method "textDocument/didSave") (did-save! s params)]
      [(string=? method "$/cancelRequest") (cancel-request! s params)]
      [(string=? method "initialized") (register-watchers! s) (start-indexing! s)]
      [(string=? method "workspace/didChangeConfiguration") (did-change-configuration! s)]
      [(string=? method "workspace/didChangeWatchedFiles") (did-change-watched-files! s params)]
      [(string=? method "window/workDoneProgress/cancel") (cancel-indexing! s (json-ref params 'token))]
      [else (log! s (log-level debug) "ignored notification ~a" method)]))

  (define (request-id? x) (or (string? x) (json-integer? x)))

  ;; Some clients send null as the parameters of a method that takes none,
  ;; which JSON-RPC does not allow; it is read as no parameters.
  (define (handle-client-message! s json)
    (let* ([object? (json-object? json)]
           [has? (lambda (key) (and object? (assq key json) #t))]
           [field (lambda (key) (cdr (assq key json)))]
           [id (and (has? 'id) (field 'id))]
           [method (and (has? 'method) (field 'method))]
           [params (if (and (has? 'params) (not (eq? (field 'params) 'null))) (field 'params) '())])
      (cond
        [(not (and object? (has? 'jsonrpc) (equal? (field 'jsonrpc) "2.0")
                   (or (json-object? params) (vector? params))))
         (if (request-id? id)
             (respond-error! s id (lsp-error invalid-request) "not a JSON-RPC 2.0 message")
             (log! s (log-level warning) "ignored a message that is not JSON-RPC 2.0"))]
        [(and (string? method) (has? 'id))
         (if (request-id? id)
             (guard (c [(invalid-params? c) (respond-error! s id (lsp-error invalid-params) (condition->string c))])
               (handle-request! s id method params))
             (respond-error! s 'null (lsp-error invalid-request) (format "~s is not a request id" id)))]
        [(string? method)
         (guard (c [(invalid-params? c) (log! s (log-level warning) "ignored ~a: ~a" method (condition->string c))])
           (handle-notification! s method params))]
        [(and (has? 'id) (or (has? 'result) (has? 'error))) (response-received! s id json)]
        [else (respond-error! s (if (request-id? id) id 'null) (lsp-error invalid-request) "not a request or a notification")])))

  (define (handle-message! s m)
    (cond
      [(client-message? m) (handle-client-message! s (client-message-json m))]
      [(task-done? m)
       (let ([key (task-done-key m)] [result (task-done-result m)] [c (task-done-condition m)])
         (cond
           [(pending? key) (request-done! s key result c)]
           [(rename-step? key) (rename-step-done! s key result c)]
           [(drop-task? key) (drop-task-done! s key result c)]
           [(diagnostics-task? key) (diagnostics-done! s key result c)]
           [(config-task? key) (config-done! s key result c)]
           [(include-task? key) (include-done! s key result c)]
           [(poll-task? key) (poll-done! s result c)]
           [(enumeration-task? key) (enumeration-done! s result c)]
           [(watched-task? key) (watched-done! s result c)]
           [(scheduler-task? key) (scheduler-task-done! (server-scheduler s) key result c)]))]
      [(settings-wanted? m) (ask-settings! s (settings-wanted-root m) (settings-wanted-answer m))]
      [(worker-event? m) (scheduler-handle-event! (server-scheduler s) m)]
      [(client-parse-error? m) (respond-error! s 'null (lsp-error parse-error) (client-parse-error-message m))]
      [(input-ended? m) (finish! s (exit-status-on-request s))]
      [(input-failed? m)
       (log! s (log-level error) "cannot read the client's messages: ~a" (condition->string (input-failed-condition m)))
       (finish! s 1)]
      [(thread-failed? m)
       (log! s (log-level error) "thread ~a failed: ~a" (thread-failed-name m) (condition->string (thread-failed-condition m)))
       (if (assq (thread-failed-name m) (server-pools s))
           (start-pool-thread! s (thread-failed-name m))
           (finish! s 1))]))

  ;; Timers run on every iteration, before the message, so a client that
  ;; never stops sending cannot delay them.
  (define (state-loop s)
    (let loop ()
      (run-due-timers! s)
      (scheduler-run-due! (server-scheduler s))
      (unless (server-exit-status s)
        (let ([m (let ([deadline (let ([a (next-deadline s)] [b (scheduler-next-deadline (server-scheduler s))])
                                   (cond [(not a) b] [(not b) a] [(time<? a b) a] [else b]))])
                   (if deadline
                       (mailbox-take! (server-state-mailbox s) deadline)
                       (mailbox-take! (server-state-mailbox s))))])
          (unless (mailbox-timeout? m) (handle-message! s m))
          (answer-parked-syncs! s)
          (unless (server-exit-status s) (loop))))))

  ;; Chez's own interrupt handler runs only after the main thread has spent
  ;; about a thousand timer ticks in Scheme code, so an idle server would not
  ;; end on Ctrl-C; the default action ends it at once. An ignored SIGCHLD
  ;; inherited from the launcher would let the kernel reap children before
  ;; they can be waited for.
  (define (reset-signals!)
    (set-signal-default! signal-child)
    (set-signal-default! signal-interrupt))

  ;; Writes to file descriptor 1 from Chez's C code, a foreign library or a
  ;; port opened later go to the log; only the writer holds the descriptor
  ;; the client reads.
  (define (protect-standard-output!)
    (let ([protocol-fd (duplicate-fd 1)])
      (duplicate-fd-onto 2 1)
      protocol-fd))

  (define (console-port log-mailbox)
    (let ([port (make-custom-textual-output-port "console"
                  (lambda (str start count)
                    (mailbox-post! log-mailbox (substring str start (fx+ start count)))
                    count)
                  #f #f #f)])
      (set-textual-port-output-size! port 0)
      port))

  (define usage
    "usage: czlsp [--stdio] [--clientProcessId N] [--log-level error|warning|info|debug] [--test]

Opening a file or a workspace runs the project's macros, and the program its
.cz names, if any: (library-directories (command \"PROGRAM\" \"ARGUMENT\" ...)).
")

  (define (parse-arguments arguments)
    (let loop ([arguments arguments] [client #f] [level (log-level info)] [test? #f])
      (define (number-argument s)
        (let ([n (string->number s 10)])
          (unless (and n (exact? n) (integer? n)) (errorf 'czlsp "~a is not a process id" s))
          n))
      (cond
        [(null? arguments) (values client level test?)]
        [(string=? (car arguments) "--stdio") (loop (cdr arguments) client level test?)]
        [(string=? (car arguments) "--help") (display usage) (exit 0)]
        [(string=? (car arguments) "--test") (loop (cdr arguments) client level #t)]
        [(and (string=? (car arguments) "--clientProcessId") (pair? (cdr arguments)))
         (loop (cddr arguments) (number-argument (cadr arguments)) level test?)]
        [(and (fx> (string-length (car arguments)) 18)
              (string=? (substring (car arguments) 0 18) "--clientProcessId="))
         (loop (cdr arguments) (number-argument (substring (car arguments) 18 (string-length (car arguments))))
               level test?)]
        [(and (string=? (car arguments) "--log-level") (pair? (cdr arguments))
              (memq (string->symbol (cadr arguments)) (enum-set->list (enum-set-universe (log-level-set)))))
         (loop (cddr arguments) client (string->symbol (cadr arguments)) test?)]
        [else (errorf 'czlsp "unknown argument ~a\n~a" (car arguments) usage)])))

  (define (run-language-server arguments)
    (let-values ([(client-pid level test?) (parse-arguments arguments)])
      (reset-signals!)
      (remove-stale-worker-directories!)
      (let* ([protocol-fd (protect-standard-output!)]
             [log-mailbox (make-mailbox log-capacity)]
             [s (make-server (make-mailbox) (make-mailbox) log-mailbox
                  (map (lambda (name) (cons name (make-mailbox))) '(request-pool layout-pool document-pool)) level test?
                  (make-document-table) (make-hashtable equal-hash equal?)
                  'uninitialized (parse-client-capabilities '()) (position-encoding utf-16) '()
                  #f #f '() 0 #f #f #f '() (make-hashtable string-hash string=?) (make-hashtable equal-hash equal?)
                  (make-hashtable string-hash string=?) '() #f
                  (make-index) '() (make-hashtable string-hash string=?) (make-hashtable string-hash string=?) 1 #f #f (make-hashtable equal-hash equal?)
                  (make-hashtable equal-hash equal?) (make-eq-hashtable) (make-eq-hashtable) no-other-directories)])
        (server-scheduler-set! s
          (make-scheduler (worker-program-beside (car (command-line))) (server-state-mailbox s)
            (make-scheduler-callbacks
              (lambda (key thunk) (submit-task! s (make-task key thunk (box 'queued))))
              (lambda (line) (log! s (log-level info) "~a" line))
              (lambda (message)
                (log! s (log-level error) "~a" message)
                (send! s (lsp-notification "window/showMessage" (list (cons 'type 1) (cons 'message message)))))
              (lambda (entry doc analysis) (analysis-delivered! s entry doc analysis))
              (lambda (entry doc analysis copy-map) (repaired-delivered! s entry doc analysis copy-map))
              (lambda (entry doc config error layout)
                (and (live-entry? s entry)
                     (begin
                       (install-configuration! s entry config error (document-entry-analysable? entry) layout)
                       (document-entry-document entry))))
              (lambda (entry doc) (document-entry-retain-version! entry (document-version doc)))
              (lambda (entry) (includers-of s (document-path (document-entry-document entry))))
              (lambda (entry) (overlay-candidates s entry))
              (lambda (path outcome) (summaries-delivered! s path outcome)))
            (if test? 0 analysis-debounce)
            (if (and test? (let ([v (getenv "CZ_TEST_DOCTORED_SHAPES")]) (and v (not (string=? v "")))))
                '("--test-doctored-shapes")
                '())))
        (console-output-port (console-port log-mailbox))
        (console-error-port (console-output-port))
        (thread-port-maker
          (lambda (name)
            (make-line-output-port name
              (lambda (line) (mailbox-post! log-mailbox (format "czlsp ~a: ~a\n" name line))))))
        (let ([out ((thread-port-maker) 'state)])
          (parameterize ([current-output-port out] [current-error-port out])
            (start-thread! s 'log (lambda () (write-log s)))
            (start-thread! s 'writer (lambda () (write-client-messages s (open-fd-output-port protocol-fd))))
            (start-thread! s 'reader (lambda () (read-client-messages s)))
            (do ([i 0 (fx+ i 1)]) ((fx= i pool-size)) (for-each (lambda (pool) (start-pool-thread! s (car pool))) (server-pools s)))
            (when client-pid (watch-client! s client-pid "--clientProcessId"))
            ;; The state thread owns every table, and after an unexpected
            ;; error none of them can be trusted; stopping lets the client
            ;; start a clean server.
            (guard (c [#t
                       (log! s (log-level error) "internal error: ~a" (condition->string c))
                       (when (eq? (server-lifecycle s) 'running)
                         (send! s (lsp-notification "window/showMessage"
                                    (list (cons 'type 1)
                                          (cons 'message (format "czlsp stopped after an internal error: ~a"
                                                           (condition->string c)))))))
                       (finish! s 1)])
              (state-loop s))
            (stop-library-commands!)
            (remove-worker-directories!)
            (server-exit-status s)))))))
