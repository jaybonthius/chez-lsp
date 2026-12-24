(library (lsp scheduler)
  (export
    make-scheduler scheduler? scheduler-task? scheduler-idle? make-scheduler-callbacks
    scheduler-macro-navigation-refusal scheduler-semantic-refusal
    scheduler-document-changed! scheduler-document-closed! scheduler-handle-event!
    scheduler-task-done! scheduler-next-deadline scheduler-run-due! scheduler-stop-all!
    ;; indexing in the background worker
    scheduler-index! scheduler-index-cancel! scheduler-index-pending scheduler-indexing?
    ;; analyses in a throwaway worker
    scheduler-run-throwaway!
    ;; rename verification in pairs of throwaway workers
    make-verification-pair verification-pair? verification-pair-path
    verification-pair-comparison
    verified-file-pair verified-file-before verified-file-after verified-file-phase0-syntax
    scheduler-run-verification! scheduler-cancel-verification!
    ;; what a test counts
    scheduler-live-workers scheduler-analyses-sent scheduler-other-directories-set!)
  (import (chezscheme) (lsp worker) (lsp analysis) (analysis document) (analysis config)
          (analysis threads) (analysis posix) (analysis text) (lsp lint)
          (analysis project) (lsp expander) (lsp facts) (analysis reader) (lsp index)
          (analysis diagnostic) (lsp canonical)
          (lsp state) (lsp outline) (lsp absent-paths))

  (define-record-type job
    (nongenerative) (sealed #t)
    (fields key
            (mutable document) (mutable due) (mutable phase) (mutable worker)
            (mutable prepared) (mutable failures) (mutable changes) (mutable held?) (mutable stock-retry)))

  ;; stamp is the indexed file's stamp from before its text was read, so a
  ;; change made after the read is still seen as one.
  (define-record-type prepared
    (nongenerative) (sealed #t)
    (fields document config config-error layout request differs-from-disk? repaired overlays stamp))

  (define-record-type index-key (nongenerative) (sealed #t) (fields path config layout includers))

  ;; A run of analyses in a worker of its own, killed when the run ends,
  ;; because what it analyses (a text with an import removed) must not stay
  ;; installed in a worker that analyses anything else.
  (define-record-type throwaway
    (nongenerative) (sealed #t)
    (fields config layout on-done
            (mutable pending) (mutable sent) (mutable results) (mutable worker) (mutable cancelled?) (mutable expander)))

  ;; Before and after cannot share a worker, which never expands an
  ;; installed library again, so each side has a fresh worker of its own,
  ;; and the two run at once, since each waits for the comparison to
  ;; consume what it wrote.
  (define-record-type verification-pair
    (nongenerative) (sealed #t)
    (fields path before after rename comparison))

  ;; before is #f when its worker was stopped at the first difference.
  (define-record-type verified-file
    (nongenerative) (sealed #t)
    (fields pair before after phase0-syntax))

  (define-record-type verification
    (nongenerative) (sealed #t)
    (fields config layout on-done
            (mutable pending) (mutable done) (mutable current)
            (mutable before) (mutable after) (mutable before-result) (mutable after-result)
            (mutable cancelled?) (mutable expander)))

  (define-record-type scheduler-task
    (nongenerative) (sealed #t)
    (fields kind job worker document))

  ;; A dead worker's end of channel can still fail its analysis, so its use
  ;; is kept as long as an event refers to the worker.
  (define-record-type use
    (nongenerative) (sealed #t)
    (fields (mutable job) (mutable binding) (mutable last-used) role (mutable overlays)))

  ;; Eight procedures in a row are easily passed in the wrong order, so each
  ;; is checked for the number of arguments its role takes. configured!
  ;; returns the document that now carries the configuration, or #f when
  ;; the document is no longer open.
  (define-record-type (callbacks make-scheduler-callbacks callbacks?)
    (nongenerative) (sealed #t)
    (fields submit! log! show-message! deliver! deliver-repaired! configured! dispatched! includers
            overlays deliver-summaries!)
    (protocol
      (lambda (new)
        (lambda (submit! log! show-message! deliver! deliver-repaired! configured! dispatched! includers
                 overlays deliver-summaries!)
          (for-each
            (lambda (name p arguments)
              (unless (and (procedure? p) (logbit? arguments (procedure-arity-mask p)))
                (assertion-violationf 'make-scheduler-callbacks "~a ~s does not take ~a arguments" name p arguments)))
            '(submit! log! show-message! deliver! deliver-repaired! configured! dispatched! includers
              overlays deliver-summaries!)
            (list submit! log! show-message! deliver! deliver-repaired! configured! dispatched! includers
                  overlays deliver-summaries!)
            '(2 1 1 3 4 5 2 1 1 2))
          (new submit! log! show-message! deliver! deliver-repaired! configured! dispatched! includers
               overlays deliver-summaries!)))))

  (define-record-type (scheduler new-scheduler scheduler?)
    (nongenerative) (sealed #t)
    (fields program events callbacks debounce worker-arguments
            jobs (mutable workers) uses (mutable next-id) (mutable tasks)
            deaths paused-until (mutable warned-budget?)
            (mutable scan-due) (mutable scan-running?) scanned
            (mutable expander) (mutable expander-after-failure?) (mutable expander-marker)
            (mutable stock-hello?) (mutable semantic-refusal)
            (mutable index-queue) (mutable index-queue-back) index-queued (mutable index-job)
            (mutable throwaways) (mutable throwaway)
            (mutable verifications) (mutable verification) (mutable other-directories)))

  ;; A repaired copy places closers by a guess, so its macros run on
  ;; altered structure; a runaway must not hold the worker long.
  (define repaired-timeout 5)

  (define crash-window 60)
  (define crash-pause 60)
  (define crash-limit 3)

  (define scan-interval 2)
  (define scan-limit 20000)

  (define (make-scheduler program events callbacks debounce worker-arguments)
    (unless (callbacks? callbacks)
      (assertion-violationf 'make-scheduler "~s is not a scheduler-callbacks record" callbacks))
    (new-scheduler program events callbacks debounce worker-arguments
      (make-eq-hashtable) '() (make-weak-eq-hashtable) 0 0 (make-hashtable string-hash string=?)
      (make-hashtable string-hash string=?) #f #f #f
      (make-hashtable string-hash string=?)
      #f #f #f #f #f '() '() (make-hashtable string-hash string=?) #f '() #f '() #f no-other-directories))

  (define (scheduler-submit! s) (callbacks-submit! (scheduler-callbacks s)))
  (define (scheduler-log! s) (callbacks-log! (scheduler-callbacks s)))
  (define (scheduler-show-message! s) (callbacks-show-message! (scheduler-callbacks s)))
  (define (scheduler-deliver! s) (callbacks-deliver! (scheduler-callbacks s)))
  (define (scheduler-deliver-repaired! s) (callbacks-deliver-repaired! (scheduler-callbacks s)))
  (define (scheduler-configured! s) (callbacks-configured! (scheduler-callbacks s)))
  (define (scheduler-dispatched! s) (callbacks-dispatched! (scheduler-callbacks s)))
  (define (scheduler-includers s) (callbacks-includers (scheduler-callbacks s)))
  (define (scheduler-overlays s) (callbacks-overlays (scheduler-callbacks s)))
  (define (scheduler-deliver-summaries! s) (callbacks-deliver-summaries! (scheduler-callbacks s)))

  (define (now) (current-time 'time-monotonic))

  (define (live s) (filter (lambda (w) (not (eq? (worker-state w) 'dead))) (scheduler-workers s)))

  (define (limits-of w) (config-worker-limits (worker-config w)))

  (define (use-of s w) (hashtable-ref (scheduler-uses s) w #f))
  (define (worker-task s w) (let ([u (use-of s w)]) (and u (use-job u))))
  (define (worker-task-set! s w j) (use-job-set! (use-of s w) j))
  (define (worker-binding s w) (let ([u (use-of s w)]) (and u (use-binding u))))
  (define (worker-last-used s w) (use-last-used (use-of s w)))
  (define (worker-role s w) (let ([u (use-of s w)]) (and u (use-role u))))
  (define (foreground-live s) (filter (lambda (w) (eq? (worker-role s w) 'foreground)) (live s)))

  (define (index-job? j) (index-key? (job-key j)))

  (define (project-of config) (config-root config))

  ;; Each live worker holds a slot, counted at its recycle threshold, a
  ;; quarter of its memory limit, whatever its role: open documents,
  ;; indexing or a throwaway run.
  (define (budget-slots s config)
    (let* ([limits (config-worker-limits config)]
           [budget (apply min (worker-limits-memory-budget limits)
                     (map (lambda (w) (worker-limits-memory-budget (limits-of w))) (live s)))]
           [threshold (quotient (worker-limits-memory limits) 4)])
      (when (and (< budget threshold) (not (scheduler-warned-budget? s)))
        (scheduler-warned-budget?-set! s #t)
        ((scheduler-log! s) (format "the memory budget of ~a MiB is below one worker's ~a MiB; using one worker"
                              (quotient budget (* 1024 1024)) (quotient threshold (* 1024 1024)))))
      (max 1 (quotient budget threshold))))

  ;; Open documents get at most one slot fewer than there are, so indexing
  ;; and throwaway runs always find one.
  (define (foreground-limits s config)
    (let ([slots (budget-slots s config)] [limits (config-worker-limits config)])
      (values (min (worker-limits-foreground limits) (max 1 (- slots 1))) (max 1 (- slots 1)) slots)))

  (define (scheduler-live-workers s) (length (live s)))

  (define (scheduler-analyses-sent s) (scheduler-next-id s))

  (define (failing-jobs s)
    (filter (lambda (j) (pair? (job-failures j))) (vector->list (hashtable-values (scheduler-jobs s)))))

  (define (release-held! s project)
    (for-each
      (lambda (j)
        (when (or (not project) (equal? (job-project j) project))
          (job-failures-set! j '())
          (job-changes-set! j '())
          (when (job-held? j) (job-held?-set! j #f) (job-due-set! j (deadline-after 0)))))
      (vector->list (hashtable-values (scheduler-jobs s))))
    (if project
        (hashtable-delete! (scheduler-scanned s) project)
        (hashtable-clear! (scheduler-scanned s))))

  (define (job-project j)
    (let ([config (document-config (job-document j))]) (and config (project-of config))))

  (define (failing-projects s)
    (let loop ([js (failing-jobs s)] [acc '()])
      (cond
        [(null? js) (reverse acc)]
        [(or (not (job-project (car js))) (assoc (job-project (car js)) acc)) (loop (cdr js) acc)]
        [else (loop (cdr js) (cons (cons (job-project (car js)) (job-document (car js))) acc))])))

  ;; A document whose analysis crashed or timed out twice is not analysed
  ;; again until something in its project changes. Without file events
  ;; from the client, the stamps of the project's source and configuration
  ;; files are taken at the first failure and compared every few seconds
  ;; while any such document waits.
  (define (scan-thunk projects)
    (lambda (cancelled?)
      (map (lambda (project)
             (let-values ([(stamps complete?) (project-stamps (document-config (cdr project)) (document-layout (cdr project)))])
               (list (car project) stamps complete?)))
           projects)))

  (define (project-stamps config layout)
    (let ([stamps (make-hashtable string-hash string=?)] [count 0] [complete? #t])
      (define (note! p)
        (let ([st (guard (c [(posix-error? c) #f]) (file-stamp p))])
          (hashtable-set! stamps p (and st (file-stamp->list st)))))
      (define (walk dir extensions)
        (when (file-directory? dir)
          (for-each
            (lambda (name)
              (let ([p (string-append dir "/" name)])
                (cond
                  [(char=? (string-ref name 0) #\.) (void)]
                  [(not complete?) (void)]
                  [(file-directory? p) (walk p extensions)]
                  [(not (member (string-append "." (or (path-extension p) "")) extensions)) (void)]
                  [(fx= count scan-limit) (set! complete? #f)]
                  [else
                   (set! count (fx+ count 1))
                   (note! p)])))
            (guard (c [(i/o-error? c) '()]) (directory-list dir)))))
      (for-each (lambda (f) (note! (car f))) (config-files config))
      (for-each note! (config-absent-files config))
      (for-each (lambda (dir) (walk dir (config-source-extensions config)))
        (cons (config-root config) (project-layout-library-directories layout)))
      (values
        (list-sort (lambda (a b) (string<? (car a) (car b)))
          (map (lambda (k) (cons k (hashtable-ref stamps k #f))) (vector->list (hashtable-keys stamps))))
        complete?)))

  (define (start-scan! s)
    (scheduler-scan-running?-set! s #t)
    (scheduler-scan-due-set! s #f)
    (submit! s 'scan #f #f #f (scan-thunk (failing-projects s))))

  (define (scheduler-idle? s)
    (and (fx= (scheduler-tasks s) 0)
         (for-all (lambda (p) (hashtable-contains? (scheduler-scanned s) (car p))) (failing-projects s))
         (for-all (lambda (j) (and (not (job-due j)) (memq (job-phase j) '(idle))))
                  (vector->list (hashtable-values (scheduler-jobs s))))
         (not (scheduler-indexing? s))
         (null? (scheduler-throwaways s)) (not (scheduler-throwaway s))
         (null? (scheduler-verifications s)) (not (scheduler-verification s))))

  (define (submit! s kind job worker document thunk)
    (scheduler-tasks-set! s (fx+ (scheduler-tasks s) 1))
    ((scheduler-submit! s) (make-scheduler-task kind job worker document) thunk))

  (define (repaired-job? j)
    (let ([p (job-prepared j)]) (and p (prepared-repaired p) #t)))

  (define (scheduler-document-changed! s key doc)
    (let ([j (or (hashtable-ref (scheduler-jobs s) key #f)
                 (let ([j (make-job key doc #f 'idle #f #f '() '() #f #f)])
                   (hashtable-set! (scheduler-jobs s) key j)
                   j))])
      (let ([hash (text-hash (document-text doc))])
        (unless (and (pair? (job-failures j)) (string=? (car (job-failures j)) hash))
          (job-failures-set! j '()))
        (unless (and (pair? (job-changes j)) (string=? (car (job-changes j)) hash))
          (job-changes-set! j '())))
      (job-held?-set! j #f)
      (job-document-set! j doc)
      (when (and (repaired-job? j) (eq? (job-phase j) 'running) (job-worker j))
        (let ([w (job-worker j)])
          (when (eq? (worker-task s w) j) (worker-task-set! s w #f))
          (job-worker-set! j #f)
          (job-phase-set! j 'idle)
          (worker-kill! w)))
      (job-due-set! j (deadline-after (scheduler-debounce s)))))

  (define (scheduler-document-closed! s key)
    (let ([j (hashtable-ref (scheduler-jobs s) key #f)])
      (when j
        (hashtable-delete! (scheduler-jobs s) key)
        (let ([w (job-worker j)])
          (when (and w (eq? (worker-task s w) j))
            (worker-task-set! s w #f)
            (worker-kill! w)))
        (for-each (lambda (w) (when (eq? (worker-binding s w) key) (worker-recycle! w))) (live s)))))

  (define (scheduler-stop-all! s)
    (for-each worker-kill! (live s)))

  (define (prepare-thunk s j doc includers overlays-of)
    (define directories (scheduler-other-directories s))
    (lambda (cancelled?)
      (let* ([config (document-config doc)]
             [layout (document-layout doc)]
             [path (document-path doc)])
        (let-values ([(config config-error layout)
                      (if (and (config-current? config) layout (project-layout-current? layout directories))
                          (values config #f layout)
                          (let-values ([(fresh error)
                                        (guard (c [(config-error? c) (values (default-project-config (config-root config) c) c)])
                                          (let ([fresh (find-project-config path (config-root config))])
                                            (check-lint-settings fresh)
                                            (values fresh #f)))])
                            (values fresh error
                              (compute-project-layout fresh
                                (and layout (string=? (project-layout-root layout) (config-root fresh)) layout)
                                directories))))])
          ;; A worker runs in its project's root; a document in a directory
          ;; that does not exist, such as one not yet saved, has none.
          (cond
            [(not (file-directory? (config-root config)))
             (make-prepared doc config config-error layout #f #f #f '() #f)]
            [else
             (let* ([cst (document-cst doc)]
                    [kind (file-kind-of config path cst includers)]
                    [overlays (filter (lambda (o) (not (disk-has-text? (car o) (cdr o)))) (overlays-of doc))]
                    [request (make-analysis-request path (document-text doc) cst kind
                               (file-kind-guessed? config path cst includers)
                               (project-layout-for-text layout (and (cst-language-line cst) #t)) overlays)])
               (cond
                 [request
                  (make-prepared doc config config-error layout request
                    (not (disk-has-text? path (document-text doc))) #f
                    (overlay-identity overlays) #f)]
                 [(and (fx> (vector-length (cst-diagnostics cst)) 0) (repair-text (document-text doc) cst))
                  => (lambda (r)
                       (make-prepared doc config config-error layout (make-repaired-request path r kind (project-layout-for-text layout (and (cst-language-line cst) #t))) #t r '() #f))]
                 [else (make-prepared doc config config-error layout #f #f #f '() #f)]))])))))

  (define (overlay-identity overlays)
    (list-sort (lambda (a b) (string<? (car a) (car b)))
      (map (lambda (o) (cons (car o) (text-hash (cdr o)))) overlays)))

  (define (disk-has-text? path t)
    (guard (c [(i/o-error? c) #f])
      (let ([bv (call-with-port (open-file-input-port path) get-bytevector-all)])
        (string=? (text-hash (make-text (decode-source-bytes (if (eof-object? bv) (make-bytevector 0) bv))))
                  (text-hash t)))))

  ;; A warm worker keeps the libraries it loaded and never reads them again,
  ;; so before it gets another analysis every file it loaded must still have
  ;; the stamp it had, and every path that would have shadowed one must
  ;; still be absent.
  (define (stamp-check-thunk w)
    (let ([files (worker-loaded-files w)] [absent (worker-absent-files w)] [config (worker-config w)])
      (lambda (cancelled?)
        (and (for-all (lambda (f) (let ([now (path-stamp (car f))]) (and (file-stamp? now) (equal? (file-stamp->list now) (cdr f)))))
                      files)
             (not (absent-paths-appeared? absent))
             (config-current? config)))))

  (define (decode-thunk j w result)
    (let ([request (prepared-request (job-prepared j))]
          [macro (if (eq? (worker-expander-outcome w) 'patched) (macro-navigation patched) (macro-navigation stock))])
      (lambda (cancelled?)
        (analysis-from-result result request macro))))

  (define (start-job! s j)
    (let ([doc (job-document j)])
      (job-due-set! j #f)
      (job-phase-set! j 'preparing)
      (submit! s 'prepare j #f doc
        (prepare-thunk s j doc ((scheduler-includers s) (job-key j)) ((scheduler-overlays s) (job-key j))))))

  (define (deliver! s j doc analysis)
    ((scheduler-deliver! s) (job-key j) doc analysis))

  (define (fail-job! s j doc reason crash?)
    (job-phase-set! j 'idle)
    (job-worker-set! j #f)
    (when crash?
      (let ([hash (text-hash (document-text doc))])
        (job-failures-set! j
          (if (and (pair? (job-failures j)) (string=? (car (job-failures j)) hash))
              (cons hash (+ (cdr (job-failures j)) 1))
              (cons hash 1))))
      (unless (or (scheduler-scan-running? s) (scheduler-scan-due s))
        (scheduler-scan-due-set! s (deadline-after 0))))
    ;; A one-off crash would show a failure only until its retry finished.
    (cond
      [(not (eq? doc (job-document j)))
       (deliver! s j doc (failed-analysis (document-path doc) (document-text doc) reason))
       (job-due-set! j (deadline-after 0))]
      [(and crash? (< (cdr (job-failures j)) 2)) (job-due-set! j (deadline-after 0))]
      [else
       (deliver! s j doc (failed-analysis (document-path doc) (document-text doc) reason))
       (when crash? (job-held?-set! j #t))]))

  (define (session-expander s)
    (let ([e (scheduler-expander s)])
      (cond
        [(not e) (start-expander-lookup! s) 'unknown]
        [(memq e '(looking building)) 'unknown]
        [(eq? (car e) 'ready) (cdr e)]
        [else #f])))

  (define (scheduler-macro-navigation-refusal s)
    (let ([e (scheduler-expander s)])
      (and (pair? e) (eq? (car e) 'stock) (format "macro navigation is unavailable: ~a" (cdr e)))))

  (define (start-expander-lookup! s)
    (scheduler-expander-set! s 'looking)
    (let ([program (scheduler-program s)])
      (submit! s 'expander-lookup #f #f #f (lambda (cancelled?) (look-up-expander program)))))

  (define (idle-worker? s w) (and (eq? (worker-state w) 'ready) (not (worker-task s w))))

  ;; Recycling more than one worker at a time would empty the pool on every
  ;; pass while a job waits for the first to go.
  (define (recycle-idle! s allowed?)
    (let ([idle (list-sort (lambda (a b) (< (worker-last-used s a) (worker-last-used s b)))
                  (filter (lambda (w) (and (idle-worker? s w) (allowed? w))) (live s)))])
      (when (and (pair? idle) (not (exists (lambda (w) (memq (worker-state w) '(stopping killed ending closing closed-killed))) (live s))))
        (worker-recycle! (or (find (lambda (w) (not (worker-binding s w))) idle) (car idle))))))

  (define (spawn! s config layout expander role j)
    (guard (c [(posix-error? c)
               ((scheduler-show-message! s) (format "czlsp cannot start a worker: ~a" (condition->string c)))
               #f])
      (let ([w (start-worker (scheduler-program s) config layout expander (scheduler-events s)
                 (scheduler-log! s) (scheduler-worker-arguments s))])
        (scheduler-workers-set! s (cons w (scheduler-workers s)))
        (hashtable-set! (scheduler-uses s) w (make-use j #f 0 role '()))
        w)))

  (define (take-worker! s j w doc)
    (worker-task-set! s w j)
    (job-worker-set! j w)
    (if (fx> (worker-runs w) 0)
        (begin
          (worker-begin-check! w)
          (job-phase-set! j 'checking)
          (submit! s 'check j w doc (stamp-check-thunk w)))
        (send! s j w)))

  ;; A worker that installed a library from its file cannot analyse with
  ;; that library's unsaved text, because it never searches for an
  ;; installed library again; so an analysis with overlays goes to a fresh
  ;; worker, or to its own bound worker that analysed with the same
  ;; overlays, and a bound worker whose overlays changed is recycled.
  (define (dispatch-job! s j)
    (let* ([p (job-prepared j)] [config (prepared-config p)] [doc (prepared-document p)]
           [overlays (prepared-overlays p)]
           [expander (if (job-stock-retry j) #f (session-expander s))]
           [stale (filter (lambda (w) (and (eq? (worker-binding s w) (job-key j)) (idle-worker? s w)
                                           (not (equal? (use-overlays (use-of s w)) overlays))))
                          (live s))]
           [candidates (filter (lambda (w) (and (idle-worker? s w) (eq? (worker-role s w) 'foreground)
                                                (not (memq w stale))
                                                (worker-configured-for? w config (layout-of-text p))
                                                (equal? (worker-expander w) expander)
                                                (or (not (worker-binding s w)) (eq? (worker-binding s w) (job-key j)))
                                                (or (null? overlays) (fx= (worker-runs w) 0)
                                                    (eq? (worker-binding s w) (job-key j)))))
                               (live s))]
           [own (find (lambda (w) (eq? (worker-binding s w) (job-key j))) candidates)]
           [chosen (or own (find (lambda (w) (not (worker-binding s w))) candidates))])
      (for-each worker-recycle! stale)
      (cond
        [(eq? expander 'unknown) (job-phase-set! j 'waiting)]
        [chosen (take-worker! s j chosen doc)]
        [(paused? s (project-of config)) (job-phase-set! j 'waiting)]
        [(let-values ([(per-project overall slots) (foreground-limits s config)])
           (and (< (length (filter (lambda (w) (equal? (project-of (worker-config w)) (project-of config))) (foreground-live s)))
                   per-project)
                (< (length (foreground-live s)) overall)
                (< (length (live s)) slots)))
         (let ([w (spawn! s config (layout-of-text p) expander 'foreground j)])
           (if (not w)
               (fail-job! s j doc "the worker could not be started" #f)
               (begin
                 (job-worker-set! j w)
                 (job-phase-set! j 'starting))))]
        [else
         (job-phase-set! j 'waiting)
         (recycle-idle! s (lambda (w) #t))])))

  (define (dispatch! s j)
    (if (index-job? j) (dispatch-index-job! s j) (dispatch-job! s j)))

  ;; One background worker serves indexing for every project, and is
  ;; recycled when it moves to another, since each project configures its
  ;; worker differently. It never displaces a worker of an open document,
  ;; except when the budget has a single slot, which every role shares.
  (define (dispatch-index-job! s j)
    (let* ([p (job-prepared j)] [config (prepared-config p)] [layout (prepared-layout p)] [doc (prepared-document p)]
           [expander (session-expander s)]
           [background (find (lambda (w) (eq? (worker-role s w) 'background)) (live s))])
      (cond
        [(eq? expander 'unknown) (job-phase-set! j 'waiting)]
        [(and background (idle-worker? s background) (worker-configured-for? background config layout)
              (equal? (worker-expander background) expander))
         (take-worker! s j background doc)]
        [background
         (when (idle-worker? s background) (worker-recycle! background))
         (job-phase-set! j 'waiting)]
        [(paused? s (project-of config)) (job-phase-set! j 'waiting)]
        [(< (length (live s)) (budget-slots s config))
         (let ([w (spawn! s config layout expander 'background j)])
           (if w
               (begin (job-worker-set! j w) (job-phase-set! j 'starting))
               (finish-index-job! s j "the worker could not be started")))]
        [else
         (job-phase-set! j 'waiting)
         (when (fx= (budget-slots s config) 1) (recycle-idle! s (lambda (w) #t)))])))

  ;; The session runs stock workers from now on; the patched expander failed
  ;; for a reason that only the expander can explain. A failure in a worker
  ;; sets the entry aside so the next session builds it once more; one that
  ;; is the expander's beyond doubt, of a fresh rebuild, is remembered once a
  ;; stock worker of this session has started, so a Chez that fails for
  ;; every worker is never blamed on the expander.
  (define (expander-failed! s reason set-aside? remember?)
    (let ([e (scheduler-expander s)])
      (when (and (pair? e) (eq? (car e) 'ready))
        (let ([entry (cdr e)])
          (scheduler-expander-set! s (cons 'stock reason))
          ((scheduler-log! s) (format "macro navigation is unavailable: ~a" reason))
          ((scheduler-show-message! s) (format "macro navigation is unavailable: ~a" reason))
          (when set-aside?
            (submit! s 'expander-file #f #f #f (lambda (cancelled?) (set-expander-entry-aside! entry))))
          (when (and remember? (scheduler-expander-after-failure? s))
            (scheduler-expander-marker-set! s (cons entry reason))
            (write-marker-if-due! s))
          (for-each (lambda (other)
                      (when (and (worker-expander other) (eq? (worker-state other) 'ready) (not (worker-task s other)))
                        (worker-recycle! other)))
            (live s))))))

  ;; Eight times the 128 MB the build uses. The builder takes no worker slot,
  ;; which is safe because every job waits while the expander is looked up
  ;; or built.
  (define builder-memory (* 1024 1024 1024))

  (define (expander-unavailable! s reason)
    (scheduler-expander-set! s (cons 'stock reason))
    ((scheduler-log! s) (format "macro navigation is unavailable: ~a" reason))
    ((scheduler-show-message! s) (format "macro navigation is unavailable: ~a" reason)))

  (define (write-marker-if-due! s)
    (let ([m (scheduler-expander-marker s)])
      (when (and m (scheduler-stock-hello? s))
        (scheduler-expander-marker-set! s #f)
        (submit! s 'expander-file #f #f #f (lambda (cancelled?) (write-expander-marker! (car m) (cdr m)))))))

  (define (file-changes-of j hash)
    (if (and (pair? (job-changes j)) (string=? (car (job-changes j)) hash)) (cdr (job-changes j)) 0))

  (define (send! s j w)
    (let* ([p (job-prepared j)] [doc (prepared-document p)] [u (use-of s w)])
      (when (or (prepared-differs-from-disk? p) (pair? (prepared-overlays p)))
        (use-binding-set! u (job-key j))
        (use-overlays-set! u (prepared-overlays p)))
      (use-last-used-set! u (scheduler-next-id s))
      (scheduler-next-id-set! s (+ (scheduler-next-id s) 1))
      (job-phase-set! j 'running)
      (unless (index-job? j) ((scheduler-dispatched! s) (job-key j) doc))
      (worker-analyze! w
        (let ([payload (analysis-request-payload (prepared-request p))])
          (if (index-job? j) payload (cons (cons 'importedNames #t) payload)))
        (file-changes-of j (text-hash (document-text doc)))
        (and (prepared-repaired p) repaired-timeout))))

  (define (paused? s project)
    (let ([until (hashtable-ref (scheduler-paused-until s) project #f)])
      (and until (not (deadline-passed? until)))))

  (define (condition->string c)
    (if (condition? c) (call-with-string-output-port (lambda (p) (display-condition c p))) (format "~s" c)))

  ;; Workers of one project that die three times within a minute without
  ;; finishing an analysis are not started again for a minute, so a crash
  ;; loop cannot spin.
  (define (note-death! s w reason)
    (let* ([project (project-of (worker-config w))]
           [recent (filter (lambda (t) (< (time-second (time-difference (now) t)) crash-window))
                           (hashtable-ref (scheduler-deaths s) project '()))]
           [deaths (cons (now) recent)])
      (hashtable-set! (scheduler-deaths s) project deaths)
      (when (>= (length deaths) crash-limit)
        (hashtable-set! (scheduler-deaths s) project '())
        (hashtable-set! (scheduler-paused-until s) project (deadline-after crash-pause))
        ((scheduler-show-message! s)
          (format "czlsp: workers for ~a failed ~a times within ~a s (last: ~a); not starting more for ~a s"
            project crash-limit crash-window reason crash-pause)))))

  (define (run-again! j)
    (job-phase-set! j 'idle)
    (job-worker-set! j #f)
    (job-due-set! j (deadline-after 0)))

  ;; The work a worker failed for its patched expander runs again in
  ;; another worker, and is no crash of the project. A patched worker's
  ;; fault is the project's or the expander's: its work runs again in a
  ;; stock worker, which counts both deaths if it dies too, and blames the
  ;; expander if it does not. The failures of a repaired copy are never
  ;; published, retried or counted.
  (define (outcome! s w o)
    (let ([j (worker-task s w)])
      (cond
        [(throwaway? j) (throwaway-outcome! s w j o)]
        [(verification? j) (verification-outcome! s w j o)]
        [(and j (index-job? j)) (index-outcome! s w j o)]
        [else (job-outcome! s w o)])))

  (define (job-outcome! s w o)
    (let ([j (worker-task s w)] [kind (worker-outcome-kind o)] [reason (worker-outcome-reason o)])
      (if (eq? kind (outcome-kind ready))
          (when (and j (eq? (job-phase j) 'starting)) (send! s j w))
          (begin
            (case kind
              [(expander-failed) (expander-failed! s reason #t #t)]
              [(expander-timed-out) (expander-failed! s reason #t #f)])
            (when j (worker-task-set! s w #f))
            (when (and j (eq? (job-worker j) w))
              (let ([doc (prepared-document (job-prepared j))] [duty? (memq (job-phase j) '(running starting checking))])
                (case kind
                  [(finished)
                   (when (eq? (job-phase j) 'running)
                     (job-phase-set! j 'decoding)
                     (submit! s 'decode j w doc (decode-thunk j w (worker-outcome-result o))))]
                  [(retry)
                   (when (eq? (job-phase j) 'running)
                     (let ([hash (text-hash (document-text doc))])
                       (job-changes-set! j (cons hash (+ (file-changes-of j hash) 1))))
                     (run-again! j))]
                  [(expander-failed expander-timed-out) (when duty? (run-again! j))]
                  [(patched-fault)
                   (when duty?
                     ((scheduler-log! s)
                       (format "worker ~a with the patched expander failed (~a); trying again with the installed expander"
                         (worker-pid w) reason))
                     (job-stock-retry-set! j reason)
                     (run-again! j))]
                  [else
                   (when duty?
                     (if (repaired-job? j)
                         (begin
                           (job-stock-retry-set! j #f)
                           (job-phase-set! j 'idle)
                           (job-worker-set! j #f))
                         (begin
                           (when (job-stock-retry j)
                             (job-stock-retry-set! j #f)
                             (note-death! s w reason))
                           (when (worker-outcome-crash? o) (note-death! s w reason))
                           (fail-job! s j doc reason (worker-outcome-crash? o)))))])))))))

  ;; A workspace can list a hundred thousand files at once, so queuing one
  ;; must not cost time in the number already queued.
  (define (scheduler-index! s path config layout includers)
    (unless (or (hashtable-contains? (scheduler-index-queued s) path)
                (let ([j (scheduler-index-job s)]) (and j (string=? (index-key-path (job-key j)) path)
                                                        (memq (job-phase j) '(preparing)))))
      (hashtable-set! (scheduler-index-queued s) path #t)
      (scheduler-index-queue-back-set! s (cons (make-index-key path config layout includers) (scheduler-index-queue-back s)))))

  (define (index-queue-empty? s)
    (and (null? (scheduler-index-queue s)) (null? (scheduler-index-queue-back s))))

  (define (scheduler-indexing? s)
    (or (not (index-queue-empty? s)) (and (scheduler-index-job s) #t)))

  (define (scheduler-index-cancel! s)
    (scheduler-index-queue-set! s '())
    (scheduler-index-queue-back-set! s '())
    (hashtable-clear! (scheduler-index-queued s))
    (let ([j (scheduler-index-job s)])
      (when j
        (scheduler-index-job-set! s #f)
        (let ([w (job-worker j)])
          (when (and w (eq? (worker-task s w) j) (memq (job-phase j) '(starting checking)))
            (worker-task-set! s w #f)
            (worker-recycle! w))))))

  (define (scheduler-index-pending s)
    (append (map index-key-path (scheduler-index-queue s))
            (map index-key-path (reverse (scheduler-index-queue-back s)))
            (let ([j (scheduler-index-job s)]) (if j (list (index-key-path (job-key j))) '()))))

  (define (start-index-job! s)
    (when (null? (scheduler-index-queue s))
      (scheduler-index-queue-set! s (reverse (scheduler-index-queue-back s)))
      (scheduler-index-queue-back-set! s '()))
    (let* ([key (car (scheduler-index-queue s))]
           [j (make-job key #f #f 'preparing #f #f '() '() #f #f)])
      (scheduler-index-queue-set! s (cdr (scheduler-index-queue s)))
      (hashtable-delete! (scheduler-index-queued s) (index-key-path key))
      (scheduler-index-job-set! s j)
      (submit! s 'prepare-index j #f #f (index-prepare-thunk key))))

  (define (layout-of-text p)
    (project-layout-for-text (prepared-layout p) (and (cst-language-line (document-cst (prepared-document p))) #t)))

  (define (stamp-list path)
    (let ([st (path-stamp path)]) (and (file-stamp? st) (file-stamp->list st))))

  (define (index-prepare-thunk key)
    (lambda (cancelled?)
      (let ([path (index-key-path key)] [config (index-key-config key)] [layout (index-key-layout key)])
        (let* ([stamp (stamp-list path)] [t (read-disk-text path)])
          (and t
               (let* ([doc (make-disk-document path t config layout)]
                      [cst (document-cst doc)]
                      [includers (index-key-includers key)]
                      [kind (file-kind-of config path cst includers)])
                 (make-prepared doc config #f layout
                   (make-analysis-request path t cst kind (file-kind-guessed? config path cst includers)
                     (project-layout-for-text layout (and (cst-language-line cst) #t)) '())
                   #f #f '() stamp)))))))

  ;; A file that could not be indexed is indexed again when it changes, which
  ;; only a dependency on the file itself shows.
  (define (finish-index-job! s j outcome)
    (when (eq? j (scheduler-index-job s))
      (scheduler-index-job-set! s #f)
      (let ([path (index-key-path (job-key j))])
        ((scheduler-deliver-summaries! s) path
          (if (string? outcome)
              (begin
                ((scheduler-log! s) (format "indexing ~a failed: ~a" path outcome))
                (let ([p (job-prepared j)])
                  (list (failed-summary path "" #f '() (list (make-dependency path "" (and p (prepared-stamp p)))) '() '()))))
              outcome)))))

  ;; The header's export clause names what a library offers, which decides
  ;; whether a definition a macro made is listed among its symbols.
  (define (offered-names c)
    (let-values ([(header specs) (cst-file-header c)])
      (if header
          (map (lambda (e) (let ([x (export-spec-external e)]) (if (token? x) (symbol-token-name c x) "")))
               (library-header-exports header))
          '())))

  (define (summaries-of doc kind analysis stamp)
    (let* ([path (document-path doc)] [t (document-text doc)] [c (document-cst doc)] [hash (text-hash t)]
           [syntactic (syntactic-definitions c (config-definition-forms (document-config doc)))]
           [errors (if analysis (map (lambda (e) (diagnostic->summary-error (car e) (cdr e))) (analysis-errors analysis)) '())]
           [dependencies (let ([files (if analysis
                                          (map (lambda (f) (make-dependency (source-file-path f) (source-file-hash f) (source-file-stamp f)))
                                               (analysis-files analysis))
                                          '())])
                           (if (exists (lambda (d) (string=? (dependency-path d) path)) files)
                               files
                               (cons (make-dependency path hash stamp) files)))])
      (if (and analysis (eq? (analysis-status analysis) 'complete) (analysis-facts analysis))
          (facts->summaries (analysis-facts analysis) path hash kind 'complete
            (map (lambda (p) (cons p (let ([f (find (lambda (f) (string=? (source-file-path f) p)) (analysis-files analysis))])
                                       (if f (source-file-hash f) ""))))
                 (analysis-includes analysis))
            dependencies errors syntactic (offered-names c))
          (list (failed-summary path hash kind (header-imports c) dependencies errors syntactic)))))

  (define (header-imports c)
    (let-values ([(header specs) (cst-file-header c)])
      (map (lambda (spec) (cons (map string->symbol (import-spec-library-name spec)) #f)) specs)))

  (define (index-decode-thunk j w result)
    (let ([p (job-prepared j)]
          [macro (if (eq? (worker-expander-outcome w) 'patched) (macro-navigation patched) (macro-navigation stock))])
      (lambda (cancelled?)
        (let ([a (analysis-from-result result (prepared-request p) macro)])
          (summaries-of (prepared-document p) (analysis-request-kind (prepared-request p)) a (prepared-stamp p))))))

  (define (index-outcome! s w j o)
    (let ([kind (worker-outcome-kind o)])
      (cond
        [(eq? kind (outcome-kind ready)) (when (eq? (job-phase j) 'starting) (send! s j w))]
        [else
         (case kind
           [(expander-failed) (expander-failed! s (worker-outcome-reason o) #t #t)]
           [(expander-timed-out) (expander-failed! s (worker-outcome-reason o) #t #f)])
         (worker-task-set! s w #f)
         (when (eq? (job-worker j) w)
           (job-worker-set! j #f)
           (case kind
             [(finished)
              (job-phase-set! j 'decoding)
              (submit! s 'decode j w (prepared-document (job-prepared j)) (index-decode-thunk j w (worker-outcome-result o)))]
             [(retry expander-failed expander-timed-out) (job-phase-set! j 'waiting)]
             [else (finish-index-job! s j (or (worker-outcome-reason o) "the analysis failed"))]))])))

  (define (scheduler-run-throwaway! s config layout requests on-done)
    (let ([run (make-throwaway config layout on-done requests '() '() #f #f #f)])
      (scheduler-throwaways-set! s (append (scheduler-throwaways s) (list run)))
      run))

  (define (start-throwaway! s)
    (let* ([run (car (scheduler-throwaways s))] [config (throwaway-config run)]
           [expander (session-expander s)])
      (cond
        [(null? (throwaway-pending run))
         (scheduler-throwaways-set! s (cdr (scheduler-throwaways s)))
         ((throwaway-on-done run) '())]
        [(eq? expander 'unknown) (void)]
        [else
        (if (< (length (live s)) (budget-slots s config))
            (begin
              (scheduler-throwaways-set! s (cdr (scheduler-throwaways s)))
              (scheduler-throwaway-set! s run)
              (throwaway-expander-set! run expander)
              (let ([w (spawn! s config (throwaway-layout run) expander 'throwaway run)])
                (if w
                    (throwaway-worker-set! run w)
                    (end-throwaway! s run "the worker could not be started"))))
            (recycle-idle! s (lambda (w) #t)))])))

  ;; The worker the run killed holds its slot until it is reaped, so the
  ;; fresh one waits for a slot as the first did.
  (define (continue-throwaway! s run)
    (if (< (length (live s)) (budget-slots s (throwaway-config run)))
        (let ([fresh (spawn! s (throwaway-config run) (throwaway-layout run) (throwaway-expander run) 'throwaway run)])
          (if fresh
              (throwaway-worker-set! run fresh)
              (end-throwaway! s run "the worker could not be started")))
        (recycle-idle! s (lambda (w) #t))))

  (define (replace-throwaway-worker! s run w)
    (worker-task-set! s w #f)
    (worker-kill! w)
    (throwaway-worker-set! run #f)
    (continue-throwaway! s run))

  (define (send-throwaway! s run w)
    (let ([request (car (throwaway-pending run))])
      (throwaway-pending-set! run (cdr (throwaway-pending run)))
      (throwaway-sent-set! run (cons request (throwaway-sent run)))
      (worker-analyze! w (analysis-request-payload request) 0)))

  (define (end-throwaway! s run outcome)
    (when (eq? run (scheduler-throwaway s))
      (scheduler-throwaway-set! s #f)
      (let ([w (throwaway-worker run)])
        (when (and w (not (eq? (worker-state w) 'dead))) (worker-kill! w)))
      (if (string? outcome)
          ((throwaway-on-done run) outcome)
          (let ([requests (reverse (throwaway-sent run))] [results (reverse (throwaway-results run))])
            (submit! s 'decode-throwaway run #f #f
              (lambda (cancelled?)
                (map (lambda (request result) (analysis-from-result (cdr result) request (car result)))
                     requests results)))))))

  ;; A result that asks for its worker to be recycled installed something
  ;; later analyses must not see, so the rest of the run goes to a fresh
  ;; worker.
  (define (throwaway-outcome! s w run o)
    (let ([kind (worker-outcome-kind o)])
      (cond
        [(throwaway-cancelled? run) (void)]
        [(eq? kind (outcome-kind ready)) (send-throwaway! s run w)]
        [(eq? kind (outcome-kind finished))
         (throwaway-results-set! run
           (cons (cons (if (eq? (worker-expander-outcome w) 'patched) (macro-navigation patched) (macro-navigation stock))
                       (worker-outcome-result o))
                 (throwaway-results run)))
         (cond
           [(null? (throwaway-pending run)) (end-throwaway! s run '())]
           [(eq? (worker-state w) 'ready) (send-throwaway! s run w)]
           [else (replace-throwaway-worker! s run w)])]
        [(eq? kind (outcome-kind retry))
         (throwaway-pending-set! run (cons (car (throwaway-sent run)) (throwaway-pending run)))
         (throwaway-sent-set! run (cdr (throwaway-sent run)))
         (replace-throwaway-worker! s run w)]
        [else
         (when (memq kind '(expander-failed expander-timed-out))
           (expander-failed! s (worker-outcome-reason o) #t (eq? kind 'expander-failed)))
         (end-throwaway! s run (or (worker-outcome-reason o) "the analysis failed"))])))

  (define (scheduler-run-verification! s config layout pairs on-done)
    (unless (and (list? pairs) (for-all verification-pair? pairs))
      (assertion-violationf 'scheduler-run-verification! "~s is not a list of verification pairs" pairs))
    (let ([run (make-verification config layout on-done pairs '() #f #f #f #f #f #f #f)])
      (scheduler-verifications-set! s (append (scheduler-verifications s) (list run)))
      run))

  ;; A cancelled run's workers are killed with their process groups at
  ;; once, since either may be inside a dependency's expansion.
  (define (scheduler-cancel-verification! s run)
    (verification-cancelled?-set! run #t)
    (scheduler-verifications-set! s (remq run (scheduler-verifications s)))
    (when (eq? run (scheduler-verification s))
      (scheduler-verification-set! s #f)
      (stop-pair-workers! run)))

  (define (stop-pair-workers! run)
    (for-each (lambda (w) (when (and w (not (eq? (worker-state w) 'dead))) (worker-kill! w)))
      (list (verification-before run) (verification-after run))))

  ;; A pair takes two slots, or runs alone when the budget has only one.
  (define (start-verification-pair! s run)
    (let ([config (verification-config run)] [expander (session-expander s)])
      (unless (eq? expander 'unknown)
        (let ([slots (budget-slots s config)] [alive (length (live s))])
          (if (or (<= (+ alive 2) slots) (and (< slots 2) (= alive 0)))
              (let ([pair (car (verification-pending run))])
                (verification-pending-set! run (cdr (verification-pending run)))
                (verification-current-set! run pair)
                (verification-expander-set! run expander)
                (verification-before-result-set! run #f)
                (verification-after-result-set! run #f)
                (let* ([before (spawn! s config (verification-layout run) expander 'throwaway run)]
                       [after (and before (spawn! s config (verification-layout run) expander 'throwaway run))])
                  (verification-before-set! run before)
                  (verification-after-set! run after)
                  (unless after (end-verification! s run "the worker could not be started"))))
              (recycle-idle! s (lambda (w) #t)))))))

  (define (start-verification! s)
    (let ([run (car (scheduler-verifications s))])
      (scheduler-verifications-set! s (cdr (scheduler-verifications s)))
      (scheduler-verification-set! s run)
      (if (null? (verification-pending run))
          (end-verification! s run '())
          (start-verification-pair! s run))))

  (define (pair-side run w)
    (cond
      [(eq? w (verification-before run)) 'before]
      [(eq? w (verification-after run)) 'after]
      [else #f]))

  (define (verify-payload pair side)
    (cons (cons 'rename (if (eq? side 'after) (verification-pair-rename pair) 'null))
          (analysis-request-payload (if (eq? side 'after) (verification-pair-after pair) (verification-pair-before pair)))))

  ;; After the first difference only the after side's analysis is wanted,
  ;; for the error the rename would cause.
  (define (advance-comparison! s run)
    (let ([cmp (verification-pair-comparison (verification-current run))])
      (let-values ([(before after) (canonical-comparison-advance! cmp)])
        (do ([i 0 (fx+ i 1)]) ((fx= i before)) (worker-consumed! (verification-before run)))
        (do ([i 0 (fx+ i 1)]) ((fx= i after)) (worker-consumed! (verification-after run))))
      (let ([outcome (canonical-comparison-outcome cmp)])
        (when (canonical-difference? outcome)
          (let ([w (verification-before run)])
            (when (and w (not (eq? (worker-state w) 'dead))) (worker-kill! w))))
        (when (and outcome (verification-after-result run)
                   (or (verification-before-result run) (canonical-difference? outcome)))
          (pair-done! s run outcome)))))

  (define (verification-chunk! s w e)
    (let ([run (worker-task s w)])
      (when (and (verification? run) (not (verification-cancelled? run)) (eq? run (scheduler-verification s)))
        (let ([side (pair-side run w)] [text (worker-event-field e 'text #f)]
              [cmp (and (verification-current run) (verification-pair-comparison (verification-current run)))])
          (when (and side cmp (string? text) (not (and (eq? side 'before) (canonical-comparison-outcome cmp))))
            (canonical-comparison-add! cmp side text)
            (advance-comparison! s run))))))

  (define (pair-done! s run outcome)
    (let ([pair (verification-current run)])
      (when (canonical-difference? outcome)
        ((scheduler-log! s)
          (format "rename verification: ~a differs after the edit~a: before ~s, after ~s"
            (verification-pair-path pair)
            (let ([r (canonical-difference-refusal outcome)]) (if r (format " (~a)" r) ""))
            (canonical-difference-before outcome) (canonical-difference-after outcome))))
      (stop-pair-workers! run)
      (verification-before-set! run #f)
      (verification-after-set! run #f)
      (verification-current-set! run #f)
      (verification-done-set! run
        (cons (list pair (verification-before-result run) (verification-after-result run)) (verification-done run)))
      (if (or (canonical-difference? outcome) (null? (verification-pending run)))
          (end-verification! s run (reverse (verification-done run)))
          (start-verification-pair! s run))))

  (define (end-verification! s run outcome)
    (when (eq? run (scheduler-verification s))
      (scheduler-verification-set! s #f)
      (stop-pair-workers! run)
      (if (or (string? outcome) (symbol? outcome))
          ((verification-on-done run) outcome)
          (submit! s 'decode-verification run #f #f
            (lambda (cancelled?)
              (map (lambda (done)
                     (apply
                       (lambda (pair before after)
                         (make-verified-file pair
                           (and before (analysis-from-result (cdr before) (verification-pair-before pair) (car before)))
                           (analysis-from-result (cdr after) (verification-pair-after pair) (car after))
                           (let ([counts (filter fixnum? (map (lambda (r) (and r (cdr (or (assq 'phase0Syntax (cdr r)) '(#f . #f)))))
                                                              (list before after)))])
                             (apply max 0 counts))))
                       done))
                   outcome))))))

  ;; A file that changed while it was verified was read in another state by
  ;; one side than by the other, or than the plan read it.
  (define (verification-outcome! s w run o)
    (let ([kind (worker-outcome-kind o)] [side (pair-side run w)])
      (cond
        [(or (verification-cancelled? run) (not side) (not (eq? run (scheduler-verification s)))) (void)]
        [(eq? kind (outcome-kind ready)) (worker-verify! w (verify-payload (verification-current run) side))]
        [(eq? kind (outcome-kind finished))
         (let ([result (cons (if (eq? (worker-expander-outcome w) 'patched) (macro-navigation patched) (macro-navigation stock))
                             (worker-outcome-result o))]
               [cmp (verification-pair-comparison (verification-current run))])
           (if (eq? side 'before)
               (verification-before-result-set! run result)
               (verification-after-result-set! run result))
           (canonical-comparison-end! cmp side)
           (advance-comparison! s run))]
        [(eq? kind (outcome-kind retry)) (end-verification! s run 'modified)]
        [else
         (when (memq kind '(expander-failed expander-timed-out))
           (expander-failed! s (worker-outcome-reason o) #t (eq? kind 'expander-failed)))
         (end-verification! s run (or (worker-outcome-reason o) "the analysis failed"))])))

  (define (hello! s w e)
    (let ([adapter (worker-event-field e 'adapter #f)])
      (unless (or (equal? adapter "ok") (scheduler-semantic-refusal s))
        (let ([reason (let ([m (and (pair? adapter) (assq 'failed adapter))])
                        (if (and m (string? (cdr m))) (cdr m) "the expansion adapter's self-test failed"))])
          (scheduler-semantic-refusal-set! s (format "semantic features are unavailable: ~a" reason))
          ((scheduler-log! s) (scheduler-semantic-refusal s))
          ((scheduler-show-message! s) (scheduler-semantic-refusal s))))
      (unless (worker-expander w)
        (scheduler-stock-hello?-set! s #t)
        (write-marker-if-due! s))))

  (define (scheduler-handle-event! s e)
    (let* ([w (worker-event-worker e)] [o (worker-handle-event! e)])
      (case (worker-event-kind e)
        [(canonical) (verification-chunk! s w e)]
        [(expander)
         (when (eq? (worker-expander-outcome w) 'patched)
           (let ([entry (worker-expander w)])
             (submit! s 'expander-file #f #f #f (lambda (cancelled?) (remove-failed-expander-entries! entry)))))]
        [(hello) (hello! s w e)]
        [else (void)])
      (when o (outcome! s w o))
      (when (eq? (worker-state w) 'dead)
        (scheduler-workers-set! s (remq w (scheduler-workers s))))))

  (define (prepared! s j doc p)
    (cond
      [(not (eq? doc (job-document j))) (job-phase-set! j 'idle) (job-due-set! j (deadline-after 0))]
      [(not (prepared-request p))
       (job-phase-set! j 'idle)
       (deliver! s j doc #f)]
      [(prepared-repaired p)
       (deliver! s j doc #f)
       (job-prepared-set! j p)
       (dispatch-job! s j)]
      [else
       (job-prepared-set! j p)
       (dispatch-job! s j)]))

  (define (scheduler-task-done! s task result c)
    (scheduler-tasks-set! s (fx- (scheduler-tasks s) 1))
    (let ([j (scheduler-task-job task)] [w (scheduler-task-worker task)] [doc (scheduler-task-document task)])
      (define (current?)
        (if (index-job? j)
            (eq? j (scheduler-index-job s))
            (eq? j (hashtable-ref (scheduler-jobs s) (job-key j) #f))))
      (case (scheduler-task-kind task)
        [(expander-lookup)
         (cond
           [c (expander-unavailable! s (format "looking up the patched expander failed: ~a" (condition->string c)))]
           [(expander-ready? result) (scheduler-expander-set! s (cons 'ready (expander-ready-directory result)))]
           [(expander-refused? result) (expander-unavailable! s (expander-refused-reason result))]
           [else
            (scheduler-expander-set! s 'building)
            (scheduler-expander-after-failure?-set! s (expander-build-after-failure? result))
            ((scheduler-log! s) "building the patched expander")
            (let ([program (scheduler-program s)])
              (submit! s 'expander-build #f #f #f
                (lambda (cancelled?) (build-expander! program result builder-memory (path-parent program)))))])]
        [(expander-build)
         (cond
           [c (expander-unavailable! s (format "building the patched expander failed: ~a" (condition->string c)))]
           [result (expander-unavailable! s result)]
           [else (start-expander-lookup! s)])]
        [(expander-file)
         (when c ((scheduler-log! s) (format "updating the expander cache failed: ~a" (condition->string c))))]
        [(scan)
         (scheduler-scan-running?-set! s #f)
         (if c
             ((scheduler-log! s) (format "scanning for changes failed: ~a" (condition->string c)))
             (for-each
               (lambda (project)
                 (let ([root (car project)] [stamps (cadr project)]
                       [baseline (hashtable-ref (scheduler-scanned s) (car project) #f)])
                   (cond
                     [(and baseline (not (equal? baseline stamps))) (release-held! s root)]
                     [baseline (void)]
                     [else
                      (unless (caddr project)
                        ((scheduler-log! s)
                          (format "scanning ~a for changes stopped after ~a files; a change in a file beyond them is seen only when its document is edited"
                            root scan-limit)))
                      (hashtable-set! (scheduler-scanned s) root stamps)])))
               result))
         (let ([failing (map car (failing-projects s))])
           (vector-for-each
             (lambda (root) (unless (member root failing) (hashtable-delete! (scheduler-scanned s) root)))
             (hashtable-keys (scheduler-scanned s)))
           (unless (null? failing) (scheduler-scan-due-set! s (deadline-after scan-interval))))]
        [(prepare)
         (cond
           [(not (current?)) (void)]
           [c ((scheduler-log! s) (format "preparing an analysis of ~a failed: ~a" (document-path doc) (condition->string c)))
              (job-phase-set! j 'idle)]
           [(and (eq? (prepared-config result) (document-config doc)) (eq? (prepared-layout result) (document-layout doc)))
            (prepared! s j doc result)]
           ;; A configuration and layout that the preparation found are
           ;; used for this analysis without a second check, because the
           ;; analysis itself can change what the check compares, as a
           ;; worker's entry in /proc does.
           [else
            (release-held! s (job-project j))
            (let ([installed ((scheduler-configured! s) (job-key j) doc (prepared-config result) (prepared-config-error result)
                               (prepared-layout result))])
              (cond
                [(not installed) (job-phase-set! j 'idle)]
                [(eq? doc (job-document j))
                 (job-document-set! j installed)
                 (prepared! s j installed
                   (make-prepared installed (prepared-config result) (prepared-config-error result) (prepared-layout result)
                     (prepared-request result) (prepared-differs-from-disk? result) (prepared-repaired result)
                     (prepared-overlays result) #f))]
                [else
                 (job-document-set! j installed)
                 (prepared! s j doc result)]))])]
        [(check)
         (cond
           [(not (and (current?) (eq? (job-worker j) w) (eq? (worker-state w) 'checking)))
            (worker-end-check! w)
            (when (eq? (worker-task s w) j) (worker-task-set! s w #f))]
           [(and (not c) result)
            (send! s j w)]
           [else
            (release-held! s (project-of (worker-config w)))
            (worker-task-set! s w #f)
            (worker-recycle! w)
            (job-worker-set! j #f)
            (dispatch! s j)])]
        [(prepare-index)
         (cond
           [(not (current?)) (void)]
           [c ((scheduler-log! s) (format "preparing to index ~a failed: ~a" (index-key-path (job-key j)) (condition->string c)))
              (finish-index-job! s j (condition->string c))]
           [(not result) (finish-index-job! s j "the file cannot be read")]
           [(not (prepared-request result))
            (finish-index-job! s j (summaries-of (prepared-document result) (prepared-kind result) #f (prepared-stamp result)))]
           [else
            (job-prepared-set! j result)
            (job-document-set! j (prepared-document result))
            (dispatch-index-job! s j)])]
        [(decode-verification)
         (unless (verification-cancelled? j)
           ((verification-on-done j)
            (if c (format "the result could not be read: ~a" (condition->string c)) result)))]
        [(decode-throwaway)
         (unless (throwaway-cancelled? j)
           ((throwaway-on-done j)
            (if c (format "the result could not be read: ~a" (condition->string c)) result)))]
        [(decode)
         (if (index-job? j)
             (when (current?)
               (finish-index-job! s j
                 (if c (format "the result could not be read: ~a" (condition->string c)) result)))
             (decode-done! s j w doc result c))]
        [else (void)])))

  (define (prepared-kind p)
    (file-kind-of (prepared-config p) (document-path (prepared-document p)) (document-cst (prepared-document p)) '()))

  (define (decode-done! s j w doc result c)
    (job-phase-set! j 'idle)
    (job-worker-set! j #f)
    (when (eq? j (hashtable-ref (scheduler-jobs s) (job-key j) #f))
      (if c
          (begin
            ((scheduler-log! s) (format "worker ~a sent an invalid result: ~a" (worker-pid w) (condition->string c)))
            (worker-kill! w)
            (unless (repaired-job? j)
              (deliver! s j doc (failed-analysis (document-path doc) (document-text doc)
                                  "internal error: the worker sent an invalid message"))))
          (begin
            (hashtable-set! (scheduler-deaths s) (project-of (worker-config w)) '())
            (if (repaired-job? j)
                ((scheduler-deliver-repaired! s) (job-key j) doc result (repaired-copy-map (prepared-repaired (job-prepared j))))
                (deliver! s j doc result))
            (when (job-stock-retry j)
              (let ([reason (job-stock-retry j)])
                (job-stock-retry-set! j #f)
                (expander-failed! s
                  (format "a worker with the patched expander failed where one without it did not: ~a" reason)
                  #f #f)))))
      (unless (eq? doc (job-document j)) (job-due-set! j (deadline-after 0)))))

  (define (scheduler-next-deadline s)
    (fold-left
      (lambda (earliest d) (if (and d (or (not earliest) (time<? d earliest))) d earliest))
      #f
      (cons (scheduler-scan-due s)
            (append (vector->list (hashtable-values (scheduler-paused-until s)))
                    (map worker-deadline (live s))
                    (map (lambda (j) (and (not (job-held? j)) (eq? (job-phase j) 'idle) (job-due j)))
                         (vector->list (hashtable-values (scheduler-jobs s))))))))

  (define (scheduler-run-due! s)
    (vector-for-each
      (lambda (project)
        (when (deadline-passed? (hashtable-ref (scheduler-paused-until s) project #f))
          (hashtable-delete! (scheduler-paused-until s) project)))
      (hashtable-keys (scheduler-paused-until s)))
    (let ([d (scheduler-scan-due s)])
      (when (and d (deadline-passed? d) (not (scheduler-scan-running? s)))
        (if (null? (failing-jobs s))
            (begin (scheduler-scan-due-set! s #f) (hashtable-clear! (scheduler-scanned s)))
            (start-scan! s))))
    (for-each
      (lambda (w)
        (let ([o (worker-handle-deadline! w)])
          (when o (outcome! s w o))))
      (live s))
    (let ([run (scheduler-throwaway s)])
      (cond
        [(and (not run) (pair? (scheduler-throwaways s))) (start-throwaway! s)]
        [(and run (not (throwaway-worker run))) (continue-throwaway! s run)]))
    (let ([run (scheduler-verification s)])
      (cond
        [(and (not run) (pair? (scheduler-verifications s))) (start-verification! s)]
        [(and run (not (verification-current run)) (pair? (verification-pending run))) (start-verification-pair! s run)]))
    (for-each
      (lambda (j)
        (cond
          [(and (eq? (job-phase j) 'idle) (job-due j) (not (job-held? j)) (deadline-passed? (job-due j))
                (document-config (job-document j)))
           (start-job! s j)]
          [(eq? (job-phase j) 'waiting) (dispatch-job! s j)]))
      (vector->list (hashtable-values (scheduler-jobs s))))
    (let ([j (scheduler-index-job s)])
      (cond
        [(and (not j) (not (index-queue-empty? s))) (start-index-job! s)]
        [(and j (eq? (job-phase j) 'waiting)) (dispatch-index-job! s j)]))))
