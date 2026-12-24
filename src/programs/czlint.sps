(import (chezscheme) (lsp analysis) (analysis document) (lsp lint) (analysis config) (lsp worker)
        (analysis threads) (analysis posix) (analysis text) (analysis reader)
        (analysis diagnostic) (analysis path) (analysis project) (lsp facts))

(define tool-version "0.1")

(define usage
  "usage: czlint [--format text|json] [--fail-level error|warning|information|hint] [--jobs N]
              [--config FILE] [--verbose] PATH...
       czlint [--config FILE] --print-layout PATH...
       czlint explain RULE
       czlint rules

Reports Chez's own errors and warnings and the lint rules' findings for each
file, and for each Scheme file under each directory. --print-layout prints,
for each path's project, where its libraries are looked for and how that was
decided, and checks nothing.

Without library-directories in the project's .cz, the libraries are
looked for in Akku's .akku/lib when the project has one, and otherwise in
the roots that the project's own library files imply: a file ROOT/a/b.sls
that defines (a b) puts ROOT on the list. A library that two such roots
supply is reported at each import of it rather than resolved by order.

With (library-directories (command \"PROGRAM\" \"ARGUMENT\" ...)) czlint runs the
project's PROGRAM, for --print-layout too, in the .cz file's directory. It
prints (library-directories \"PATH\" ...); when it fails or takes over 10 s,
that is an error, and libraries are looked for as without the entry.

Analysing a file expands and compiles it, which runs its macros and every
eval-when form, as compiling it with Chez would, and the language its first
line names, as #!NAME; each analysis runs in a worker process with a memory
limit and a timeout. The workers of one czlint process share a memory
budget, half of the machine's or the cgroup's memory by default; several
czlint processes or language servers do not share it, and when the machine
runs out the kernel ends workers before czlint.

A file whose first line names a language is read by that language, with the
chez-lang found on the library directories, and is the library its path
below a library directory names.

Exit status: 0 when no finding is at or above --fail-level (warning by
default), 1 when one is, 2 on a usage, configuration or internal error, or
when no file could be checked.
")

(define (fail fmt . args)
  (remove-worker-directories!)
  (let ([err (transcoded-port (standard-error-port) (native-transcoder))])
    (apply fprintf err fmt args)
    (newline err)
    (flush-output-port err)
    (exit 2)))

(define (condition->string c)
  (if (condition? c)
      (call-with-string-output-port (lambda (p) (display-condition c p)))
      (format "~s" c)))

(define-record-type options
  (nongenerative) (sealed #t)
  (fields (mutable format) (mutable fail-level) (mutable jobs) (mutable config) (mutable verbose?) (mutable print-layout?)
          (mutable paths)))

(define (parse-options arguments)
  (let ([o (make-options 'text 'warning 2 #f #f #f '())])
    (let loop ([args arguments])
      (define (value) (if (pair? (cdr args)) (cadr args) (fail "~a needs a value\n~a" (car args) usage)))
      (if (null? args)
          (begin
            (when (null? (options-paths o)) (fail "no path to check\n~a" usage))
            (options-paths-set! o (reverse (options-paths o)))
            o)
          (case (car args)
            [("--format")
             (let ([v (string->symbol (value))])
               (unless (memq v '(text json)) (fail "--format takes text or json"))
               (options-format-set! o v)
               (loop (cddr args)))]
            [("--fail-level")
             (let ([v (string->symbol (value))])
               (unless (memq v '(error warning information hint)) (fail "--fail-level takes error, warning, information or hint"))
               (options-fail-level-set! o v)
               (loop (cddr args)))]
            [("--jobs")
             (let ([n (string->number (value) 10)])
               (unless (and n (exact? n) (integer? n) (> n 0)) (fail "--jobs takes a positive integer"))
               (options-jobs-set! o n)
               (loop (cddr args)))]
            [("--config") (options-config-set! o (value)) (loop (cddr args))]
            [("--verbose") (options-verbose?-set! o #t) (loop (cdr args))]
            [("--print-layout") (options-print-layout?-set! o #t) (loop (cdr args))]
            [("--help" "-h") (display usage) (exit 0)]
            [else
             (when (and (fx> (string-length (car args)) 1) (char=? (string-ref (car args) 0) #\-))
               (fail "unknown option ~a\n~a" (car args) usage))
             (options-paths-set! o (cons (car args) (options-paths o)))
             (loop (cdr args))])))))

(define (severity-rank s)
  (case s [(error) 0] [(warning) 1] [(information) 2] [else 3]))

(define (explain name)
  (let ([r (find-rule (string->symbol name))])
    (unless r (fail "there is no rule named ~a" name))
    (printf "~a (~a, needs the ~a, ~a by default, ~a~a)\n\n~a\n\n~a\n\nInstead of:\n  ~a\nwrite:\n  ~a\n"
      (rule-name r) (rule-category r) (rule-source r) (if (rule-enabled? r) "on" "off") (rule-severity r)
      (if (rule-suppressible? r) "" ", cannot be suppressed")
      (rule-summary r) (rule-rationale r) (rule-bad-example r) (rule-good-example r))))

(define (list-rules)
  (for-each
    (lambda (r)
      (printf "~a\t~a\t~a\t~a\t~a\n" (rule-name r) (rule-category r) (rule-source r)
        (if (rule-enabled? r) "on" "off") (rule-severity r)))
    all-rules))

;; A throwaway job's text is one the project does not have, an import-drop
;; test's, so it runs in a fresh worker that is recycled after it.
(define-record-type (job new-job job?)
  (nongenerative) (sealed #t)
  (fields path config layout text cst request throwaway?
          (mutable analysis) (mutable failure) (mutable file-changes) (mutable drops)))

(define (read-file-text path)
  (let ([bv (call-with-port (open-file-input-port path) get-bytevector-all)])
    (make-text (decode-source-bytes (if (eof-object? bv) (make-bytevector 0) bv)))))

;; A file outside the current directory would otherwise be analysed as part
;; of an unrelated project, by a worker in an unrelated directory.
(define (config-for options path)
  (let ([c (if (options-config options)
               (read-config-file (options-config options))
               (find-project-config path
                 (let ([cwd (canonical-path (current-directory))])
                   (if (path-relative-to path cwd) cwd (path-parent path)))))])
    (check-lint-settings c)
    c))

(define (paths-to-check options)
  (let ([seen (make-hashtable string-hash string=?)])
    (filter
      (lambda (p) (and (not (hashtable-ref seen p #f)) (begin (hashtable-set! seen p #t) #t)))
      (apply append
        (map (lambda (p)
               (let ([p (canonical-path p)])
                 (cond
                   [(file-directory? p) (project-source-files (config-for options (string-append p "/.")) p)]
                   [(file-exists? p) (list p)]
                   [else (fail "~a does not exist" p)])))
             (options-paths options))))))

(define (make-job path config layout)
  (let* ([t (read-file-text path)]
         [c (read-document config path t)]
         [kind (file-kind-of config path c '())])
    (new-job path config layout t c (make-analysis-request path t c kind (file-kind-guessed? config path c '()) layout)
      #f #f #f 0 #f)))

(define (command-error-report layout)
  (let ([c (project-layout-command-error layout)])
    (make-file-report (config-error-path c) (read-file-text (config-error-path c)) 'ok #f '()
      (list (make-diagnostic 'configuration-error (severity error) (config-error-start c) (config-error-end c)
              (condition-message c) '() (diagnostic-tag-set))))))

;; The notes concern a project, not a file, so each project's go to
;; standard error once.
(define (layout-finder)
  (let ([layouts (make-hashtable string-hash string=?)] [order '()])
    (values
      (lambda (config)
        (let ([root (config-root config)])
          (or (hashtable-ref layouts root #f)
              (let ([layout (compute-project-layout config #f)])
                (hashtable-set! layouts root layout)
                (set! order (cons layout order))
                (let ([err (transcoded-port (standard-error-port) (native-transcoder))])
                  (for-each (lambda (n) (fprintf err "czlint: note: ~a\n" n)) (project-layout-notes layout))
                  (flush-output-port err))
                layout))))
      (lambda () (reverse order)))))

(define crash-limit 3)

(define (project-key config) (config-root config))

;; Only the thread that reaps workers signals them, so no signal can reach a
;; reused pid; here that is the main thread.
(define (run-analyses! jobs jobs-limit log)
  (let* ([events (make-mailbox)]
         [workers '()]
         [tasks (make-eq-hashtable)]
         [queue (filter job-request jobs)]
         [budget (apply min (map (lambda (j) (worker-limits-memory-budget (config-worker-limits (job-config j)))) jobs))]
         [threshold (apply max (map (lambda (j) (quotient (worker-limits-memory (config-worker-limits (job-config j))) 4)) jobs))]
         [slots (max 1 (min jobs-limit (quotient budget threshold)))]
         [crashes (make-hashtable string-hash string=?)]
         [program (worker-program-beside (car (command-line)))])
    (define (live) (filter (lambda (w) (not (eq? (worker-state w) 'dead))) workers))
    (define (idle? w) (and (eq? (worker-state w) 'ready) (not (hashtable-ref tasks w #f))))
    (define (finish-job! j analysis failure)
      (job-analysis-set! j analysis)
      (job-failure-set! j failure))
    (define (send! w j)
      (hashtable-set! tasks w j)
      (worker-analyze! w (analysis-request-payload (job-request j)) (job-file-changes j)))
    (define (dispatch!)
      (let loop ()
        (when (pair? queue)
          (let* ([j (car queue)]
                 [idle (find idle? (live))]
                 [matching (find (lambda (w) (and (idle? w) (worker-configured-for? w (job-config j) (job-layout j))
                                                  (or (not (job-throwaway? j)) (fx= (worker-runs w) 0))))
                                 (live))])
            (cond
              [(>= (hashtable-ref crashes (project-key (job-config j)) 0) crash-limit)
               (set! queue (cdr queue))
               (finish-job! j #f (format "the workers for ~a keep failing" (project-key (job-config j))))
               (loop)]
              [matching (set! queue (cdr queue)) (send! matching j) (loop)]
              [(< (length (live)) slots)
               (set! queue (cdr queue))
               (let ([w (start-worker program (job-config j) (job-layout j) #f events log)])
                 (set! workers (cons w workers))
                 (hashtable-set! tasks w j))
               (loop)]
              [idle (worker-recycle! idle) (loop)]
              [else (void)])))))
    (define (decode! j result)
      (let ([a (analysis-from-result result (job-request j) (macro-navigation stock))])
        (if (eq? (analysis-status a) (run-status complete))
            (begin
              (hashtable-set! crashes (project-key (job-config j)) 0)
              (finish-job! j a #f))
            (finish-job! j #f (analysis-failure a)))))
    (define (outcome! w o)
      (let ([j (hashtable-ref tasks w #f)])
        (if (eq? (worker-outcome-kind o) (outcome-kind ready))
            (when j (send! w j))
            (begin
              (hashtable-delete! tasks w)
              (when j
                (case (worker-outcome-kind o)
                  [(finished)
                   (when (job-throwaway? j) (worker-recycle! w))
                   (guard (c [#t
                              (log (format "worker ~a sent an invalid result: ~a" (worker-pid w) (condition->string c)))
                              (finish-job! j #f "internal error: the worker sent an invalid message")
                              (worker-kill! w)])
                     (decode! j (worker-outcome-result o)))]
                  [(retry)
                   (job-file-changes-set! j (+ (job-file-changes j) 1))
                   (set! queue (cons j queue))]
                  [else
                   (when (worker-outcome-crash? o)
                     (hashtable-update! crashes (project-key (job-config j)) (lambda (n) (+ n 1)) 0))
                   (finish-job! j #f (worker-outcome-reason o))]))))))
    (define (next-deadline)
      (fold-left (lambda (earliest w)
                   (let ([d (worker-deadline w)])
                     (if (and d (or (not earliest) (time<? d earliest))) d earliest)))
                 #f (live)))
    (define (wait!)
      (let* ([d (next-deadline)] [e (if d (mailbox-take! events d) (mailbox-take! events))])
        (if (mailbox-timeout? e)
            (for-each (lambda (w) (let ([o (worker-handle-deadline! w)]) (when o (outcome! w o)))) (live))
            (let ([o (worker-handle-event! e)])
              (when o (outcome! (worker-event-worker e) o))))))
    ;; A worker that has died can still fail its analysis when the end of its
    ;; channel arrives, so the loop waits for every analysis, not for every
    ;; live worker.
    (let loop ()
      (dispatch!)
      (when (or (pair? queue) (fx> (hashtable-size tasks) 0))
        (wait!)
        (loop)))
    (for-each worker-recycle! (live))
    (let loop ()
      (when (pair? (live))
        (wait!)
        (loop)))))

(define (report-for j includes-of)
  (let* ([a (job-analysis j)]
         [failure (job-failure j)]
         [contributions (apply append (map (lambda (a) (analysis-diagnostics-for a (job-path j))) (includes-of (job-path j))))]
         [own (if a (analysis-diagnostics-for a (job-path j)) '())]
         [reads? (fx= (vector-length (cst-diagnostics (job-cst j))) 0)]
         [findings (document-diagnostics (job-cst j) (append own contributions) failure (job-config j) (job-path j)
                     (and a (analysis-facts a)) (job-kind j) (job-drops j))])
    (make-file-report (job-path j) (job-text j)
      (if failure 'blocked 'ok)
      failure
      (if (and reads? a) '() (list 'compiler))
      findings)))

(define (job-kind j) (and (job-request j) (analysis-request-kind (job-request j))))

(define (unused-import-enabled? config path)
  (let ([settings (config-lint config)])
    (and (cond [(assq 'unused-import (lint-settings-switches settings)) => cdr] [else #t])
         (not (exists (lambda (ignore) (and (memq 'unused-import (lint-ignore-rules ignore)) (glob-match? (lint-ignore-glob ignore) path)))
                      (lint-settings-ignores settings))))))

(define (run-drop-tests! jobs jobs-limit log)
  (let ([tests
         (apply append
           (map (lambda (j)
                  (let ([a (job-analysis j)])
                    (if (and a (analysis-facts a) (unused-import-enabled? (job-config j) (job-path j)))
                        (map (lambda (span)
                               (let* ([t (blanked-text (job-text j) span)] [c (read-document (job-config j) (job-path j) t)])
                                 (list j span
                                   (new-job (job-path j) (job-config j) (job-layout j) t c
                                     (make-analysis-request (job-path j) t c (job-kind j)
                                       (analysis-request-kind-guessed? (job-request j)) (job-layout j))
                                     #t #f #f 0 #f))))
                             (unused-import-candidates
                               (make-lint-input (job-path j) (job-cst j) (analysis-diagnostics-for a (job-path j))
                                 (fact-source-set reader compiler expansion)
                                 (job-config j) (analysis-facts a) (job-kind j) #f)))
                        '())))
                jobs))])
    (for-each (lambda (j) (when (job-analysis j) (job-drops-set! j '()))) jobs)
    (unless (null? tests)
      (run-analyses! (map caddr tests) jobs-limit log)
      (for-each
        (lambda (test)
          (let ([j (car test)] [span (cadr test)] [dropped (job-analysis (caddr test))])
            (when (and dropped (import-dropped-unused? (job-analysis j) dropped (job-path j) span))
              (job-drops-set! j (cons span (job-drops j))))))
        tests))))

(define (main arguments)
  (cond
    [(and (pair? arguments) (string=? (car arguments) "explain"))
     (unless (= (length arguments) 2) (fail "usage: czlint explain RULE"))
     (explain (cadr arguments))
     0]
    [(and (pair? arguments) (string=? (car arguments) "rules") (null? (cdr arguments)))
     (list-rules)
     0]
    [else
     (let* ([options (parse-options arguments)]
            [log-mailbox (make-mailbox 10000)]
            [log (if (options-verbose? options)
                     (lambda (line) (mailbox-post! log-mailbox line))
                     (lambda (line) (void)))])
       (thread-port-maker
         (lambda (name) (make-line-output-port name (lambda (line) (log (format "czlint ~a: ~a" name line))))))
       (when (options-verbose? options)
         (fork-thread
           (lambda ()
             (let ([err (transcoded-port (standard-error-port) (native-transcoder))])
               (let loop ()
                 (let ([line (mailbox-take! log-mailbox)])
                   (unless (mailbox-timeout? line)
                     (put-string err line) (newline err) (flush-output-port err)
                     (loop))))))))
       (if (options-print-layout? options)
           (print-layouts options)
           (check-paths options log)))]))

(define (print-layouts options)
  (let-values ([(layout-of layouts) (layout-finder)])
    (for-each
      (lambda (p)
        (let ([p (canonical-path p)])
          (unless (file-exists? p) (fail "~a does not exist" p))
          (layout-of (config-for options (if (file-directory? p) (string-append p "/.") p)))))
      (options-paths options))
    (for-each
      (lambda (layout)
        (for-each (lambda (line) (put-string (current-output-port) line) (newline)) (project-layout->lines layout)))
      (layouts))
    0))

(define (check-paths options log)
  (let-values ([(layout-of layouts) (layout-finder)])
    (let* ([paths (paths-to-check options)]
           [jobs (let loop ([paths paths] [acc '()])
                   (if (null? paths)
                       (reverse acc)
                       (let ([config (config-for options (car paths))])
                         (loop (cdr paths) (cons (make-job (car paths) config (layout-of config)) acc)))))])
      (when (pair? jobs)
        (run-analyses! (after-imports jobs job-path job-layout) (options-jobs options) log)
        (run-drop-tests! jobs (options-jobs options) log))
      (let* ([included (make-hashtable string-hash string=?)]
             [includes-of (lambda (path) (hashtable-ref included path '()))])
        (for-each
          (lambda (j)
            (let ([a (job-analysis j)])
              (when a
                (for-each (lambda (p) (hashtable-update! included p (lambda (as) (cons a as)) '()))
                  (analysis-includes a)))))
          jobs)
        (let* ([own-jobs (filter (lambda (j) (not (hashtable-contains? included (job-path j)))) jobs)]
               [extra (filter (lambda (p) (not (exists (lambda (j) (string=? (job-path j) p)) jobs)))
                              (vector->list (hashtable-keys included)))]
               [include-jobs (append (filter (lambda (j) (hashtable-contains? included (job-path j))) jobs)
                                     (map (lambda (p)
                                            (let* ([config (config-for options p)] [t (read-file-text p)])
                                              (new-job p config (layout-of config) t (read-document config p t) #f #f #f #f 0 #f)))
                                          extra))]
               [checked (append (map (lambda (j) (report-for j includes-of)) own-jobs)
                                (map (lambda (j)
                                       (job-analysis-set! j #f)
                                       (job-failure-set! j #f)
                                       (let ([r (report-for j includes-of)])
                                         (make-file-report (file-report-path r) (file-report-text r) 'ok #f '()
                                           (file-report-findings r))))
                                     include-jobs))]
               [reports (append checked (map command-error-report (filter project-layout-command-error (layouts))))]
               [out (current-output-port)])
          (if (eq? (options-format options) 'json)
              (write-json-report reports
                (let loop ([es (apply append (map (lambda (j) (config-environment (job-config j))) jobs))] [acc '()])
                  (cond
                    [(null? es) (reverse acc)]
                    [(assoc (caar es) acc) (loop (cdr es) acc)]
                    [else (loop (cdr es) (cons (car es) acc))]))
                (map project-layout->json (layouts))
                tool-version out)
              (write-text-report reports out))
          (flush-output-port out)
          (cond
            [(and (pair? checked) (for-all (lambda (r) (eq? (file-report-status r) 'blocked)) checked)) 2]
            [(exists (lambda (r)
                       (exists (lambda (d) (<= (severity-rank (diagnostic-severity d)) (severity-rank (options-fail-level options))))
                               (file-report-findings r)))
                     reports)
             1]
            [else 0]))))))

(unless (and (equal? (call-with-values scheme-version-number list) '(10 4 1)) (threaded?))
  (fail "czlint needs threaded Chez Scheme 10.4.1, not ~a~a"
    (scheme-version) (if (threaded?) "" " (non-threaded)")))

;; An ignored SIGCHLD inherited from the launcher would let the kernel reap
;; workers before they can be waited for; Chez's own interrupt handler runs
;; only after the main thread has spent about a thousand timer ticks in
;; Scheme code, so an idle linter would not end on Ctrl-C.
(set-signal-default! signal-child)
(set-signal-default! signal-interrupt)

(define (config-error-location c)
  (let ([path (config-error-path c)])
    (guard (e [(i/o-error? e) path])
      (let* ([t (read-file-text path)] [line (text-offset-line t (min (config-error-start c) (text-length t)))])
        (format "~a:~a:~a" path (+ line 1) (+ 1 (- (config-error-start c) (text-line-start t line))))))))

(remove-stale-worker-directories!)

(exit
  (guard (c [(config-error? c)
             (fail "~a: error: ~a" (config-error-location c) (condition-message c))]
            [#t (fail "czlint: ~a" (condition->string c))])
    (let ([status (main (cdr (command-line)))])
      (remove-worker-directories!)
      status)))
