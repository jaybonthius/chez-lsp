(import (chezscheme) (check) (hazards) (programs) (lsp-client) (lsp worker) (analysis config)
        (analysis threads) (analysis text) (analysis reader) (lsp analysis) (analysis document) (analysis posix)
        (analysis project) (analysis path))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

;; The owner makes its directory under TMPDIR when it starts its first
;; worker, so every directory this file's workers and programs make is
;; below one the test watches.
(define base (format "/tmp/chez-tools-tmpdir-~a" (process-id)))
(system (format "rm -rf '~a'" base))
(mkdir base #o700)
(putenv "TMPDIR" base)

(define program (string-append (current-directory) "/build/bin/chez-lsp-worker.so"))
(define linter (string-append (current-directory) "/build/bin/chez-lint.so"))

(define (entries dir) (if (file-directory? dir) (list-sort string<? (directory-list dir)) '()))

(define (roots) (map (lambda (name) (string-append base "/" name)) (entries base)))

(define (prefix? p s) (and (<= (string-length p) (string-length s)) (string=? p (substring s 0 (string-length p)))))

(define (pause milliseconds) (sleep (make-time 'time-duration (* milliseconds 1000000) 0)))

(define (next-event events)
  (let ([e (mailbox-take! events (deadline-after 30))])
    (when (mailbox-timeout? e) (errorf 'next-event "no event within 30 s"))
    e))

(define (until-dead w events)
  (let loop ()
    (unless (eq? (worker-state w) 'dead)
      (worker-handle-event! (next-event events))
      (loop))))

(define (until-ready w events)
  (let loop ()
    (let ([o (worker-handle-event! (next-event events))])
      (unless (and o (eq? (worker-outcome-kind o) (outcome-kind ready)))
        (loop)))))

(define project
  (list (cons ".chez-tools" "(root)\n")
        (cons "lib/a.sls" "(library (lib a) (export v) (import (chezscheme)) (define v 1))\n")
        (cons "main.sps" "(import (chezscheme) (lib a))\n(display v)\n")))

(define (start p events)
  (let ([config (find-project-config (project-file p "x") (project-root p))])
    (values (start-worker program config (compute-project-layout config #f) #f events (lambda (line) (void))) config)))

;; A worker killed from outside, as the kernel kills one out of memory,
;; never runs its own cleanup.
(define (kill-and-reap! w events)
  (guard (c [(posix-error? c) (void)]) (process-signal! (worker-pid w) signal-kill))
  (until-dead w events))

(test "a worker killed while it starts or tests itself, or while idle, leaves no directory once reaped, nor its owner once it has no worker"
  (let ([p (make-project "dir-start" project)] [saw-self-test? #f])
    (for-each
      (lambda (delay)
        (let ([events (make-mailbox)])
          (let-values ([(w config) (start p events)])
            (check (file-directory? (worker-directory w)))
            (pause delay)
            (when (exists (lambda (name) (prefix? "run-" name)) (entries (worker-directory w)))
              (set! saw-self-test? #t))
            (kill-and-reap! w events)
            (check-equal? (list delay #f) (list delay (file-exists? (worker-directory w)))))))
      (map (lambda (i) (* i 15)) (iota 30)))
    (check saw-self-test?)
    (let ([events (make-mailbox)])
      (let-values ([(w config) (start p events)])
        (until-ready w events)
        (kill-and-reap! w events)
        (check (not (file-exists? (worker-directory w))))))
    (let ([events (make-mailbox)])
      (let-values ([(w config) (start p events)])
        (until-ready w events)
        (worker-recycle! w)
        (until-dead w events)
        (check (not (file-exists? (worker-directory w))))))
    (check-equal? '() (roots))
    (remove-project! p)))

(test "a worker killed while it analyses with a text in place of a file, as a rename's verification does, leaves no copy"
  (let* ([p (make-project "dir-overlay" project)] [events (make-mailbox)]
         [slow (make-text "(library (lib a) (export v) (import (chezscheme))\n  (define-syntax slow (lambda (x) (sleep (make-time 'time-duration 0 60)) #'1))\n  (define v (slow)))\n")])
    (let-values ([(w config) (start p events)])
      (until-ready w events)
      (let* ([path (project-file p "main.sps")] [t (make-text (call-with-input-file path get-string-all))]
             [c (read-document config path t)]
             [request (make-analysis-request path t c (file-kind-of config path c '()) (file-kind-guessed? config path c '())
                        (worker-layout w)
                        (list (cons (project-file p "lib/a.sls") slow)))])
        (worker-analyze! w (analysis-request-payload request) 0)
        (check (wait-until 20
                 (lambda ()
                   (exists (lambda (run) (file-exists? (string-append (worker-directory w) "/" run "/0/a.sls")))
                           (filter (lambda (name) (prefix? "run-" name)) (entries (worker-directory w)))))))
        (kill-and-reap! w events)
        (check (not (file-exists? (worker-directory w))))))
    (remove-project! p)))

(define (files-named name dir)
  (apply append
    (map (lambda (entry)
           (let ([path (string-append dir "/" entry)])
             (cond
               [(file-directory? path) (files-named name path)]
               [(string=? entry name) (list path)]
               [else '()])))
         (entries dir))))

(test "an importer analysed against an open library's unsaved text, which changes while a macro of it sleeps, leaves no copy once the server stops"
  (let ([p (make-project "dir-server-overlay"
             (list (cons ".chez-tools" "(root)\n")
                   (cons "lib/a.sls" "(library (lib a) (export v) (import (chezscheme)) (define v 1))\n")
                   (cons "main.sps" "(import (chezscheme) (lib a))\n(display v)\n")))]
        [own (roots)]
        [version (lambda (n)
                   (format "(library (lib a) (export v) (import (chezscheme))\n  (define-syntax slow (lambda (x) (sleep (make-time 'time-duration 0 3)) #'~a))\n  (define v (slow)))\n" n))])
    (let ([c (start-server)] [lib (path->uri (project-file p "lib/a.sls"))] [main (path->uri (project-file p "main.sps"))])
      (initialize! c)
      (open-document! c lib 1 (version 1))
      (open-document! c main 1 (call-with-input-file (project-file p "main.sps") get-string-all))
      (check (wait-until 20 (lambda () (pair? (files-named "a.sls" base)))))
      (change-document! c lib 2 (full-change (version 2)))
      (pause 500)
      (change-document! c lib 3 (full-change (version 3)))
      (pause 500)
      (stop-server! c))
    (check-equal? '() (files-named "a.sls" base))
    (check-equal? own (roots))
    (remove-project! p)))

;; chez-lint is killed while its worker expands a macro that sleeps, so
;; neither it nor its worker cleans up.
(test "the directory of an owner killed with its workers is removed by the next owner to start, and a finished owner's by itself"
  (let ([p (make-project "dir-owner"
             (list (cons ".chez-tools" "(root)\n")
                   (cons "slow.sps" "(import (chezscheme))\n(define-syntax slow (lambda (x) (sleep (make-time 'time-duration 0 60)) #'1))\n(display (slow))\n")
                   (cons "fast.sps" "(import (chezscheme))\n(display 1)\n")))]
        [own (roots)])
    (let* ([null (open-null-fd)]
           [pid (spawn-process (self-executable-path) (list "scheme" "-q" "--program" linter (project-file p "slow.sps"))
                  (list (cons 1 null) (cons 2 null)) (project-root p))]
           [stale (and (wait-until 20 (lambda () (> (length (roots)) (length own))))
                       (find (lambda (r) (not (member r own))) (roots)))])
      (close-fd null)
      (check stale)
      (check (wait-until 20 (lambda () (and stale (pair? (entries stale)) (pair? (worker-pids-in (project-root p)))))))
      (process-signal! pid signal-kill)
      (process-wait-exit pid)
      (process-reap! pid)
      (check (wait-until 10 (lambda () (null? (worker-pids-in (project-root p))))))
      (check (and stale (file-directory? stale)))
      (let ([r (run-program linter (list (project-file p "fast.sps")) (project-root p) 120)])
        (check-equal? 0 (exit-status-code (program-status r))))
      (check-equal? own (roots)))
    (remove-project! p)))

(test "a language server removes stale directories as it starts and its own as it exits"
  (let ([stale (make-temporary-directory (string-append base "/chez-tools-scratch-"))]
        [unrelated (string-append base "/chez-tools-scratch-notes")]
        [own (roots)])
    (mkdir (string-append stale "/worker-abcdef") #o700)
    (mkdir unrelated #o700)
    (let ([c (start-server)])
      (initialize! c)
      (check (not (file-exists? stale)))
      (check (file-directory? unrelated))
      (stop-server! c))
    (check-equal? (list-sort string<? (cons unrelated (filter (lambda (r) (not (string=? r stale))) own))) (roots))
    (delete-directory unrelated)))

(system (format "rm -rf '~a'" base))

(test-exit)
