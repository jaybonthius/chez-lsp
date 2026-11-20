(import (chezscheme) (check) (hazards) (lsp-client) (analysis posix) (analysis path) (analysis threads))

(define linter (string-append (current-directory) "/build/bin/chez-lint.so"))

(define (looping-library helper)
  (format "(library (a) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (system \"sleep ~a &\") (let loop () (loop))))\n  (define v (m)))\n" helper))

(define (helper-pattern helper) (format "sleep ~a[~a]" (substring helper 0 2) (substring helper 2 3)))

(define (project-with name helper preload?)
  (make-project name
    (append
      (list (cons ".chez-tools" (if preload? "(root) (preload \"preload.ss\")\n" "(root)\n")))
      (if preload?
          (list (cons "preload.ss" (format "(system \"sleep ~a &\") (let loop () (loop))\n" helper))
                (cons "a.sls" "(library (a) (export) (import (chezscheme)))\n"))
          (list (cons "a.sls" (looping-library helper)))))))

(define (open-in-server! c p)
  (initialize! c)
  (open-document! c (path->uri (project-file p "a.sls")) 1 (call-with-input-file (project-file p "a.sls") get-string-all)))

(define (start-linter p)
  (spawn-process (self-executable-path) (list "scheme" "-q" "--program" linter (project-root p))
    '() (project-root p)))

(define (await-worker-and-helper p helper)
  (check (wait-until 10 (lambda () (and (pair? (worker-pids-in (project-root p)))
                                        (pair? (processes-matching (helper-pattern helper))))))))

(define (check-all-gone p helper)
  (check (wait-until 1 (lambda () (and (null? (worker-pids-in (project-root p)))
                                       (null? (processes-matching (helper-pattern helper))))))))

(define (kill-and-reap! pid sig)
  (process-signal! pid sig)
  (let ([status (process-wait-exit pid)])
    (process-reap! pid)
    status))

(test "killing the server leaves no worker and no helper"
  (let* ([p (project-with "orphan-server" "611" #f)] [c (start-server)])
    (open-in-server! c p)
    (await-worker-and-helper p "611")
    (process-signal! (client-pid c) signal-kill)
    (await-exit c)
    (check-all-gone p "611")
    (remove-project! p)))

(test "killing the linter leaves no worker and no helper"
  (let* ([p (project-with "orphan-linter" "612" #f)] [pid (start-linter p)])
    (await-worker-and-helper p "612")
    (check-equal? signal-kill (exit-status-signal (kill-and-reap! pid signal-kill)))
    (check-all-gone p "612")
    (remove-project! p)))

(test "killing the server while a preload loops, before hello, leaves nothing"
  (let* ([p (project-with "orphan-preload-server" "613" #t)] [c (start-server)])
    (open-in-server! c p)
    (await-worker-and-helper p "613")
    (process-signal! (client-pid c) signal-kill)
    (await-exit c)
    (check-all-gone p "613")
    (remove-project! p)))

(test "killing the linter while a preload loops, before hello, leaves nothing"
  (let* ([p (project-with "orphan-preload-linter" "614" #t)] [pid (start-linter p)])
    (await-worker-and-helper p "614")
    (kill-and-reap! pid signal-kill)
    (check-all-gone p "614")
    (remove-project! p)))

(test "Ctrl-C ends an idle server at once by the signal, and its workers and helpers follow"
  (let* ([p (project-with "interrupt-server" "615" #f)] [c (start-server)])
    (open-in-server! c p)
    (await-worker-and-helper p "615")
    (let ([start (current-time 'time-monotonic)])
      (process-group-signal! (client-pid c) signal-interrupt)
      (let ([status (await-exit c)])
        (check-equal? signal-interrupt (exit-status-signal status))
        (check (< (seconds-since start) 0.1))))
    (check-all-gone p "615")
    (remove-project! p)))

(test "Ctrl-C ends a linter waiting for a result at once by the signal, and its workers and helpers follow"
  (let* ([p (project-with "interrupt-linter" "616" #f)] [pid (start-linter p)])
    (await-worker-and-helper p "616")
    (let ([start (current-time 'time-monotonic)] [done (make-mailbox)])
      (fork-thread (lambda () (mailbox-post! done (process-wait-exit pid))))
      (process-group-signal! pid signal-interrupt)
      (let ([status (mailbox-take! done)])
        (check (< (seconds-since start) 0.1))
        (process-reap! pid)
        (check-equal? signal-interrupt (exit-status-signal status))))
    (check-all-gone p "616")
    (remove-project! p)))

(define (signals-ignored pid)
  (call-with-input-file (format "/proc/~a/status" pid)
    (lambda (in)
      (let loop ()
        (let ([line (get-line in)])
          (cond
            [(eof-object? line) #f]
            [(and (fx> (string-length line) 7) (string=? (substring line 0 7) "SigIgn:"))
             (let ([v (substring line 7 (string-length line))])
               (list->string (filter (lambda (ch) (not (char-whitespace? ch))) (string->list v))))]
            [else (loop)]))))))

(test "a server started with SIGCHLD and SIGHUP ignored still sees a worker die and replaces it"
  (let* ([p (make-project "signal-state"
              (list (cons ".chez-tools" "(root)\n")
                    (cons "a.sls" "(library (a) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (load-shared-object \"libc.so.6\") ((foreign-procedure \"kill\" (int int) int) ((foreign-procedure \"getpid\" () int)) 9)))\n  (define v (m)))\n")
                    (cons "b.sls" "(library (b) (export f) (import (chezscheme)) (define-syntax m (lambda (x) (sleep (make-time 'time-duration 0 1)) #'1)) (define v (m)) (define (f) (car 1 2)))\n")))]
         [c (start-server '("--test") "build/bin/chez-lsp.so"
              (list "/bin/sh" "-c" "trap '' CHLD HUP; exec \"$0\" \"$@\""))])
    (initialize! c)
    (let ([a (path->uri (project-file p "a.sls"))] [b (path->uri (project-file p "b.sls"))])
      (open-document! c a 1 (call-with-input-file (project-file p "a.sls") get-string-all))
      (sync c)
      (check (exists (lambda (d) (equal? (field d 'message) "Chez could not check this file: the worker was killed by SIGKILL"))
                     (vector->list (field (car (last-pair (publications c a))) 'diagnostics))))
      (open-document! c b 1 (call-with-input-file (project-file p "b.sls") get-string-all))
      (check (wait-until 5 (lambda () (pair? (worker-pids-in (project-root p))))))
      (let ([pids (worker-pids-in (project-root p))])
        (check (pair? pids))
        (when (pair? pids) (check-equal? "0000000000001000" (signals-ignored (car pids)))))
      (sync c)
      (check (exists (lambda (d) (equal? (field d 'code) "argument-count"))
                     (vector->list (field (car (last-pair (publications c b))) 'diagnostics)))))
    (stop-server! c)
    (check (wait-until 2 (lambda () (null? (worker-pids-in (project-root p))))))
    (remove-project! p)))

(test-exit)
