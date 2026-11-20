(library (hazards)
  (export
    ;; fixture projects
    make-project project-root project-file write-project-file! remove-project!
    ;; hazards
    hazard? hazard-name hazard-files hazard-expected hazard-follow-up hazards hazard-project-entries
    ok-library ok-library-message
    ;; processes
    worker-pids-in processes-matching wait-until seconds-since)
  (import (chezscheme) (analysis posix))

  (define-record-type (project new-project project?)
    (nongenerative) (sealed #t)
    (fields root))

  (define (write-text! file text)
    (let ([dir (path-parent file)])
      (system (format "mkdir -p '~a'" dir)))
    (call-with-output-file file (lambda (out) (put-string out text)) 'truncate))

  ;; A project lives in a directory of its own under /tmp, so the workers
  ;; of one test, whose working directory is their project's root, can be
  ;; told from another test's.
  (define (make-project name entries)
    (let ([root (format "/tmp/chez-tools-~a-~a" name (process-id))])
      (system (format "rm -rf '~a'" root))
      (for-each (lambda (e) (write-text! (string-append root "/" (car e)) (cdr e))) entries)
      (new-project root)))

  (define (project-file p name) (string-append (project-root p) "/" name))

  (define (write-project-file! p name text) (write-text! (project-file p name) text))

  (define (remove-project! p) (system (format "rm -rf '~a'" (project-root p))))

  (define (seconds-since start)
    (let ([d (time-difference (current-time 'time-monotonic) start)])
      (+ (time-second d) (/ (time-nanosecond d) 1e9))))

  (define (wait-until seconds ok?)
    (let ([start (current-time 'time-monotonic)])
      (let loop ()
        (cond
          [(ok?) #t]
          [(> (seconds-since start) seconds) #f]
          [else (sleep (make-time 'time-duration 20000000 0)) (loop)]))))

  (define (shell-output command)
    (let-values ([(to-stdin from-stdout from-stderr pid)
                  (open-process-ports command (buffer-mode block) (native-transcoder))])
      (close-port to-stdin)
      (let ([s (get-string-all from-stdout)])
        (close-port from-stdout)
        (close-port from-stderr)
        (if (eof-object? s) "" s))))

  (define (lines s)
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(fx= i (string-length s)) (reverse (if (fx> i start) (cons (substring s start i) acc) acc))]
        [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (if (fx> i start) (cons (substring s start i) acc) acc))]
        [else (loop (fx+ i 1) start acc)])))

  (define (processes-matching pattern)
    (map string->number (lines (shell-output (format "pgrep -f '~a' || true" pattern)))))

  (define (worker-pids-in root)
    (filter
      (lambda (pid)
        (equal? (shell-output (format "readlink /proc/~a/cwd 2>/dev/null || true" pid)) (string-append root "\n")))
      (processes-matching "chez-lsp-worker[.]so")))

  (define-record-type hazard
    (nongenerative) (sealed #t)
    (fields name files expected follow-up))

  (define ok-library
    "(library (ok) (export f) (import (chezscheme)) (define (f) (car 1 2)))\n")

  (define ok-library-message "possible incorrect argument count in call (car 1 2)")

  (define (library-with-macro name transformer)
    (format "(library (~a) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) ~a))\n  (define v (m)))\n"
      name transformer))

  (define libc "(load-shared-object \"libc.so.6\")")

  (define (write-to-channel bytes-expression)
    (format "(begin ~a (let ([bv ~a]) ((foreign-procedure \"write\" (int u8* size_t) ssize_t) 4 bv (bytevector-length bv))) #'1)"
      libc bytes-expression))

  (define hazards
    (list
      (make-hazard "exit" (list (cons "a.sls" (library-with-macro "a" "(exit 7)")))
        "the analysed code called exit with 7" #f)
      (make-hazard "exit-in-guard" (list (cons "a.sls" (library-with-macro "a" "(guard (e [#t #f]) (exit 7))")))
        "the analysed code called exit with 7" #f)
      (make-hazard "loop" (list (cons "a.sls" (library-with-macro "a" "(let loop () (loop))")))
        "analysis did not finish within 3 s" #f)
      (make-hazard "loop-in-guard"
        (list (cons "a.sls" (library-with-macro "a" "(let loop () (guard (e [#t (loop)]) (raise 'again)))")))
        "analysis did not finish within 3 s" #f)
      (make-hazard "allocate"
        (list (cons "a.sls" (library-with-macro "a" "(let loop ([keep '()]) (loop (cons (make-bytevector 1000000) keep)))")))
        "the worker ran out of memory (limit 512 MiB)" #f)
      (make-hazard "print"
        (list (cons "a.sls" (library-with-macro "a" "(do ([i 0 (+ i 1)]) ((= i 1000) #'1) (printf \"printed line ~a\\n\" i))")))
        #f #f)
      (make-hazard "print-threads"
        (list (cons "a.sls"
                (library-with-macro "a"
                  (string-append
                    "(let ([done (make-mutex)] [left 4] [c (make-condition)])"
                    " (do ([t 0 (+ t 1)]) ((= t 4))"
                    "  (fork-thread (lambda () (do ([i 0 (+ i 1)]) ((= i 500)) (display (format \"thread ~a line ~a\\n\" t i)))"
                    "   (with-mutex done (set! left (- left 1)) (condition-signal c)))))"
                    " (do ([i 0 (+ i 1)]) ((= i 500)) (display (format \"analysis line ~a\\n\" i)))"
                    " (with-mutex done (let wait () (unless (= left 0) (condition-wait c done) (wait))))"
                    " #'1)"))))
        #f #f)
      (make-hazard "partial-line" (list (cons "a.sls" (library-with-macro "a" "(display \"no newline at the end\") #'1")))
        #f #f)
      (make-hazard "replaced-exit-handler"
        (list (cons "a.sls" (library-with-macro "a" "(exit-handler void) #'1"))
              (cons "b.sls" (library-with-macro "b" "(exit 7)")))
        #f "the analysed code called exit with 7")
      (make-hazard "replaced-abort-handler"
        (list (cons "a.sls" (library-with-macro "a" "(abort-handler void) #'1"))
              (cons "b.sls" (library-with-macro "b" "(abort)")))
        #f "the analysed code called abort")
      (make-hazard "abort-in-guard" (list (cons "a.sls" (library-with-macro "a" "(guard (e [#t #f]) (abort))")))
        "the analysed code called abort" #f)
      (make-hazard "reset" (list (cons "a.sls" (library-with-macro "a" "(reset)")))
        "the analysed code called reset" #f)
      (make-hazard "thread-exit"
        (list (cons "a.sls"
                (library-with-macro "a"
                  "(let ([m (make-mutex)] [c (make-condition)] [done #f]) (fork-thread (lambda () (with-mutex m (set! done #t) (condition-signal c)) (exit 3))) (with-mutex m (let wait () (unless done (condition-wait c m) (wait)))) #'1)")))
        #f #f)
      (make-hazard "thread-runs-on"
        (list (cons "a.sls" (library-with-macro "a" "(fork-thread (lambda () (let loop () (loop)))) #'1")))
        #f #f)
      (make-hazard "close-channel"
        (list (cons "a.sls" (library-with-macro "a" (format "(begin ~a ((foreign-procedure \"close\" (int) int) 4) (let loop () (loop)))" libc))))
        "the worker closed its channel" #f)
      (make-hazard "standard-output-and-error"
        (list (cons "a.sls"
                (library-with-macro "a"
                  (format "(begin ~a (let ([w (foreign-procedure \"write\" (int string size_t) ssize_t)]) (w 1 \"to fd 1\\n\" 8) (do ([i 0 (+ i 1)]) ((= i 100000) #'1) (w 2 \"flooding standard error with this line\\n\" 39))))" libc))))
        #f #f)
      (make-hazard "garbage" (list (cons "a.sls" (library-with-macro "a" (write-to-channel "(string->utf8 \"garbage\\r\\n\\r\\n\")"))))
        "the worker sent an invalid message" #f)
      (make-hazard "long-number"
        (list (cons "a.sls"
                (library-with-macro "a"
                  (write-to-channel
                    "(let ([body (string-append \"{\\\"type\\\":\\\"output\\\",\\\"id\\\":1,\\\"text\\\":\" (make-string 400000 #\\7) \"}\")]) (string->utf8 (string-append \"Content-Length: \" (number->string (string-length body)) \"\\r\\n\\r\\n\" body)))"))))
        "the worker sent an invalid message" #f)
      (make-hazard "oversized-frame"
        (list (cons "a.sls" (library-with-macro "a" (write-to-channel "(string->utf8 \"Content-Length: 100000000\\r\\n\\r\\n\")"))))
        "the worker sent an invalid message" #f)
      (make-hazard "optimize-level"
        (list (cons "a.sls" "(library (a) (export) (import (chezscheme)) (eval-when (compile) (optimize-level 3)))\n")
              (cons "b.sls" (library-with-macro "b" "(syntax-violation 'm (format \"optimize level ~a\" (optimize-level)) x)")))
        #f "optimize level 2")
      (make-hazard "timer-handler"
        (list (cons "a.sls" (library-with-macro "a" "(timer-interrupt-handler (lambda () (exit 9))) (set-timer 10000000) #'1"))
              (cons "b.sls" (library-with-macro "b" "(let loop ([i 0]) (if (= i 20000000) #'1 (loop (+ i 1))))")))
        #f #f)
      (make-hazard "process-standard-error"
        (list (cons "a.sls" (library-with-macro "a" "(system \"ls -l /proc/self/fd >&2\") #'1")))
        #f #f)
      (make-hazard "helper-then-exit"
        (list (cons "a.sls" (library-with-macro "a" "(system \"sleep 607 &\") (exit 0)")))
        "the analysed code called exit with 0" #f)
      (make-hazard "preload-exit" (list (cons "preload.ss" "(display \"partial\") (exit 7)\n") (cons "a.sls" ok-library))
        "preload" #f)
      (make-hazard "preload-abort" (list (cons "preload.ss" "(abort)\n") (cons "a.sls" ok-library))
        "preload" #f)
      (make-hazard "preload-reset" (list (cons "preload.ss" "(reset)\n") (cons "a.sls" ok-library))
        "preload" #f)))

  (define (hazard-project-entries h)
    (append
      (list (cons ".chez-tools"
                  (string-append "(root) (worker (timeout 3) (memory-limit 512))"
                    (if (assoc "preload.ss" (hazard-files h)) " (preload \"preload.ss\")" "")
                    "\n"))
            (cons "zz-ok.sls" ok-library))
      (hazard-files h))))
