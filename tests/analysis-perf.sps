(import (chezscheme) (lsp-client) (hazards) (programs) (lsp worker) (analysis config)
        (analysis threads) (analysis path) (analysis posix)
        (analysis project) (analysis text) (analysis reader) (analysis document) (lsp analysis))

(define failures 0)

(define (gate! name measured bound)
  (printf "~a: ~,1f ms (bound ~a ms)~a\n" name measured bound (if (<= measured bound) "" " FAIL"))
  (unless (<= measured bound) (set! failures (+ failures 1))))

(define (milliseconds-since start)
  (let ([d (time-difference (current-time 'time-monotonic) start)])
    (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1e6))))

(define (median xs)
  (let ([v (list->vector (sort < xs))]) (vector-ref v (quotient (vector-length v) 2))))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

(define source (string-append (current-directory) "/src"))

(define project
  (make-project "analysis-perf"
    (list (cons ".cz"
            (format "(root) (library-directories \".\" ~s ~s ~s)\n" source
              (string-append (getenv "ANALYSIS_DIR") "/src") (string-append (getenv "FMT_DIR") "/src"))))))

(define config (find-project-config (project-file project "x") (project-root project)))

(define program (string-append (current-directory) "/build/bin/czlsp-worker.so"))

(define (spawn-to-hello)
  (let* ([events (make-mailbox)] [start (current-time 'time-monotonic)]
         [w (start-worker program config (compute-project-layout config #f) #f events (lambda (line) (void)))])
    (define (next-event)
      (let ([e (mailbox-take! events (deadline-after 10))])
        (when (mailbox-timeout? e) (errorf 'spawn-to-hello "no event within 10 s"))
        e))
    (let loop ()
      (let ([o (worker-handle-event! (next-event))])
        (if (and o (eq? (worker-outcome-kind o) (outcome-kind ready)))
            (let ([ms (milliseconds-since start)])
              (worker-recycle! w)
              (let wait ()
                (unless (eq? (worker-state w) 'dead)
                  (worker-handle-event! (next-event))
                  (wait)))
              ms)
            (loop))))))

(gate! "worker spawn to hello, with the warning table's self-test (median of 7)"
  (median (map (lambda (i) (spawn-to-hello)) (iota 7))) 300)

;; Each change appends a space, so every version is new text that compiles
;; like the one before, in a worker that has already loaded the library's
;; dependencies.
(define (compiler-diagnostics-latency original)
  (let* ([text (call-with-input-file original get-string-all)]
         [file (begin (write-project-file! project "lsp/protocol.sls" text)
                      (project-file project "lsp/protocol.sls"))]
         [c (start-server)] [uri (path->uri file)])
    (dynamic-wind
      void
      (lambda ()
        (initialize! c (list (cons 'workspaceFolders (vector (list (cons 'uri (path->uri (project-root project))))))))
        (open-document! c uri 1 text)
        (sync c)
        (let ([published (vector->list (field (car (last-pair (publications c uri))) 'diagnostics))])
          (unless (null? published)
            (errorf 'compiler-diagnostics-latency "the library does not compile cleanly: ~s" published)))
        (let loop ([v 2] [times '()] [text text])
          (if (> v 11)
              times
              (let ([start (current-time 'time-monotonic)] [text (string-append text " ")])
                (change-document! c uri v (full-change text))
                (sync c)
                (loop (+ v 1) (cons (milliseconds-since start) times) text)))))
      (lambda () (stop-server! c)))))

(let ([times (compiler-diagnostics-latency (string-append source "/lsp/protocol.sls"))])
  (gate! (format "compiler diagnostics after didChange, a library with three source dependencies, reused worker, debounce 0 (median of 10; max ~,1f ms)"
           (apply max times))
    (median times) 200))


;; Every environment Chez makes leaves an entry on each of its symbols that
;; outlives it, so each environment a worker makes for an analysis slows
;; every later one. Programs share one; each script has its own, and the
;; worker asks to be recycled after twenty.
(define (warm-worker-growth name text first middle last)
  (let* ([p (make-project "warm-worker" (list (cons ".cz" "(root)\n") (cons name text)))]
         [config (find-project-config (project-file p "x") (project-root p))]
         [events (make-mailbox)]
         [w (start-worker program config (compute-project-layout config #f) #f events (lambda (line) (void)))])
    (define (outcome)
      (let loop ()
        (let ([e (mailbox-take! events (deadline-after 20))])
          (when (mailbox-timeout? e) (errorf 'warm-worker-growth "no event within 20 s"))
          (or (worker-handle-event! e) (loop)))))
    (define (analysis-time)
      (let* ([path (project-file p name)] [t (make-text (call-with-input-file path get-string-all))]
             [c (read-document config path t)] [start (current-time 'time-monotonic)])
        (worker-analyze! w (analysis-request-payload
                             (make-analysis-request path t c (file-kind-of config path c '())
                               (file-kind-guessed? config path c '()) (worker-layout w)))
          0)
        (let ([o (outcome)])
          (unless (eq? (worker-outcome-kind o) (outcome-kind finished))
            (errorf 'warm-worker-growth "~a: ~a" (worker-outcome-kind o) (worker-outcome-reason o)))
          (milliseconds-since start))))
    (dynamic-wind
      void
      (lambda ()
        (let loop () (unless (eq? (worker-outcome-kind (outcome)) (outcome-kind ready)) (loop)))
        (let ([before (median (map (lambda (i) (analysis-time)) (iota first)))])
          (for-each (lambda (i) (analysis-time)) (iota middle))
          (- (median (map (lambda (i) (analysis-time)) (iota last))) before)))
      (lambda ()
        (worker-kill! w)
        (remove-project! p)))))

(gate! "growth of a program's analysis time over a warm worker's hundred analyses (medians of the first ten and the last nine)"
  (warm-worker-growth "main.sps" "(import (chezscheme))\n(define (f x) (list x (vector x)))\n(display (f 1))\n" 10 80 9) 10)

(gate! "growth of a script's analysis time over the twenty a worker runs before it is recycled (medians of the first five and the last five)"
  (warm-worker-growth "main.ss" "(define (f x) (list x (vector x)))\n(display (f 1))\n" 5 9 5) 15)

(define (source-lines dir)
  (let walk ([dir dir])
    (apply +
      (map (lambda (name)
             (let ([p (string-append dir "/" name)])
               (cond
                 [(file-directory? p) (walk p)]
                 [(equal? (path-extension p) "sls")
                  (length (filter (lambda (c) (char=? c #\newline)) (string->list (call-with-input-file p get-string-all))))]
                 [else 0])))
           (directory-list dir)))))

;; The bound is three seconds for every three thousand lines, the target for
;; an ordinary library project linted with two workers.
(let* ([dir (string-append source "/lsp")] [lines (source-lines dir)]
       [r (run-program (string-append (current-directory) "/build/bin/czlint.so")
            (list "--jobs" "2" "--config" (project-file project ".cz") dir) (project-root project) 300)])
  (gate! (format "czlint --jobs 2 over this repository's ~a lines of libraries" lines)
    (* 1000 (program-seconds r)) (* 3000 (/ lines 3000.0))))

;; Each library has a body of some length, as real files do, so the cold
;; time includes reading past the header.
(define layout-project
  (make-project "layout-perf"
    (cons (cons ".cz" "(root)\n")
          (apply append
            (map (lambda (d)
                   (map (lambda (f)
                          (cons (format "src/p~a/m~a.sls" d f)
                                (format "(library (p~a m~a)\n  (export f)\n  (import (chezscheme))\n~a  (define (f x) x))\n"
                                  d f (apply string-append (make-list 40 "  ;; a line of the body, as a comment\n")))))
                        (iota 30)))
                 (iota 50))))))

(let* ([config (find-project-config (project-file layout-project "x.ss") (project-root layout-project))]
       [start (current-time 'time-monotonic)]
       [layout (compute-project-layout config #f)]
       [cold (milliseconds-since start)])
  (gate! (format "layout inference over ~a library files, cold" (length (project-layout-library-files layout)))
    cold 2000)
  (write-project-file! layout-project "src/p7/m7.sls" "(library (p7 renamed) (export) (import (chezscheme)))\n")
  (let* ([start (current-time 'time-monotonic)]
         [next (compute-project-layout config layout)]
         [warm (milliseconds-since start)])
    (unless (= (length (project-layout-library-files next)) 1500)
      (errorf 'layout-inference "~a library files after one edit" (length (project-layout-library-files next))))
    (gate! "layout inference after one changed header" warm 50)))

(remove-project! layout-project)
(remove-project! project)

(exit (if (= failures 0) 0 1))
