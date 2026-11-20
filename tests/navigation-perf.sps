(import (chezscheme) (lsp-client) (programs) (hazards) (analysis path) (lsp worker) (analysis config)
        (analysis project) (analysis threads))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

(define failures 0)

(define (gate! name measured bound)
  (printf "~a: ~,1f ms (bound ~a ms)~a\n" name measured bound (if (<= measured bound) "" " FAIL"))
  (unless (<= measured bound) (set! failures (+ failures 1))))

(define (milliseconds-since start)
  (let ([d (time-difference (current-time 'time-monotonic) start)])
    (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1e6))))

(define (percentile xs p)
  (let ([v (list->vector (sort < xs))])
    (vector-ref v (min (- (vector-length v) 1) (exact (floor (* p (vector-length v))))))))

(define root (current-directory))

(define entry
  (let* ([cache (string-append (getenv "XDG_CACHE_HOME") "/chez-tools/expander")]
         [run (run-program (string-append root "/build/bin/chez-lsp-build-expander.so")
                (list (string-append root "/lib/ChezScheme") cache) root 120)]
         [key (utf8->string (program-output run))])
    (string-append cache "/" (substring key 0 (fx- (string-length key) 1)))))

;; A library of 10,000 lines: procedures that call the one before them,
;; through a macro and a record type of their own.
(define (large-library)
  (let ([out (open-output-string)])
    (put-string out "(library (large)\n  (export f0)\n  (import (chezscheme))\n")
    (put-string out "  (define-syntax twice (syntax-rules () [(_ e) (begin e e)]))\n")
    (put-string out "  (define-record-type cell (fields value))\n")
    (put-string out "  (define (f0 x) (cell-value (make-cell x)))\n")
    (do ([i 1 (+ i 1)]) ((= i 2000))
      (fprintf out "  (define (f~a x)\n    (let ([y (+ x ~a)])\n      (twice (f~a y))\n      (cell-value (make-cell y))))\n\n" i i (- i 1)))
    (put-string out ")\n")
    (get-output-string out)))

(define (position text offset)
  (let loop ([i 0] [line 0] [column 0])
    (if (= i offset)
        (list (cons 'line line) (cons 'character column))
        (if (char=? (string-ref text i) #\newline) (loop (+ i 1) (+ line 1) 0) (loop (+ i 1) line (+ column 1))))))

(define (offsets-of text needle limit)
  (let loop ([i 0] [acc '()])
    (cond
      [(or (>= (length acc) limit) (> (+ i (string-length needle)) (string-length text))) (reverse acc)]
      [(string=? needle (substring text i (+ i (string-length needle)))) (loop (+ i 1) (cons (+ i (string-length needle) -1) acc))]
      [else (loop (+ i 1) acc)])))

;; Only answers with content count: a request answered with nothing or an
;; error says nothing about the time an answer takes.
(define (timed c uri text method offsets)
  (let ([times (map (lambda (offset)
                      (let* ([start (current-time 'time-monotonic)]
                             [r (request c method (list (cons 'textDocument (list (cons 'uri uri)))
                                                        (cons 'position (position text offset))))])
                        (cons (milliseconds-since start) r)))
                    offsets)])
    (let ([answered (filter (lambda (t) (let ([v (response-result (cdr t))]) (and v (not (eq? v 'null)) (not (equal? v '#())))))
                            times)])
      (unless (= (length answered) (length times))
        (printf "~a: ~a of ~a requests had no answer\n" method (- (length times) (length answered)) (length times))
        (set! failures (+ failures 1)))
      (map car times))))

(let* ([text (large-library)]
       [p (make-project "navigation-perf" (list (cons ".chez-tools" "(root)\n") (cons "large.sls" text)))]
       [c (start-server)])
  (dynamic-wind
    void
    (lambda ()
      (initialize! c '((general (positionEncodings . #("utf-32")))))
      (let ([uri (path->uri (project-file p "large.sls"))])
        (open-document! c uri 1 text)
        (sync c)
        (let ([uses (offsets-of text "(twice (f" 200)] [lets (offsets-of text "(+ x" 200)])
          (for-each
            (lambda (method)
              (let ([times (timed c uri text method uses)])
                (gate! (format "~a on a 10,000-line library, 95th percentile of ~a" method (length times))
                  (percentile times 0.95) 20)))
            '("textDocument/definition" "textDocument/hover" "textDocument/documentHighlight"))
          (let ([times (timed c uri text "textDocument/completion" lets)])
            (gate! (format "textDocument/completion on a 10,000-line library, 95th percentile of ~a" (length times))
              (percentile times 0.95) 50)))))
    (lambda () (stop-server! c) (remove-project! p))))

(define (spawn-to-hello expander)
  (let* ([p (make-project "spawn-perf" (list (cons ".chez-tools" "(root)\n")))]
         [config (find-project-config (project-file p "x") (project-root p))]
         [layout (compute-project-layout config #f)]
         [events (make-mailbox)]
         [start (current-time 'time-monotonic)]
         [w (start-worker (string-append root "/build/bin/chez-lsp-worker.so") config layout expander events (lambda (l) (void)))])
    (define (next-event)
      (let ([e (mailbox-take! events (deadline-after 30))])
        (when (mailbox-timeout? e) (errorf 'spawn-to-hello "no event within 30 s"))
        e))
    (let loop ()
      (let ([o (worker-handle-event! (next-event))])
        (unless (and o (eq? (worker-outcome-kind o) (outcome-kind ready))) (loop))))
    (let ([ms (milliseconds-since start)])
      (worker-kill! w)
      (let wait ()
        (unless (eq? (worker-state w) 'dead)
          (worker-handle-event! (next-event))
          (wait)))
      (remove-project! p)
      ms)))

(let ([stock (map (lambda (i) (spawn-to-hello #f)) (iota 5))]
      [patched (map (lambda (i) (spawn-to-hello entry)) (iota 5))])
  (gate! "worker spawn to hello, with the adapter's self-test (median of 5)" (percentile stock 0.5) 300)
  (gate! "worker spawn to hello, with the expander swap and both self-tests (median of 5)" (percentile patched 0.5) 300))

(exit (if (= failures 0) 0 1))
