(import (chezscheme) (reader-oracle) (lsp-client) (analysis text) (analysis path) (analysis posix))

(define failures 0)

(define (gate! name measured bound)
  (printf "~a: ~,1f ms (bound ~a ms)~a\n" name measured bound (if (<= measured bound) "" " FAIL"))
  (unless (<= measured bound) (set! failures (+ failures 1))))

(define (milliseconds thunk)
  (collect (collect-maximum-generation))
  (let ([start (current-time 'time-monotonic)])
    (thunk)
    (let ([d (time-difference (current-time 'time-monotonic) start)])
      (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1e6)))))

(define (median xs) (let ([v (list->vector (sort < xs))]) (vector-ref v (quotient (vector-length v) 2))))

(define (s-directory)
  (find (lambda (dir) (file-exists? (string-append dir "/s/read.ss"))) (corpus-directories)))

(let ([dir (s-directory)])
  (if (not dir)
      (printf "formatting performance: skipped, no corpus in CHEZ_TOOLS_CORPORA holds Chez's s/read.ss\n")
      (let* ([files (filter (lambda (p) (equal? (path-extension p) "ss")) (corpus-files (string-append dir "/s")))]
             [texts (map read-source-file files)]
             [s (fold-left (lambda (best s) (if (> (text-line-count (make-text s)) (text-line-count (make-text best))) s best))
                  (car texts) (cdr texts))]
             [lines (text-line-count (make-text s))])
        ;; Each request follows a change, as when typing, so the document's
        ;; text is read again before it is answered.
        (let ([client (start-server '())] [uri (path->uri (string-append "/tmp/chez-tools-format-perf-" (number->string (process-id)) ".ss"))])
          (dynamic-wind
            void
            (lambda ()
              (initialize! client)
              (open-document! client uri 1 s)
              (gate! "onTypeFormatting of the last line after each change, through the server (median of 9)"
                (median
                  (map (lambda (k)
                         (let ([line (+ lines k)])
                           (change-document! client uri (+ k 2) (range-change (- line 1) 0 (- line 1) 0 "\n"))
                           (milliseconds
                             (lambda ()
                               (request client "textDocument/onTypeFormatting"
                                 (list (cons 'textDocument (list (cons 'uri uri)))
                                       (cons 'position (list (cons 'line line) (cons 'character 0)))
                                       (cons 'ch "\n")
                                       (cons 'options (list (cons 'tabSize 2) (cons 'insertSpaces #t)))))))))
                       (iota 9)))
                50))
            (lambda () (stop-server! client))))
        (printf "formatting performance: ~a failures\n" failures))))

(exit (if (= failures 0) 0 1))
