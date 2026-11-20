(import (chezscheme) (lsp-client) (reader-oracle) (analysis threads))

(define failures 0)

(define (gate! name measured bound)
  (printf "~a: ~,1f ms (bound ~a ms)~a\n" name measured bound (if (<= measured bound) "" " FAIL"))
  (unless (<= measured bound) (set! failures (+ failures 1))))

(define (milliseconds-since start)
  (let ([d (time-difference (current-time 'time-monotonic) start)])
    (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1e6))))

(define (median xs)
  (let ([v (list->vector (sort < xs))]) (vector-ref v (quotient (vector-length v) 2))))

;; Documentation data of the size the server will link: 3,000 entries of a
;; name, a signature line, a paragraph of text and a link, about 4 MB. The
;; text is pseudo-random, because object files are compressed and repeated
;; text would shrink to nothing.
(define pseudo-random-text
  (let ([state 12345] [alphabet "abcdefghijklmnopqrstuvwxyz ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789(),."])
    (lambda (n)
      (let ([s (make-string n)])
        (do ([i 0 (fx+ i 1)]) ((fx= i n) s)
          (set! state (modulo (+ (* state 1103515245) 12345) 2147483648))
          (string-set! s i (string-ref alphabet (modulo (quotient state 65536) (string-length alphabet)))))))))

(define (write-stub-documentation! file)
  (call-with-output-file file
    (lambda (out)
      (write
        `(library (documentation-stub)
           (export documentation)
           (import (chezscheme))
           (define documentation
             ',(list->vector
                 (map (lambda (i)
                        (vector (format "name-~a" i)
                                (format "(name-~a ~a)" i (pseudo-random-text 50))
                                (pseudo-random-text 1300)
                                (format "https://example.org/~a" (pseudo-random-text 20))))
                      (iota 3000)))))
        out))
    'replace))

(define (build-stub-server!)
  (let ([dir "build/perf"])
    (unless (file-directory? dir) (mkdir dir))
    (write-stub-documentation! (string-append dir "/documentation-stub.sls"))
    ;; The program writes the data on request, so the optimizer cannot drop it.
    (call-with-output-file (string-append dir "/chez-lsp-with-documentation.sps")
      (lambda (out)
        (for-each (lambda (form) (write form out) (newline out))
          '((import (chezscheme) (lsp server) (documentation-stub))
            (when (member "--write-documentation" (command-line-arguments)) (write documentation))
            (exit (run-language-server (cdr (command-line)))))))
      'replace)
    (parameterize ([library-directories (cons (cons dir dir) (library-directories))]
                   [compile-imported-libraries #t]
                   [generate-wpo-files #t]
                   [compile-file-message #f])
      (compile-program (string-append dir "/chez-lsp-with-documentation.sps"))
      ;; Linked as build.ss links the programs, without type recovery, which
      ;; fails inside compile-whole-program on Chez 10.4.1 for this server.
      (let ([left (parameterize ([enable-type-recovery #f])
                    (compile-whole-program (string-append dir "/chez-lsp-with-documentation.wpo")
                      (string-append dir "/chez-lsp-with-documentation-linked.so") #f))])
        (unless (null? left) (errorf 'lsp-perf "libraries left to run time: ~s" left))))
    (string-append dir "/chez-lsp-with-documentation-linked.so")))

(define (initialize-latency program)
  (let ([start (current-time 'time-monotonic)])
    (let ([c (start-server '() program)])
      (dynamic-wind
        void
        (lambda () (initialize! c) (milliseconds-since start))
        (lambda () (stop-server! c))))))

(let ([program (build-stub-server!)])
  (let ([plain (map (lambda (i) (initialize-latency "build/bin/chez-lsp.so")) (iota 7))]
        [with-data (map (lambda (i) (initialize-latency program)) (iota 7))])
    (gate! "initialize after process start, with the documentation data the server links (median of 7)"
      (median plain) 200)
    (gate! "initialize after process start, with 4 MB of documentation data (median of 7)"
      (median with-data) 200)))

(define (cpnanopass)
  (find file-exists? (map (lambda (dir) (string-append dir "/s/cpnanopass.ss")) (corpus-directories))))

(define (prefix-lines s limit)
  (let loop ([i 0] [last-line-end 0])
    (cond
      [(or (fx= i (string-length s)) (fx>= i limit)) (substring s 0 last-line-end)]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1))]
      [else (loop (fx+ i 1) last-line-end)])))

;; Each change inserts a space at the start, so every version is new text
;; that reads like the one before.
(define (diagnostics-latency text)
  (let ([c (start-server '())] [uri "file:///tmp/chez-tools-perf/perf.ss"])
    (dynamic-wind
      void
      (lambda ()
        (initialize! c '((general (positionEncodings . #("utf-16")))))
        (open-document! c uri 1 text)
        (await-diagnostics c uri 1)
        (let loop ([v 2] [times '()])
          (if (> v 21)
              times
              (let ([start (current-time 'time-monotonic)])
                (change-document! c uri v (range-change 0 0 0 0 " "))
                (await-diagnostics c uri v)
                (loop (+ v 1) (cons (milliseconds-since start) times))))))
      (lambda () (stop-server! c)))))

(define scheme-block
  "(define (walk-tree tree visit)
  ;; a comment with \"quotes\" and (parens)
  (let loop ([tree tree] [depth 0] [seen '()])
    (cond
      [(pair? tree) (loop (car tree) (fx+ depth 1) (cons #\\a seen))
                    (loop (cdr tree) depth seen)]
      [(vector? tree) (vector-for-each (lambda (x) (loop x depth seen)) tree)]
      [(string? tree) (visit (string-append \"leaf: \" tree) #t #f 1.5e3 #x1F)]
      [else (visit tree '#(1 2 3) `(a ,depth ,@seen) #'syntax)])))
#| a block comment
   spanning lines |#
#;(ignored datum)
")

(define (repeated-text size)
  (let ([out (open-output-string)])
    (let loop ([written 0])
      (when (< written size)
        (put-string out scheme-block)
        (loop (+ written (string-length scheme-block)))))
    (get-output-string out)))

;; Chez's s/cpnanopass.ss is real code of the size the bounds were set for;
;; without it, repeated text of the same sizes keeps the gates measured.
(let-values ([(small large source)
              (let ([file (cpnanopass)])
                (if file
                    (let ([text (read-source-file file)]) (values (prefix-lines text 50000) text "s/cpnanopass.ss"))
                    (values (repeated-text 50000) (repeated-text 600000) "generated text")))])
  (let ([small-times (diagnostics-latency small)] [large-times (diagnostics-latency large)])
    (gate! (format "reader diagnostics after didChange, ~a characters of ~a (median of 20; max ~,1f ms)"
             (string-length small) source (apply max small-times))
      (median small-times) 20)
    (gate! (format "reader diagnostics after didChange, ~a characters of ~a (median of 20; max ~,1f ms)"
             (string-length large) source (apply max large-times))
      (median large-times) 100)))

(exit (if (= failures 0) 0 1))
