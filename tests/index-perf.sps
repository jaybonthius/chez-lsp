(import (chezscheme) (lsp-client) (analysis path) (analysis threads))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

;; The corpora are the lint corpora's directories, read from
;; CHEZ_TOOLS_LINT_CORPORA (entries DIR[=LIB,...][|GLOB,...]); each is a
;; workspace folder of one server, which indexes all of them.
(define (split s c)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
      [else (loop (fx+ i 1) start parts)])))

(define folders
  (let ([value (getenv "CHEZ_TOOLS_LINT_CORPORA")])
    (if value
        (map (lambda (entry) (canonical-path (car (split (car (split entry #\|)) #\=))))
             (filter (lambda (e) (not (string=? e ""))) (split value #\:)))
        '())))

(define resident-bound (* 300 1024 1024))

(define (resident-bytes pid)
  (let loop ([lines (split (call-with-input-file (format "/proc/~a/status" pid) get-string-all) #\newline)])
    (cond
      [(null? lines) #f]
      [(and (>= (string-length (car lines)) 6) (string=? (substring (car lines) 0 6) "VmRSS:"))
       (* 1024 (string->number (list->string (filter char-numeric? (string->list (car lines))))))]
      [else (loop (cdr lines))])))

(define (seconds-since start)
  (let ([d (time-difference (current-time 'time-monotonic) start)])
    (+ (time-second d) (/ (time-nanosecond d) 1e9))))

(define failures 0)

(if (null? folders)
    (printf "index perf: skipped, CHEZ_TOOLS_LINT_CORPORA is not set\n")
    (let ([c (start-server)] [start (current-time 'time-monotonic)])
      (initialize! c '() (map path->uri folders))
      (let ([id (send-request c "chez-tools/sync" '())])
        (await-message c (lambda (m) (and (pair? m) (equal? (field m 'id) id) (assq 'result m))) 7200))
      (let* ([state (response-result (request c "chez-tools/test/index" '()))]
             [rss (resident-bytes (client-pid c))])
        (printf "index of ~a folders: ~a files in ~,1f s, complete ~a\n" (length folders) (vector-length (field state 'files))
          (seconds-since start) (field state 'complete))
        (printf "server resident size with the index: ~,1f MB (bound 300 MB)~a\n" (/ rss 1048576.0)
          (if (<= rss resident-bound) "" " FAIL"))
        (unless (eq? #t (field state 'complete)) (set! failures (+ failures 1)))
        (unless (<= rss resident-bound) (set! failures (+ failures 1))))
      (stop-server! c)))

(exit (if (= failures 0) 0 1))
