(import (chezscheme) (lsp-client) (hazards) (analysis path) (analysis threads) (analysis config) (analysis project)
        (lsp index) (lsp indexing))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

;; The corpora are the lint corpora's directories, read from
;; CZ_LINT_CORPORA (entries DIR[=LIB,...][|GLOB,...]); each is a
;; workspace folder of one server, which indexes all of them.
(define (split s c)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
      [else (loop (fx+ i 1) start parts)])))

(define folders
  (let ([value (getenv "CZ_LINT_CORPORA")])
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

(define failures 0)

(define (gate! name measured bound)
  (printf "~a: ~,1f ms (bound ~a ms)~a\n" name measured bound (if (<= measured bound) "" " FAIL"))
  (unless (<= measured bound) (set! failures (+ failures 1))))

(define (milliseconds-since start) (* 1000 (seconds-since start)))

;; The server's own time, its workers' left out: fields 14 and 15 of
;; /proc/PID/stat, after the parenthesised name, in clock ticks of 10 ms.
(define (server-cpu-milliseconds pid)
  (let* ([stat (call-with-input-file (format "/proc/~a/stat" pid) get-string-all)]
         [after-name (let loop ([i (- (string-length stat) 1)]) (if (char=? (string-ref stat i) #\)) (+ i 2) (loop (- i 1))))]
         [fields (split (substring stat after-name (string-length stat)) #\space)])
    (* 10 (+ (string->number (list-ref fields 11)) (string->number (list-ref fields 12))))))

(define (tiny-library name) (format "(library ~a (export) (import (chezscheme)))\n" name))

;; Indexing a file must cost the server time independent of the number of
;; files already indexed or queued.
(let* ([files 2000]
       [p (make-project "index-perf-cpu"
            (cons (cons ".cz" "(root)\n")
                  (map (lambda (i) (cons (format "lib/d~a/m~a.sls" (quotient i 20) i) (tiny-library (format "(d~a m~a)" (quotient i 20) i))))
                       (iota files))))]
       [c (start-server)])
  (initialize! c '() (list (path->uri (project-root p))))
  (let ([id (send-request c "czlsp/sync" '())])
    (await-message c (lambda (m) (and (pair? m) (equal? (field m 'id) id) (assq 'result m))) 3600))
  (gate! (format "server time per file indexed, ~a files" files)
    (/ (server-cpu-milliseconds (client-pid c)) files) 3)
  (stop-server! c)
  (remove-project! p))

;; A changed file is read again with its project's layout brought up to
;; date, not one computed from nothing, which for these 3000 libraries
;; takes about half a second. The layout reads them and the index does not:
;; .sch is a library extension and no source extension.
(let* ([p (make-project "index-perf-change"
            (cons* (cons ".cz" "(root)\n")
                   (cons "lib/a.sls" "(library (lib a) (export before) (import (chezscheme)) (define before 1))\n")
                   (map (lambda (i)
                          (cons (format "bulk/p~a/m~a.sch" (quotient i 30) i)
                                (format "(library (p~a m~a)\n  (export f)\n  (import (chezscheme))\n~a  (define (f x) x))\n"
                                  (quotient i 30) i (apply string-append (make-list 400 "  ;; a line of the body, as a comment\n")))))
                        (iota 3000))))]
       [c (start-server)]
       [uri (path->uri (project-file p "lib/a.sls"))])
  (initialize! c '((workspace (didChangeWatchedFiles (dynamicRegistration . #t)))) (list (path->uri (project-root p))))
  (respond-to! c (field (await-message c (lambda (m) (and (pair? m) (equal? (field m 'method) "client/registerCapability")))) 'id)
    'null)
  (sync c)
  (let ([times
         (map (lambda (i)
                (let ([name (format "after~a" i)])
                  (write-project-file! p "lib/a.sls"
                    (format "(library (lib a) (export ~a) (import (chezscheme)) (define ~a 1))\n" name name))
                  (let ([start (current-time 'time-monotonic)])
                    (notify c "workspace/didChangeWatchedFiles"
                      (list (cons 'changes (vector (list (cons 'uri uri) (cons 'type 2))))))
                    (let loop ()
                      (sync c)
                      (unless (pair? (vector->list (response-result (request c "workspace/symbol" (list (cons 'query name))))))
                        (loop)))
                    (milliseconds-since start))))
              (iota 7))])
    (gate! "a changed file indexed again, in a project whose layout reads 3000 libraries (median of 7)"
      (list-ref (list-sort < times) 3) 400))
  (stop-server! c)
  (remove-project! p))

;; The files that read a saved library are indexed again together, and
;; each is checked against its project's layout, whose stamps take tens of
;; milliseconds to check in a large workspace.
(let* ([p (make-project "index-perf-readers"
            (cons* (cons ".cz" "(root)\n")
                   (append
                     (map (lambda (i) (cons (format "lib/r~a.sls" i) (tiny-library (format "(lib r~a)" i)))) (iota 300))
                     (map (lambda (i)
                            (cons (format "bulk/p~a/m~a.sch" (quotient i 30) i) (tiny-library (format "(p~a m~a)" (quotient i 30) i))))
                          (iota 3000)))))]
       [root (project-root p)]
       [layout (compute-project-layout (find-project-config (project-file p "x.ss") root) #f)]
       [paths (map (lambda (i) (project-file p (format "lib/r~a.sls" i))) (iota 300))]
       [start (current-time 'time-monotonic)]
       [changes (index-paths (list root) (list root) (index-view (make-index)) (make-layout-cache (list layout) no-other-directories) paths)])
  (unless (= 300 (length (index-changes-changed changes)))
    (errorf 'index-paths "~a of 300 files to index" (length (index-changes-changed changes))))
  (gate! "300 files that read a saved library, checked for indexing in a project of 3300 files"
    (milliseconds-since start) 200)
  (remove-project! p))

(if (null? folders)
    (printf "index perf: skipped, CZ_LINT_CORPORA is not set\n")
    (let ([c (start-server)] [start (current-time 'time-monotonic)])
      (initialize! c '() (map path->uri folders))
      (let ([id (send-request c "czlsp/sync" '())])
        (await-message c (lambda (m) (and (pair? m) (equal? (field m 'id) id) (assq 'result m))) 7200))
      (let* ([state (response-result (request c "czlsp/test/index" '()))]
             [rss (resident-bytes (client-pid c))])
        (printf "index of ~a folders: ~a files in ~,1f s, complete ~a\n" (length folders) (vector-length (field state 'files))
          (seconds-since start) (field state 'complete))
        (printf "server resident size with the index: ~,1f MB (bound 300 MB)~a\n" (/ rss 1048576.0)
          (if (<= rss resident-bound) "" " FAIL"))
        (unless (eq? #t (field state 'complete)) (set! failures (+ failures 1)))
        (unless (<= rss resident-bound) (set! failures (+ failures 1))))
      (stop-server! c)))

(exit (if (= failures 0) 0 1))
