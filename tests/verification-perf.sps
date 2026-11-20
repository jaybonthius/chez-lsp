(import (chezscheme) (lsp-client) (hazards) (lsp worker) (analysis config) (analysis threads)
        (analysis path) (analysis text) (lsp analysis) (analysis document) (analysis project))

(define failures 0)

(define (gate! name measured bound unit)
  (printf "~a: ~,1f ~a (bound ~a ~a)~a\n" name measured unit bound unit (if (<= measured bound) "" " FAIL"))
  (unless (<= measured bound) (set! failures (+ failures 1))))

(define (peak-mebibytes pid)
  (let* ([status (call-with-input-file (format "/proc/~a/status" pid) get-string-all)]
         [at (let loop ([i 0]) (cond [(> (+ i 6) (string-length status)) (errorf 'peak-mebibytes "no VmHWM for ~a" pid)]
                                     [(string=? (substring status i (+ i 6)) "VmHWM:") (+ i 6)]
                                     [else (loop (+ i 1))]))]
         [digits (let loop ([i at] [acc '()])
                   (let ([c (string-ref status i)])
                     (cond
                       [(char-numeric? c) (loop (+ i 1) (cons c acc))]
                       [(null? acc) (loop (+ i 1) acc)]
                       [else (list->string (reverse acc))])))])
    (/ (string->number digits) 1024.0)))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

;; Nanopass's test compiler, the largest file of nanopass, from the copy of
;; nanopass the patched expander is built with.
(define nanopass (string-append (current-directory) "/lib/ChezScheme/nanopass"))

(define project
  (let ([p (make-project "verification-perf" (list (cons ".chez-tools" "(root)\n")))])
    (system (format "cp -r '~a/nanopass.ss' '~a/nanopass' '~a/tests' '~a/'" nanopass nanopass nanopass (project-root p)))
    p))

(define file (project-file project "tests/compiler.ss"))

(define program (string-append (current-directory) "/build/bin/chez-lsp-worker.so"))

(define (verify-one-side)
  (let* ([events (make-mailbox)]
         [config (find-project-config file (project-root project))]
         [layout (compute-project-layout config #f)]
         [w (start-worker program config layout #f events (lambda (line) (void)))]
         [t (make-text (call-with-input-file file get-string-all))]
         [c (read-document config file t)]
         [request (cons (cons 'rename 'null)
                        (analysis-request-payload (make-analysis-request file t c (file-kind-of config file c '())
                                                                         (file-kind-guessed? config file c '()) layout)))])
    (define (next-event)
      (let ([e (mailbox-take! events (deadline-after 120))])
        (when (mailbox-timeout? e) (errorf 'verify-one-side "no event within 120 s"))
        e))
    (let loop ([start #f] [characters 0])
      (let* ([e (next-event)] [o (worker-handle-event! e)])
        (when (eq? (worker-event-kind e) (event-kind canonical)) (worker-consumed! w))
        (let ([characters (if (eq? (worker-event-kind e) (event-kind canonical))
                              (+ characters (string-length (worker-event-field e 'text "")))
                              characters)])
          (cond
            [(and o (eq? (worker-outcome-kind o) (outcome-kind ready)))
             (worker-verify! w request)
             (loop (current-time 'time-monotonic) characters)]
            [(and o (eq? (worker-outcome-kind o) (outcome-kind finished)))
             (let ([seconds (seconds-since start)] [peak (peak-mebibytes (worker-pid w))]
                   [status (cdr (assq 'status (worker-outcome-result o)))])
               (worker-kill! w)
               (unless (equal? status "complete") (errorf 'verify-one-side "the verification ~a" status))
               (printf "canonical text of ~a: ~a characters\n" (path-last file) characters)
               (values seconds peak))]
            [o (errorf 'verify-one-side "~a: ~a" (worker-outcome-kind o) (worker-outcome-reason o))]
            [else (loop start characters)]))))))

(let-values ([(seconds peak) (verify-one-side)])
  (gate! "verify analysis of nanopass tests/compiler.ss, one side" seconds 8 "s")
  (gate! "verify analysis of nanopass tests/compiler.ss, one side's peak resident size" peak 600 "MiB"))

(define (offset->position text offset)
  (let loop ([i 0] [line 0] [column 0])
    (if (= i offset)
        (list (cons 'line line) (cons 'character column))
        (if (char=? (string-ref text i) #\newline) (loop (+ i 1) (+ line 1) 0) (loop (+ i 1) line (+ column 1))))))

(define (text-index text part)
  (let loop ([i 0]) (if (string=? (substring text i (+ i (string-length part))) part) i (loop (+ i 1)))))

;; Both sides stream the whole program through the server, which keeps only
;; the pieces it has not compared yet.
(let* ([c (start-server)] [uri (path->uri file)] [text (call-with-input-file file get-string-all)])
  (dynamic-wind
    void
    (lambda ()
      (initialize! c '() (list (path->uri (project-root project))))
      (open-document! c uri 1 text)
      (let ([id (send-request c "chez-tools/sync" '())])
        (await-message c (lambda (m) (and (pair? m) (equal? (field m 'id) id))) 600))
      (let* ([start (current-time 'time-monotonic)]
             [id (send-request c "textDocument/rename"
                   (list (cons 'textDocument (list (cons 'uri uri)))
                         (cons 'position (offset->position text (+ (text-index text "(lambda (x) (Expr x env)) body1") 9)))
                         (cons 'newName "x_renamed")))]
             [r (await-message c (lambda (m) (and (pair? m) (equal? (field m 'id) id) (or (assq 'result m) (assq 'error m)))) 600)])
        (unless (field r 'result) (errorf 'rename "the rename was not answered with edits: ~s" r))
        (printf "rename of a local of nanopass tests/compiler.ss, verified: ~,1f s\n" (seconds-since start))
        (gate! "server peak resident size after verifying a rename in nanopass tests/compiler.ss"
          (peak-mebibytes (client-pid c)) 300 "MiB")))
    (lambda () (stop-server! c))))

(remove-project! project)

(exit (if (= failures 0) 0 1))
