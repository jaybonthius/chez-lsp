(import (chezscheme) (check) (hazards) (lsp worker) (analysis config) (analysis threads)
        (analysis text) (lsp analysis) (analysis document) (analysis project))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

(define program (string-append (current-directory) "/build/bin/chez-lsp-worker.so"))

(define (next-event events seconds)
  (let ([e (mailbox-take! events (deadline-after seconds))])
    (if (mailbox-timeout? e) #f e)))

(define (start p . arguments)
  (let* ([events (make-mailbox)]
         [config (find-project-config (project-file p "x") (project-root p))]
         [w (start-worker program config (compute-project-layout config #f) #f events (lambda (line) (void)) arguments)])
    (let loop ([hello #f])
      (let* ([e (or (next-event events 20) (errorf 'start "no event within 20 s"))]
             [hello (if (eq? (worker-event-kind e) (event-kind hello)) (worker-event-payload e) hello)]
             [o (worker-handle-event! e)])
        (if (and o (eq? (worker-outcome-kind o) (outcome-kind ready)))
            (values w events config hello)
            (loop hello))))))

(define (stop! w) (worker-kill! w))

(define (request-for w config p name)
  (let* ([path (project-file p name)] [t (make-text (call-with-input-file path get-string-all))]
         [c (read-document config path t)])
    (cons (cons 'rename 'null)
          (analysis-request-payload
            (make-analysis-request path t c (file-kind-of config path c '()) (file-kind-guessed? config path c '())
              (worker-layout w))))))

(define (verify w events request)
  (worker-verify! w request)
  (let ([out (open-output-string)])
    (let loop ()
      (let* ([e (or (next-event events 120) (errorf 'verify "no event within 120 s"))] [o (worker-handle-event! e)])
        (when (eq? (worker-event-kind e) (event-kind canonical))
          (put-string out (worker-event-field e 'text ""))
          (worker-consumed! w))
        (if (and o (eq? (worker-outcome-kind o) (outcome-kind finished)))
            (values (get-output-string out) (worker-outcome-result o))
            (loop))))))

(define (verified-text p name)
  (let-values ([(w events config hello) (start p)])
    (let-values ([(text result) (verify w events (request-for w config p name))])
      (stop! w)
      text)))

(define (contains? needle haystack)
  (let ([n (string-length needle)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length haystack))
           (or (string=? needle (substring haystack i (+ i n))) (loop (+ i 1)))))))

(define project
  (list (cons ".chez-tools" "(root)\n(file-kind \"**/*.ss\" script)\n")
        (cons "lib/a.sls" "(library (lib a) (export f m) (import (chezscheme))\n  (define (f x) (list 'a x))\n  (define-syntax m (lambda (s) #`(quote #,car))))\n")
        (cons "lib/b.sls" "(library (lib b) (export g) (import (chezscheme) (lib a))\n  (define cell (vector 'b))\n  (define (g y) (list (f y) cell #'g)))\n")
        (cons "prog.sps" "(import (chezscheme) (lib b))\n(define (h z) (g z))\n(display (h 1))\n")
        (cons "script.ss" "(import (chezscheme) (lib a))\n(define v (f 2))\n(define w (m))\n(display v)\n")
        (cons "closures.ss"
              "(define-syntax sourced (lambda (s) (let ([n 7]) #`(quote #,(lambda () n)))))\n(define-syntax sourceless (lambda (s) #`(quote #,(eval '(lambda () 8)))))\n(display (list ((sourced)) ((sourceless))))\n")))

(test "a worker's self-test checks the walk's record types and the code layout, and a doctored one makes verification unavailable"
  (let ([p (make-project "verify-self-test" project)])
    (let-values ([(w events config hello) (start p)])
      (check-equal? "ok" (cdr (assq 'verification hello)))
      (stop! w))
    (let-values ([(w events config hello) (start p "--test-doctored-code-layout")])
      (let ([v (cdr (assq 'verification hello))])
        (check (and (pair? v) (contains? "code object" (cdr (assq 'failed v))))))
      (check-equal? "ok" (cdr (assq 'adapter hello)))
      (let-values ([(text result) (verify w events (request-for w config p "prog.sps"))])
        (check-equal? "failed" (cdr (assq 'status result)))
        (check (contains? "verification is unavailable" (cdr (assq 'failure result))))
        (check-equal? "" text))
      (stop! w))
    (let-values ([(w events config hello) (start p "--test-doctored-wrap-shapes")])
      (let ([v (cdr (assq 'verification hello))])
        (check (and (pair? v) (contains? "interface has the fields" (cdr (assq 'failed v))))))
      (check-equal? "ok" (cdr (assq 'adapter hello)))
      (stop! w))
    (remove-project! p)))

(test "a quoted system procedure is written by its name, another procedure with its code, and syntax in run-time code is counted"
  (let ([p (make-project "verify-values" project)])
    (let-values ([(w events config hello) (start p)])
      (let-values ([(text result) (verify w events (request-for w config p "script.ss"))])
        (check (contains? "(prim car)" text))
        (check-equal? 0 (cdr (assq 'phase0Syntax result))))
      (let-values ([(text result) (verify w events (request-for w config p "closures.ss"))])
        (check (contains? (string-append ") " (string #\x1) "src" (string #\x1F) (project-file p "closures.ss")) text))
        (check (contains? "(proc (code (lname #f) #f " text))
        (check (contains? "(relocs" text)))
      (let-values ([(text result) (verify w events (request-for w config p "lib/b.sls"))])
        (check (> (cdr (assq 'phase0Syntax result)) 0)))
      (stop! w))
    (remove-project! p)))

;; Their renames are refused and accepted by verification only if the
;; quoted procedures reach the walk.
(test "the rename probes of quoted procedures are written by their code and relocations"
  (let* ([names '("name-closure.ss" "same-closure.ss")]
         [p (make-project "verify-quoted-proc"
              (cons (cons ".chez-tools" "(root)\n(file-kind \"**/*.ss\" script)\n")
                    (map (lambda (name)
                           (cons name (call-with-input-file (string-append "tests/fixtures/rename/quoted-proc/" name) get-string-all)))
                         names)))])
    (for-each
      (lambda (name)
        (let ([text (verified-text p name)])
          (check (contains? "(proc (code (lname " text))
          (check (contains? " #vu8(" text))
          (check (contains? "(relocs" text))))
      names)
    (remove-project! p)))

(test "a program quoting an eq? hashtable gives one canonical text in six fresh workers"
  (let ([p (make-project "verify-hashtable"
             (list (cons ".chez-tools" "(root)\n")
                   (cons "main.sps"
                         "(import (chezscheme))\n(define-syntax table (lambda (s) (let ([h (make-eq-hashtable)]) (hashtable-set! h 'one 1) (hashtable-set! h 'two 2) (hashtable-set! h 'three 3) #`(quote #,h))))\n(display (hashtable-keys (table)))\n")))])
    (let ([texts (map (lambda (i) (verified-text p "main.sps")) (iota 6))])
      (check (for-all (lambda (t) (string=? t (car texts))) texts))
      (check (contains? "a hashtable whose order follows addresses" (car texts))))
    (remove-project! p)))

;; The server's memory for a comparison is bounded by the chunks a worker
;; may send before the server has consumed them.
(test "a verification worker sends two chunks of its text and waits until one is consumed"
  (let ([p (make-project "verify-window"
             (list (cons ".chez-tools" "(root)\n")
                   (cons "main.sps"
                         (format "(import (chezscheme))\n(define big '~s)\n(display (vector-length big))\n"
                           (list->vector (iota 20000))))))])
    (let-values ([(w events config hello) (start p)])
      (worker-verify! w (request-for w config p "main.sps"))
      (let ([chunks (lambda (seconds)
                      (let loop ([n 0])
                        (let ([e (next-event events seconds)])
                          (cond
                            [(not e) n]
                            [(eq? (worker-event-kind e) (event-kind canonical)) (worker-handle-event! e) (loop (+ n 1))]
                            [else (worker-handle-event! e) (loop n)]))))])
        (check-equal? 2 (chunks 3))
        (worker-consumed! w)
        (check-equal? 1 (chunks 2))
        (worker-consumed! w)
        (worker-consumed! w)
        (check-equal? 2 (chunks 2)))
      (stop! w))
    (remove-project! p)))

(test-exit)
