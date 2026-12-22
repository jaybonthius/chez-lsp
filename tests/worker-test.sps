(import (chezscheme) (check) (hazards) (lsp worker) (analysis config) (analysis threads)
        (analysis text) (analysis reader) (lsp analysis) (analysis document) (analysis posix) (analysis project)
        (lsp facts) (lsp absent-paths))

(include "worker/bridge.ss")

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

(define program (string-append (current-directory) "/build/bin/czlsp-worker.so"))

(define (next-event events)
  (let ([e (mailbox-take! events (deadline-after 20))])
    (when (mailbox-timeout? e) (errorf 'next-event "no event within 20 s"))
    e))

(define (next-outcome events)
  (let loop ()
    (or (worker-handle-event! (next-event events)) (loop))))

(define (start p)
  (let* ([events (make-mailbox)]
         [config (find-project-config (project-file p "x") (project-root p))]
         [w (start-worker program config (compute-project-layout config #f) #f events (lambda (line) (void)))])
    (let loop ([hello #f])
      (let* ([e (next-event events)]
             [hello (if (eq? (worker-event-kind e) (event-kind hello)) (worker-event-payload e) hello)]
             [o (worker-handle-event! e)])
        (if (and o (eq? (worker-outcome-kind o) (outcome-kind ready)))
            (values w events config hello)
            (loop hello))))))

(define (start-logging p log)
  (let* ([events (make-mailbox)]
         [config (find-project-config (project-file p "x") (project-root p))]
         [w (start-worker program config (compute-project-layout config #f) #f events log)])
    (let loop ()
      (let ([o (worker-handle-event! (next-event events))])
        (if (and o (eq? (worker-outcome-kind o) (outcome-kind ready)))
            (values w events config)
            (loop))))))

(define (stop! w events)
  (worker-recycle! w)
  (let loop ()
    (unless (eq? (worker-state w) 'dead)
      (worker-handle-event! (next-event events))
      (loop))))

(define (file-text p name)
  (make-text (decode-source-bytes (call-with-port (open-file-input-port (project-file p name)) get-bytevector-all))))

(define (analyse-outcome w events config p name file-changes)
  (let* ([path (project-file p name)] [t (file-text p name)] [c (read-document config path t)]
         [kind (file-kind-of config path c '())]
         [request (make-analysis-request path t c kind (file-kind-guessed? config path c '()) (worker-layout w))])
    (worker-analyze! w (analysis-request-payload request) file-changes)
    (values (next-outcome events) request)))

(define (analyse w events config p name)
  (let-values ([(o request) (analyse-outcome w events config p name 0)])
    (unless (eq? (worker-outcome-kind o) (outcome-kind finished))
      (errorf 'analyse "~a: ~a" (worker-outcome-kind o) (worker-outcome-reason o)))
    (let ([result (worker-outcome-result o)])
      (values result (analysis-from-result result request (macro-navigation stock))))))

(define (conditions result) (cdr (assq 'conditions result)))

(define (contains? needle haystack)
  (let ([n (string-length needle)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) (string-length haystack))
           (or (string=? needle (substring haystack i (fx+ i n))) (loop (fx+ i 1)))))))

(define bom (string #\xFEFF))

(define decoding-project
  (list (cons ".cz" "(root)\n")
        (cons "bom.sls" (string-append bom "(library (bom) (export b) (import (chezscheme)) (define (b) \"\x3BB;\"))\n"))
        (cons "crlf.sls" "(library (crlf)\r\n  (export c)\r\n  (import (chezscheme))\r\n  (define (c) 2))\r\n")
        (cons "importer.sls" "(library (importer) (export f) (import (chezscheme) (bom) (crlf) (bad)) (define (f) (list (b) (c) (bad))))\n")))

(test "the worker says hello with its version and the warning table's self-test"
  (let ([p (make-project "worker-hello" decoding-project)])
    (let-values ([(w events config hello) (start p)])
      (check-equal? "10.4.1" (cdr (assq 'chezVersion hello)))
      (check-equal? "ok" (cdr (assq 'warningTable hello)))
      (check-equal? (worker-pid w) (cdr (assq 'pid hello)))
      (stop! w events)
      (check-equal? 0 (exit-status-code (worker-exit-status w))))
    (remove-project! p)))

(test "the worker's file hashes equal the server's for a byte-order mark, CRLF endings and an invalid byte"
  (let ([p (make-project "worker-decoding" decoding-project)])
    (call-with-port (open-file-output-port (project-file p "bad.sls") (file-options no-fail))
      (lambda (out)
        (put-bytevector out (string->utf8 "(library (bad) (export bad) (import (chezscheme)) (define (bad) \""))
        (put-u8 out #xFF)
        (put-bytevector out (string->utf8 "\"))\n"))))
    (let-values ([(w events config hello) (start p)])
      (let-values ([(result analysis) (analyse w events config p "importer.sls")])
        (check-equal? '#() (conditions result))
        (for-each
          (lambda (name)
            (let ([f (find (lambda (f) (string=? (source-file-path f) (project-file p name))) (analysis-files analysis))])
              (check f)
              (when f (check-equal? (text-hash (file-text p name)) (source-file-hash f)))))
          '("bom.sls" "crlf.sls" "bad.sls")))
      (stop! w events))
    (remove-project! p)))

(define warm-project
  (list (cons ".cz" "(root)\n")
        (cons "lib/a.sls" "(library (lib a) (export f) (import (chezscheme)) (define (f x) x))\n")
        (cons "lib/b.sls" "(library (lib b) (export g) (import (chezscheme) (lib a)) (define (g) (f 1 2)))\n")
        (cons "one.sls" "(library (one) (export h) (import (chezscheme) (lib a)) (define (h) (f) (car 1 2)))\n")
        (cons "two.sps" "(import (chezscheme) (lib b))\n(define (k) (g 1))\n(k)\n(format \"~a ~a\" 1)\n")
        (cons "three.ss" "(define (s) (undefined-in-script 1))\n(car)\n")))

(define (results-in w events config p names)
  (let loop ([names names] [acc '()])
    (if (null? names)
        (reverse acc)
        (let-values ([(result analysis) (analyse w events config p (car names))])
          (loop (cdr names) (cons (conditions result) acc))))))

(test "an analysis in a warm worker equals one in a fresh worker"
  (let ([p (make-project "worker-warm" warm-project)] [names '("one.sls" "two.sps" "three.ss")])
    (let-values ([(w events config hello) (start p)])
      (let ([warm (results-in w events config p (append names names))])
        (stop! w events)
        (for-each
          (lambda (name warm-result)
            (let-values ([(w events config hello) (start p)])
              (check-equal? (list name (car (results-in w events config p (list name)))) (list name warm-result))
              (stop! w events)))
          names (list-tail warm (length names)))))
    (remove-project! p)))

(define slow-dependency
  "(library (lib slow) (export s) (import (chezscheme)) (define-syntax m (lambda (x) (sleep (make-time 'time-duration 500000000 0)) #'1)) (define (s) (m)))\n")

(test "a file that changes between Chez's read and the worker's asks for a retry, and fails the retry"
  (let ([p (make-project "worker-changed"
             (list (cons ".cz" "(root)\n")
                   (cons "lib/slow.sls" slow-dependency)
                   (cons "main.sls" "(library (main) (export) (import (chezscheme) (lib slow)))\n")))])
    (for-each
      (lambda (file-changes expected)
        (write-project-file! p "lib/slow.sls" slow-dependency)
        (let-values ([(w events config hello) (start p)])
          (fork-thread
            (lambda ()
              (sleep (make-time 'time-duration 200000000 0))
              (write-project-file! p "lib/slow.sls" "(library (lib slow) (export s) (import (chezscheme)) (define (s) 1))\n")))
          (let-values ([(o request) (analyse-outcome w events config p "main.sls" file-changes)])
            (check-equal? expected (list (worker-outcome-kind o) (worker-outcome-reason o) (worker-outcome-crash? o))))
          (stop! w events)))
      '(0 1)
      '((retry #f #f) (failed "a file changed while it was being analysed" #f)))
    (remove-project! p)))

(define (flooding-library name)
  (format "(library (~a) (export) (import (chezscheme))\n  (define-syntax m\n    (lambda (x)\n      (load-shared-object \"libc.so.6\")\n      (let ([w (foreign-procedure \"write\" (int u8* size_t) ssize_t)] [line (string->utf8 (string-append \"x\" (make-string 20 #\\x3BB) \"\\n\"))])\n        (do ([i 0 (+ i 1)]) ((= i 20000) #'1) (w 2 line (bytevector-length line))))))\n  (define v (m)))\n" name))

(test "standard error is logged whole, character by character, up to its limit in each analysis"
  (let ([p (make-project "worker-errors"
             (list (cons ".cz" "(root)\n") (cons "a.sls" (flooding-library "a")) (cons "b.sls" (flooding-library "b"))))]
        [lines '()] [m (make-mutex)])
    (define (logged) (with-mutex m lines))
    (define (discards) (length (filter (lambda (l) (contains? "further standard error output of this analysis is discarded" l)) (logged))))
    (let-values ([(w events config) (start-logging p (lambda (line) (with-mutex m (set! lines (cons line lines)))))])
      (analyse w events config p "a.sls")
      (check (wait-until 5 (lambda () (= 1 (discards)))))
      (analyse w events config p "b.sls")
      (check (wait-until 5 (lambda () (= 2 (discards)))))
      (check-equal? '() (filter (lambda (l) (memv #\xFFFD (string->list l))) (logged)))
      (stop! w events))
    (remove-project! p)))

(define (position-of s needle)
  (let ([n (string-length needle)])
    (let loop ([i 0])
      (if (string=? needle (substring s i (fx+ i n))) i (loop (fx+ i 1))))))

(test "output printed during an analysis is cut at 64 KiB of UTF-8"
  (let ([p (make-project "worker-output"
             (list (cons ".cz" "(root)\n")
                   (cons "a.sls" "(library (a) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (display (make-string 40000 #\\x3BB)) (newline) #'1))\n  (define v (m)))\n")))]
        [lines '()] [m (make-mutex)])
    (let-values ([(w events config) (start-logging p (lambda (line) (with-mutex m (set! lines (cons line lines)))))])
      (analyse w events config p "a.sls")
      (let ([output (find (lambda (l) (contains? " output: " l)) (with-mutex m lines))])
        (check output)
        (when output
          (let ([text (substring output (+ (position-of output " output: ") 9) (string-length output))])
            (check (<= (bytevector-length (string->utf8 text)) 65536))
            (check (> (string-length text) 30000)))))
      (stop! w events))
    (remove-project! p)))

(define (open-descriptors) (length (directory-list "/proc/self/fd")))

(test "a worker that cannot be started leaves no descriptor open"
  (let* ([p (make-project "worker-unstartable" (list (cons ".cz" "(root)\n")))]
         [config (find-project-config (project-file p "x") (project-root p))]
         [layout (compute-project-layout config #f)])
    (remove-project! p)
    (let ([before (open-descriptors)])
      (check-raises posix-error? (start-worker program config layout #f (make-mailbox) (lambda (line) (void))))
      (check-equal? before (open-descriptors)))))

;; Only loading a patched expander can be slow before a worker reports its
;; expander; a stock worker has the whole start-up time for its hello.
(test "a stock worker's first deadline is the hello's"
  (let* ([p (make-project "worker-stock-deadline" (list (cons ".cz" "(root)\n")))]
         [config (find-project-config (project-file p "x") (project-root p))]
         [events (make-mailbox)]
         [w (start-worker program config (compute-project-layout config #f) #f events (lambda (line) (void)))]
         [left (time-difference (worker-deadline w) (current-time 'time-monotonic))])
    (check (> (time-second left) 8))
    (worker-kill! w)
    (let loop ()
      (unless (eq? (worker-state w) 'dead)
        (worker-handle-event! (next-event events))
        (loop)))
    (remove-project! p)))

;; The reader posts hello before closed, but the waiter's exited can come
;; before both.
(test "a failed preload whose exit is handled before its hello stays dead, with one failure"
  (let* ([p (make-project "worker-preload-order"
              (list (cons ".cz" "(root) (preload \"p.ss\")\n") (cons "p.ss" "(car '())\n")))]
         [config (find-project-config (project-file p "x") (project-root p))]
         [events (make-mailbox)]
         [w (start-worker program config (compute-project-layout config #f) #f events (lambda (line) (void)))]
         [es (let loop ([acc '()])
               (if (for-all (lambda (k) (exists (lambda (e) (eq? (worker-event-kind e) k)) acc)) '(hello closed exited))
                   acc
                   (loop (cons (next-event events) acc))))]
         [outcomes (filter values
                     (map (lambda (k) (worker-handle-event! (find (lambda (e) (eq? (worker-event-kind e) k)) es)))
                          '(exited hello closed)))])
    (check-equal? 'dead (worker-state w))
    (check-equal? #f (worker-deadline w))
    (check-equal? '((failed #t)) (map (lambda (o) (list (worker-outcome-kind o) (worker-outcome-crash? o))) outcomes))
    (remove-project! p)))

(test "the bridge reads each form as one pass of Chez's reader over the whole file does"
  (for-each
    (lambda (file)
      (let* ([text (call-with-input-file file get-string-all)]
             [c (read-cst (make-text text) (make-reader-mode (syntax-mode chezscheme) (fold-mode no-fold)))]
             [sfd (text-source-file-descriptor file text)]
             [whole (let ([ip (open-string-input-port text)])
                      (let loop ([pos 0] [acc '()])
                        (let-values ([(x end) (get-datum/annotations ip sfd pos)])
                          (if (eof-object? x) (reverse acc) (loop end (cons x acc))))))]
             [bridged (map (lambda (f)
                             (let ([x (top-level-form-node f)] [mode (top-level-form-mode f)])
                               (read-form text sfd
                                 (make-form-span (if (node? x) (node-start x) (token-start x))
                                   (if (node? x) (node-end x) (token-end x))
                                   (eq? (reader-mode-syntax mode) 'r6rs) (eq? (reader-mode-fold mode) 'fold)))))
                           (vector->list (cst-top-level-forms c)))])
        (define (spans x)
          (cond
            [(annotation? x)
             (cons (list (source-object-bfp (annotation-source x)) (source-object-efp (annotation-source x)))
                   (spans (annotation-expression x)))]
            [(pair? x) (append (spans (car x)) (spans (cdr x)))]
            [(vector? x) (apply append (map spans (vector->list x)))]
            [else '()]))
        (check-equal? (list file (map annotation-stripped whole)) (list file (map annotation-stripped bridged)))
        (check-equal? (list file (apply append (map spans whole))) (list file (apply append (map spans bridged))))))
    (list (string-append (getenv "ANALYSIS_DIR") "/src/analysis/config.sls") "src/worker/run.ss" "tests/fixtures/diagnostics/err.sls" "build.ss")))

(test "an included file is reported with the text the run read from disk, though the server gave an overlay for it"
  (let ([p (make-project "worker-include-overlay"
             (list (cons ".cz" "(root)\n")
                   (cons "frag.ss" "(define (g) 1)\n")
                   (cons "main.sps" "(import (chezscheme))\n(include \"frag.ss\")\n(display (g))\n")))])
    (let-values ([(w events config hello) (start p)])
      (let* ([path (project-file p "main.sps")] [t (file-text p "main.sps")] [c (read-document config path t)]
             [request (make-analysis-request path t c (file-kind-of config path c '()) (file-kind-guessed? config path c '())
                        (worker-layout w)
                        (list (cons (project-file p "frag.ss") (make-text "(define (g) 2)\n"))))])
        (worker-analyze! w (analysis-request-payload request) 0)
        (let* ([o (next-outcome events)]
               [analysis (analysis-from-result (worker-outcome-result o) request (macro-navigation stock))]
               [f (find (lambda (f) (string=? (source-file-path f) (project-file p "frag.ss"))) (analysis-files analysis))])
          (check f)
          (when f (check-equal? (text-hash (file-text p "frag.ss")) (source-file-hash f)))))
      (stop! w events))
    (remove-project! p)))

(test "a message is whole whatever the name of the procedure that raised it"
  (let ([p (make-project "worker-who"
             (list (cons ".cz" "(root)\n")
                   (cons "a.sls"
                         "(library (a) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (syntax-violation 'shapes:area \"no: such shape\" x)))\n  (define v (m)))\n")
                   (cons "b.sls"
                         "(library (b) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (error #f \"no name\")))\n  (define v (m)))\n")))])
    (let-values ([(w events config hello) (start p)])
      (for-each
        (lambda (name message)
          (let-values ([(result analysis) (analyse w events config p name)])
            (check-equal? (list message)
              (map (lambda (c) (cdr (assq 'message c))) (vector->list (conditions result))))))
        '("a.sls" "b.sls") '("no: such shape (m)" "no name"))
      (stop! w events))
    (remove-project! p)))

(test "a macro that compiles a library to an object file of its own gets the file"
  (let ([p (make-project "worker-own-object"
             (list (cons ".cz" "(root)\n")
                   (cons "lib/part.sls" "(library (lib part) (export part) (import (chezscheme)) (define part 1))\n")
                   (cons "lib/other.sls" "(library (lib other) (export other) (import (chezscheme) (lib part)) (define other part))\n")
                   (cons "a.sls"
                         "(library (a) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (maybe-compile-library \"lib/other.sls\" \"other.so\") #'1))\n  (define v (m)))\n")))])
    (let-values ([(w events config hello) (start p)])
      (let-values ([(result analysis) (analyse w events config p "a.sls")])
        (check-equal? '#() (conditions result))
        (check (file-exists? (project-file p "other.so"))))
      (stop! w events))
    (remove-project! p)))

;; A library that is not found is searched for again in every analysis
;; that imports it, and the worker is checked against every place searched
;; before each analysis.
(test "a worker remembers each place a missing library was searched for once, however often it is searched"
  (let ([p (make-project "worker-absent-once"
             (list (cons ".cz" "(root)\n")
                   (cons "lib/present.sls" "(library (lib present) (export) (import (chezscheme)))\n")
                   (cons "main.sps" "(import (chezscheme) (lib absent))\n(display 1)\n")))])
    (let-values ([(w events config hello) (start p)])
      (analyse w events config p "main.sps")
      (let ([searched (absent-paths-count (worker-absent-files w))])
        (check (> searched 0))
        (analyse w events config p "main.sps")
        (analyse w events config p "main.sps")
        (check-equal? searched (absent-paths-count (worker-absent-files w))))
      (stop! w events))
    (remove-project! p)))

(test "a library compiled again in a warm worker changes the names its importers' analyses offer"
  (let ([p (make-project "worker-reinstalled-names"
             (list (cons ".cz" "(root)\n")
                   (cons "lib/a.sls" "(library (lib a) (export old-name) (import (chezscheme)) (define old-name 1))\n")
                   (cons "main.sps" "(import (chezscheme) (lib a))\n(display old-name)\n")))])
    (define (offered w events config)
      (let-values ([(result analysis) (analyse w events config p "main.sps")])
        (map environment-name-name
          (filter (lambda (e) (member (environment-name-name e) '("old-name" "new-name")))
                  (facts-environment-names (analysis-facts analysis))))))
    (let-values ([(w events config hello) (start p)])
      (analyse w events config p "lib/a.sls")
      (check-equal? '("old-name") (offered w events config))
      (write-project-file! p "lib/a.sls"
        "(library (lib a) (export old-name new-name) (import (chezscheme)) (define old-name 1) (define new-name 2))\n")
      (analyse w events config p "lib/a.sls")
      (check-equal? '("new-name" "old-name") (list-sort string<? (offered w events config)))
      (stop! w events))
    (remove-project! p)))

(test-exit)
