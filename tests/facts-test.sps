(import (chezscheme) (check) (programs) (hazards) (lsp worker) (analysis config) (analysis threads)
        (analysis text) (analysis reader) (lsp analysis) (analysis document) (analysis posix) (analysis project)
        (lsp facts))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

(define root (current-directory))
(define worker-program (string-append root "/build/bin/chez-lsp-worker.so"))
(define fixtures (string-append root "/tests/fixtures/facts"))

;; The expected renderings are stored beside the fixtures; with this
;; variable set the test writes them instead, for review.
(define regenerate? (let ([v (getenv "CHEZ_TOOLS_REGENERATE")]) (and v (not (string=? v "")))))

(define expander
  (let* ([cache (string-append (getenv "XDG_CACHE_HOME") "/chez-tools/expander")]
         [run (run-program (string-append root "/build/bin/chez-lsp-build-expander.so")
                (list (string-append root "/lib/ChezScheme") cache) root 120)]
         [key (utf8->string (program-output run))])
    (string-append cache "/" (substring key 0 (fx- (string-length key) 1)))))

(define (next-event events)
  (let ([e (mailbox-take! events (deadline-after 60))])
    (when (mailbox-timeout? e) (errorf 'next-event "no event within 60 s"))
    e))

(define (started w events)
  (let loop ([hello #f])
    (let* ([e (next-event events)]
           [hello (if (eq? (worker-event-kind e) (event-kind hello)) (worker-event-payload e) hello)]
           [o (worker-handle-event! e)])
      (cond
        [(not o) (loop hello)]
        [(eq? (worker-outcome-kind o) (outcome-kind ready)) hello]
        [else (errorf 'started "~a: ~a" (worker-outcome-kind o) (worker-outcome-reason o))]))))

(define (start dir expander)
  (let* ([events (make-mailbox)]
         [config (find-project-config (string-append dir "/x") dir)]
         [w (start-worker worker-program config (compute-project-layout config #f) expander events (lambda (line) (void)))])
    (started w events)
    (values w events config)))

(define (stop! w events)
  (worker-recycle! w)
  (let loop ()
    (unless (eq? (worker-state w) 'dead)
      (worker-handle-event! (next-event events))
      (loop))))

(define (next-outcome events)
  (or (worker-handle-event! (next-event events)) (next-outcome events)))

(define (file-text path)
  (make-text (decode-source-bytes (call-with-port (open-file-input-port path) get-bytevector-all))))

(define (analyse w events config path patched?)
  (let* ([t (file-text path)] [c (read-document config path t)]
         [kind (file-kind-of config path c '())]
         [request (make-analysis-request path t c kind (file-kind-guessed? config path c '()) (worker-layout w))])
    (worker-analyze! w (analysis-request-payload request) 0)
    (let ([o (next-outcome events)])
      (unless (eq? (worker-outcome-kind o) (outcome-kind finished))
        (errorf 'analyse "~a: ~a" (worker-outcome-kind o) (worker-outcome-reason o)))
      (let ([result (worker-outcome-result o)])
        (values result
          (analysis-from-result result request (if patched? (macro-navigation patched) (macro-navigation stock))))))))

(define (relative path)
  (let ([n (string-length fixtures)])
    (if (and (> (string-length path) n) (string=? (substring path 0 n) fixtures))
        (substring path (+ n 1) (string-length path))
        path)))

(define texts (make-hashtable string-hash string=?))
(define (text-of path)
  (or (hashtable-ref texts path #f)
      (let ([t (file-text path)]) (hashtable-set! texts path t) t)))

(define (where path start)
  (if start
      (let ([t (text-of path)])
        (format "~a:~a:~a" (relative path) (+ 1 (text-offset-line t start))
          (+ 1 (- start (text-line-start t (text-offset-line t start))))))
      "nowhere"))

(define (origin-text o)
  (if o (format "made by ~a" (where (origin-path o) (origin-start o))) "no origin"))

(define (key-text k)
  (format "~a ~a ~a ~a ~a/~a at ~a~a" (relative (definition-key-path k)) (or (definition-key-library k) "program")
    (definition-key-kind k) (definition-key-name k) (definition-key-ordinal k) (definition-key-name-count k)
    (if (definition-key-start k) (where (definition-key-path k) (definition-key-start k)) "nowhere")
    (if (definition-key-generated? k) " (generated)" "")))

(define (target-text t)
  (cond
    [(binder? t) (format "~a@~a" (binder-name t) (if (binder-start t) (where (binder-path t) (binder-start t)) (origin-text (binder-origin t))))]
    [(keyword-binder? t)
     (format "keyword ~a@~a" (keyword-binder-name t)
       (if (keyword-binder-start t) (where (keyword-binder-path t) (keyword-binder-start t)) (origin-text (keyword-binder-origin t))))]
    [(definition-key? t) (key-text t)]
    [(eq? t 'builtin) "builtin"]
    [(symbol? t) (format "primitive ~a" t)]
    [else (format "~s" t)]))

(define (rendering a)
  (let ([f (analysis-facts a)])
    (list-sort string<?
      (append
        (map (lambda (b)
               (format "binder ~a ~a at ~a, ~a~a" (binder-name b) (binder-role b)
                 (where (binder-path b) (binder-start b)) (origin-text (binder-origin b))
                 (if (binder-key b) (format ", key ~a" (key-text (binder-key b))) "")))
             (facts-binders f))
        (map (lambda (b)
               (format "keyword ~a ~a ~a at ~a, ~a~a" (keyword-binder-name b) (keyword-binder-role b) (keyword-binder-kind b)
                 (where (keyword-binder-path b) (keyword-binder-start b)) (origin-text (keyword-binder-origin b))
                 (if (keyword-binder-key b) (format ", key ~a" (key-text (keyword-binder-key b))) "")))
             (facts-keyword-binders f))
        (map (lambda (r) (format "reference at ~a -> ~a" (where (reference-path r) (reference-start r)) (target-text (reference-target r))))
             (filter (lambda (r) (not (eq? (reference-target r) 'builtin))) (facts-references f)))
        (map (lambda (x) (format "assignment at ~a -> ~a" (where (assignment-path x) (assignment-target-start x))
                           (target-text (assignment-target x))))
             (facts-assignments f))))))

(define (expected-file name patched?) (format "~a/~a.~a" fixtures name (if patched? "patched" "stock")))

(define (check-rendering name lines patched?)
  (let ([file (expected-file name patched?)])
    (if regenerate?
        (call-with-output-file file (lambda (out) (for-each (lambda (l) (put-string out l) (newline out)) lines)) 'replace)
        (let ([expected (call-with-input-file file
                          (lambda (in) (let loop ([acc '()]) (let ([l (get-line in)]) (if (eof-object? l) (reverse acc) (loop (cons l acc)))))))])
          (unless (equal? expected lines)
            (for-each (lambda (l) (unless (member l lines) (printf "  missing: ~a\n" l))) expected)
            (for-each (lambda (l) (unless (member l expected) (printf "  unexpected: ~a\n" l))) lines))
          (check-equal? (list name (length expected)) (list name (length lines)))
          (check (equal? expected lines))))))

(define (fixture-run dir files patched?)
  (let-values ([(w events config) (start (string-append fixtures "/" dir) (and patched? expander))])
    (for-each
      (lambda (file)
        (let-values ([(result a) (analyse w events config (string-append fixtures "/" dir "/" file) patched?)])
          (check-rendering (string-append dir "/" (path-root file))
            (cons (format "unresolved labels ~a, unknown records ~a, unpaired definitions ~a"
                    (cdr (assq 'unresolvedLabels result)) (cdr (assq 'unknownRecords result))
                    (cdr (assq 'unpairedDefinitions result)))
                  (rendering a))
            patched?)))
      files)
    (stop! w events)))

(test "the matrix fixtures give the facts of the record walk, with keyword facts in a patched worker"
  (fixture-run "matrix" '("m/a.sls" "prog.sps" "prog2.sps" "script.ss") #f)
  (fixture-run "matrix" '("m/a.sls" "prog.sps" "prog2.sps" "script.ss") #t))

(test "macro uses of every kind resolve to their definitions, and generated definitions to the macro uses that made them"
  (fixture-run "coverage" '("m/mac.sls" "prog.sps") #t)
  (fixture-run "origins" '("prog.sps" "prog-script.ss" "caught.sps" "caught-script.ss") #t))

(test "definitions of one name that macros and modules make in one library have distinct keys"
  (fixture-run "keys" '("twice.sls" "user.sps" "datum.sls" "counter.sps") #t))

(test "a warm worker gives the same facts as a fresh one"
  (let ([dir (string-append fixtures "/coverage")] [files '("m/mac.sls" "prog.sps")])
    (let-values ([(w events config) (start dir expander)])
      (let ([warm (map (lambda (f) (let-values ([(r a) (analyse w events config (string-append dir "/" f) #t)]) (rendering a)))
                       (append files files))])
        (stop! w events)
        (for-each
          (lambda (f warm-lines)
            (let-values ([(w events config) (start dir expander)])
              (let-values ([(r a) (analyse w events config (string-append dir "/" f) #t)])
                (check-equal? (list f warm-lines) (list f (rendering a))))
              (stop! w events)))
          files (list-tail warm (length files)))))))

(test "the adapter's self-test fails, naming the field, when a record shape differs"
  (let* ([events (make-mailbox)]
         [dir (string-append fixtures "/keys")]
         [config (find-project-config (string-append dir "/x") dir)]
         [w (start-worker worker-program config (compute-project-layout config #f) #f events (lambda (line) (void))
              '("--test-doctored-shapes"))]
         [hello (started w events)]
         [adapter (cdr (assq 'adapter hello))])
    (check (pair? adapter))
    (check (let ([m (cdr (assq 'failed adapter))])
             (and (string? m) (string=? m "Lsrc:ref:Expr has the fields (maybe-src x), not (maybe-src renamed-x)"))))
    (let-values ([(result a) (analyse w events config (string-append dir "/twice.sls") #f)])
      (check-equal? 'null (cdr (assq 'facts result)))
      (check-equal? 'complete (analysis-status a)))
    (stop! w events)))

(define (replace-all s old new)
  (let ([out (open-output-string)] [n (string-length old)])
    (let loop ([i 0])
      (cond
        [(fx> (fx+ i n) (string-length s)) (put-string out (substring s i (string-length s))) (get-output-string out)]
        [(string=? old (substring s i (fx+ i n))) (put-string out new) (loop (fx+ i n))]
        [else (write-char (string-ref s i) out) (loop (fx+ i 1))]))))

;; A thread a transformer forks inherits the worker's expansion hooks, and
;; what it expands is not part of the analysis.
(test "a thread a transformer forks adds nothing to the facts"
  (let ([dir (string-append fixtures "/threads")])
    (let-values ([(w events config) (start dir expander)])
      (let ([rendered (map (lambda (name)
                             (let-values ([(result a) (analyse w events config (string-append dir "/" name) #t)])
                               (cons (cdr (assq 'unresolvedLabels result)) (rendering a))))
                           '("forked.ss" "plain.ss"))])
        (check-equal? 0 (car (car rendered)))
        (check-equal? (cadr rendered)
          (map (lambda (x) (if (string? x) (replace-all x "forked.ss" "plain.ss") x)) (car rendered))))
      (stop! w events))))

(define (starts-with? prefix s)
  (and (fx<= (string-length prefix) (string-length s)) (string=? prefix (substring s 0 (string-length prefix)))))

(test "what a library defines in a file it includes is placed in that file, whether it is longer or shorter than the library"
  (for-each
    (lambda (included-lines patched?)
      (let* ([comments (lambda (n) (apply string-append (map (lambda (i) (format ";; line ~a\n" i)) (iota n))))]
             [p (make-project (format "facts-include-~a-~a" included-lines (if patched? "patched" "stock"))
                  (list (cons ".chez-tools" "(root)\n")
                        (cons "lib/a.sls" (string-append "(library (lib a) (export f) (import (chezscheme)) (include \"b.ss\"))\n"
                                            (comments (fx- 40 included-lines))))
                        (cons "lib/b.ss" (string-append (comments included-lines) "(define (f x) (let ([unused 1]) x))\n"))
                        (cons "prog.sps" "(import (chezscheme) (lib a))\n(f 1)\n")))]
             [line (fx+ included-lines 1)]
             [key (format "lib/b.ss (lib a) variable f 0/1 at lib/b.ss:~a:10" line)])
        (let-values ([(w events config) (start (project-root p) (and patched? expander))])
          (let ([rendered
                 (lambda (file)
                   (let-values ([(result a) (analyse w events config (project-file p file) patched?)])
                     (check-equal? (list file 'complete) (list file (analysis-status a)))
                     (map (lambda (l) (replace-all l (string-append (project-root p) "/") ""))
                          (if (analysis-facts a) (rendering a) '()))))])
            (let ([library (rendered "lib/a.sls")])
              (check-equal? (list (format "binder f definition at lib/b.ss:~a:10, no origin, key ~a" line key)
                                  (format "binder unused let at lib/b.ss:~a:22, no origin" line))
                            (filter (lambda (l) (exists (lambda (head) (starts-with? head l)) '("binder f " "binder unused "))) library)))
            (check (member (format "reference at prog.sps:2:2 -> ~a" key) (rendered "prog.sps"))))
          (stop! w events))
        (remove-project! p)))
    '(40 0 40 0)
    '(#f #f #t #t)))

(test-exit)
