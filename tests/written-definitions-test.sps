(import (chezscheme) (check) (hazards) (analysis threads) (analysis config) (analysis project)
        (analysis document) (analysis text) (analysis reader) (analysis posix) (analysis diagnostic)
        (lsp analysis) (lsp facts) (lsp worker))

(define root (current-directory))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

(define (next-outcome events)
  (let ([e (mailbox-take! events (deadline-after 60))])
    (when (mailbox-timeout? e) (errorf 'next-outcome "no event within 60 s"))
    (or (worker-handle-event! e) (next-outcome events))))

(define (file-text path)
  (make-text (decode-source-bytes (call-with-port (open-file-input-port path) get-bytevector-all))))

;; The facts of each file, in an order in which a file follows those it
;; imports, because a worker that met a library through its importer is
;; replaced once it analyses the library itself.
(define (facts-of p files)
  (let* ([events (make-mailbox)]
         [config (find-project-config (project-file p "x") (project-root p))]
         [layout (compute-project-layout config #f)]
         [w (start-worker (string-append root "/build/bin/czlsp-worker.so") config layout #f events (lambda (line) (void)))])
    (define (expect-outcome kind)
      (let ([o (next-outcome events)])
        (unless (eq? (worker-outcome-kind o) kind)
          (errorf 'facts-of "~a: ~a" (worker-outcome-kind o) (worker-outcome-reason o)))
        (worker-outcome-result o)))
    (define (analyse file)
      (let* ([path (project-file p file)] [t (file-text path)] [c (read-document config path t)]
             [request (make-analysis-request path t c (file-kind-of config path c '())
                        (file-kind-guessed? config path c '()) layout)])
        (worker-analyze! w (analysis-request-payload request) 0)
        (let ([a (analysis-from-result (expect-outcome (outcome-kind finished)) request (macro-navigation stock))])
          (check-equal? (list file '()) (list file (map (lambda (e) (diagnostic-message (cdr e))) (analysis-errors a))))
          (analysis-facts a))))
    (dynamic-wind
      void
      (lambda ()
        (expect-outcome (outcome-kind ready))
        (let loop ([files (after-imports files (lambda (file) (project-file p file)) (lambda (file) layout))] [found '()])
          (if (null? files)
              (reverse found)
              (loop (cdr files) (cons (cons (car files) (analyse (car files))) found)))))
      (lambda ()
        (worker-recycle! w)
        (let loop ()
          (unless (eq? (worker-state w) 'dead)
            (worker-handle-event! (mailbox-take! events (deadline-after 60)))
            (loop)))))))

(define (clause-datum clause)
  (append (map string->symbol (car clause)) (if (cdr clause) (string->symbol (cdr clause)) '())))

(define (signature-datum signature) (and signature (map clause-datum signature)))

(define (definition-binders facts)
  (list-sort (lambda (a b) (< (binder-start a) (binder-start b)))
    (filter (lambda (b) (and (memq (binder-role b) '(definition letrec)) (binder-start b)
                             (string=? (binder-path b) (facts-path facts))))
            (facts-binders facts))))

(define (descriptions facts)
  (map (lambda (b)
         (list (string->symbol (binder-name b)) (signature-datum (binder-parameters b)) (binder-documentation b)
               (and (binder-signature b) #t)))
       (definition-binders facts)))

(define (check-descriptions name entries file expected)
  (let ([p (make-project name entries)])
    (dynamic-wind
      void
      (lambda ()
        (let ([found (descriptions (cdar (facts-of p (list file))))])
          (for-each (lambda (e) (check-equal? e (assq (car e) found))) expected)))
      (lambda () (remove-project! p)))))

(define definers
  "(library (definers)
  (export define-wrapped define-again define-documented define-optional define-quoting define-connected
          define-reversed define-curried define-memoized define-option define-cell define-two memoize
          define-result define-lazy define-guarded define-handler)
  (import (chezscheme))
  (define (wrap p) p)
  (define (memoize p) p)
  (define-syntax define-wrapped
    (syntax-rules ()
      [(_ (name . formals) e1 e2 ...) (define name (wrap (lambda formals e1 e2 ...)))]
      [(_ name e) (define name (wrap e))]))
  (define-syntax define-again (syntax-rules () [(_ . definition) (define-wrapped . definition)]))
  (define-syntax define-documented
    (syntax-rules () [(_ (name . formals) documentation e1 e2 ...) (define (name . formals) e1 e2 ...)]))
  (define-syntax define-optional
    (lambda (x)
      (define (optional? f) (syntax-case f () [[n e] #t] [_ #f]))
      (syntax-case x ()
        [(_ (name formal ...) documentation e1 e2 ...)
         (let*-values ([(optional required) (partition optional? #'(formal ...))])
           (with-syntax ([(r ...) required] [((o d) ...) optional])
             (let loop ([given '()] [left #'((o d) ...)] [clauses '()])
               (syntax-case left ()
                 [() (with-syntax ([(clause ...) (reverse (cons #`[(r ... #,@given) e1 e2 ...] clauses))])
                       #'(define name (wrap (case-lambda clause ...))))]
                 [((n e) . rest)
                  (loop (append given (list #'n)) #'rest
                    (cons #`[(r ... #,@given) (name r ... #,@given e)] clauses))]))))])))
  (define-syntax define-quoting
    (syntax-rules () [(_ (name . formals) e1 e2 ...) (define name (wrap '(lambda formals e1 e2 ...)))]))
  (define-syntax define-connected
    (syntax-rules () [(_ (name . formals) e1 e2 ...) (define name (wrap (lambda (connection . formals) e1 e2 ...)))]))
  (define-syntax define-reversed
    (syntax-rules () [(_ (name a b) e1 e2 ...) (define name (wrap (lambda (b a) e1 e2 ...)))]))
  (define-syntax define-curried
    (syntax-rules () [(_ (name a b) e1 e2 ...) (define name (wrap (lambda (a) (lambda (b) e1 e2 ...))))]))
  (define-syntax define-memoized
    (syntax-rules () [(_ (name) documentation e1 e2 ...) (define name (memoize (let ([name (lambda () e1 e2 ...)]) name)))]))
  (define-syntax define-option
    (syntax-rules () [(_ name default documentation) (define name (list default documentation))]))
  (define-syntax define-cell (syntax-rules () [(_ (name) e) (define name (list e))]))
  (define-syntax define-result (syntax-rules () [(_ (name) e) (define-values (name) e)]))
  (define-syntax define-lazy (syntax-rules () [(_ (name) e) (define name (delay e))]))
  (define-syntax define-guarded
    (syntax-rules () [(_ (name) e) (define name (parameterize ([print-length 1]) (guard (c [#t #f]) e)))]))
  (define-syntax define-handler
    (syntax-rules () [(_ (name . formals) e ...) (define name (wrap (lambda (connection) (lambda formals e ...))))]))
  (define-syntax define-two
    (syntax-rules () [(_ a x b y) (define-values (a b) (letrec* ([a x] [b y]) (values a b)))])))
")

(define plain-definitions
  "(library (plain)
  (export)
  (import (chezscheme) (definers) (rename (only (chezscheme) define-values) (define-values define-renamed)))
  (define-wrapped (insert! buffer position . contents) (list buffer position contents))
  (define-again (again a b) \"Twice expanded.\" (list a b))
  (define-wrapped (all . arguments) arguments)
  (define-wrapped (returns-text a) \"not documentation\")
  (define-documented (documented a b) \"Says so.\" (list a b))
  (define (chez a) \"In place.\" a)
  (define-optional (go a [b 2] [c (lambda (k) k)]) \"Moves.\" (list a b c))
  (define-wrapped choose (case-lambda [(a) a] [(a b . c) (list a b c)]))
  (define-wrapped twice (lambda (n) (* 2 n)))
  (define-wrapped number (max 1 2))
  (define-wrapped promise (delay 1))
  (define-quoting (worker input emit) \"Quoted.\" (emit input))
  (define-connected (query a b) \"Adds one.\" (list a b))
  (define-reversed (swapped a b) \"Reversed.\" (list a b))
  (define-curried (curried a b) \"One by one.\" (list a b))
  (define-memoized (once) \"Runs once.\" (display 1))
  (define-option picker (lambda (text) text) \"Its default takes text.\")
  (define-cell (cell) (map (lambda () 1) '()))
  (define remembered (memoize (lambda (n) n)))
  (define-two server (memoize (lambda () 1)) client (list (lambda (server screen) server)))
  (define-values (single) (list 1 2))
  (define-renamed (renamed) (list 1 2))
  (define-result (result) (list 1 2))
  (define-lazy (lazy) (list 1 2))
  (define-guarded (guarded) (list 1 2))
  (define-handler (handle request) \"Makes a handler.\" (list request))
  (define (outer)
    (define-wrapped (inner x) \"Inside.\" x)
    (letrec* ([server (memoize 1)] [client (list (lambda (server screen title) title))]) (inner client)))
  (module (nested) (define-wrapped (nested x y) (list x y))))
")

(test "a procedure a macro wrapped has the parameters and the documentation of its definition as written"
  (check-descriptions "written-plain" (list '(".cz" . "(root)\n") (cons "definers.sls" definers) (cons "plain.sls" plain-definitions))
    "plain.sls"
    '((insert! ((buffer position . contents)) #f #f)
      (again ((a b)) "Twice expanded." #f)
      (all (arguments) #f #f)
      (returns-text ((a)) #f #f)
      (go ((a) (a b) (a b c)) "Moves." #f)
      (choose ((a) (a b . c)) #f #f)
      (twice ((n)) #f #f)
      (inner ((x)) "Inside." #f)
      (nested ((x y)) #f #f))))

(test "a procedure the expansion shows has its parameters from there, and its documentation as written"
  (check-descriptions "written-proved" (list '(".cz" . "(root)\n") (cons "definers.sls" definers) (cons "plain.sls" plain-definitions))
    "plain.sls"
    '((documented ((a b)) "Says so." #t)
      (chez ((a)) "In place." #t)
      (outer (()) #f #t))))

(test "a definition whose value holds no procedure with the parameters written has none"
  (check-descriptions "written-none" (list '(".cz" . "(root)\n") (cons "definers.sls" definers) (cons "plain.sls" plain-definitions))
    "plain.sls"
    '((number #f #f #f)
      (promise #f #f #f)
      (worker #f #f #f)
      (query #f #f #f)
      (swapped #f #f #f)
      (curried #f #f #f)
      (once (()) "Runs once." #f)
      (picker #f #f #f)
      (cell #f #f #f)
      (remembered #f #f #f)
      (server #f #f #f)
      (client #f #f #f)
      (single #f #f #f)
      (renamed #f #f #f)
      (result #f #f #f)
      (lazy #f #f #f)
      (guarded #f #f #f)
      (handle #f #f #f))))

(test "circular data in a file, quoted or given to a macro, ends its analysis as in any other file"
  (let ([p (make-project "written-circular"
             (list '(".cz" . "(root)\n")
                   (cons "tail.sls"
                         "#!chezscheme\n(library (tail) (export f) (import (chezscheme)) (define (f a) '#0=(a . #0#)))\n")
                   (cons "head.sls"
                         "#!chezscheme\n(library (head) (export f) (import (chezscheme)) (define (f a) '#0=(b #0#)))\n")
                   (cons "script.ss" "#!chezscheme\n(define before 1)\n(define x '#0=(b #0#))\n(define after 1)\n")
                   (cons "form.sls"
                         "#!chezscheme
(library (form) (export f) (import (chezscheme))
  (define-syntax define-quoted (syntax-rules () [(_ name . data) (define name (list 'data))]))
  (define-quoted ring . #0=(1 . #0#))
  (define (f a) ring))\n")))])
    (dynamic-wind
      void
      (lambda ()
        (check-equal? '(("tail.sls" (f ((a)) #f #t)) ("head.sls" (f ((a)) #f #t)) ("form.sls" (ring #f #f #f) (f ((a)) #f #t)) ("script.ss"))
          (map (lambda (found) (cons (car found) (descriptions (cdr found)))) (facts-of p '("tail.sls" "head.sls" "form.sls" "script.ss")))))
      (lambda () (remove-project! p)))))

(test "Chez's own defining forms with a list after the head give their parameters or none"
  (check-descriptions "written-chez"
    (list '(".cz" . "(root)\n")
          (cons "chez.sls"
                "(library (chez)
  (export)
  (import (chezscheme))
  (define-values (single) (list 1 2))
  (define-values (first second) (values (lambda () 1) (lambda (second) second)))
  (define-values (some . others) (values 1 2 3))
  (define-record-type (point new-point point?) (fields x))
  (define-structure (pair-of left right) ([sum (lambda () 1)]))
  (define-structure (empty))
  (define-enumeration color (red green) colors)
  (define-ftype (number int) (count unsigned))
  (define-syntax (transform x) #'1)
  (define-condition-type &odd &condition make-odd odd-condition? (part odd-part))
  (trace-define (traced a b) (list a b))
  (trace-define traced-value (lambda (a) a))
  (meta define (expanding a) a))
"))
    "chez.sls"
    '((single #f #f #f)
      (first #f #f #f)
      (second #f #f #f)
      (some #f #f #f)
      (others #f #f #f)
      (new-point #f #f #f)
      (make-odd #f #f #f)
      (traced ((a b)) #f #f)
      (traced-value ((a)) #f #f))))

(define wrapping-chez
  "(library (wrapping-chez)
  (export define)
  (import (rename (chezscheme) (define chez:define)))
  (export (import (except (chezscheme) define)))
  (chez:define (kept p) p)
  (define-syntax define
    (syntax-rules ()
      [(_ (name . formals) e1 e2 ...) (chez:define name (kept (lambda formals e1 e2 ...)))]
      [(_ name e) (chez:define name (kept e))]
      [(_ name) (chez:define name)])))
")

(define (libraries-below directory)
  (let walk ([below ""])
    (apply append
      (map (lambda (name)
             (let ([file (string-append below name)])
               (cond
                 [(file-directory? (string-append directory "/" file)) (walk (string-append file "/"))]
                 [(member (path-extension file) '("sls" "ss")) (list file)]
                 [else '()])))
           (list-sort string<? (directory-list (string-append directory "/" below)))))))

(define (import-replaced text)
  (let ([n (string-length "(chezscheme)")])
    (let loop ([i 0])
      (cond
        [(> (+ i n) (string-length text)) text]
        [(string=? (substring text i (+ i n)) "(chezscheme)")
         (string-append (substring text 0 i) "(wrapping-chez)" (substring text (+ i n) (string-length text)))]
        [else (loop (+ i 1))]))))

(define corpus
  (apply append
    (map (lambda (variable)
           (let ([directory (string-append (getenv variable) "/src")])
             (map (lambda (file) (cons file (call-with-input-file (string-append directory "/" file) get-string-all)))
                  (libraries-below directory))))
         '("ANALYSIS_DIR" "FMT_DIR"))))

(define (corpus-parameters name entries)
  (let ([p (make-project name (cons '(".cz" . "(root)\n") entries))])
    (dynamic-wind
      void
      (lambda ()
        (map (lambda (found) (cons (car found) (descriptions (cdr found))))
             (facts-of p (filter (lambda (file) (string=? (path-extension file) "sls")) (map car corpus)))))
      (lambda () (remove-project! p)))))

(test "definitions made with a transparent wrapping define have the parameters Chez's define gives them"
  (let ([plain (corpus-parameters "written-corpus-plain" corpus)]
        [wrapped (corpus-parameters "written-corpus-wrapped"
                   (cons (cons "wrapping-chez.sls" wrapping-chez)
                     (map (lambda (e) (cons (car e) (import-replaced (cdr e)))) corpus)))])
    (define (count definitions ok?) (length (filter ok? (apply append (map cdr definitions)))))
    (check (> (count plain cadr) 400))
    (check (> (count wrapped (lambda (d) (and (cadr d) (not (cadddr d))))) 300))
    (for-each
      (lambda (a b)
        (check-equal? (cons (car a) (map (lambda (d) (list-head d 3)) (cdr a)))
          (cons (car b) (map (lambda (d) (list-head d 3)) (cdr b)))))
      plain wrapped)))

(test-exit)
