;; The prefix must not collide with a name the environment already holds;
;; another is tried until none does.
(define (probe-prefix names)
  (let loop ([n 0])
    (let ([prefix (format "probe~a%" (if (fx= n 0) "" n))])
      (if (exists (lambda (s) (string-prefix? prefix (symbol->string s))) names)
          (loop (fx+ n 1))
          prefix))))

(define (probed s prefix) (string->symbol (string-append prefix s)))

(define (probe-import prefix)
  `(prefix (only (chezscheme) syntax vector ...) ,(string->symbol prefix)))

;; The ellipsis escape lets the probe take ... itself, which every import
;; set holding (rnrs) or (chezscheme) binds.
(define (probe-identifiers env names prefix)
  (eval `(,(probed "vector" prefix)
          ,@(map (lambda (n) `(,(probed "syntax" prefix) (,(probed "..." prefix) ,n))) names))
        env))

;; Every environment Chez makes leaves an entry on each of its symbols that
;; outlives it, and each entry slows every later lookup of the symbol, so
;; a worker makes the environments of an import set once and keeps them.
;; The documented libraries are Chez's and never change; a library the
;; worker compiles again replaces the installed one, which can change what
;; an import set binds.
(define documented-environments (make-hashtable equal-hash equal?))
(define import-set-names (make-hashtable equal-hash equal?))
(define import-set-bindings (make-hashtable equal-hash equal?))

(define (forget-import-environments!)
  (hashtable-clear! import-set-names)
  (hashtable-clear! import-set-bindings))

(define (documented-environment lib prefix)
  (let ([key (cons lib prefix)])
    (or (hashtable-ref documented-environments key #f)
        (let ([bound (make-eq-hashtable)])
          (for-each (lambda (s) (hashtable-set! bound s #t)) (environment-symbols (environment lib)))
          (let ([entry (cons bound (environment lib (probe-import prefix)))])
            (hashtable-set! documented-environments key entry)
            entry)))))

;; Unbound names compare equal under free-identifier=?, so a name counts as
;; a documented binding only when the documented library binds it too.
(define (environment-names names probe-environment documented-libraries)
  (let* ([prefix (probe-prefix names)]
         [own (probe-identifiers (probe-environment prefix) names prefix)]
         [documented
          (map (lambda (lib)
                 (let ([entry (documented-environment lib prefix)])
                   (list lib (car entry) (probe-identifiers (cdr entry) names prefix))))
               documented-libraries)])
    (map (lambda (name i)
           (cons (symbol->string name)
                 (let ([match (find (lambda (d)
                                      (and (hashtable-contains? (cadr d) name)
                                           (free-identifier=? (vector-ref own i) (vector-ref (caddr d) i))))
                                    documented)])
                   (and match (car match)))))
         names (iota (length names)))))

(define (analysis-environment-names kind forms script-environment documented-libraries)
  (if (string=? kind "script")
      (environment-names (environment-symbols script-environment)
        (lambda (prefix) (eval `(import ,(probe-import prefix)) script-environment) script-environment)
        documented-libraries)
      (let ([specs (import-specs-of kind forms)])
        (cond
          [(not specs) '()]
          [(hashtable-ref import-set-names (cons specs documented-libraries) #f)]
          [else
           ;; The form built for a language's file imports names no text can hold.
           (let ([names (environment-names (remp gensym? (environment-symbols (apply environment specs)))
                          (lambda (prefix) (apply environment (append specs (list (probe-import prefix)))))
                          documented-libraries)])
             (hashtable-set! import-set-names (cons specs documented-libraries) names)
             names)]))))

(define (import-specs-of kind forms)
  (let ([first (and (pair? forms) (strip (car forms)))])
    (cond
      [(and (string=? kind "library") (list? first) (fx>= (length first) 4) (eq? (car first) 'library)
            (pair? (cadddr first)) (eq? (car (cadddr first)) 'import))
       (cdr (cadddr first))]
      [(and (string=? kind "program") (pair? first) (eq? (car first) 'import)) (cdr first)]
      [(and (string=? kind "program") (pair? first) (eq? (car first) 'top-level-program) (pair? (cdr first))
            (pair? (cadr first)) (eq? (car (cadr first)) 'import))
       (cdr (cadr first))]
      [else #f])))

(define (strip x) (if (annotation? x) (annotation-stripped x) x))

(define (library-reference-name r)
  (and (list? r) (pair? r) (symbol? (car r)) (filter symbol? r)))

(define (import-set-library set)
  (cond
    [(and (pair? set) (memq (car set) '(only except prefix rename)) (pair? (cdr set))) (import-set-library (cadr set))]
    [(and (pair? set) (eq? (car set) 'library) (pair? (cdr set))) (library-reference-name (cadr set))]
    [else (library-reference-name set)]))

(define (import-spec-library spec)
  (if (and (pair? spec) (eq? (car spec) 'for) (pair? (cdr spec)))
      (import-set-library (cadr spec))
      (import-set-library spec)))

(define (imported-libraries kind forms)
  (let ([specs (or (import-specs-of kind forms) '())])
    (filter values (map import-spec-library specs))))

;; Each import spec of the header with its annotation, whose source is the
;; spec's span, and the names it binds, which tell whether a token of the
;; text could refer to one of them. A spec whose library the compilation
;; did not install is not evaluated, since that would load the library
;; where no hook sees it; its names are #f, unknown.
(define (import-entries-of kind forms)
  (define (expression x) (if (annotation? x) (annotation-expression x) x))
  (define (clause x)
    (let ([d (expression x)]) (and (pair? d) (eq? (strip (car d)) 'import) (cdr d))))
  (let* ([first (and (pair? forms) (expression (car forms)))]
         [specs (cond
                  [(and (string=? kind "library") (list? first) (fx>= (length first) 4) (eq? (strip (car first)) 'library))
                   (clause (cadddr first))]
                  [(and (string=? kind "program") (pair? first) (eq? (strip (car first)) 'top-level-program) (pair? (cdr first)))
                   (clause (cadr first))]
                  [(string=? kind "program") (clause (car forms))]
                  [else #f])])
    (filter values
      (map (lambda (spec)
             (let ([name (import-spec-library (strip spec))])
               (and name
                    (list name spec
                      (guard (c [#t #f])
                        (and (member name (library-list))
                             (map car (bindings-of (strip spec)))))))))
           (or specs '())))))

;; The expander records a name's label under the environment's token, and a
;; syntax object in its place when the name also has properties.
(define (bindings-of spec)
  (let ([set (if (and (pair? spec) (eq? (car spec) 'for)) (cadr spec) spec)])
    (or (hashtable-ref import-set-bindings set #f)
        (let* ([env (environment set)] [token (environment-token env)]
               [bindings (map (lambda (s)
                                (let ([label (#%$sgetprop s token #f)])
                                  (cons (symbol->string s) (and (symbol? label) label))))
                              (remp gensym? (environment-symbols env)))])
          (hashtable-set! import-set-bindings set bindings)
          bindings))))

;; An import may stand in any body, such as one a macro makes a library of.
(define (body-import-specs forms)
  (define (specs d)
    (cond
      [(not (and (pair? d) (list? d))) '()]
      [(eq? (car d) 'import) (cdr d)]
      [(memq (car d) '(quote quasiquote syntax quasisyntax)) '()]
      [else (apply append (map specs d))]))
  (apply append (map (lambda (form) (specs (strip form))) forms)))

;; The names of Chez's own libraries are among the environment's, except
;; for those a language's body imports, which the environment does not
;; cover. An import the file does not write itself has no library here, so
;; no edit of the file can end it.
(define (imported-bindings kind units body documented-libraries)
  (define (bindings specs written? skipped)
    (filter values
      (map (lambda (spec)
             (let ([name (import-spec-library spec)])
               (and name (not (member name skipped)) (member name (library-list))
                    (guard (c [#t #f])
                      (cons (and written? name) (bindings-of spec))))))
           specs)))
  (append (bindings (if body (body-import-specs body) '()) #t '())
          (bindings (or (import-specs-of kind units) (body-import-specs units))
            (or (not body) (and (pair? units) (memq (car units) body) #t))
            documented-libraries)))

;; Every label a binding Chez provides denotes, found by re-exporting each
;; built-in library's names from a probe library: export specs are
;; references the observer reports. The worker has installed no library of
;; its own yet, so every library it knows is Chez's.
(define (collect-builtin-labels!)
  (let ([name (gensym "cz-probe")] [libraries (library-list)])
    (parameterize ([(expand-observer-parameter)
                    (lambda (kind id label type step phase)
                      (when (and (eq? kind 'reference) label) (hashtable-set! builtin-labels label #t)))])
      (for-each
        (lambda (lib)
          (expand `(library (,name) (export ,@(environment-symbols (environment lib))) (import ,lib))))
        libraries))))
