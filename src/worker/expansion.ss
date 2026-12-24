;; Nanopass appends a build counter to each record type's name
;; (Lsrc:ref:Expr.17), which changes between builds of Chez.
(define (record-type-base-name rtd)
  (let* ([s (symbol->string (record-type-name rtd))] [n (string-length s)])
    (let loop ([i (fx- n 1)])
      (cond
        [(or (fx< i 0) (not (char-numeric? (string-ref s i))))
         (if (and (fx>= i 0) (fx< i (fx- n 1)) (char=? (string-ref s i) #\.)) (substring s 0 i) s)]
        [else (loop (fx- i 1))]))))

(define (rtd-ancestors rtd)
  (let loop ([rtd rtd] [acc '()])
    (if rtd (loop (record-type-parent rtd) (cons rtd acc)) (reverse acc))))

(define (rtd-fields rtd)
  (apply append
    (map (lambda (r)
           (let ([names (vector->list (record-type-field-names r))])
             (map (lambda (name i) (cons name (record-accessor r i))) names (iota (length names)))))
         (reverse (rtd-ancestors rtd)))))

(define (field-names rtd) (vector->list (record-type-field-names rtd)))

(define expected-shapes
  '(("Lsrc:ref:Expr" ref (maybe-src x) "Lsrc:Expr")
    ("Lsrc:set!:Expr" set! (maybe-src x e) "Lsrc:Expr")
    ("Lsrc:call:Expr" call (preinfo e0 e1) "Lsrc:Expr")
    ("Lsrc:case-lambda:Expr" case-lambda (preinfo cl) "Lsrc:Expr")
    ("Lsrc:clause:CaseLambdaClause" clause (x* interface body) "Lsrc:CaseLambdaClause")
    ("Lsrc:letrec:Expr" letrec (x* e* body) "Lsrc:Expr")
    ("Lsrc:letrec*:Expr" letrec* (x* e* body) "Lsrc:Expr")
    ("Lsrc:quote:Expr" quote (d) "Lsrc:Expr")
    ("Lexpand:library/rt:rtLibrary" library/rt (uid dl* db* dv* de* body) "Lexpand:rtLibrary")
    ("Lexpand:library/ct:ctLibrary" library/ct (uid export-id* import-code visit-code) "Lexpand:ctLibrary")
    ("Lexpand:visit-only:Outer" visit-only (inner) "Lexpand:Outer")
    ("Lexpand:program:Program" program (uid body) "Lexpand:Program")
    ("Lexpand:recompile-info:Outer" recompile-info (rcinfo) "Lexpand:Outer")))

;; A test makes the self-test expect a renamed field, as a Chez release
;; that changed a record's shape would look.
(define (doctored-shapes shapes)
  (map (lambda (e) (if (string=? (car e) "Lsrc:ref:Expr") (list (car e) (cadr e) '(maybe-src renamed-x) (cadddr e)) e))
       shapes))

(define expected-plain-shapes
  '(("prelex" (name flags source operand $uname))
    ("primref" (name flags arity))
    ("preinfo" (src sexpr))
    ("recompile-info" (import-req* include-req*))
    ("libreq" (path version uid))))

(define-record-type shapes
  (nongenerative) (sealed #t)
  (fields nanopass languages known kinds fields
          prelex-rtd prelex-name prelex-flags prelex-source primref-rtd primref-name preinfo-rtd preinfo-src
          recompile-info-rtd recompile-info-imports libreq-rtd libreq-path))

(define (shape-kind sh x)
  (and (record? x) (hashtable-ref (shapes-kinds sh) (record-rtd x) #f)))

(define (node-ref sh x field)
  ((cdr (assq field (hashtable-ref (shapes-fields sh) (record-rtd x) '()))) x))

;; Only the expander's output languages are walked; a record of another
;; nanopass language, such as a foreign type, is a value in a field.
(define (nanopass-node? sh x)
  (and (record? x)
       (let ([ancestors (rtd-ancestors (record-rtd x))])
         (exists (lambda (language) (memq language ancestors)) (shapes-languages sh)))
       #t))

(define (instance-of? rtd x)
  (and (record? x) (memq rtd (rtd-ancestors (record-rtd x))) #t))

(define (prelex? sh x) (and (record? x) (eq? (record-rtd x) (shapes-prelex-rtd sh))))
(define (primref? sh x) (and (record? x) (eq? (record-rtd x) (shapes-primref-rtd sh))))
(define (primref-named? sh x names) (and (primref? sh x) (memq ((shapes-primref-name sh) x) names) #t))

(define descended-roots '("nanopass-record" "preinfo" "recompile-info"))

(define (reached-record-types trees)
  (let ([seen (make-eq-hashtable)] [visited (make-eq-hashtable)])
    (let visit ([x trees])
      (cond
        [(and (record? x) (not (hashtable-contains? visited x)))
         (hashtable-set! visited x #t)
         (let ([rtd (record-rtd x)])
           (hashtable-set! seen rtd #t)
           (when (member (record-type-base-name (car (last-pair (rtd-ancestors rtd)))) descended-roots)
             (for-each (lambda (f) (visit ((cdr f) x))) (rtd-fields rtd))))]
        [(and (pair? x) (list? x)) (for-each visit x)]
        [else (void)]))
    (vector->list (hashtable-keys seen))))

;; Record types are learnt from a live expansion and then compared by
;; identity: their names carry build counters, and the descriptor is exact.
(define (learn-shapes trees)
  (call/cc
    (lambda (k)
      (define (fail fmt . args) (k (apply format fmt args)))
      (let* ([rtds (reached-record-types trees)]
             [all (let ([t (make-eq-hashtable)])
                    (for-each (lambda (r) (for-each (lambda (a) (hashtable-set! t a #t)) (rtd-ancestors r))) rtds)
                    (vector->list (hashtable-keys t)))]
             [named (lambda (name)
                      (let ([matches (filter (lambda (r) (string=? (record-type-base-name r) name)) all)])
                        (unless (fx= (length matches) 1)
                          (fail "~a record types named ~a were reached, not one" (length matches) name))
                        (car matches)))]
             [nanopass (named "nanopass-record")]
             [kinds (make-eq-hashtable)] [fields (make-eq-hashtable)] [known (make-eq-hashtable)])
        (for-each (lambda (r) (when (memq nanopass (rtd-ancestors r)) (hashtable-set! known r #t))) rtds)
        (for-each
          (lambda (e)
            (let ([r (named (car e))])
              (unless (equal? (field-names r) (caddr e))
                (fail "~a has the fields ~s, not ~s" (car e) (field-names r) (caddr e)))
              (unless (and (record-type-parent r)
                           (string=? (record-type-base-name (record-type-parent r)) (cadddr e)))
                (fail "the parent of ~a is not ~a" (car e) (cadddr e)))
              (hashtable-set! kinds r (cadr e))
              (hashtable-set! fields r (rtd-fields r))))
          expected-shapes)
        (for-each
          (lambda (e)
            (let ([r (named (car e))])
              (unless (equal? (field-names r) (cadr e))
                (fail "~a has the fields ~s, not ~s" (car e) (field-names r) (cadr e)))))
          expected-plain-shapes)
        (let ([accessor (lambda (name field) (cdr (assq field (rtd-fields (named name)))))])
          (make-shapes nanopass (list (named "Lsrc") (named "Lexpand")) known kinds fields
            (named "prelex") (accessor "prelex" 'name) (accessor "prelex" 'flags) (accessor "prelex" 'source)
            (named "primref") (accessor "primref" 'name)
            (named "preinfo") (accessor "preinfo" 'src)
            (named "recompile-info") (accessor "recompile-info" 'import-req*)
            (named "libreq") (accessor "libreq" 'path)))))))

(define-record-type capture
  (nongenerative) (sealed #t)
  (fields tree unit own? source-form))

;; A test sets this to the expander in force before the swap, as an
;; initialiser that read (current-expand) would hold it, to check that the
;; self-test catches such a capture.
(define stale-expand #f)

;; The wrappers read the current expander and evaluator when they are made,
;; inside each run, so they always wrap the expander in force. A library
;; that is loaded from source is expanded here, which installs it as a
;; normal load does and keeps its tree, so references into it resolve to its
;; definitions. A thread that project code forks inherits the wrappers with
;; every other parameter; what it expands is not part of the analysis, and
;; it would share the list of captures with the analysing thread.
;; A tree captured while another expansion is under way is transformer
;; code.
(define (capture-hooks document-unit walker)
  (let ([captured '()] [expand (or stale-expand (current-expand))] [evaluate (current-eval)] [owner (get-thread-id)]
        [depth 0])
    (define (capture! tree unit own? nested? source-form)
      (cond
        [(not walker) (set! captured (cons (make-capture tree unit own? source-form) captured))]
        [own? ((canonical-walk-tree! walker) tree nested?)]
        [else (void)]))
    (define (owner?) (fx= (get-thread-id) owner))
    (define expand-hook
      (lambda args
        (if (owner?)
            (let ([nested? (fx> depth 0)])
              (let ([tree (dynamic-wind
                            (lambda () (set! depth (fx+ depth 1)))
                            (lambda () (apply expand args))
                            (lambda () (set! depth (fx- depth 1))))])
                (capture! tree (expansion-unit) (eq? (expansion-unit) document-unit) nested? #f)
                tree))
            (apply expand args))))
    (values
      expand-hook
      (case-lambda
        [(x) ((current-eval) x (interaction-environment))]
        [(x env)
         (let ([name (and (owner?) (library-form-library-name x))] [source (source-of-annotation x)])
           (cond
             [name
              (let ([unit (cons (and source (source-file-descriptor-path (source-object-sfd source)))
                                name)])
                (parameterize ([expansion-unit unit])
                  (let ([tree (sc-expand x env #t #t)])
                    (if walker
                        ((canonical-walk-library! walker) name tree)
                        (capture! tree unit #f #f x)))))]
             [else
              ;; Code compiled under another expander is in no captured tree.
              (when (and walker (owner?) (not (eq? (current-expand) expand-hook)))
                ((canonical-walk-bypass! walker)))
              (evaluate x env)]))])
      (lambda () (reverse captured)))))

(define (source-of-annotation x)
  (and (annotation? x) (annotation-source x)))

;; Kept for the worker's life: a library loaded in one analysis stays
;; installed, and a later analysis that imports it refers to the same
;; labels. The path is the file that start and end count in, which for a
;; definition in an included file is not its library's or program's file.

(define-record-type definition
  (nongenerative) (sealed #t)
  (fields path library kind name ordinal name-count start end generated? parameters))

;; Labels are the keys; a library that is no longer referenced takes its
;; entries with it.
(define variable-definitions (make-weak-eq-hashtable))
(define keyword-definitions (make-weak-eq-hashtable))
(define builtin-labels (make-weak-eq-hashtable))

;; Labels of meta definitions, which a later analysis that imports their
;; library refers to from that library's macros.
(define meta-labels (make-weak-eq-hashtable))

;; Labels a preload bound: its definitions, loaded before any analysis and
;; never captured, are not facts, but references to them are resolved.
(define preload-labels (make-weak-eq-hashtable))

;; A preload given as source is loaded with the observer, so its macros are
;; keyword definitions that later analyses navigate to.
(define (observing-preload file thunk)
  (if expander-patched?
      (let ([log (new-expansion-log)] [unit (cons (if (path-absolute? file) file (join-path (current-directory) file)) #f)])
        (parameterize ([(expand-observer-parameter) (expansion-log-observer log)] [expansion-unit unit])
          (thunk))
        (let ([events ((expansion-log-events log))])
          (for-each (lambda (e) (when (eq? (expansion-event-kind e) 'bind) (hashtable-set! preload-labels (expansion-event-label e) #t)))
            events)
          (register-keyword-definitions! (distinct-events events))))
      (thunk)))

;; Labels that code assigns with $set-top-level-value! itself, outside any
;; definition, as a global variable it manages; references to them make no
;; fact.
(define assigned-labels (make-weak-eq-hashtable))

(define (source-path s) (let ([p (source-file-descriptor-path (source-object-sfd s))]) (and (string? p) p)))

(define (position-of source origin)
  (cond
    [(and source (source-path source)) (values (source-path source) (source-object-bfp source) (source-object-efp source) #f)]
    [(and origin (source-path origin)) (values (source-path origin) (source-object-bfp origin) (source-object-efp origin) #t)]
    [else (values #f #f #f #f)]))

(define (ordinals names)
  (let ([counts (make-hashtable string-hash string=?)])
    (for-each (lambda (n) (hashtable-update! counts n (lambda (c) (fx+ c 1)) 0)) names)
    (let loop ([names names] [seen (make-hashtable string-hash string=?)] [acc '()])
      (if (null? names)
          (reverse acc)
          (let ([i (hashtable-ref seen (car names) 0)])
            (hashtable-set! seen (car names) (fx+ i 1))
            (loop (cdr names) seen (cons (cons i (hashtable-ref counts (car names) 1)) acc)))))))

(define-record-type run-binder
  (nongenerative) (sealed #t)
  (fields id name source role init scope signature written-signature documentation
          (mutable reads) (mutable writes) (mutable label) (mutable origin) (mutable key)))

(define-record-type keyword-binder
  (nongenerative) (sealed #t)
  (fields id name source role origin key label kind))

(define-record-type run-reference (nongenerative) (sealed #t) (fields source target))
(define-record-type run-assignment (nongenerative) (sealed #t) (fields source target))
(define-record-type run-call (nongenerative) (sealed #t) (fields source callee arguments))

(define-record-type top-level-variable
  (nongenerative) (sealed #t)
  (fields label (mutable reads) (mutable writes) (mutable sites)))

(define-record-type facts
  (nongenerative) (sealed #t)
  (fields binders keyword-binders references assignments calls imports
          (mutable unknown-records) (mutable unresolved-labels) (mutable unpaired)))

(define-record-type walk
  (nongenerative) (sealed #t)
  (fields shapes written binders top-level seen-libraries
          (mutable next-id) (mutable references) (mutable assignments) (mutable calls)
          (mutable unknown-records) (mutable unresolved-labels) (mutable libraries) (mutable imports)))

(define (new-walk sh written seen-libraries)
  (make-walk sh written (make-eq-hashtable) (make-eq-hashtable) seen-libraries 0 '() '() '() 0 0 '() '()))

(define (new-id! w)
  (let ([id (walk-next-id w)]) (walk-next-id-set! w (fx+ id 1)) id))

(define (push-reference! w r) (walk-references-set! w (cons r (walk-references w))))

(define (preinfo-source sh preinfo)
  (and (instance-of? (shapes-preinfo-rtd sh) preinfo)
       (let ([s ((shapes-preinfo-src sh) preinfo)]) (and (source-object? s) s))))

(define (prelex-name sh p) (symbol->string ((shapes-prelex-name sh) p)))

(define (prelex-source sh p) (source-of-annotation ((shapes-prelex-source sh) p)))

(define (binder-of w p) (hashtable-ref (walk-binders w) p #f))

(define (add-binder! w p role init scope signature written-signature documentation)
  (let ([b (make-run-binder (new-id! w) (prelex-name (walk-shapes w) p) (prelex-source (walk-shapes w) p)
             role init scope signature written-signature documentation 0 0 #f #f #f)])
    (hashtable-set! (walk-binders w) p b)
    b))

(define (add-definition-binder! w p e role scope)
  (let* ([sh (walk-shapes w)] [form (written-definition (walk-written w) (prelex-source sh p))])
    (let-values ([(procedure documentation) (if form (written-procedure sh form e) (values #f #f))])
      (let ([signature (signature-of sh e)])
        (add-binder! w p role (init-shape sh e) scope signature
          (and (not signature) procedure (signature-of sh procedure)) documentation)))))

(define (init-shape sh e)
  (case (shape-kind sh e)
    [(case-lambda) 'procedure]
    [(quote) 'constant]
    [(ref) 'reference]
    [(call) 'call]
    [else 'other]))

;; A clause's interface is its count of required arguments, or minus one
;; less that count when it takes a rest argument.
(define (signature-of sh e)
  (and (eq? (shape-kind sh e) 'case-lambda)
       (map (lambda (cl)
              (let ([names (map (lambda (p) (prelex-name sh p)) (node-ref sh cl 'x*))]
                    [interface (node-ref sh cl 'interface)])
                (if (fx< interface 0)
                    (let ([required (fx- -1 interface)])
                      (cons (list-head names required) (list-ref names required)))
                    (cons names #f))))
            (node-ref sh e 'cl))))

(define (quoted-symbol sh x)
  (and (eq? (shape-kind sh x) 'quote)
       (let ([d (node-ref sh x 'd)]) (and (symbol? d) d))))

(define (argument-shape w x)
  (let ([sh (walk-shapes w)])
    (case (shape-kind sh x)
      [(quote)
       (let ([d (node-ref sh x 'd)])
         (cons 'literal
           (cond
             [(string? d) 'string] [(pair? d) 'pair] [(vector? d) 'vector] [(bytevector? d) 'bytevector]
             [(flonum? d) 'flonum] [(fixnum? d) 'fixnum] [(bignum? d) 'bignum] [(char? d) 'character]
             [(symbol? d) 'symbol] [(boolean? d) 'boolean] [(null? d) 'null] [else 'other])))]
      [(ref) (let ([b (binder-of w (node-ref sh x 'x))]) (if b (cons 'local b) 'other))]
      [else 'other])))

(define (top-level-variable! w label)
  (or (hashtable-ref (walk-top-level w) label #f)
      (let ([v (make-top-level-variable label 0 0 '())])
        (hashtable-set! (walk-top-level w) label v)
        v)))

;; The scope of a binder is the source of the nearest node at or above its
;; binding form that has one, because the case-lambda a let expands to and
;; every letrec carry none.
(define (walk-tree! w tree)
  (let ([sh (walk-shapes w)])
    (define (walk x scope role)
      (cond
        [(nanopass-node? sh x)
         (unless (hashtable-contains? (shapes-known sh) (record-rtd x))
           (walk-unknown-records-set! w (fx+ (walk-unknown-records w) 1)))
         (case (shape-kind sh x)
           [(ref)
            (let ([b (binder-of w (node-ref sh x 'x))] [src (node-ref sh x 'maybe-src)])
              (when b
                (run-binder-reads-set! b (fx+ (run-binder-reads b) 1))
                (when (source-object? src) (push-reference! w (make-run-reference src b)))))]
           [(set!)
            (let ([b (binder-of w (node-ref sh x 'x))] [src (node-ref sh x 'maybe-src)])
              (when b
                (run-binder-writes-set! b (fx+ (run-binder-writes b) 1))
                (when (source-object? src)
                  (walk-assignments-set! w (cons (make-run-assignment src b) (walk-assignments w)))))
              (walk (node-ref sh x 'e) (if (source-object? src) src scope) #f))]
           [(case-lambda)
            (let ([scope (or (preinfo-source sh (node-ref sh x 'preinfo)) scope)])
              (for-each
                (lambda (cl)
                  (for-each (lambda (p) (add-binder! w p (or role 'parameter) #f scope #f #f #f)) (node-ref sh cl 'x*))
                  (walk (node-ref sh cl 'body) scope #f))
                (node-ref sh x 'cl)))]
           [(call) (walk-call x scope)]
           [(letrec letrec*)
            (let ([role (if (eq? role 'program-body) 'definition 'letrec)])
              (for-each (lambda (p e) (add-definition-binder! w p e role scope))
                (node-ref sh x 'x*) (node-ref sh x 'e*))
              (for-each (lambda (e) (walk e scope #f)) (node-ref sh x 'e*))
              (walk (node-ref sh x 'body) scope #f))]
           [(library/rt)
            (let ([uid (node-ref sh x 'uid)])
              (unless (hashtable-contains? (walk-seen-libraries w) uid)
                (hashtable-set! (walk-seen-libraries w) uid #t)
                (let ([binders (map (lambda (p e) (add-definition-binder! w p e 'definition scope))
                                    (node-ref sh x 'dv*) (node-ref sh x 'de*))])
                  (for-each (lambda (b label) (run-binder-label-set! b label)) binders (node-ref sh x 'dl*))
                  (walk-libraries-set! w (cons binders (walk-libraries w))))
                (for-each (lambda (e) (walk e scope #f)) (node-ref sh x 'de*))
                (walk (node-ref sh x 'body) scope #f)))]
           [(program) (walk (node-ref sh x 'body) scope 'program-body)]
           [(recompile-info)
            (let ([info (node-ref sh x 'rcinfo)])
              (when (instance-of? (shapes-recompile-info-rtd sh) info)
                (for-each
                  (lambda (req)
                    (when (instance-of? (shapes-libreq-rtd sh) req)
                      (let ([path ((shapes-libreq-path sh) req)])
                        (unless (member path (walk-imports w))
                          (walk-imports-set! w (cons path (walk-imports w)))))))
                  ((shapes-recompile-info-imports sh) info))))]
           [(quote) (void)]
           [else
            (for-each (lambda (f) (unless (eq? (car f) 'tag) (walk ((cdr f) x) scope #f)))
              (rtd-fields (record-rtd x)))])]
        [(and (pair? x) (list? x)) (for-each (lambda (y) (walk y scope #f)) x)]
        [else (void)]))
    (define (walk-call x scope)
      (let* ([src (preinfo-source sh (node-ref sh x 'preinfo))]
             [scope (or src scope)]
             [e0 (node-ref sh x 'e0)] [args (node-ref sh x 'e1)]
             [label (and (primref-named? sh e0 '($top-level-value $set-top-level-value!))
                         (pair? args) (quoted-symbol sh (car args)))])
        (cond
          [(and label (primref-named? sh e0 '($top-level-value)))
           (let ([v (top-level-variable! w label)])
             (top-level-variable-reads-set! v (fx+ (top-level-variable-reads v) 1))
             (when src (push-reference! w (make-run-reference src v))))]
          [label
           (hashtable-set! assigned-labels label #t)
           (let ([v (top-level-variable! w label)]
                 [site (or src (and (pair? (cdr args)) (eq? (shape-kind sh (cadr args)) 'case-lambda)
                                    (preinfo-source sh (node-ref sh (cadr args) 'preinfo))))])
             (top-level-variable-writes-set! v (fx+ (top-level-variable-writes v) 1))
             (when site (top-level-variable-sites-set! v (cons site (top-level-variable-sites v))))
             (for-each (lambda (a) (walk a scope #f)) (cdr args)))]
          [else
           (let ([callee (cond
                           [(primref? sh e0) ((shapes-primref-name sh) e0)]
                           [(eq? (shape-kind sh e0) 'ref) (binder-of w (node-ref sh e0 'x))]
                           [else #f])])
             (when (and src callee)
               (walk-calls-set! w
                 (cons (make-run-call src callee (map (lambda (a) (argument-shape w a)) args)) (walk-calls w)))))
           ;; let-values binds the consumer's formals and then the user's
           ;; names to them with a let, so a let whose every value is a
           ;; values binder binds values too.
           (let ([consumer (and (primref-named? sh e0 '(call-with-values)) (fx= (length args) 2)
                                (eq? (shape-kind sh (cadr args)) 'case-lambda) (cadr args))])
             (walk e0 scope
               (and (eq? (shape-kind sh e0) 'case-lambda)
                    (if (and (pair? args)
                             (for-all (lambda (a)
                                        (and (eq? (shape-kind sh a) 'ref)
                                             (let ([b (binder-of w (node-ref sh a 'x))]) (and b (eq? (run-binder-role b) 'values)))))
                                      args))
                        'values
                        'let)))
             (for-each (lambda (a) (walk a scope (and (eq? a consumer) 'values))) args))])))
    (walk tree #f #f)))

(define keyword-kinds
  '(define-syntax module internal-define-syntax internal-module alias internal-alias let-syntax))

(define (keyword-role kind)
  (case kind
    [(alias internal-alias) 'alias]
    [(let-syntax) 'local]
    [else 'definition]))

(define (source-key s) (and s (list (source-path s) (source-object-bfp s) (source-object-efp s))))

;; A library body is expanded more than once, so one identifier can be
;; reported several times; one identifier can also be bound twice with one
;; label, as a keyword and then a property on it.
(define (distinct-events events)
  (let ([seen (make-hashtable equal-hash equal?)])
    (filter
      (lambda (e)
        (let ([k (list (expansion-event-kind e) (expansion-event-type e)
                       (or (source-key (expansion-event-source e))
                           (list (expansion-event-name e) (expansion-event-unit e)))
                       (expansion-event-label e))])
          (and (not (hashtable-ref seen k #f))
               (begin (hashtable-set! seen k #t) #t))))
      events)))

(define (event-name e)
  (let ([n (expansion-event-name e)]) (if (symbol? n) (symbol->string n) (format "~a" n))))

(define (event-bind? e kinds)
  (and (eq? (expansion-event-kind e) 'bind) (memq (expansion-event-type e) kinds) #t))

;; The first bind of each label and name is its definition; later binds of
;; the label are other names for it (an alias, a renamed import). Ordinals
;; count a unit's keyword definitions in the order the expander bound them,
;; which is the body's order.
(define (register-keyword-definitions! events)
  (let ([fresh '()] [counts (make-hashtable equal-hash equal?)])
    (for-each
      (lambda (e)
        (when (event-bind? e '(define-syntax module alias))
          (let ([unit (expansion-event-unit e)] [name (event-name e)] [label (expansion-event-label e)])
            (when (and unit (not (keyword-entry label name)))
              (let* ([alias? (eq? (expansion-event-type e) 'alias)]
                     [k (cons unit name)]
                     [ordinal (if alias? 0 (hashtable-ref counts k 0))])
                (unless alias? (hashtable-set! counts k (fx+ ordinal 1)))
                (set! fresh (cons (list label name unit ordinal alias? e) fresh)))))))
      events)
    (for-each
      (lambda (f)
        (apply
          (lambda (label name unit ordinal alias? e)
            (let-values ([(path start end generated?) (position-of (expansion-event-source e) (expansion-event-origin e))])
              (hashtable-update! keyword-definitions label
                (lambda (entries)
                  (append entries
                    (list (vector name
                            (make-definition (or path (car unit)) (cdr unit) 'keyword name ordinal
                              (if alias? 1 (hashtable-ref counts (cons unit name) 1))
                              start end generated? #f)
                            alias?))))
                '())))
          f))
      (reverse fresh))))

(define (keyword-entry label name)
  (find (lambda (e) (string=? (vector-ref e 0) name)) (hashtable-ref keyword-definitions label '())))

(define (keyword-definition-named label name)
  (let ([e (keyword-entry label name)]) (and e (vector-ref e 1))))

;; Another name for a label, such as an import's new name, reaches the
;; label's definition; an alias of a variable is not a definition of it.
(define (keyword-definition-of label)
  (let ([e (find (lambda (e) (not (vector-ref e 2))) (hashtable-ref keyword-definitions label '()))])
    (and e (vector-ref e 1))))

(define (library-binders w lib)
  (let ([sh (walk-shapes w)])
    (map (lambda (p e label)
           (let ([b (add-definition-binder! w p e 'definition #f)])
             (run-binder-label-set! b label)
             b))
         (node-ref sh lib 'dv*) (node-ref sh lib 'de*) (node-ref sh lib 'dl*))))

;; A generated definition without a position of its own is placed at the
;; macro use that made it.
(define (register-variable-definitions! binders unit origins)
  (for-each
    (lambda (b o)
      (let ([origin (or (run-binder-origin b)
                        (and (run-binder-label b) (hashtable-ref origins (run-binder-label b) #f)))])
        (unless (run-binder-source b) (run-binder-origin-set! b origin))
        (let-values ([(path start end generated?) (position-of (run-binder-source b) origin)])
          (let ([d (make-definition (or path (car unit)) (cdr unit) 'variable (run-binder-name b) (car o) (cdr o)
                     start end generated? (or (run-binder-signature b) (run-binder-written-signature b)))])
            (run-binder-key-set! b d)
            (when (run-binder-label b) (hashtable-set! variable-definitions (run-binder-label b) d))))))
    binders (ordinals (map run-binder-name binders))))

;; A dependency's tree is read only for its definitions: nothing in it is a
;; fact about the analysed text.
(define (dependency-libraries sh tree)
  (let loop ([x tree] [acc '()])
    (cond
      [(eq? (shape-kind sh x) 'library/rt) (cons x acc)]
      [(and (nanopass-node? sh x) (string-prefix? "Lexpand" (record-type-base-name (record-rtd x))))
       (fold-left (lambda (acc f) (if (eq? (car f) 'tag) acc (loop ((cdr f) x) acc))) acc (rtd-fields (record-rtd x)))]
      [(and (pair? x) (list? x)) (fold-left (lambda (acc y) (loop y acc)) acc x)]
      [else acc])))

(define (name-position-source annotations site)
  (let ([target (source-key site)] [seen (make-eq-hashtable)])
    (define (name-of x) (source-of-annotation (defined-name x)))
    (let search ([xs annotations])
      (and (pair? xs) (not (hashtable-contains? seen xs))
           (or (let ([x (car xs)])
                 (hashtable-set! seen xs #t)
                 (and (annotation? x)
                      (if (equal? (source-key (annotation-source x)) target)
                          (name-of x)
                          (let ([d (annotation-expression x)]) (and (list? d) (search d))))))
               (search (cdr xs)))))))

(define-record-type collected
  (nongenerative) (sealed #t)
  (fields binders keyword-binders references assignments calls imports unknown-records unresolved-labels unpaired
          macro-binder-spans defined-names))

;; In a script every definition and assignment of a name is one variable:
;; each write site whose name can be found is a binder, all sharing one key,
;; and the key is placed at the first site in a top-level form.
;; A variable a macro made has no name token; it is placed at the macro use
;; that made it, as a library's or a program's is.
(define (library-label? w label)
  (exists (lambda (binders) (exists (lambda (b) (eq? (run-binder-label b) label)) binders)) (walk-libraries w)))

(define (script-variables w annotations unit origins)
  (map (lambda (v)
         (let* ([name (symbol->string (top-level-variable-label v))]
                [sites (reverse (top-level-variable-sites v))]
                [tokens (filter values (map (lambda (s) (name-position-source annotations s)) sites))]
                [top-level (filter (lambda (s) (exists (lambda (a) (equal? (source-key (annotation-source a)) (source-key s)))
                                                       annotations))
                                   sites)]
                [first-token (or (and (pair? top-level) (name-position-source annotations (car top-level)))
                                 (and (pair? tokens) (car tokens)))])
           (let* ([origin (and (not first-token) (hashtable-ref origins (top-level-variable-label v) #f))])
             (let-values ([(path start end generated?) (position-of first-token origin)])
               (let ([d (make-definition (or path (car unit)) #f 'variable name 0 1 start end generated? #f)])
                 (cons (top-level-variable-label v)
                       (cons d
                         (map (lambda (token)
                                (make-run-binder (new-id! w) name token 'top-level #f #f #f #f #f
                                  (top-level-variable-reads v) (top-level-variable-writes v)
                                  (top-level-variable-label v) (and (not token) origin) d))
                              (if (null? tokens) (if origin (list #f) '()) tokens)))))))))
       ;; A library's own variables are placed as its definitions are.
       (filter (lambda (v) (and (fx> (top-level-variable-writes v) 0) (not (library-label? w (top-level-variable-label v)))))
         (vector->list (hashtable-values (walk-top-level w))))))

(define (collect-facts sh captures log script? document-unit annotations in-document?)
  (let ([w (new-walk sh (written-definitions annotations) (make-eq-hashtable))]
        [events (if log (distinct-events ((expansion-log-events log))) '())]
        [origins (make-eq-hashtable)]
        [unresolved 0])
    (for-each
      (lambda (e)
        (when (and (event-bind? e '(define internal-define)) (expansion-event-origin e)
                   (not (hashtable-contains? origins (expansion-event-label e))))
          (hashtable-set! origins (expansion-event-label e) (expansion-event-origin e))))
      events)
    (register-keyword-definitions! events)
    (for-each
      (lambda (c)
        (if (capture-own? c)
            (walk-tree! w (capture-tree c))
            (let ([scratch (new-walk sh (written-definitions (list (capture-source-form c))) (walk-seen-libraries w))])
              (for-each
                (lambda (lib)
                  (unless (hashtable-contains? (walk-seen-libraries w) (node-ref sh lib 'uid))
                    (hashtable-set! (walk-seen-libraries w) (node-ref sh lib 'uid) #t)
                    (register-variable-definitions! (library-binders scratch lib) (capture-unit c) origins)
                    (walk-tree! (new-walk sh (make-eqv-hashtable) (make-eq-hashtable)) lib)))
                (dependency-libraries sh (capture-tree c))))))
      captures)
    (for-each (lambda (binders) (register-variable-definitions! binders document-unit origins))
      (walk-libraries w))
    ;; A generated variable is joined to its bind event through the
    ;; reference event at the token of a reference to it, never by its name.
    (let ([event-at (make-hashtable equal-hash equal?)])
      (for-each
        (lambda (e)
          (when (and (eq? (expansion-event-kind e) 'reference) (expansion-event-source e))
            (hashtable-set! event-at (source-key (expansion-event-source e)) e)))
        events)
      (for-each
        (lambda (r)
          (let ([b (run-reference-target r)])
            (when (and (run-binder? b) (not (run-binder-source b)) (not (run-binder-origin b)))
              (let ([e (hashtable-ref event-at (source-key (run-reference-source r)) #f)])
                (when e
                  (let ([o (hashtable-ref origins (expansion-event-label e) #f)])
                    (when o (run-binder-origin-set! b o))))))))
        (walk-references w)))
    (for-each (lambda (e) (when (event-bind? e '(meta-define internal-meta-define))
                            (hashtable-set! meta-labels (expansion-event-label e) #t)))
      events)
    (let* ([scripts (if script? (script-variables w annotations document-unit origins) '())]
           [script-definitions (let ([t (make-eq-hashtable)])
                                 (for-each (lambda (s) (hashtable-set! t (car s) (cadr s))) scripts)
                                 t)]
           [keyword-binders
            (let ([seen (make-hashtable equal-hash equal?)])
              (filter values
                (map (lambda (e)
                       (and (event-bind? e keyword-kinds)
                            (equal? (expansion-event-unit e) document-unit)
                            (not (hashtable-ref seen (cons (expansion-event-label e) (event-name e)) #f))
                            (begin
                              (hashtable-set! seen (cons (expansion-event-label e) (event-name e)) #t)
                              (make-keyword-binder (new-id! w) (event-name e) (expansion-event-source e)
                                (keyword-role (expansion-event-type e)) (expansion-event-origin e)
                                (and (memq (expansion-event-type e) '(define-syntax module))
                                     (keyword-definition-named (expansion-event-label e) (event-name e)))
                                (expansion-event-label e)
                                (if (memq (expansion-event-type e) '(module internal-module)) 'module 'macro)))))
                     events)))]
           [keyword-named (let ([t (make-hashtable equal-hash equal?)])
                            (for-each (lambda (b) (hashtable-set! t (cons (keyword-binder-label b) (keyword-binder-name b)) b))
                              keyword-binders)
                            t)]
           [keyword-by-label (let ([t (make-eq-hashtable)])
                               (for-each (lambda (b)
                                           (when (and (eq? (keyword-binder-role b) 'definition)
                                                      (not (hashtable-contains? t (keyword-binder-label b))))
                                             (hashtable-set! t (keyword-binder-label b) b)))
                                 keyword-binders)
                               t)]
           [bound-labels (let ([t (make-eq-hashtable)])
                           (for-each (lambda (e) (when (eq? (expansion-event-kind e) 'bind) (hashtable-set! t (expansion-event-label e) #t)))
                             events)
                           t)]
           [record-spans (let ([t (make-hashtable equal-hash equal?)])
                           (for-each (lambda (r) (hashtable-set! t (source-key (run-reference-source r)) #t)) (walk-references w))
                           t)]
           ;; An export spec, an alias's target or a property's identifier
           ;; names a variable where no reference record exists; the bind
           ;; event at the binder's token gives the variable's label.
           [variable-binders (let ([by-span (make-hashtable equal-hash equal?)] [t (make-eq-hashtable)])
                               (vector-for-each
                                 (lambda (b) (when (run-binder-source b) (hashtable-set! by-span (source-key (run-binder-source b)) b)))
                                 (hashtable-values (walk-binders w)))
                               (for-each
                                 (lambda (e)
                                   (when (and (event-bind? e '(define internal-define lambda)) (expansion-event-source e))
                                     (let ([b (hashtable-ref by-span (source-key (expansion-event-source e)) #f)])
                                       (when (and b (not (hashtable-contains? t (expansion-event-label e))))
                                         (hashtable-set! t (expansion-event-label e) b)))))
                                 events)
                               t)]
           [variable-labels (let ([t (make-eq-hashtable)])
                              (for-each (lambda (e)
                                          (when (event-bind? e '(define internal-define lambda meta-define internal-meta-define))
                                            (hashtable-set! t (expansion-event-label e) #t)))
                                events)
                              t)]
           [record-references
            (filter values
              (map (lambda (r)
                     (let ([t (run-reference-target r)])
                       (if (run-binder? t)
                           r
                           (let ([label (top-level-variable-label t)])
                             (cond
                               [(hashtable-ref script-definitions label #f)
                                => (lambda (d) (make-run-reference (run-reference-source r) d))]
                               [(hashtable-ref variable-definitions label #f)
                                => (lambda (d) (make-run-reference (run-reference-source r) d))]
                               ;; A meta definition's label is assigned at
                               ;; expansion time, and makes no fact.
                               [(or (fx> (top-level-variable-writes t) 0) (hashtable-contains? meta-labels label)
                                    (hashtable-contains? assigned-labels label) (hashtable-contains? preload-labels label))
                                #f]
                               ;; A script may refer to a variable nothing
                               ;; defines, which Chez only warns about.
                               [script? #f]
                               [else (set! unresolved (fx+ unresolved 1)) #f])))))
                   (walk-references w)))]
           [event-references
            (filter values
              (map (lambda (e)
                     (and (eq? (expansion-event-kind e) 'reference) (expansion-event-source e)
                          (in-document? (expansion-event-source e))
                          (let ([label (expansion-event-label e)] [name (event-name e)] [src (expansion-event-source e)])
                            (cond
                              [(hashtable-ref keyword-named (cons label name) #f) => (lambda (b) (make-run-reference src b))]
                              [(keyword-definition-named label name) => (lambda (d) (make-run-reference src d))]
                              [(hashtable-contains? record-spans (source-key src)) #f]
                              [(hashtable-ref variable-binders label #f) => (lambda (b) (make-run-reference src b))]
                              [(hashtable-ref variable-definitions label #f) => (lambda (d) (make-run-reference src d))]
                              [(hashtable-ref script-definitions label #f) => (lambda (d) (make-run-reference src d))]
                              [(hashtable-contains? variable-labels label) #f]
                              [(hashtable-ref keyword-by-label label #f) => (lambda (b) (make-run-reference src b))]
                              [(keyword-definition-of label) => (lambda (d) (make-run-reference src d))]
                              [(hashtable-contains? builtin-labels label) (make-run-reference src 'builtin)]
                              [(or (not label) (hashtable-contains? bound-labels label)
                                   (hashtable-contains? variable-definitions label)
                                   (hashtable-contains? script-definitions label)
                                   (hashtable-contains? preload-labels label)
                                   (hashtable-contains? assigned-labels label)
                                   script?)
                               #f]
                              [else (set! unresolved (fx+ unresolved 1)) #f]))))
                   events))])
      (make-collected
        (append (vector->list (hashtable-values (walk-binders w))) (apply append (map cddr scripts)))
        keyword-binders
        ;; A token that names a binding through an alias refers to the
        ;; alias, the binding the user wrote there.
        (let ([aliased (make-hashtable equal-hash equal?)])
          (for-each (lambda (r)
                      (let ([t (run-reference-target r)])
                        (when (or (keyword-binder? t) (and (definition? t) (eq? (definition-kind t) 'keyword)))
                          (hashtable-set! aliased (source-key (run-reference-source r)) #t))))
            event-references)
          (let ([seen (make-hashtable equal-hash equal?)])
            (filter (lambda (r)
                      (let ([k (cons (source-key (run-reference-source r)) (run-reference-target r))])
                        (and (not (hashtable-contains? seen k)) (hashtable-set! seen k #t) #t)))
              (append (filter (lambda (r) (not (hashtable-contains? aliased (source-key (run-reference-source r)))))
                              record-references)
                      event-references))))
        (walk-assignments w)
        (walk-calls w)
        (walk-imports w)
        (walk-unknown-records w)
        unresolved
        (if log ((expansion-log-unpaired log)) 0)
        ;; A binding made in transformer code, or by a template, shows what
        ;; it changes where the macro is used.
        (let ([t (make-hashtable equal-hash equal?)])
          (for-each
            (lambda (e)
              (when (and (eq? (expansion-event-kind e) 'bind) (not (eq? (expansion-event-type e) 'pattern))
                         (expansion-event-source e)
                         (or (not (eqv? (expansion-event-phase e) 0)) (expansion-event-marked? e)))
                (hashtable-set! t (source-key (expansion-event-source e)) #t)))
            events)
          t)
        ;; A library or program with an error gives no tree to take these from,
        ;; but the expander binds its definitions before it meets most errors.
        (map event-name
          (filter (lambda (e)
                    (and (event-bind? e '(define)) (not (expansion-event-marked? e))
                         (equal? (expansion-event-unit e) document-unit)))
                  events))))))

;; file-index is #f for a source object outside the analysed text and its
;; includes, whose facts are not facts about this text; path-index is #f for
;; a file whose content is not known, since a key's position means nothing
;; without its text.

(define (json-or-null x) (if x x 'null))

(define (signature-json sig)
  (if sig
      (list->vector (map (lambda (cl) (vector (list->vector (car cl)) (json-or-null (cdr cl)))) sig))
      'null))

(define (collected->json c file-index path-index library-name)
  (let ([ids (make-eq-hashtable)])
    (define (span-json s)
      (let ([i (and s (file-index s))])
        (and i (vector i (source-object-bfp s) (source-object-efp s)))))
    (define (key-json d)
      (let ([i (path-index (definition-path d))])
        (and i
             (vector i
               (if (definition-library d) (list->vector (map symbol->string (definition-library d))) 'null)
               (symbol->string (definition-kind d)) (definition-name d) (definition-ordinal d) (definition-name-count d)
               (json-or-null (definition-start d)) (json-or-null (definition-end d)) (definition-generated? d)))))
    (define (target-json t)
      (cond
        [(run-binder? t) (let ([id (hashtable-ref ids t #f)]) (and id (vector "local" id)))]
        [(keyword-binder? t) (let ([id (hashtable-ref ids t #f)]) (and id (vector "local" id)))]
        [(definition? t) (let ([k (key-json t)]) (and k (vector "definition" k)))]
        [(eq? t 'builtin) (vector "builtin")]
        [(symbol? t) (vector "primitive" (symbol->string t))]
        [else #f]))
    (let* ([own (lambda (b source origin)
                  (or (and source (file-index source)) (and (not source) origin (file-index origin))))]
           [targets (let ([t (make-eq-hashtable)])
                      (for-each
                        (lambda (r) (when (file-index (run-reference-source r)) (hashtable-set! t (run-reference-target r) #t)))
                        (collected-references c))
                      (for-each
                        (lambda (r) (when (file-index (run-assignment-source r)) (hashtable-set! t (run-assignment-target r) #t)))
                        (collected-assignments c))
                      t)]
           [binders (filter (lambda (b)
                              (or (own b (run-binder-source b) (run-binder-origin b))
                                  (and (not (run-binder-source b)) (hashtable-contains? targets b))))
                            (collected-binders c))]
           [keyword-binders (filter (lambda (b)
                                      (own b (keyword-binder-source b) (keyword-binder-origin b)))
                                    (collected-keyword-binders c))])
      (for-each (lambda (b) (hashtable-set! ids b (run-binder-id b))) binders)
      (for-each (lambda (b) (hashtable-set! ids b (keyword-binder-id b))) keyword-binders)
      (list
        (cons 'library (if library-name (list->vector (map symbol->string library-name)) 'null))
        (cons 'definedNames (list->vector (collected-defined-names c)))
        (cons 'binders
          (list->vector
            (map (lambda (b)
                   (let* ([at (span-json (run-binder-source b))]
                          [origin (span-json (run-binder-origin b))]
                          [scope (span-json (run-binder-scope b))]
                          [file (cond [at (vector-ref at 0)] [origin (vector-ref origin 0)] [else 0])])
                     (vector (run-binder-id b) (run-binder-name b) file
                       (if at (vector-ref at 1) 'null) (if at (vector-ref at 2) 'null)
                       (symbol->string (run-binder-role b))
                       (if (run-binder-init b) (symbol->string (run-binder-init b)) 'null)
                       (if (and scope (eqv? (vector-ref scope 0) file)) (vector-ref scope 1) 'null)
                       (if (and scope (eqv? (vector-ref scope 0) file)) (vector-ref scope 2) 'null)
                       (if (and (not at) origin) origin 'null)
                       (signature-json (run-binder-signature b))
                       (let ([d (run-binder-key b)]) (or (and d (key-json d)) 'null))
                       (run-binder-reads b) (run-binder-writes b)
                       (and (run-binder-source b)
                            (hashtable-contains? (collected-macro-binder-spans c) (source-key (run-binder-source b))))
                       (signature-json (run-binder-written-signature b))
                       (json-or-null (run-binder-documentation b)))))
                 binders)))
        (cons 'keywordBinders
          (list->vector
            (map (lambda (b)
                   (let* ([at (span-json (keyword-binder-source b))]
                          [origin (span-json (keyword-binder-origin b))])
                     (vector (keyword-binder-id b) (keyword-binder-name b)
                       (if at (vector-ref at 0) (vector-ref origin 0))
                       (if at (vector-ref at 1) 'null) (if at (vector-ref at 2) 'null)
                       (symbol->string (keyword-binder-role b))
                       (if (and (not at) origin) origin 'null)
                       (let ([d (keyword-binder-key b)]) (or (and d (key-json d)) 'null))
                       (symbol->string (keyword-binder-kind b)))))
                 keyword-binders)))
        (cons 'references
          (list->vector
            (filter values
              (map (lambda (r)
                     (let ([at (span-json (run-reference-source r))] [t (target-json (run-reference-target r))])
                       (and at t (vector (vector-ref at 0) (vector-ref at 1) (vector-ref at 2) t))))
                   (collected-references c)))))
        (cons 'assignments
          (list->vector
            (filter values
              (map (lambda (r)
                     (let ([at (span-json (run-assignment-source r))] [t (target-json (run-assignment-target r))])
                       (and at t (vector (vector-ref at 0) (vector-ref at 1) (vector-ref at 2) t))))
                   (collected-assignments c)))))
        (cons 'calls
          (list->vector
            (filter values
              (map (lambda (call)
                     (let ([at (span-json (run-call-source call))] [callee (target-json (run-call-callee call))])
                       (and at callee
                            (vector (vector-ref at 0) (vector-ref at 1) (vector-ref at 2) callee
                              (list->vector
                                (map (lambda (a)
                                       (cond
                                         [(and (pair? a) (eq? (car a) 'literal)) (vector "literal" (symbol->string (cdr a)))]
                                         [(and (pair? a) (eq? (car a) 'local) (hashtable-ref ids (cdr a) #f))
                                          => (lambda (id) (vector "local" id))]
                                         [else "other"]))
                                     (run-call-arguments call)))))))
                   (collected-calls c)))))))))

(define expander-probe-program
  "(import (chezscheme))
   (define-record-type point (fields x (mutable y)))
   (define-syntax swap! (syntax-rules () [(_ a b) (let ([t a]) (set! a b) (set! b t))]))
   (module m (f) (define (f . xs) (apply + xs)))
   (import m)
   (define (g p) (let loop ([i 0] [acc '()]) (if (= i 3) (reverse acc) (loop (+ i 1) (cons (point-x p) acc)))))
   (let ([a 1] [b 2]) (swap! a b) (list a b (f a b) (g (make-point 1 2)) (case a [(1) 'one] [else 'other])))")

(define (probe-expansion)
  (let ([out (open-output-string)] [forms (read-all (open-string-input-port expander-probe-program))])
    (parameterize ([expand-output out] [print-gensym #f] [gensym-count 0])
      (compile-to-port (list (cons 'top-level-program forms)) (discarding-port)))
    (get-output-string out)))

(define (read-all port)
  (let loop ([acc '()])
    (let ([x (read port)])
      (if (eof-object? x) (reverse acc) (loop (cons x acc))))))

(define expander-fixture
  "(import (chezscheme))
(define-syntax mk-mod
  (lambda (x)
    (syntax-case x ()
      [(k d ...) (with-syntax ([n (datum->syntax #'k 'gmod)]) #'(module n () d ...))])))
(mk-mod (define-record-type r2 (fields a)))
(import gmod)
(define-syntax mk-kw
  (lambda (x)
    (syntax-case x ()
      [(k d) (with-syntax ([n (datum->syntax #'k 'gkw)]) #'(define-syntax n (let () d (lambda (y) #'1))))])))
(mk-kw (define-record-type r3 (fields b)))
(define-record-type pt (fields x))
(define-syntax swap
  (lambda (stx)
    (define (helper s) s)
    (syntax-case (helper stx) ()
      [(_ a b) #'(let ([tmp a]) (set! a b) (set! b tmp))])))
(define p 1)
(define q 2)
(swap p q)
(define-syntax with-ctx
  (lambda (x)
    (syntax-case x ()
      [(k e) (with-syntax ([in-ctx (datum->syntax #'k 'in-ctx)])
               #'(let-syntax ([in-ctx (syntax-rules () [(_ v) (list v)])]) e))])))
(meta define meta-v 3)
(alias p-alias p)
(define pk #f)
(define-property p pk 'prop)
(define (body-fn)
  (define-syntax lmac2 (syntax-rules () [(_) 2]))
  (module lm-mod (lm-x) (define lm-x 1))
  (import lm-mod)
  (define-record-type lr (fields w))
  (lmac2))
(list (make-pt 1) (gkw) (with-ctx (in-ctx 5)) p-alias (body-fn))
")

(define (text-span text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (cond
        [(fx> (fx+ i n) (string-length text)) #f]
        [(string=? (substring text i (fx+ i n)) part) (list i (fx+ i n))]
        [else (loop (fx+ i 1))]))))

(define (read-annotated text path)
  (let ([sfd (make-source-file-descriptor path (open-bytevector-input-port (string->utf8 text)))]
        [port (open-string-input-port text)])
    (let loop ([pos 0] [acc '()])
      (let-values ([(x end) (get-datum/annotations port sfd pos)])
        (if (eof-object? x) (reverse acc) (loop end (cons x acc)))))))

;; The observer, through the same path an analysis takes, must report what
;; the recorder relies on: every binding kind and reference type it reads,
;; a macro use resolved to its definition, a module name in import, and
;; the origins of definitions that macros made without a position.
(define (expander-fixture-problem)
  (let* ([log (new-expansion-log)]
         [unit (cons "expander-fixture.sps" #f)]
         [forms (read-annotated expander-fixture "expander-fixture.sps")])
    (let-values ([(expand-hook eval-hook captured) (capture-hooks unit #f)])
      (parameterize ([(expand-observer-parameter) (expansion-log-observer log)]
                     [expansion-unit unit]
                     [current-expand expand-hook]
                     [current-eval eval-hook])
        (compile-to-port (list (cons 'top-level-program forms)) (discarding-port))))
    (let* ([leftover ((expansion-log-end-of-unit! log))]
           [events ((expansion-log-events log))]
           [binds (filter (lambda (e) (eq? (expansion-event-kind e) 'bind)) events)]
           [references (filter (lambda (e) (eq? (expansion-event-kind e) 'reference)) events)]
           [span (lambda (s) (and s (list (source-object-bfp s) (source-object-efp s))))]
           [bind-named (lambda (name) (find (lambda (e) (and (eq? (expansion-event-name e) name)
                                                              (not (eq? (expansion-event-type e) 'pattern))))
                                            binds))]
           [origin-of (lambda (name) (let ([e (bind-named name)]) (and e (span (expansion-event-origin e)))))]
           [reference-at (lambda (part offset)
                           (let ([at (text-span expander-fixture part)])
                             (find (lambda (e) (let ([s (span (expansion-event-source e))])
                                                 (and s at (fx= (car s) (fx+ (car at) offset)))))
                                   references)))])
      (cond
        [(not (fx= leftover 0)) (format "~a definition references were left unpaired" leftover)]
        [(not (fx= ((expansion-log-unpaired log)) 0)) "a definition was bound with no reference to pair"]
        [(find (lambda (kind) (not (exists (lambda (e) (eq? (expansion-event-type e) kind)) binds)))
               '(define internal-define lambda meta-define define-syntax internal-define-syntax module internal-module
                 alias let-syntax pattern property))
         => (lambda (kind) (format "no ~a binding was reported" kind))]
        [(find (lambda (type) (not (exists (lambda (e) (eq? (expansion-event-type e) type)) references)))
               (cons 'local-syntax core-definition-types))
         => (lambda (type) (format "no reference of type ~a was reported" type))]
        [(not (equal? (origin-of 'make-pt) (text-span expander-fixture "(define-record-type pt (fields x))")))
         "make-pt was not placed at its define-record-type"]
        [(not (equal? (origin-of 'gmod) (text-span expander-fixture "(mk-mod (define-record-type r2 (fields a)))")))
         "gmod was not placed at the macro use that made it"]
        [(not (equal? (origin-of 'gkw) (text-span expander-fixture "(mk-kw (define-record-type r3 (fields b)))")))
         "gkw was not placed at the macro use that made it"]
        [(not (equal? (origin-of 'in-ctx) (text-span expander-fixture "(with-ctx (in-ctx 5))")))
         "in-ctx was not placed at the macro use that made it"]
        [(let ([use (reference-at "(swap p q)" 1)] [def (bind-named 'swap)])
           (not (and use def (eq? (expansion-event-label use) (expansion-event-label def)))))
         "a use of swap was not resolved to its definition"]
        [(let ([use (reference-at "(import gmod)" 8)] [def (bind-named 'gmod)])
           (not (and use def (eq? (expansion-event-label use) (expansion-event-label def)))))
         "the module name in (import gmod) was not resolved to its module"]
        [else #f]))))

;; Loading the patched expander resets every parameter syntax.ss defines and
;; forgets installed libraries, and a damaged object can leave the process
;; without (chezscheme); so nothing is loaded before the entry is proven
;; intact, and on any failure the worker reports it and ends.
(define (install-patched-expander dir)
  (let ([parent (path-parent dir)] [key (path-last dir)])
    (or (expander-path-problem parent dir (effective-user-id))
        (expander-manifest-problem dir key)
        (let ([stock (probe-expansion)])
          (load (join-path dir "syntax-observer.so"))
          (load (join-path dir "env.so"))
          (cond
            [(not (procedure? (expand-observer-parameter))) "the loaded expander has no observer"]
            [(not (eq? (current-expand) (#%$top-level-value 'sc-expand)))
             "the expander in force is not the loaded one"]
            [(not (string=? stock (probe-expansion)))
             "the patched expander's output differs from the installed Chez's"]
            [else
             (collect-builtin-labels!)
             (expander-fixture-problem)])))))

;;; The adapter's self-test: a library and its dependency, built to reach
;;; each construct the walk handles, expanded as an analysis expands, must
;;; give the expected record shapes and facts.

(define adapter-fixture-library
  "(library (cz-self-test one)
  (export f g renamed strlen v1 k1 k2)
  (import (chezscheme) (cz-self-test two))
  (include \"self-test-include.ss\")
  (define-record-type cell (fields value))
  (define count 0)
  (define (f x . rest)
    (set! count (+ count 1))
    (let loop ([i 0]) (if (< i x) (loop (+ i 1)) (cell-value (make-cell rest)))))
  (define g (case-lambda [(a) (two-id a)] [(a b) (let ([t a]) (list t b))]))
  (define-values (v1 v2) (values 1 2))
  (define-syntax tmp-def (syntax-rules () [(_) (define tmp 1)]))
  (tmp-def)
  (tmp-def)
  (define (noted procedure) procedure)
  (define-syntax define-noted
    (syntax-rules () [(_ (name . formals) e1 e2 ...) (define name (noted (lambda formals e1 e2 ...)))]))
  (define-noted (wrapped first . others) \"text\" (cons first others))
  (module m1 (k1) (define k 1) (define k1 k))
  (module m2 (k2) (define k 2) (define k2 k))
  (import m1 m2)
  (define strlen (foreign-procedure \"strlen\" (string) size_t))
  (define callback (foreign-callable (lambda (n) (if (> n 0) n (pariah (- n)))) (int) int))
  (define (renamed y) (included-proc y)))
")

(define adapter-fixture-program
  "(import (chezscheme) (cz-self-test one))
(define (h n) (if (= n 0) (f 1) (h (- n 1))))
(display (list (h 2) (g 1 2) v1))
")

(define adapter-fixture-files
  (list (cons "cz-self-test/two.sls"
              "(library (cz-self-test two) (export (rename (id two-id))) (import (chezscheme)) (define (id x) x))\n")
        (cons "cz-self-test/self-test-include.ss" "(define (included-proc y) y)\n")
        (cons "cz-self-test/one.sls" adapter-fixture-library)
        (cons "cz-self-test/main.sps" adapter-fixture-program)))


(define (json-field x key) (cond [(and (pair? x) (assq key x)) => cdr] [else #f]))

(define (fixture-span part) (text-span adapter-fixture-library part))

;; Each check names what it expects, so a failure says which construct the
;; installed Chez expands differently.
(define (adapter-facts-problem facts)
  (let* ([binders (vector->list (json-field facts 'binders))]
         [references (vector->list (json-field facts 'references))]
         [assignments (vector->list (json-field facts 'assignments))]
         [named (lambda (name) (filter (lambda (b) (equal? (vector-ref b 1) name)) binders))]
         [one (lambda (name) (let ([bs (named name)]) (and (fx= (length bs) 1) (car bs))))]
         [role? (lambda (b r) (and b (equal? (vector-ref b 5) r)))]
         [ordinal (lambda (b) (let ([k (vector-ref b 11)]) (and (vector? k) (list (vector-ref k 4) (vector-ref k 5)))))]
         [local-target (lambda (fact) (let ([t (vector-ref fact 3)]) (and (equal? (vector-ref t 0) "local") (vector-ref t 1))))]
         [reference-at (lambda (part)
                         (let ([s (fixture-span part)])
                           (and s (find (lambda (r) (and (eqv? (vector-ref r 0) 0) (eqv? (vector-ref r 1) (car s))))
                                        references))))]
         [binder-with-id (lambda (id) (find (lambda (b) (eqv? (vector-ref b 0) id)) binders))])
    (cond
      [(not (and (role? (one "count") "definition") (equal? (vector-ref (one "count") 6) "constant")
                 (equal? (ordinal (one "count")) '(0 1))))
       "count is not a keyed definition of a constant"]
      [(not (and (role? (one "f") "definition")
                 (equal? (vector-ref (one "f") 10) (vector (vector (vector "x") "rest")))))
       "f's signature is not (x . rest)"]
      [(not (let ([b (one "wrapped")])
              (and b (eq? (vector-ref b 10) 'null) (equal? (vector-ref b 15) (vector (vector (vector "first") "others")))
                   (equal? (vector-ref b 16) "text"))))
       "a procedure a macro wrapped does not have the parameters and the documentation written in its definition"]
      [(not (and (role? (one "x") "parameter") (role? (one "i") "parameter") (role? (one "loop") "letrec")
                 (role? (one "t") "let") (fx= (length (named "a")) 2)))
       "the roles of formals and local definitions are not the expected ones"]
      [(not (let ([tmps (named "tmp")])
              (and (fx= (length tmps) 2)
                   (equal? (list-sort (lambda (a b) (< (car a) (car b))) (map ordinal tmps)) '((0 2) (1 2)))
                   (equal? (vector-ref (car tmps) 3) (vector-ref (cadr tmps) 3)))))
       "the two definitions of tmp that one macro made do not have distinct ordinals"]
      [(not (let ([ks (named "k")])
              (and (fx= (length ks) 2)
                   (equal? (list-sort (lambda (a b) (< (car a) (car b))) (map ordinal ks)) '((0 2) (1 2))))))
       "the two k that two modules define do not have distinct ordinals"]
      [(not (let ([b (one "included-proc")]) (and b (fx> (vector-ref b 2) 0))))
       "a definition from an included file is not placed in that file"]
      [(not (let ([r (reference-at "two-id a")])
              (and r (equal? (vector-ref (vector-ref r 3) 0) "definition")
                   (let ([k (vector-ref (vector-ref r 3) 1)])
                     (and (equal? (vector-ref k 1) (vector "cz-self-test" "two"))
                          (equal? (vector-ref k 3) "id"))))))
       "a renamed import does not resolve to the definition it renames"]
      [(not (let* ([r (reference-at "cell-value (make-cell")] [b (and r (local-target r) (binder-with-id (local-target r)))])
              (and b (eq? (vector-ref b 3) 'null) (role? b "definition"))))
       "a record accessor is not a definition without a position"]
      [(not (exists (lambda (a) (eqv? (local-target a) (vector-ref (one "count") 0))) assignments))
       "the set! of count is not an assignment of count"]
      [(not (role? (one "strlen") "definition")) "the definition of a foreign procedure is missing"]
      [else #f])))
