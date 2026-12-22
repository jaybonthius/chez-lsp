(define (list-node? x) (and (node? x) (eq? (node-kind x) 'list)))

(define (head-name c x)
  (and (list-node? x)
       (let ([h (node-head-token x)]) (and h (eq? (token-kind h) 'symbol) (symbol-token-name c h)))))

(define (data-of x) (vector->list (node-data x)))

;; A datum comment is not code, so nothing in it is judged.
(define (list-nodes c)
  (let loop ([x (cst-root c)] [acc '()])
    (fold-left
      (lambda (acc child)
        (if (and (node? child) (not (eq? (node-kind child) 'datum-comment)))
            (loop child (if (eq? (node-kind child) 'list) (cons child acc) acc))
            acc))
      acc
      (vector->list (node-children x)))))

(define (forms-of c) (reverse (list-nodes c)))

;; A name is bound by a syntax-binding form when it is the form's second
;; datum, the first datum of that datum, or the first datum of a list in
;; it: this covers define-syntax, let-syntax and alias without knowing which
;; the form is, and a name taken wrongly only silences.
(define (syntax-bound-tokens x)
  (let ([data (data-of x)])
    (if (fx< (length data) 2)
        '()
        (let ([second (cadr data)])
          (cond
            [(token? second) (list second)]
            [(list-node? second)
             (let ([inner (data-of second)])
               (filter token?
                 (append
                   (if (and (pair? inner) (token? (car inner))) (list (car inner)) '())
                   (map (lambda (y) (and (list-node? y) (pair? (data-of y)) (car (data-of y)))) inner))))]
            [else '()])))))

;; A form that binds several macros, as let-syntax does, has a body that
;; is code, so only its binding list holds templates; the rest of a form
;; that names one macro is its transformer.
(define (transformer-span x)
  (let* ([data (data-of x)] [second (and (fx>= (length data) 2) (cadr data))])
    (cond
      [(not second) #f]
      [(or (token? second) (and (list-node? second) (pair? (data-of second)) (token? (car (data-of second)))))
       (cons (token-end (car data)) (node-end x))]
      [else (cons (node-start second) (node-end second))])))

(define-record-type keyword-context
  (nongenerative) (sealed #t)
  (fields input documented rebound transformers bound-starts))

(define (keyword-context-for input)
  (let* ([c (lint-input-cst input)] [f (lint-input-facts input)]
         [binding-forms (config-syntax-binding-forms (lint-input-config input))]
         [syntax-forms (filter (lambda (x) (let ([h (head-name c x)]) (and h (member h binding-forms))))
                               (list-nodes c))]
         [documented (make-hashtable string-hash string=?)]
         [rebound (make-hashtable string-hash string=?)]
         [bound-starts (make-eqv-hashtable)])
    (for-each
      (lambda (e)
        (let ([lib (environment-name-library e)])
          (when (and lib (documentation-for lib (environment-name-name e)))
            (hashtable-set! documented (environment-name-name e) lib))))
      (facts-environment-names f))
    (for-each
      (lambda (x)
        (for-each (lambda (tok) (when (memq (token-kind tok) '(symbol gensym))
                                  (hashtable-set! rebound (symbol-token-name c tok) #t)))
          (syntax-bound-tokens x)))
      syntax-forms)
    (vector-for-each
      (lambda (start)
        (when (exists (lambda (x)
                        (or (binder? x) (keyword-binder? x) (assignment? x)
                            (and (reference? x) (variable-target? (reference-target x)))))
                      (hashtable-ref (facts-at f) start '()))
          (hashtable-set! bound-starts start #t)))
      (hashtable-keys (facts-at f)))
    (make-keyword-context input documented rebound (filter values (map transformer-span syntax-forms)) bound-starts)))

;; An exported macro whose expansion holds identifiers made with
;; datum->syntax can give names this library's scope, and so reach any of
;; its definitions from text the analysis never sees. The identifier may
;; be made by any procedure the transformer calls: one whose text here
;; spells the standard datum->syntax, or one imported under a name that is
;; not the standard binding of that name, which may be datum->syntax
;; renamed or a procedure of another library that calls it, when the
;; transformer calls it at expand time rather than naming it in a
;; template.
(define (exports-identifier-maker? input)
  (let* ([c (lint-input-cst input)] [exported (exported-names c)]
         [names (facts-environment-names (lint-input-facts input))]
         [standard-maker? (let ([e (find (lambda (e) (string=? (environment-name-name e) "datum->syntax")) names)])
                            (and e (environment-name-library e) (documentation-for (environment-name-library e) "datum->syntax")))]
         [other-imports (let ([t (make-hashtable string-hash string=?)])
                          (for-each (lambda (e) (unless (environment-name-library e) (hashtable-set! t (environment-name-name e) #t)))
                            names)
                          t)]
         [binding-forms (config-syntax-binding-forms (lint-input-config input))]
         [macros (filter (lambda (x)
                           (and (transformer-span x)
                                (exists (lambda (tok) (and (memq (token-kind tok) '(symbol gensym))
                                                           (member (symbol-token-name c tok) exported)))
                                        (syntax-bound-tokens x))))
                         (filter (lambda (x) (let ([h (head-name c x)]) (and h (member h binding-forms)))) (list-nodes c)))]
         [transformers (map transformer-span macros)]
         [maker-call? (lambda (tok)
                        (and (eq? (token-kind tok) 'symbol) (not (cst-quoted-data? c tok))
                             (let ([name (symbol-token-name c tok)])
                               (or (and standard-maker? (string=? name "datum->syntax"))
                                   (and (hashtable-contains? other-imports name)
                                        (in-spans? transformers (token-start tok))
                                        (not (cst-syntax-template? c tok))
                                        (not (exists (lambda (n) (member (head-name c n) '("syntax-rules" "identifier-syntax")))
                                                     (cst-path-at c (token-start tok)))))))))])
    (and (pair? macros) (exists maker-call? (vector->list (cst-tokens c))))))

(define (in-spans? spans offset) (exists (lambda (s) (fx<= (car s) offset (fx- (cdr s) 1))) spans))

;; A stock analysis leaves no fact for a keyword, so a token is taken for
;; the documented binding of its name when the text's imports give that
;; binding to the name and nothing in the text could have rebound it: no
;; variable fact at the token, no syntax-binding form binding the name,
;; outside quoted data, templates and transformers, in a form that
;; expanded completely. A patched analysis's keyword facts are not used,
;; so czlint and the server agree.
(define (standard-keyword? ctx tok name)
  (let* ([input (keyword-context-input ctx)] [c (lint-input-cst input)])
    (and (token? tok) (eq? (token-kind tok) 'symbol)
         (string=? (symbol-token-name c tok) name)
         (hashtable-contains? (keyword-context-documented ctx) name)
         (not (hashtable-contains? (keyword-context-rebound ctx) name))
         (not (hashtable-contains? (keyword-context-bound-starts ctx) (token-start tok)))
         (not (in-spans? (keyword-context-transformers ctx) (token-start tok)))
         (in-spans? (facts-completed-forms (lint-input-facts input)) (token-start tok))
         (not (cst-quoted-data? c tok))
         (not (cst-syntax-template? c tok)))))

(define (keyword-forms ctx name)
  (filter (lambda (x) (let ([h (node-head-token x)]) (and h (standard-keyword? ctx h name))))
          (forms-of (lint-input-cst (keyword-context-input ctx)))))

(define (with-facts input kinds proc)
  (if (and (lint-input-facts input) (memq (lint-input-kind input) kinds))
      (proc)
      '()))

(define all-kinds '(library program script))

(define (finding rule start end message)
  (make-diagnostic rule (severity warning) start end message '() (diagnostic-tag-set)))

(define (span-of x) (if (token? x) (cons (token-start x) (token-end x)) (cons (node-start x) (node-end x))))

;; A rule about a standard procedure judges a call the expander resolved
;; to that procedure whose head the user wrote and whose arguments are
;; exactly the list's data, each call once although a library body is
;; expanded twice.
(define (primitive-calls input names)
  (let ([f (lint-input-facts input)] [c (lint-input-cst input)] [path (lint-input-path input)]
        [seen (make-hashtable equal-hash equal?)])
    (filter
      (lambda (k)
        (and (symbol? (call-callee k)) (memq (call-callee k) names)
             (call-head-start k) (string=? (call-path k) path)
             (let ([node (cst-node-at-span c (call-start k) (call-end k))])
               (and (list-node? node) (fx= (fx- (vector-length (node-data node)) 1) (call-argument-count k))))
             (not (hashtable-ref seen (cons (call-start k) (call-end k)) #f))
             (begin (hashtable-set! seen (cons (call-start k) (call-end k)) #t) #t)))
      (facts-calls f))))

;; The datum written at an argument's place, which a rule checks as well
;; as the expansion's view, so a literal a macro supplied is never taken
;; for one the user wrote.
(define (call-argument-datum input k i)
  (list-ref (data-of (cst-node-at-span (lint-input-cst input) (call-start k) (call-end k))) (fx+ i 1)))

(define (written-literal? c x)
  (cond
    [(token? x) (and (memq (token-kind x) '(string number character boolean)) #t)]
    [(eq? (node-kind x) 'abbreviation) (eq? (token-subkind (vector-ref (node-children x) 0)) 'quote)]
    [(list-node? x) (eq? (token-subkind (vector-ref (node-children x) 0)) 'bytevector)]
    [else #f]))

(define (literal-argument input k i kinds)
  (let ([a (list-ref (call-arguments k) i)])
    (and (pair? a) (eq? (car a) 'literal) (memq (cdr a) kinds)
         (written-literal? (lint-input-cst input) (call-argument-datum input k i))
         (cdr a))))

(define (token-value c tok)
  (guard (e [#t (values #f #f)])
    (let ([x (read (open-string-input-port (token-text c tok)))])
      (if (eof-object? x) (values #f #f) (values #t x)))))

;; Chez's format directives, with optional parameters, as the message of
;; error and its kin shows them unformatted. A ~ before anything else, as
;; in a path, is not one, and neither is an upper-case one, which in a
;; message names a directive, as an implementation of format does.
(define (format-directive s)
  (let ([n (string-length s)])
    (let loop ([i 0])
      (cond
        [(fx>= i n) #f]
        [(char=? (string-ref s i) #\~)
         (let skip ([j (fx+ i 1)])
           (cond
             [(fx= j n) #f]
             [(or (char-numeric? (string-ref s j)) (char=? (string-ref s j) #\,)) (skip (fx+ j 1))]
             [(memv (string-ref s j) '(#\a #\s #\d #\b #\o #\x #\c #\e #\f #\g #\%))
              (substring s i (fx+ j 1))]
             [else (loop (fx+ i 1))]))]
        [else (loop (fx+ i 1))]))))

(define unformatted-message-procedures '(error assertion-violation warning syntax-violation))

(define (error-format-directive-findings input)
  (with-facts input all-kinds
    (lambda ()
      (let ([c (lint-input-cst input)])
        (filter values
          (map (lambda (k)
                 (and (fx>= (call-argument-count k) 2)
                      (literal-argument input k 1 '(string))
                      (let ([x (call-argument-datum input k 1)])
                        (let-values ([(ok? s) (token-value c x)])
                          (let ([d (and ok? (string? s) (format-directive s))])
                            (and d
                                 (finding 'error-format-directive (token-start x) (token-end x)
                                   (format "~a does not format its message, so ~a is shown as written; ~a"
                                     (call-callee k) d
                                     (if (eq? (call-callee k) 'syntax-violation)
                                         "build the message with format"
                                         (format "use ~af or pass the value as an irritant" (call-callee k)))))))))))
               (primitive-calls input unformatted-message-procedures)))))))

;; Each of these changes the object its first argument names.
(define mutating-procedures
  '(set-car! set-cdr! string-set! string-fill! string-truncate! vector-set! vector-fill! vector-set-fixnum!
    vector-sort! bytevector-fill! bytevector-truncate! bytevector-u8-set! bytevector-s8-set!
    bytevector-u16-set! bytevector-s16-set! bytevector-u32-set! bytevector-s32-set!
    bytevector-u64-set! bytevector-s64-set! bytevector-uint-set! bytevector-sint-set!
    bytevector-ieee-single-set! bytevector-ieee-double-set!
    bytevector-u16-native-set! bytevector-s16-native-set! bytevector-u32-native-set! bytevector-s32-native-set!
    bytevector-u64-native-set! bytevector-s64-native-set!
    bytevector-ieee-single-native-set! bytevector-ieee-double-native-set!))

(define (literal-mutation-findings input)
  (with-facts input all-kinds
    (lambda ()
      (filter values
        (map (lambda (k)
               (and (fx>= (call-argument-count k) 1)
                    (let ([kind (literal-argument input k 0 '(string pair vector bytevector))])
                      (and kind
                           (let ([span (span-of (call-argument-datum input k 0))])
                             (finding 'literal-mutation (car span) (cdr span)
                               (format "~a changes a literal ~a, a constant that every run of this code shares; build a fresh one instead"
                                 (call-callee k) kind)))))))
             (primitive-calls input mutating-procedures))))))

(define identity-comparisons
  '((eq? 0 1) (memq 0) (assq 0) (remq 0)
    (eq-hashtable-ref 1) (eq-hashtable-set! 1) (eq-hashtable-contains? 1) (eq-hashtable-update! 1)
    (eq-hashtable-delete! 1) (eq-hashtable-cell 1)))

;; Chez makes every empty string, vector and bytevector one object, so
;; comparing with an empty one by identity is exact.
(define (empty-literal? c x)
  (let ([text (text-substring (cst-text c) (car (span-of x)) (cdr (span-of x)))])
    (guard (e [#t #f])
      (let ([v (read (open-string-input-port text))])
        (let ([v (if (and (pair? v) (eq? (car v) 'quote) (pair? (cdr v))) (cadr v) v)])
          (or (equal? v "") (equal? v '#()) (equal? v #vu8())))))))

(define (eq-on-literal-findings input)
  (with-facts input all-kinds
    (lambda ()
      (apply append
        (map (lambda (k)
               (filter values
                 (map (lambda (i)
                        (and (fx< i (call-argument-count k))
                             (let ([kind (literal-argument input k i '(string flonum bignum pair vector bytevector))])
                               (and kind (not (empty-literal? (lint-input-cst input) (call-argument-datum input k i)))
                                    (let ([span (span-of (call-argument-datum input k i))])
                                      (finding 'eq-on-literal (car span) (cdr span)
                                        (format "~a compares a literal ~a by identity, which is unspecified; compare with equal? or eqv?"
                                          (call-callee k) kind)))))))
                      (cdr (assq (call-callee k) identity-comparisons)))))
             (primitive-calls input (map car identity-comparisons)))))))

;; The keys of a clause are its first datum's elements, or that datum
;; alone where Chez's case takes a single key; an else clause has none.
(define (case-clause-keys ctx x)
  (if (not (list-node? x))
      '()
      (let ([data (data-of x)])
        (cond
          [(null? data) '()]
          [(list-node? (car data)) (data-of (car data))]
          [(standard-keyword? ctx (car data) "else") '()]
          [else (list (car data))]))))

;; Only keys whose value is plain are compared; a compound key or one that
;; does not read is never called a duplicate.
(define (key-value c x)
  (cond
    [(not (token? x)) (values #f #f)]
    [(eq? (token-kind x) 'symbol) (values #t (string->symbol (symbol-token-name c x)))]
    [(memq (token-kind x) '(number character string boolean)) (token-value c x)]
    [else (values #f #f)]))

(define (duplicate-case-datum-findings input)
  (with-facts input all-kinds
    (lambda ()
      (let* ([ctx (keyword-context-for input)] [c (lint-input-cst input)])
        (apply append
          (map (lambda (x)
                 (let* ([lib (hashtable-ref (keyword-context-documented ctx) "case" #f)]
                        [same? (if (equal? lib '(rnrs)) eqv? equal?)])
                   (let loop ([clauses (cddr (data-of x))] [earlier '()] [acc '()])
                     (if (null? clauses)
                         (reverse acc)
                         (let* ([keys (filter values
                                        (map (lambda (k) (let-values ([(ok? v) (key-value c k)]) (and ok? (cons k v))))
                                             (case-clause-keys ctx (car clauses))))]
                                [found (filter (lambda (kv) (exists (lambda (e) (same? (cdr e) (cdr kv))) earlier)) keys)])
                           (loop (cdr clauses) (append keys earlier)
                             (append (reverse
                                       (map (lambda (kv)
                                              (finding 'duplicate-case-datum (token-start (car kv)) (token-end (car kv))
                                                (format "~a is a key of an earlier clause of this case, so this clause is never chosen for it"
                                                  (token-text c (car kv)))))
                                            found))
                                     acc)))))))
               (keyword-forms ctx "case")))))))

(define (line-number t offset) (fx+ 1 (text-offset-line t offset)))

;; Definitions a macro made are not named in a top-level form's own name
;; position, and set! names its variable there too, so only a site under
;; the documented define counts.
(define (script-definition-sites ctx)
  (let* ([input (keyword-context-input ctx)] [c (lint-input-cst input)])
    (filter values
      (map (lambda (x)
             (and (list-node? x) (standard-keyword? ctx (node-head-token x) "define")
                  (fx> (vector-length (node-data x)) 1)
                  (let ([second (vector-ref (node-data x) 1)])
                    (cond
                      [(token? second) second]
                      [(and (list-node? second) (pair? (data-of second)) (token? (car (data-of second))))
                       (car (data-of second))]
                      [else #f]))))
           (map top-level-form-node (vector->list (cst-top-level-forms c)))))))

(define chez-scheme-names
  (let ([names (make-hashtable string-hash string=?)])
    (for-each (lambda (s) (hashtable-set! names (symbol->string s) #t))
      (environment-symbols (environment '(chezscheme))))
    names))

;; Chez rejects both in a library and a top-level program, so only a
;; script, whose definitions are assignments to the interaction
;; environment, is judged.
(define (top-level-redefinition-findings input)
  (with-facts input '(script)
    (lambda ()
      (let* ([ctx (keyword-context-for input)] [c (lint-input-cst input)] [t (cst-text c)] [path (lint-input-path input)]
             [sites (let ([starts (make-eqv-hashtable)])
                      (for-each (lambda (b) (when (and (eq? (binder-role b) 'top-level) (binder-start b) (string=? (binder-path b) path))
                                              (hashtable-set! starts (binder-start b) #t)))
                        (facts-binders (lint-input-facts input)))
                      (filter (lambda (tok) (hashtable-contains? starts (token-start tok))) (script-definition-sites ctx)))]
             [first-site (make-hashtable string-hash string=?)])
        (filter values
          (map (lambda (tok)
                 (let* ([name (symbol-token-name c tok)] [earlier (hashtable-ref first-site name #f)])
                   (cond
                     [earlier
                      (finding 'top-level-redefinition (token-start tok) (token-end tok)
                        (format "~a is defined again, replacing its definition at line ~a" name (line-number t (token-start earlier))))]
                     [else
                      (hashtable-set! first-site name tok)
                      (and (hashtable-contains? chez-scheme-names name)
                           (finding 'top-level-redefinition (token-start tok) (token-end tok)
                             (format "this definition replaces Chez Scheme's ~a for all code that runs after it" name)))])))
               sites))))))

;; A macro defined in a script is used by the files that load it, and one
;; in a library whose exports come from text the analysis cannot see may
;; be used there, so neither is judged; a use in an included file counts.
(define (unused-macro-findings input)
  (with-facts input '(library program)
    (lambda ()
      (let* ([c (lint-input-cst input)] [f (lint-input-facts input)] [config (lint-input-config input)]
             [defining (filter (lambda (h) (member h (config-syntax-binding-forms config))) (config-definition-forms config))]
             [ctx (keyword-context-for input)]
             [by-name (tokens-by-name c)]
             [candidates
              (filter values
                (map (lambda (x)
                       (let ([data (data-of x)])
                         (and (fx>= (length data) 2)
                              (not (in-spans? (keyword-context-transformers ctx) (node-start x)))
                              (not (cst-syntax-template? c (car data)))
                              (not (cst-quoted-data? c (car data)))
                              (let ([name (cond
                                            [(token? (cadr data)) (cadr data)]
                                            [(and (list-node? (cadr data)) (pair? (data-of (cadr data))) (token? (car (data-of (cadr data)))))
                                             (car (data-of (cadr data)))]
                                            [else #f])])
                                (and name (eq? (token-kind name) 'symbol)
                                     (let ([n (symbol-token-name c name)])
                                       (and (fx= (length (hashtable-ref by-name n '())) 1)
                                            (not (intentionally-unused? input n))
                                            name)))))))
                     (filter (lambda (x) (let ([h (head-name c x)]) (and h (member h defining)))) (list-nodes c))))])
        (if (or (null? candidates) (not (exports-in-text? input)) (not (every-export-written? c (facts-imports f))))
            '()
            (let ([elsewhere (other-file-names f (lint-input-path input))])
              (filter values
                (map (lambda (tok)
                       (let ([n (symbol-token-name c tok)])
                         (and (not (hashtable-contains? elsewhere n))
                              (make-diagnostic 'unused-macro (severity warning) (token-start tok) (token-end tok)
                                (format "~a is defined but never used" n) '() (diagnostic-tag-set unnecessary)))))
                     candidates))))))))

(define (other-file-names f path)
  (let ([names (make-hashtable string-hash string=?)])
    (for-each
      (lambda (file)
        (unless (string=? (car file) path)
          (let ([c (read-cst (cdr file) (make-reader-mode (syntax-mode chezscheme) (fold-mode no-fold)))])
            (vector-for-each
              (lambda (tok) (when (memq (token-kind tok) '(symbol gensym)) (hashtable-set! names (symbol-token-name c tok) #t)))
              (cst-tokens c)))))
      (filter cdr (facts-file-texts f)))
    names))

(define local-roles '(let letrec parameter values))

(define (shadowed-standard-name-findings input)
  (with-facts input all-kinds
    (lambda ()
      (let* ([ctx (keyword-context-for input)] [path (lint-input-path input)] [groups (make-hashtable equal-hash equal?)])
        (define (standard-procedure? b)
          (and (memq (binder-role b) local-roles)
               (let* ([lib (hashtable-ref (keyword-context-documented ctx) (binder-name b) #f)]
                      [d (and lib (documentation-for lib (binder-name b)))])
                 (and d (string=? (documentation-category d) "procedure")))))
        (for-each
          (lambda (b)
            (when (and (binder-start b) (string=? (binder-path b) path))
              (hashtable-update! groups (cons (binder-start b) (binder-end b)) (lambda (l) (cons b l)) '())))
          (facts-binders (lint-input-facts input)))
        (filter values
          (map (lambda (span)
                 (let ([group (hashtable-ref groups span '())])
                   (and (for-all standard-procedure? group)
                        (let ([name (binder-name (car group))])
                          (finding 'shadowed-standard-name (car span) (cdr span)
                            (format "~a shadows the standard procedure ~a, so a call of ~a in its scope calls this binding instead" name name name))))))
               (list-sort (lambda (a b) (fx< (car a) (car b))) (vector->list (hashtable-keys groups)))))))))

(define (catch-all-guard-findings input)
  (with-facts input all-kinds
    (lambda ()
      (let* ([ctx (keyword-context-for input)] [c (lint-input-cst input)])
        (apply append
          (map (lambda (x)
                 (let ([data (data-of x)])
                   (if (and (fx>= (length data) 2) (list-node? (cadr data)))
                       (filter values
                         (map (lambda (clause)
                                (and (list-node? clause) (pair? (data-of clause))
                                     (let ([test (car (data-of clause))])
                                       (and (token? test)
                                            (or (standard-keyword? ctx test "else")
                                                (and (eq? (token-kind test) 'boolean)
                                                     (let-values ([(ok? v) (token-value c test)]) (and ok? (eq? v #t)))))
                                            (finding 'catch-all-guard (node-start clause) (node-end clause)
                                              "this clause catches every condition, so a bug becomes a default; name the conditions it can handle")))))
                              (cdr (data-of (cadr data)))))
                       '())))
               (keyword-forms ctx "guard")))))))

(define (boolean-value c x)
  (and (token? x) (eq? (token-kind x) 'boolean)
       (let-values ([(ok? v) (token-value c x)]) (and ok? (if v 'true 'false)))))

(define (if-findings input rule judge)
  (with-facts input all-kinds
    (lambda ()
      (let ([ctx (keyword-context-for input)])
        (filter values
          (map (lambda (x)
                 (let ([message (judge ctx (data-of x))])
                   (and message
                        (make-diagnostic rule (severity hint) (node-start x) (node-end x) message '() (diagnostic-tag-set)))))
               (keyword-forms ctx "if")))))))

(define (if-to-when-findings input)
  (if-findings input 'if-to-when
    (lambda (ctx data) (and (fx= (length data) 3) "an if without an else branch is clearer as when"))))

(define (if-boolean-findings input)
  (if-findings input 'if-boolean
    (lambda (ctx data)
      (and (fx= (length data) 4)
           (let* ([c (lint-input-cst (keyword-context-input ctx))]
                  [arms (list (boolean-value c (caddr data)) (boolean-value c (cadddr data)))])
             (cond
               [(equal? arms '(true false)) "(if c #t #f) is c, when c is a boolean"]
               [(equal? arms '(false true)) "(if c #f #t) is (not c)"]
               [else #f]))))))

(define (if-begin-findings input)
  (if-findings input 'if-begin
    (lambda (ctx data)
      (and (memv (length data) '(3 4))
           (exists (lambda (arm) (and (list-node? arm) (standard-keyword? ctx (node-head-token arm) "begin")))
                   (cddr data))
           "a begin in an arm of an if is clearer as cond"))))

(define (old-define-record-findings input)
  (with-facts input all-kinds
    (lambda ()
      (let ([ctx (keyword-context-for input)])
        (map (lambda (x)
               (let ([h (node-head-token x)])
                 (make-diagnostic 'old-define-record (severity hint) (token-start h) (token-end h)
                   "define-record is Chez's older form; define-record-type is the R6RS one" '() (diagnostic-tag-set))))
             (keyword-forms ctx "define-record"))))))

(define (mutex-pairing-findings input)
  (with-facts input all-kinds
    (lambda ()
      (map (lambda (k)
             (finding 'mutex-pairing (call-start k) (call-end k)
               "a mutex taken with mutex-acquire stays held when the code before mutex-release raises; use with-mutex"))
           (primitive-calls input '(mutex-acquire))))))

(define (thread-hazards-findings input)
  (with-facts input all-kinds
    (lambda ()
      (let* ([ctx (keyword-context-for input)] [c (lint-input-cst input)])
        (append
          (map (lambda (k)
                 (finding 'thread-hazards (call-start k) (call-end k)
                   (case (call-callee k)
                     [(make-parameter) "a parameter made with make-parameter is shared by every thread; use make-thread-parameter"]
                     [else "call/1cc's continuation must not be invoked from another thread or after the call returns"])))
               (primitive-calls input '(make-parameter call/1cc)))
          (filter values
            (map (lambda (x)
                   (let ([data (data-of x)])
                     (and (fx>= (length data) 4)
                          (not (exists (lambda (y) (and (token? y) (eq? (token-kind y) 'symbol)
                                                        (string=? (symbol-token-name c y) "__collect_safe")))
                                       (list-head (cdr data) (fx- (length data) 4))))
                          (finding 'thread-hazards (node-start x) (node-end x)
                            "a foreign call without __collect_safe holds up every other thread's garbage collection until it returns; declare it __collect_safe if it may block"))))
                 (keyword-forms ctx "foreign-procedure"))))))))
