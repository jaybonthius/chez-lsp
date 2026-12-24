(library (lsp facts)
  (export
    ;; facts of one analysis
    decode-facts facts? facts-path facts-text-hash facts-library-name facts-completed-forms
    facts-binders facts-keyword-binders facts-references facts-assignments facts-calls facts-imports
    facts-environment-names facts-macro-navigation facts-at facts-binder facts-file-texts
    macro-navigation macro-navigation-set
    ;; binders and references
    binder? binder-id binder-name binder-path binder-start binder-end binder-role binder-init
    binder-scope-start binder-scope-end binder-origin binder-signature binder-key binder-reads binder-writes
    binder-macro? binder-parameters binder-documentation
    keyword-binder? keyword-binder-id keyword-binder-name keyword-binder-path keyword-binder-start
    keyword-binder-end keyword-binder-role keyword-binder-origin keyword-binder-key keyword-binder-kind
    reference? reference-path reference-start reference-end reference-target
    assignment? assignment-path assignment-start assignment-end assignment-target-start assignment-target-end
    assignment-target
    call? call-path call-start call-end call-head-start call-head-end call-callee call-arguments call-argument-count
    origin? origin-path origin-start origin-end
    ;; definition keys
    definition-key? definition-key-path definition-key-library definition-key-kind definition-key-name
    definition-key-ordinal definition-key-name-count definition-key-hash definition-key-start
    definition-key-end definition-key-generated? definition-key=? target-identity
    ;; imports and environment names
    library-import? library-import-library library-import-path library-import-spec-start library-import-spec-end
    library-import-names
    environment-name? environment-name-name environment-name-library
    facts-defined-names facts-imported-names imported-names-library imported-names-names
    imported-name-name imported-name-keyword? imported-name-parameters
    &bad-facts make-bad-facts bad-facts?)
  (import (chezscheme) (analysis text) (analysis reader))

  (define-enumeration macro-navigation (patched stock) macro-navigation-set)

  (define-condition-type &bad-facts &error make-bad-facts bad-facts?)

  (define (bad fmt . args)
    (raise (condition (make-bad-facts) (make-who-condition 'decode-facts)
             (make-message-condition (apply format fmt args)))))

  (define-record-type origin (nongenerative) (sealed #t) (fields path start end))

  ;; The signature is what the expansion proves. The written signature is
  ;; that of a procedure a macro wrapped, which may accept other arguments,
  ;; so no finding rests on it.
  ;; macro? is true for a binding made in transformer code or by a
  ;; template, which shows what it changes where the macro is used.
  (define-record-type binder
    (nongenerative) (sealed #t)
    (fields id name path start end role init scope-start scope-end origin signature key reads writes macro?
            written-signature documentation))

  (define (binder-parameters b) (or (binder-signature b) (binder-written-signature b)))

  (define-record-type keyword-binder
    (nongenerative) (sealed #t)
    (fields id name path start end role origin key kind))

  (define-record-type reference (nongenerative) (sealed #t) (fields path start end target))

  (define-record-type assignment
    (nongenerative) (sealed #t)
    (fields path start end target-start target-end target))

  (define-record-type call
    (nongenerative) (sealed #t)
    (fields path start end head-start head-end callee arguments))

  (define (call-argument-count k) (length (call-arguments k)))

  (define-record-type definition-key
    (nongenerative) (sealed #t)
    (fields path library kind name ordinal name-count hash start end generated?))

  (define-record-type library-import (nongenerative) (sealed #t) (fields library path spec-start spec-end names))

  (define-record-type environment-name (nongenerative) (sealed #t) (fields name library))

  (define-record-type imported-names (nongenerative) (sealed #t) (fields library names))
  (define-record-type imported-name (nongenerative) (sealed #t) (fields name keyword? parameters))

  (define-record-type facts
    (nongenerative) (sealed #t)
    (fields path text-hash library-name completed-forms binders keyword-binders references assignments calls
            imports environment-names defined-names imported-names macro-navigation at by-id file-texts))

  (define (facts-binder f id) (hashtable-ref (facts-by-id f) id #f))

  ;; Identity is the path, library, kind, name and ordinal. A key computed
  ;; from one text of a file joins one computed from another text only for
  ;; a name defined once in each, because an edit that adds a definition of
  ;; the name before another shifts the ordinals.
  (define (definition-key=? a b)
    (and (string=? (definition-key-path a) (definition-key-path b))
         (equal? (definition-key-library a) (definition-key-library b))
         (eq? (definition-key-kind a) (definition-key-kind b))
         (string=? (definition-key-name a) (definition-key-name b))
         (eqv? (definition-key-ordinal a) (definition-key-ordinal b))
         (or (string=? (definition-key-hash a) (definition-key-hash b))
             (and (eqv? (definition-key-name-count a) 1) (eqv? (definition-key-name-count b) 1)))))

  ;; A binder's id is fresh in every run, so across two analyses a local
  ;; binding is known by its token, or by the macro use that made it.
  (define (target-identity t)
    (cond
      [(definition-key? t)
       (list 'key (definition-key-path t) (definition-key-library t) (definition-key-kind t)
             (definition-key-name t) (definition-key-ordinal t))]
      [(and (binder? t) (binder-key t)) (target-identity (binder-key t))]
      [(and (keyword-binder? t) (keyword-binder-key t)) (target-identity (keyword-binder-key t))]
      [(binder? t)
       (list 'local (binder-path t) (or (binder-start t) (let ([o (binder-origin t)]) (and o (origin-start o)))) (binder-name t))]
      [(keyword-binder? t)
       (list 'local (keyword-binder-path t) (or (keyword-binder-start t) (let ([o (keyword-binder-origin t)]) (and o (origin-start o))))
             (keyword-binder-name t))]
      [(symbol? t) (list 'primitive t)]
      [else (list 'builtin)]))

  (define (json-ref x key)
    (cond [(and (pair? x) (assq key x)) => cdr] [else (bad "the facts have no ~a" key)]))

  (define (vector-of x what)
    (unless (vector? x) (bad "~a is not a list" what))
    (vector->list x))

  (define (offset? x) (and (fixnum? x) (fx>= x 0)))
  (define (null->false x) (if (eq? x 'null) #f x))

  (define (string-list x) (and (vector? x) (for-all string? (vector->list x)) (vector->list x)))

  ;; Facts in a file whose text is not known cannot be checked against its
  ;; tokens, so they are not kept.
  (define (decode-facts json path t c files macro)
    (let* ([file-info (lambda (i)
                        (unless (and (fixnum? i) (fx>= i 0) (fx< i (vector-length files)))
                          (bad "file ~s is not in the result" i))
                        (vector-ref files i))]
           [file-path (lambda (i) (vector-ref (file-info i) 0))]
           [file-text (lambda (i) (vector-ref (file-info i) 2))]
           [file-cst (lambda (i) (let ([thunk (vector-ref (file-info i) 3)]) (and thunk (thunk))))]
           [check-span (lambda (i start end)
                         (let ([text (file-text i)])
                           (unless (and (offset? start) (offset? end) (fx<= start end)
                                        (or (not text) (fx<= end (text-length text))))
                             (bad "the span ~s ~s ~s lies outside its file" i start end))))]
           [symbol-token (lambda (i start end)
                           (let ([cst (file-cst i)])
                             (and cst
                                  (let ([tok (cst-token-at cst start)])
                                    (and tok (fx= (token-start tok) start) (fx= (token-end tok) end)
                                         (memq (token-kind tok) '(symbol gensym primitive))
                                         tok)))))]
           [token-name (lambda (i tok) (symbol-token-name (file-cst i) tok))]
           [list-node? (lambda (i start end)
                         (let ([cst (file-cst i)])
                           (and cst (let ([n (cst-node-at-span cst start end)]) (and n (node? n) (eq? (node-kind n) 'list))))))]
           [decode-origin (lambda (o)
                            (and (vector? o) (fx= (vector-length o) 3)
                                 (begin
                                   (check-span (vector-ref o 0) (vector-ref o 1) (vector-ref o 2))
                                   (and (list-node? (vector-ref o 0) (vector-ref o 1) (vector-ref o 2))
                                        (make-origin (file-path (vector-ref o 0)) (vector-ref o 1) (vector-ref o 2))))))]
           [decode-key (lambda (k)
                         (unless (and (vector? k) (fx= (vector-length k) 9)) (bad "a key ~s is malformed" k))
                         (let ([i (vector-ref k 0)] [start (null->false (vector-ref k 6))] [end (null->false (vector-ref k 7))])
                           (when start (check-span i start end))
                           (unless (and (string? (vector-ref k 3)) (fixnum? (vector-ref k 4)) (fixnum? (vector-ref k 5))
                                        (member (vector-ref k 2) '("variable" "keyword")))
                             (bad "a key ~s is malformed" k))
                           (make-definition-key (file-path i)
                             (and (vector? (vector-ref k 1)) (map string->symbol (string-list (vector-ref k 1))))
                             (string->symbol (vector-ref k 2)) (vector-ref k 3) (vector-ref k 4) (vector-ref k 5)
                             (vector-ref (file-info i) 1) start end (eq? (vector-ref k 8) #t))))]
           [decode-signature (lambda (sig)
                               (and (vector? sig)
                                    (map (lambda (cl) (cons (string-list (vector-ref cl 0)) (null->false (vector-ref cl 1))))
                                         (vector->list sig))))]
           [ids (make-eqv-hashtable)]
           [binders
            (filter values
              (map (lambda (b)
                     (unless (and (vector? b) (fx= (vector-length b) 17) (fixnum? (vector-ref b 0)) (string? (vector-ref b 1)))
                       (bad "a binder ~s is malformed" b))
                     (when (hashtable-contains? ids (vector-ref b 0)) (bad "binder id ~s is used twice" (vector-ref b 0)))
                     (let* ([i (vector-ref b 2)] [start (null->false (vector-ref b 3))] [end (null->false (vector-ref b 4))]
                            [tok (and start (begin (check-span i start end) (symbol-token i start end)))]
                            [kept? (and (file-text i)
                                        (or (not start)
                                            (and tok (string=? (token-name i tok) (vector-ref b 1)))))]
                            [binder (make-binder (vector-ref b 0) (vector-ref b 1) (file-path i) (and kept? start) (and kept? end)
                                      (string->symbol (vector-ref b 5)) (and (string? (vector-ref b 6)) (string->symbol (vector-ref b 6)))
                                      (null->false (vector-ref b 7)) (null->false (vector-ref b 8))
                                      (decode-origin (vector-ref b 9))
                                      (decode-signature (vector-ref b 10))
                                      (and (vector? (vector-ref b 11)) (decode-key (vector-ref b 11)))
                                      (vector-ref b 12) (vector-ref b 13) (eq? (vector-ref b 14) #t)
                                      (decode-signature (vector-ref b 15)) (and (string? (vector-ref b 16)) (vector-ref b 16)))])
                       (hashtable-set! ids (vector-ref b 0) (and kept? binder))
                       (and kept? binder)))
                   (vector-of (json-ref json 'binders) "binders")))]
           [keyword-binders
            (filter values
              (map (lambda (b)
                     (unless (and (vector? b) (fx= (vector-length b) 9) (fixnum? (vector-ref b 0)) (string? (vector-ref b 1))
                                  (member (vector-ref b 8) '("macro" "module")))
                       (bad "a keyword binder ~s is malformed" b))
                     (when (hashtable-contains? ids (vector-ref b 0)) (bad "binder id ~s is used twice" (vector-ref b 0)))
                     (let* ([i (vector-ref b 2)] [start (null->false (vector-ref b 3))] [end (null->false (vector-ref b 4))]
                            [tok (and start (begin (check-span i start end) (symbol-token i start end)))]
                            [kept? (and (file-text i) (or (not start) (and tok (string=? (token-name i tok) (vector-ref b 1)))))]
                            [binder (make-keyword-binder (vector-ref b 0) (vector-ref b 1) (file-path i) start end
                                      (string->symbol (vector-ref b 5)) (decode-origin (vector-ref b 6))
                                      (and (vector? (vector-ref b 7)) (decode-key (vector-ref b 7)))
                                      (string->symbol (vector-ref b 8)))])
                       (hashtable-set! ids (vector-ref b 0) (and kept? binder))
                       (and kept? binder)))
                   (vector-of (json-ref json 'keywordBinders) "keyword binders")))]
           [target (lambda (t)
                     (unless (and (vector? t) (fx>= (vector-length t) 1)) (bad "a target ~s is malformed" t))
                     (let ([kind (vector-ref t 0)])
                       (cond
                         [(equal? kind "local")
                          (unless (hashtable-contains? ids (vector-ref t 1)) (bad "no binder has id ~s" (vector-ref t 1)))
                          (or (hashtable-ref ids (vector-ref t 1) #f) 'dropped)]
                         [(equal? kind "definition") (decode-key (vector-ref t 1))]
                         [(equal? kind "primitive") (string->symbol (vector-ref t 1))]
                         [(equal? kind "builtin") 'builtin]
                         [else (bad "a target ~s is malformed" t)])))]
           [references
            (filter values
              (map (lambda (r)
                     (unless (and (vector? r) (fx= (vector-length r) 4)) (bad "a reference ~s is malformed" r))
                     (let* ([i (vector-ref r 0)] [start (vector-ref r 1)] [end (vector-ref r 2)]
                            [tg (begin (check-span i start end) (target (vector-ref r 3)))]
                            [tok (symbol-token i start end)])
                       (and tok (not (eq? tg 'dropped))
                            (or (not (or (binder? tg) (keyword-binder? tg)))
                                (string=? (token-name i tok) (if (binder? tg) (binder-name tg) (keyword-binder-name tg))))
                            (make-reference (file-path i) start end tg))))
                   (vector-of (json-ref json 'references) "references")))]
           [assignments
            (filter values
              (map (lambda (a)
                     (unless (and (vector? a) (fx= (vector-length a) 4)) (bad "an assignment ~s is malformed" a))
                     (let* ([i (vector-ref a 0)] [start (vector-ref a 1)] [end (vector-ref a 2)]
                            [tg (begin (check-span i start end) (target (vector-ref a 3)))]
                            [name (cond [(binder? tg) (binder-name tg)] [(definition-key? tg) (definition-key-name tg)] [else #f])]
                            [cst (file-cst i)]
                            [form (and cst (cst-node-at-span cst start end))])
                       (and name (not (eq? tg 'dropped))
                            (let ([candidates
                                   (if (and form (node? form))
                                       (filter (lambda (x) (and (token? x) (eq? (token-kind x) 'symbol)
                                                                (string=? (symbol-token-name cst x) name)))
                                               (cdr (vector->list (node-data form))))
                                       '())])
                              (if (fx= (length candidates) 1)
                                  (make-assignment (file-path i) start end (token-start (car candidates)) (token-end (car candidates)) tg)
                                  (make-assignment (file-path i) start end #f #f tg))))))
                   (vector-of (json-ref json 'assignments) "assignments")))]
           [argument (lambda (a)
                       (cond
                         [(and (vector? a) (fx= (vector-length a) 2) (equal? (vector-ref a 0) "literal") (string? (vector-ref a 1)))
                          (cons 'literal (string->symbol (vector-ref a 1)))]
                         [(and (vector? a) (fx= (vector-length a) 2) (equal? (vector-ref a 0) "local"))
                          (hashtable-ref ids (vector-ref a 1) #f)]
                         [else #f]))]
           [calls
            (filter values
              (map (lambda (k)
                     (unless (and (vector? k) (fx= (vector-length k) 5)) (bad "a call ~s is malformed" k))
                     (let* ([i (vector-ref k 0)] [start (vector-ref k 1)] [end (vector-ref k 2)]
                            [callee (begin (check-span i start end) (target (vector-ref k 3)))]
                            [cst (file-cst i)]
                            [form (and cst (cst-node-at-span cst start end))]
                            [head (and form (node? form) (node-head-token form))]
                            [head-ok? (and head
                                           (cond
                                             [(symbol? callee)
                                              (and (memq (token-kind head) '(symbol primitive))
                                                   (equal? (symbol-token-name cst head) (symbol->string callee)))]
                                             [(binder? callee)
                                              (exists (lambda (r) (and (eq? (reference-target r) callee)
                                                                       (fx= (reference-start r) (token-start head))
                                                                       (string=? (reference-path r) (file-path i))))
                                                      references)]
                                             [else #f]))])
                       (and (not (eq? callee 'dropped))
                            (make-call (file-path i) start end (and head-ok? (token-start head)) (and head-ok? (token-end head))
                              callee (let ([args (vector-ref k 4)]) (if (vector? args) (map argument (vector->list args)) '()))))))
                   (vector-of (json-ref json 'calls) "calls")))]
           [at (make-eqv-hashtable)])
      (define (note! start x) (when start (hashtable-update! at start (lambda (l) (cons x l)) '())))
      (for-each (lambda (b) (when (string=? (binder-path b) path) (note! (binder-start b) b))) binders)
      (for-each (lambda (b) (when (string=? (keyword-binder-path b) path) (note! (keyword-binder-start b) b))) keyword-binders)
      (for-each (lambda (r) (when (string=? (reference-path r) path) (note! (reference-start r) r))) references)
      (for-each (lambda (a) (when (string=? (assignment-path a) path) (note! (assignment-target-start a) a))) assignments)
      ;; A primitive's name at the head of a call written in the source is a
      ;; reference to the primitive.
      (for-each (lambda (k)
                  (when (and (symbol? (call-callee k)) (call-head-start k) (string=? (call-path k) path)
                             (not (exists reference? (hashtable-ref at (call-head-start k) '()))))
                    (note! (call-head-start k) (make-reference path (call-head-start k) (call-head-end k) (call-callee k)))))
        calls)
      (let ([by-id (make-eqv-hashtable)])
        (for-each (lambda (b) (hashtable-set! by-id (binder-id b) b)) binders)
        (for-each (lambda (b) (hashtable-set! by-id (keyword-binder-id b) b)) keyword-binders)
        (make-facts path (text-hash t)
          (let ([l (json-ref json 'library)]) (and (vector? l) (map string->symbol (string-list l))))
          (map (lambda (s) (cons (vector-ref s 0) (vector-ref s 1))) (vector-of (json-ref json 'completedForms) "forms"))
          binders keyword-binders references assignments calls
          (map (lambda (i)
                 (let ([start (vector-ref i 2)] [end (vector-ref i 3)])
                   (make-library-import (map string->symbol (string-list (vector-ref i 0)))
                     (and (string? (vector-ref i 1)) (vector-ref i 1))
                     (and (offset? start) (offset? end) (fx<= start end) (fx<= end (text-length t)) start)
                     (and (offset? start) (offset? end) (fx<= start end) (fx<= end (text-length t)) end)
                     (string-list (vector-ref i 4)))))
               (vector-of (json-ref json 'imports) "imports"))
          (map (lambda (e)
                 (make-environment-name (vector-ref e 0)
                   (and (vector? (vector-ref e 1)) (map string->symbol (string-list (vector-ref e 1))))))
               (vector-of (json-ref json 'environment) "environment names"))
          (string-list (json-ref json 'definedNames))
          (map (lambda (i)
                 (make-imported-names (and (vector? (vector-ref i 0)) (map string->symbol (string-list (vector-ref i 0))))
                   (map (lambda (n)
                          (make-imported-name (vector-ref n 0) (string=? (vector-ref n 1) "keyword")
                            (decode-signature (vector-ref n 2))))
                        (vector->list (vector-ref i 1)))))
               (vector-of (json-ref json 'importedNames) "imported names"))
          macro at by-id
          (map (lambda (i) (cons (vector-ref (vector-ref files i) 0) (vector-ref (vector-ref files i) 2)))
               (iota (vector-length files))))))))
