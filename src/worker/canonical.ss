;; The comparison reads a special token, a start character, a tag, fields
;; each after a separator, and an end character, by its tag, and compares
;; the rest of the text literally. write escapes these three characters in
;; every string, symbol and character it prints, and the fields escape them
;; too, so the literal text never holds one.
(define token-start #\x1)
(define token-end #\x2)
(define token-separator #\x1F)

;; The server may hold two chunks of each side unread, so their size bounds
;; its memory for a comparison.
(define canonical-chunk-characters 10000)

;; A special token is never split between chunks, so it must fit in one.
(define canonical-field-limit 8000)

(define expected-wrap-shapes
  '(("syntax-object" syntax-object (expression wrap))
    ("fixed-ribcage" fixed-ribcage (symnames marks label/pls))
    ("extensible-ribcage" extensible-ribcage (chunks))
    ("top-ribcage" top-ribcage (key mutable?))
    ("import-interface" import-interface (interface new-marks))
    ("barrier" barrier (marks))
    ("local-label" local-label (binding level))
    ("interface" interface (marks exports ht))))

(define (doctored-wrap-shapes shapes)
  (map (lambda (e) (if (string=? (car e) "interface") (list (car e) (cadr e) '(marks exports renamed-ht)) e)) shapes))

;; The code object's fields, as displacements from its name field
;; (s/cmacros.ss, define-primitive-structure-disps code): a test moves one,
;; as a Chez release that changed the layout would.
(define code-layout '((length . -16) (arity-mask . 8) (info . 24) (data . 40)))

(define (doctored-code-layout layout)
  (map (lambda (f) (if (eq? (car f) 'info) (cons 'info 16) f)) layout))

(define-record-type canonical-shapes
  (nongenerative) (sealed #t)
  (fields kinds fields code-name-offset))

(define verification-shapes #f)
(define verification-failure "the self-test has not run")

(define (any-record-rtd x) (#%$record-type-descriptor x))

(define (wrap-kind csh x)
  (and (#%$record? x) (hashtable-ref (canonical-shapes-kinds csh) (any-record-rtd x) #f)))

(define (wrap-ref csh x field)
  ((cdr (assq field (hashtable-ref (canonical-shapes-fields csh) (any-record-rtd x) '()))) x))

(define (code-field c offset type) (#%$object-ref type c offset))

(define (code-name-offset-of c layout)
  (let ([arity (cdr (assq 'arity-mask layout))] [info (cdr (assq 'info layout))])
    (let loop ([k 0])
      (and (fx< k 256)
           (if (and (eq? (code-field c k 'scheme-object) (#%$code-name c))
                    (eqv? (code-field c (fx+ k arity) 'scheme-object) (#%$code-arity-mask c))
                    (eq? (code-field c (fx+ k info) 'scheme-object) (#%$code-info c)))
               k
               (loop (fx+ k 1)))))))

(define (code-bytes c name-offset)
  (let* ([len (code-field c (fx+ name-offset (cdr (assq 'length code-layout))) 'iptr)]
         [data (fx+ name-offset (cdr (assq 'data code-layout)))]
         [bv (make-bytevector len)])
    (do ([i 0 (fx+ i 1)]) ((fx= i len)) (bytevector-u8-set! bv i (code-field c (fx+ data i) 'unsigned-8)))
    (for-each
      (lambda (r)
        (do ([i (cdr r) (fx+ i 1)]) ((or (fx= i (fx+ (cdr r) 8)) (fx>= i len))) (bytevector-u8-set! bv i 0)))
      (((inspect/object c) 'reloc+offset) 'value))
    bv))

(define (code-layout-probe a b) (list a b))

;; Two procedures compiled from one text with different constants differ
;; only in relocated slots, and two with different fixnums in their
;; instructions; reading the wrong bytes would make one of the two
;; comparisons fail.
(define (code-layout-problem layout)
  (let ([offset (code-name-offset-of (#%$closure-code code-layout-probe) layout)])
    (if (not offset)
        (values #f "the code object's name, arity mask and information are not where the layout puts them")
        (let ([bytes (lambda (expr) (code-bytes (#%$closure-code (compile expr (scheme-environment))) offset))])
          (cond
            [(not (equal? (bytes '(lambda (x) (list x 'self-test-a))) (bytes '(lambda (x) (list x 'self-test-b)))))
             (values #f "two procedures that differ only in a constant have different code")]
            [(equal? (bytes '(lambda (x) (list x 1))) (bytes '(lambda (x) (list x 2))))
             (values #f "two procedures that differ in a fixnum have the same code")]
            [else (values offset #f)])))))

;; An import interface may hold its interface's name, whose top-level value
;; the interface is.
(define (reached-quoted-record-types sh trees)
  (let ([seen (make-eq-hashtable)] [visited (make-eq-hashtable)])
    (define (datum x)
      (unless (or (not (or (pair? x) (vector? x) (#%$record? x) (box? x))) (hashtable-contains? visited x))
        (hashtable-set! visited x #t)
        (cond
          [(pair? x) (datum (car x)) (datum (cdr x))]
          [(vector? x) (vector-for-each datum x)]
          [(box? x) (datum (unbox x))]
          [(symbol-hashtable? x) (vector-for-each datum (hashtable-cells x))]
          [(hashtable? x) (void)]
          [else
           (let ([rtd (any-record-rtd x)])
             (hashtable-set! seen rtd #t)
             (for-each
               (lambda (f)
                 (let ([v ((cdr f) x)])
                   (datum (if (and (symbol? v) (string=? (record-type-base-name rtd) "import-interface"))
                              (#%$top-level-value v)
                              v))))
               (rtd-fields rtd)))])))
    (let walk ([x trees])
      (cond
        [(nanopass-node? sh x)
         (if (eq? (shape-kind sh x) 'quote)
             (datum (node-ref sh x 'd))
             (for-each (lambda (f) (walk ((cdr f) x))) (rtd-fields (record-rtd x))))]
        [(and (pair? x) (list? x)) (for-each walk x)]
        [else (void)]))
    (vector->list (hashtable-keys seen))))

(define (learn-canonical-shapes sh trees layout)
  (call/cc
    (lambda (k)
      (define (fail fmt . args) (k (apply format fmt args)))
      (let ([rtds (reached-quoted-record-types sh trees)] [kinds (make-eq-hashtable)] [fields (make-eq-hashtable)])
        (for-each
          (lambda (e)
            (let ([matches (filter (lambda (r) (string=? (record-type-base-name r) (car e))) rtds)])
              (unless (fx= (length matches) 1)
                (fail "~a record types named ~a were reached in quoted syntax, not one" (length matches) (car e)))
              (let ([r (car matches)])
                (unless (equal? (field-names r) (caddr e))
                  (fail "~a has the fields ~s, not ~s" (car e) (field-names r) (caddr e)))
                (hashtable-set! kinds r (cadr e))
                (hashtable-set! fields r (rtd-fields r)))))
          expected-wrap-shapes)
        (let-values ([(offset problem) (code-layout-problem layout)])
          (when problem (fail "~a" problem))
          (make-canonical-shapes kinds fields offset))))))

(define dependency-labels (make-weak-eq-hashtable))
(define dependency-label-definitions (make-weak-eq-hashtable))
(define dependency-roots (make-hashtable equal-hash equal?))

(define (library-text name) (format "~s" name))

(define (top-label-name g)
  (let ([nm (#%$symbol-name g)])
    (and (pair? nm) (string? (car nm)) (string? (cdr nm))
         (let* ([u (car nm)] [suffix (string-append ":" (cdr nm))] [n (string-length u)] [m (string-length suffix)])
           (and (fx> n m) (string=? (substring u (fx- n m) n) suffix) (string->symbol (cdr nm)))))))

(define (given-name g)
  (let ([n (#%$symbol-name g)]) (and (pair? n) (string? (cdr n)) (cdr n))))

(define (label-of label/pl) (if (pair? label/pl) (car label/pl) label/pl))

(define (resolved-label/pl csh id)
  (vector-ref (wrap-ref csh (car (cdr (wrap-ref csh id 'wrap))) 'label/pls) 0))

(define (expansion-time-node? sh x)
  (case (shape-kind sh x)
    [(library/ct visit-only) #t]
    [(call) (primref-named? sh (node-ref sh x 'e0) '($sc-put-cte $sc-put-property!))]
    [else #f]))

;; A source-loaded library's gensyms are named across processes by what
;; identifies them in the library: its uid by the library; an exported
;; label by its export names, in the order of the export vector; any other
;; by the name the expander gave it and its ordinal among the library's
;; unexported gensyms of that name. Walk order alone would let a rename
;; shift the ordinals of gensyms it does not touch.
(define (note-dependency-library! sh csh name tree)
  (let ([lib (library-text name)] [counts (make-hashtable equal-hash equal?)] [seen (make-eq-hashtable)]
        [order '()] [uids '()] [exports (make-eq-hashtable)] [roots '()] [ct 0])
    (define (note! g)
      (unless (or (hashtable-contains? dependency-labels g) (hashtable-contains? seen g))
        (hashtable-set! seen g #t)
        (set! order (cons g order))))
    (define (data x)
      (cond
        [(gensym? x) (note! x)]
        [(pair? x) (unless (hashtable-contains? seen x) (hashtable-set! seen x #t) (data (car x)) (data (cdr x)))]
        [(vector? x) (vector-for-each data x)]
        [(eq? (wrap-kind csh x) 'interface)
         (vector-for-each
           (lambda (id)
             (let ([l (label-of (resolved-label/pl csh id))] [export-name (wrap-ref csh id 'expression)])
               (when (gensym? l)
                 (note! l)
                 (hashtable-update! exports l (lambda (ns) (cons export-name ns)) '()))))
           (wrap-ref csh x 'exports))]
        [else (void)]))
    (let walk ([x tree])
      (cond
        [(and (nanopass-node? sh x) (not (hashtable-contains? seen x)))
         (hashtable-set! seen x #t)
         (let ([ct? (expansion-time-node? sh x)])
           (when (memq (shape-kind sh x) '(library/ct library/rt))
             (set! uids (cons (node-ref sh x 'uid) uids)))
           (when ct? (set! ct (fx+ ct 1)))
           (if (eq? (shape-kind sh x) 'quote)
               (let ([v (node-ref sh x 'd)])
                 (when (and (fx= ct 0) (not (gensym? v)))
                   (set! roots (cons v roots)))
                 (data v))
               (for-each (lambda (f) (walk ((cdr f) x))) (rtd-fields (record-rtd x))))
           (when ct? (set! ct (fx- ct 1))))]
        [(and (pair? x) (list? x)) (for-each walk x)]
        [else (void)]))
    (hashtable-update! dependency-roots name
      (lambda (old) (append old (fold-left (lambda (acc v) (weak-cons v acc)) '() roots)))
      '())
    (for-each
      (lambda (g)
        (let ([gname (given-name g)])
          (when gname (hashtable-set! dependency-label-definitions g (cons name (string->symbol gname))))
          (hashtable-set! dependency-labels g
            (cond
              [(memq g uids) (vector 'uid lib)]
              [(hashtable-ref exports g #f) => (lambda (ns) (vector 'export lib (map symbol->string (reverse ns))))]
              [else
               (let ([n (hashtable-ref counts gname 0)])
                 (hashtable-set! counts gname (fx+ n 1))
                 (vector 'dep lib gname n))]))))
      (reverse order))))

;; Identifier resolution: the expander's own search through a wrap
;; (id->label/pl), read from the wrap's records. Nothing is created, so a
;; top-marked name that a mutable top-level environment would bind on demand
;; is reported as that environment's variable.
(define (same-marks? x y)
  (or (eq? x y) (and (pair? x) (pair? y) (eq? (car x) (car y)) (same-marks? (cdr x) (cdr y)))))

(define top-marks '(top))

(define (assoc-marks ls marks)
  (and (pair? ls) (if (same-marks? (caar ls) marks) (cdar ls) (assoc-marks (cdr ls) marks))))

(define (interface-lookup csh sym marks iface new-marks)
  (let loop ([marks marks] [new-marks new-marks])
    (if (null? new-marks)
        (assoc-marks (symbol-hashtable-ref (wrap-ref csh iface 'ht) sym '()) marks)
        (and (pair? marks) (eq? (car marks) (car new-marks)) (loop (cdr marks) (cdr new-marks))))))

(define (top-lookup csh sym marks ribcage)
  (let* ([token (wrap-ref csh ribcage 'key)]
         [new (#%$sgetprop sym token #f)]
         [found (and new
                     (let f ([new new])
                       (cond
                         [(pair? new) (or (f (car new)) (f (cdr new)))]
                         [(symbol? new) (and (same-marks? marks top-marks) new)]
                         [(same-marks? marks (car (wrap-ref csh new 'wrap))) (resolved-label/pl csh new)]
                         [else #f])))]
         [found (or found
                    (and (eq? token '*system*) (same-marks? marks top-marks) (#%$sgetprop sym '*flags* #f) sym))])
    (if (and (same-marks? marks top-marks) (not (eq? token '*system*))
             (or (and found (gensym? (label-of found)))
                 (and (not found) (wrap-ref csh ribcage 'mutable?))))
        (vector 'script-variable sym)
        found)))

(define (resolve-identifier csh sym marks subst)
  (let search ([subst subst] [marks marks])
    (if (null? subst)
        #f
        (let ([fst (car subst)])
          (if (eq? fst 'shift)
              (search (cdr subst) (cdr marks))
              (case (wrap-kind csh fst)
                [(fixed-ribcage)
                 (let ([names (wrap-ref csh fst 'symnames)] [markv (wrap-ref csh fst 'marks)]
                       [labels (wrap-ref csh fst 'label/pls)])
                   (let f ([i 0])
                     (cond
                       [(fx= i (vector-length names)) (search (cdr subst) marks)]
                       [(and (eq? (vector-ref names i) sym) (same-marks? marks (vector-ref markv i)))
                        (vector-ref labels i)]
                       [else (f (fx+ i 1))])))]
                [(extensible-ribcage)
                 (let f ([chunks (wrap-ref csh fst 'chunks)])
                   (if (null? chunks)
                       (search (cdr subst) marks)
                       (let ([chunk (car chunks)])
                         (cond
                           [(symbol-hashtable? chunk)
                            (or (assoc-marks (symbol-hashtable-ref chunk sym '()) marks) (f (cdr chunks)))]
                           [(eq? (wrap-kind csh chunk) 'import-interface)
                            (let* ([i (wrap-ref csh chunk 'interface)] [i (if (symbol? i) (#%$top-level-value i) i)])
                              (or (interface-lookup csh sym marks i (wrap-ref csh chunk 'new-marks)) (f (cdr chunks))))]
                           [(eq? (wrap-kind csh chunk) 'barrier)
                            (if (same-marks? marks (wrap-ref csh chunk 'marks)) #f (f (cdr chunks)))]
                           [else (vector 'unknown "a ribcage chunk of an unknown kind")]))))]
                [(top-ribcage) (or (top-lookup csh sym marks fst) (search (cdr subst) marks))]
                [else (vector 'unknown "a substitution of an unknown kind")]))))))

(define-record-type canonical-walk
  (nongenerative) (sealed #t)
  (fields tree! library! bypass! error! finish!))

(define (field-escape s)
  (let ([out (open-output-string)])
    (string-for-each
      (lambda (c)
        (if (or (char<? c #\space) (char=? c #\\))
            (fprintf out "\\x~x;" (char->integer c))
            (write-char c out)))
      s)
    (get-output-string out)))

;; Symbols, strings and characters are written by write, whose output for a
;; given value these parameters fix; a transformer can set any of them
;; during the expansion the walk runs inside.
(define (with-canonical-printing thunk)
  (parameterize ([print-radix 10] [print-gensym #t] [print-graph #f] [print-level #f] [print-length #f]
                 [print-unicode #t] [print-extended-identifiers #f] [print-char-name #f] [print-brackets #f]
                 [print-vector-length #f] [print-precision #f] [case-sensitive #t])
    (thunk)))

;; Two values the walk writes alike are equal for every purpose a program
;; can observe, or the walk writes a refusal; positions, which the
;; comparison maps through the edits, and the renamed binding's own name are
;; the only differences it allows. The walk writes as it goes and builds no
;; canonical tree, which for a large file would take gigabytes.
(define (make-canonical-walker sh csh emit-chunk! own-library rename map-path text-of)
  (let ([out (open-output-string)] [written 0]
        [lex-numbers (make-weak-eq-hashtable)] [lex-count 0]
        [gensym-numbers (make-weak-eq-hashtable)] [gensym-count 0]
        [gensyms-by-unique (make-hashtable string-hash string=?)]
        [printed-gensyms (make-hashtable string-hash string=?)] [printed-gensyms-read? #f]
        [label-numbers (make-weak-eq-hashtable)] [label-count 0]
        [code-numbers (make-weak-eq-hashtable)] [code-count 0]
        [plist-written (make-weak-eq-hashtable)]
        [shared (make-eq-hashtable)]
        [phase 0] [in-ct 0] [phase0-syntax 0] [count-phase0? #t]
        [last-position #f] [unit-roots '()] [required '()] [bypassed? #f]
        [node-fields (make-eq-hashtable)] [file-texts (make-hashtable string-hash string=?)]
        [sfd-paths (make-weak-eq-hashtable)]
        [default-record-writer (record-writer (make-record-type-descriptor 'probe #f #f #f #f '#()))])

    (define (flush!)
      (let ([s (get-output-string out)])
        (let loop ([i 0])
          (when (fx< i (string-length s))
            (let ([j (fxmin (string-length s) (fx+ i canonical-chunk-characters))])
              (emit-chunk! (substring s i j))
              (loop j))))
        (set! written 0)))
    (define (d s)
      (put-string out s)
      (set! written (fx+ written (string-length s)))
      (when (fx>= written canonical-chunk-characters) (flush!)))
    (define (w x) (d (format "~s" x)))
    (define (open! tag) (d "(") (d tag))
    (define (sp) (d " "))
    (define (close!) (d ")"))
    (define (special! tag . fields)
      (let ([s (call-with-string-output-port
                 (lambda (p)
                   (write-char token-start p)
                   (put-string p tag)
                   (for-each (lambda (f) (write-char token-separator p) (put-string p (field-escape f))) fields)
                   (write-char token-end p)))])
        (if (fx> (string-length s) canonical-field-limit)
            (refuse! "a name or path too long to compare")
            (begin
              (when (fx> (fx+ written (string-length s)) canonical-chunk-characters) (flush!))
              (d s)))))
    (define (refuse! what)
      (special! "refuse" what))

    (define (fields-of rtd)
      (or (hashtable-ref node-fields rtd #f)
          (let ([fs (rtd-fields rtd)]) (hashtable-set! node-fields rtd fs) fs)))

    (define (number! table key count set-count!)
      (or (hashtable-ref table key #f)
          (begin (hashtable-set! table key count) (set-count! (fx+ count 1)) count)))

    ;; Positions are not compared; the comparison keeps the last one for
    ;; its message.
    (define (sfd-path sfd)
      (or (hashtable-ref sfd-paths sfd #f)
          (let ([p (format "~a" (map-path (source-file-descriptor-path sfd)))]) (hashtable-set! sfd-paths sfd p) p)))
    (define (position! src)
      (when (source-object? src)
        (let ([path (sfd-path (source-object-sfd src))] [bfp (source-object-bfp src)])
          (unless (and last-position (equal? (car last-position) path) (eqv? (cdr last-position) bfp))
            (set! last-position (cons path bfp))
            (special! "@" path (number->string bfp))))))

    (define (gensym-number g)
      (or (hashtable-ref gensym-numbers g #f)
          (let ([n gensym-count])
            (set! gensym-count (fx+ n 1))
            (hashtable-set! gensym-numbers g n)
            (let ([nm (#%$symbol-name g)])
              (when (and (pair? nm) (string? (car nm))) (hashtable-set! gensyms-by-unique (car nm) g)))
            n)))

    ;; A string printed during the expansion can hold a gensym the walk meets
    ;; only later in the tree, or never. Every gensym printed so far is
    ;; interned, so the oblist names it; a text shaped like a gensym that
    ;; names none stays text.
    (define (printed-gensym unique)
      (or (hashtable-ref gensyms-by-unique unique #f)
          (begin
            (unless printed-gensyms-read?
              (set! printed-gensyms-read? #t)
              (for-each
                (lambda (s)
                  (when (gensym? s)
                    (let ([nm (#%$symbol-name s)])
                      (when (and (pair? nm) (string? (car nm))) (hashtable-set! printed-gensyms (car nm) s)))))
                (oblist)))
            (hashtable-ref printed-gensyms unique #f))))

    (define (dependency-label! v)
      (case (vector-ref v 0)
        [(uid) (open! "uid ") (w (vector-ref v 1)) (close!)]
        [(export) (apply special! "export" (vector-ref v 1) (vector-ref v 2))]
        [else
         (if (vector-ref v 2)
             (special! "dep" (vector-ref v 1) (number->string (vector-ref v 3)) (vector-ref v 2))
             (special! "dep" (vector-ref v 1) (number->string (vector-ref v 3))))]))

    ;; A label or a binding's name: identity only, since no program sees
    ;; its pretty name.
    (define (gensym! g)
      (cond
        [(hashtable-ref dependency-labels g #f) => dependency-label!]
        [(top-label-name g) => (lambda (name) (special! "gvar" (symbol->string name)))]
        [else (open! "g ") (w (gensym-number g)) (close!)]))

    (define (label-gensym? g)
      (or (hashtable-contains? dependency-labels g) (#%$sgetprop g '*cte* #f) (top-label-name g)))

    ;; A gensym as data: symbol->string shows its pretty name.
    (define (data-gensym! g)
      (if (label-gensym? g)
          (gensym! g)
          (begin (open! "g ") (w (gensym-number g)) (d " (pretty ") (w (symbol->string g)) (d "))"))))

    (define (name! n)
      (open! "lname ")
      (cond
        [(gensym? n) (gensym! n)]
        [(symbol? n) (special! "name" (symbol->string n))]
        [(string? n) (special! "name" n)]
        [else (w n)])
      (close!))

    (define (lex! p)
      (open! "lex ")
      (w (number! lex-numbers p lex-count (lambda (n) (set! lex-count n))))
      (sp) (name! ((shapes-prelex-name sh) p))
      (sp) (w ((shapes-prelex-flags sh) p))
      (close!))

    (define (preinfo! x)
      (let ([rtd (record-rtd x)])
        (open! (symbol->string (record-type-name rtd)))
        (for-each
          (lambda (f)
            (sp)
            (case (car f)
              [(src) (position! ((cdr f) x)) (d "_")]
              [(sexpr) (d "_")]
              [(name) (name! ((cdr f) x))]
              [else (datum! ((cdr f) x) #f)]))
          (fields-of rtd))
        (close!)))

    (define (canon x)
      (cond
        [(nanopass-node? sh x) (node! x)]
        [(prelex? sh x) (lex! x)]
        [(primref? sh x) (open! "prim ") (w ((shapes-primref-name sh) x)) (close!)]
        [(instance-of? (shapes-preinfo-rtd sh) x) (preinfo! x)]
        [(and (pair? x) (list? x)) (open! "list") (for-each (lambda (e) (sp) (canon e)) x) (close!)]
        [(gensym? x) (gensym! x)]
        [else (datum! x #f)]))

    (define (top-level-variable-call x)
      (and (eq? (shape-kind sh x) 'call)
           (primref-named? sh (node-ref sh x 'e0) '($top-level-value $set-top-level-value! $define-top-level-value top-level-bound?))
           (let ([args (node-ref sh x 'e1)])
             (and (pair? args) (eq? (shape-kind sh (car args)) 'quote)
                  (let ([v (node-ref sh (car args) 'd)])
                    (and (symbol? v)
                         (if (gensym? v) (top-label-name v) v)))))))

    (define (note-requirements! x)
      (let ([info (node-ref sh x 'rcinfo)])
        (when (instance-of? (shapes-recompile-info-rtd sh) info)
          (for-each
            (lambda (req)
              (when (instance-of? (shapes-libreq-rtd sh) req)
                (let ([name ((shapes-libreq-path sh) req)])
                  (unless (member name required) (set! required (cons name required))))))
            ((shapes-recompile-info-imports sh) info)))))

    (define (node! x)
      (let ([rtd (record-rtd x)] [kind (shape-kind sh x)])
        (cond
          [(top-level-variable-call x)
           => (lambda (name)
                (open! "call ") (canon (node-ref sh x 'preinfo)) (sp) (canon (node-ref sh x 'e0))
                (sp) (special! "gvar" (symbol->string name))
                (for-each (lambda (e) (sp) (canon e)) (cdr (node-ref sh x 'e1)))
                (close!))]
          [else
           (let ([ct? (expansion-time-node? sh x)])
             (when (eq? kind 'recompile-info) (note-requirements! x))
             (when ct? (set! in-ct (fx+ in-ct 1)))
             (open! (symbol->string (record-type-name rtd)))
             (for-each
               (lambda (f)
                 (sp)
                 (cond
                   [(eq? (car f) 'maybe-src) (position! ((cdr f) x)) (d "_")]
                   [(and (eq? kind 'quote) (eq? (car f) 'd))
                    (let ([v ((cdr f) x)])
                      (when (and (fx= phase 0) (fx= in-ct 0))
                        (set! unit-roots (weak-cons v unit-roots)))
                      (datum! v #f))]
                   [else (canon ((cdr f) x))]))
               (fields-of rtd))
             (close!)
             (when ct? (set! in-ct (fx- in-ct 1))))])))

    (define (label! l)
      (cond
        [(not l) (d "(unbound)")]
        [(and (vector? l) (eq? (vector-ref l 0) 'script-variable)) (special! "gvar" (symbol->string (vector-ref l 1)))]
        [(and (vector? l) (eq? (vector-ref l 0) 'unknown)) (refuse! (vector-ref l 1))]
        [(pair? l)
         (open! "pl ") (label! (car l))
         (for-each
           (lambda (p)
             (sp) (label! (car p)) (sp)
             (if (or (symbol? (cdr p)) (eq? (wrap-kind csh (cdr p)) 'local-label)) (label! (cdr p)) (datum! (cdr p) #f)))
           (cdr l))
         (close!)]
        [(gensym? l) (gensym! l)]
        [(symbol? l) (open! "sys ") (w l) (close!)]
        [(eq? (wrap-kind csh l) 'local-label)
         (let ([b (wrap-ref csh l 'binding)])
           (if (and (pair? b) (eq? (car b) 'lexical) (prelex? sh (cdr b)))
               (lex! (cdr b))
               (begin
                 (open! "lab ")
                 (w (number! label-numbers l label-count (lambda (n) (set! label-count n))))
                 (sp) (w (if (and (pair? b) (symbol? (car b))) (car b) #f)) (sp) (w (wrap-ref csh l 'level))
                 (close!))))]
        [else (refuse! "a label of an unknown kind")]))

    ;; At phase 0 a program can compare, expand or print the syntax object,
    ;; so each identifier is written with its name, compared literally, and
    ;; its binding. In transformer code every use is an expansion the
    ;; comparison sees, so only the name is written, with the rename
    ;; allowance. Inside a syntax object a pair, a vector or a syntax object
    ;; met again under the same chain of wraps is written (sref N), so a
    ;; cyclic syntax object ends; met under other wraps, its identifiers may
    ;; resolve differently, so it is written again with the number of its
    ;; first writing.
    (define (syntax-object! x)
      (let ([ph (if (and (fx= phase 0) (fx= in-ct 0)) 0 1)] [seen (make-eq-hashtable)] [count 0])
        (when (and (fx= ph 0) count-phase0?) (set! phase0-syntax (fx+ phase0-syntax 1)))
        (open! "stx ") (w ph) (sp)
        (let walk ([e x] [marks '()] [subst '()] [ctx '()])
          (define (once tag k)
            (let* ([prior (hashtable-ref seen e '())] [same (assq ctx prior)])
              (if same
                  (begin (open! "sref ") (w (cdr same)) (close!))
                  (let ([n count])
                    (set! count (fx+ n 1))
                    (hashtable-set! seen e (cons (cons ctx n) prior))
                    (open! tag) (w n)
                    (unless (null? prior) (d " (again ") (w (cdar (last-pair prior))) (d ")"))
                    (k)
                    (close!)))))
          (cond
            [(and (eq? (wrap-kind csh e) 'syntax-object) (memq e ctx))
             => (lambda (tail)
                  (let ([first (assq (cdr tail) (hashtable-ref seen e '()))])
                    (open! "sref ") (w (if first (cdr first) -1)) (close!)))]
            [(eq? (wrap-kind csh e) 'syntax-object)
             (once "S "
               (lambda ()
                 (let ([wr (wrap-ref csh e 'wrap)])
                   (sp)
                   (walk (wrap-ref csh e 'expression) (append marks (car wr)) (append subst (cdr wr)) (cons e ctx)))))]
            [(annotation? e) (position! (annotation-source e)) (walk (annotation-expression e) marks subst ctx)]
            [(symbol? e)
             (open! "id ")
             (cond
               [(gensym? e)
                (d "(gid ") (gensym! e) (sp)
                (if (fx= ph 0) (begin (open! "s ") (w (string->symbol (symbol->string e))) (close!)) (special! "name" (symbol->string e)))
                (close!)]
               [(uninterned-symbol? e) (datum! e #t)]
               [(fx= ph 0) (open! "s ") (w e) (close!) (property-list! e)]
               [else (special! "name" (symbol->string e)) (property-list! e)])
             (when (fx= ph 0) (sp) (label! (resolve-identifier csh e marks subst)))
             (close!)]
            [(pair? e) (once "P " (lambda () (sp) (walk (car e) marks subst ctx) (sp) (walk (cdr e) marks subst ctx)))]
            [(vector? e) (once "V " (lambda () (vector-for-each (lambda (y) (sp) (walk y marks subst ctx)) e)))]
            [else (datum! e #t)]))
        (close!)))

    ;; A program reads a table's order through hashtable-keys,
    ;; hashtable-entries and hashtable-cells, so a table is written with its
    ;; cells in that order. The order is the same in every process when each
    ;; key's hash is; otherwise it follows addresses, which a rename can
    ;; change with no difference the walk could write.
    (define (address-free-key? k deep?)
      (let f ([k k] [depth 0])
        (or (fixnum? k) (char? k) (boolean? k) (null? k) (number? k)
            (and deep?
                 (fx< depth 100)
                 (or (string? k) (bytevector? k)
                     (and (symbol? k) (not (gensym? k)) (not (uninterned-symbol? k)))
                     (and (pair? k) (f (car k) (fx+ depth 1)) (f (cdr k) (fx+ depth 1)))
                     (and (vector? k) (for-all (lambda (e) (f e (fx+ depth 1))) (vector->list k))))))))
    (define (order-determined? h cells)
      (or (fx< (vector-length cells) 2)
          (let ([keys (map car (vector->list cells))])
            (cond
              [(hashtable-hash-function h) (for-all (lambda (k) (address-free-key? k #t)) keys)]
              [(eq? (hashtable-equivalence-function h) eq?)
               (for-all (lambda (k) (or (fixnum? k) (char? k) (boolean? k) (null? k))) keys)]
              [else (for-all (lambda (k) (address-free-key? k #f)) keys)]))))
    (define (hashtable-header! h)
      (open! "H ")
      (w (cond [(symbol-hashtable? h) 'symbol] [(eq? (hashtable-equivalence-function h) eq?) 'eq]
               [(eq? (hashtable-equivalence-function h) eqv?) 'eqv] [else 'generic]))
      (sp) (w (cond [(hashtable-weak? h) 'weak] [(hashtable-ephemeron? h) 'ephemeron] [else 'strong]))
      (sp) (w (hashtable-mutable? h))
      (when (hashtable-hash-function h)
        (sp) (datum! (hashtable-equivalence-function h) #f) (sp) (datum! (hashtable-hash-function h) #f)))
    (define (cell! c key-in-syntax?)
      (let ([n (hashtable-ref shared c #f)])
        (if n
            (begin (open! "ref ") (w n) (close!))
            (begin
              (hashtable-set! shared c (hashtable-size shared))
              (d "(") (datum! (car c) key-in-syntax?) (sp) (datum! (cdr c) #f) (d ")")))))
    (define (hashtable! h)
      (let ([cells (hashtable-cells h)])
        (hashtable-header! h)
        (if (order-determined? h cells)
            (vector-for-each (lambda (c) (sp) (cell! c #f)) cells)
            (begin (sp) (refuse! "a hashtable whose order follows addresses")))
        (close!)))

    ;; The expander's interface table is not reachable by a program, and its
    ;; keys are the names of the identifiers it exports, so its entries are
    ;; ordered by the printed key, reading the entry that is the renamed
    ;; definition under its new name as the old name.
    (define (renamed-definition-label? l)
      (and (gensym? l)
           (let ([def (hashtable-ref dependency-label-definitions l #f)])
             (if def
                 (and (equal? (car def) (car rename)) (eq? (cdr def) (caddr rename)))
                 (and (not (hashtable-contains? dependency-labels l)) (equal? (own-library) (car rename)))))))
    (define (entry-key k v)
      (if (and rename (eq? k (caddr rename))
               (renamed-definition-label? (label-of (if (pair? v) (if (pair? (car v)) (cdar v) (car v)) v))))
          (symbol->string (cadr rename))
          (parameterize ([print-gensym #f] [print-graph #t]) (format "~s" k))))
    (define (interface-table! h)
      (let ([es (list-sort (lambda (a b) (string<? (car a) (car b)))
                  (map (lambda (c) (cons (entry-key (car c) (cdr c)) c)) (vector->list (hashtable-cells h))))])
        (hashtable-header! h)
        (let loop ([es es] [prev #f])
          (unless (null? es)
            (sp)
            (if (and prev (string=? (caar es) prev))
                (refuse! "hashtable keys with one printed form")
                (cell! (cdar es) #t))
            (loop (cdr es) (caar es))))
        (close!)))

    ;; Strings: a printed gensym of this process and a printed location are
    ;; the only parts a rename or an edit changes without changing the
    ;; program; each is written by what it denotes.
    (define (file-text path)
      (or (hashtable-ref file-texts path #f)
          (let ([t (text-of path)]) (hashtable-set! file-texts path t) t)))
    ;; Only a column within its line: "line 1, char 23" must not alias
    ;; "line 2, char 1".
    (define (char-offset path line char)
      (let ([text (file-text path)])
        (and (string? text)
             (let f ([i 0] [l 1])
               (cond
                 [(fx= l line)
                  (let ([end (let g ([j i]) (if (or (fx= j (string-length text)) (char=? (string-ref text j) #\newline)) j (g (fx+ j 1))))])
                    (and (fx>= char 1) (fx<= (fx+ i (fx- char 1)) end) (fx+ i (fx- char 1))))]
                 [(fx= i (string-length text)) #f]
                 [(char=? (string-ref text i) #\newline) (f (fx+ i 1) (fx+ l 1))]
                 [else (f (fx+ i 1) l)])))))
    (define (string! s)
      (let ([n (string-length s)])
        (define (digits i) (let f ([j i]) (if (and (fx< j n) (char-numeric? (string-ref s j))) (f (fx+ j 1)) j)))
        (define (literal-at i lit)
          (let ([m (string-length lit)]) (and (fx<= (fx+ i m) n) (string=? (substring s i (fx+ i m)) lit) (fx+ i m))))
        (define (gensym-at i)
          (and (literal-at i "#{")
               (let* ([space (let f ([j (fx+ i 2)])
                               (cond [(fx= j n) #f] [(char=? (string-ref s j) #\space) j] [(memv (string-ref s j) '(#\{ #\})) #f] [else (f (fx+ j 1))]))]
                      [end (and space (let f ([j (fx+ space 1)])
                                        (cond [(fx= j n) #f] [(char=? (string-ref s j) #\}) j] [(memv (string-ref s j) '(#\space #\{)) #f] [else (f (fx+ j 1))])))]
                      [g (and end (printed-gensym (substring s (fx+ space 1) end)))])
                 (and g (list (fx+ end 1) (substring s (fx+ i 2) space) g)))))
        (define (location-at i)
          (let* ([a (literal-at i "line ")] [b (and a (digits a))] [c (and b (fx> b a) (literal-at b ", char "))]
                 [e (and c (digits c))] [f (and e (fx> e c) (literal-at e " of "))])
            (and f
                 (let* ([end (let g ([j f]) (if (and (fx< j n) (not (memv (string-ref s j) '(#\space #\) #\> #\] #\" #\newline)))) (g (fx+ j 1)) j))]
                        [path (map-path (substring s f end))]
                        [offset (char-offset path (string->number (substring s a b)) (string->number (substring s c e)))])
                   (and offset (list end path offset))))))
        (let loop ([i 0] [start 0] [parts '()])
          (cond
            [(fx= i n)
             (if (null? parts)
                 (begin (open! "k ") (w s) (close!))
                 (begin
                   (open! "str")
                   (for-each (lambda (part) (sp) (part)) (reverse (cons (let ([t (substring s start n)]) (lambda () (w t))) parts)))
                   (close!)))]
            ;; A program can read the gensym back from the string, and its
            ;; property list with it.
            [(gensym-at i)
             => (lambda (m)
                  (let ([t (substring s start i)] [g (caddr m)])
                    (loop (car m) (car m)
                      (cons* (lambda ()
                               (d "(gs ") (w (cadr m)) (sp) (gensym! g)
                               (unless (label-gensym? g) (property-list! g))
                               (d ")"))
                             (lambda () (w t))
                             parts))))]
            [(location-at i)
             => (lambda (m)
                  (let ([t (substring s start i)])
                    (loop (car m) (car m)
                      (cons* (lambda () (special! "loc" (cadr m) (number->string (caddr m))))
                             (lambda () (w t))
                             parts))))]
            [else (loop (fx+ i 1) start parts)]))))

    ;; A symbol's property list is reachable from the quoted symbol
    ;; (getprop), and an expansion can set it.
    (define (property-list! s)
      (let ([pl (property-list s)])
        (unless (or (null? pl) (hashtable-contains? plist-written s))
          (hashtable-set! plist-written s #t)
          (d " (plist")
          (for-each (lambda (x) (sp) (datum! x #f)) pl)
          (close!))))

    (define (flonum-bits x)
      (let ([bv (make-bytevector 8)])
        (bytevector-ieee-double-native-set! bv 0 x)
        (bytevector-u64-native-ref bv 0)))

    ;; in-syntax? is true inside a syntax object, where a symbol is an
    ;; identifier's name. Every value that is not an immediate is
    ;; numbered on its first occurrence and written (ref N) after, since eq?
    ;; tells a shared object from an equal copy.
    (define (datum! x in-syntax?)
      (cond
        [(or (fixnum? x) (char? x) (boolean? x) (null? x)) (open! "k ") (w x) (close!)]
        [(eq? x (void)) (d "(k void)")]
        [(eof-object? x) (d "(k eof)")]
        [(bwp-object? x) (d "(k bwp)")]
        [(eq? x (#%$unbound-object)) (d "(k unbound)")]
        [(gensym? x) (data-gensym! x) (unless (label-gensym? x) (property-list! x))]
        ;; Neither interned nor a gensym; its identity is not its name.
        [(uninterned-symbol? x)
         (open! "u ") (w (gensym-number x)) (sp) (w (symbol->string x)) (close!) (property-list! x)]
        [(symbol? x)
         (if in-syntax? (special! "name" (symbol->string x)) (begin (open! "s ") (w x) (close!)))
         (property-list! x)]
        [(hashtable-ref shared x #f) => (lambda (n) (open! "ref ") (w n) (close!))]
        [else
         (hashtable-set! shared x (hashtable-size shared))
         (cond
           [(string? x) (d (if (immutable-string? x) "(immutable " "(mutable ")) (string! x) (close!)]
           ;; The printed form of a NaN drops its payload and sign.
           [(flonum? x) (open! "fl ") (w (flonum-bits x)) (close!)]
           [(and (number? x) (not (exact? x)))
            (open! "cfl ") (w (flonum-bits (real-part x))) (sp) (w (flonum-bits (imag-part x))) (close!)]
           [(number? x) (open! "k ") (w x) (close!)]
           [(bytevector? x) (open! (if (immutable-bytevector? x) "ki " "k ")) (w x) (close!)]
           [(fxvector? x) (open! "k ") (w x) (close!)]
           [(flvector? x) (open! "flv") (for-each (lambda (e) (sp) (w (flonum-bits e))) (flvector->list x)) (close!)]
           [(procedure? x) (procedure! x)]
           [(hashtable? x) (hashtable! x)]
           ;; An environment's bindings, an ftype pointer's memory and a
           ;; port's state are not in their fields.
           [(environment? x) (refuse! "environment")]
           [(ftype-pointer? x) (refuse! "ftype pointer")]
           [(port? x) (refuse! "port")]
           [(thread? x) (refuse! "thread")]
           [(mutex? x) (refuse! "mutex")]
           [(thread-condition? x) (refuse! "condition variable")]
           [(or (pair? x) (vector? x) (box? x) (#%$record? x)) (compound! x in-syntax?)]
           [else (refuse! "a value of a kind the walk cannot write")])]))

    ;; A procedure is written with its code: the code's name, source, arity,
    ;; machine code with the relocated slots cleared, and relocations, each
    ;; constant as data and each code object likewise; so two procedures
    ;; compiled from one text under different bindings, or differing only in
    ;; an immediate, are told apart. Code in the static generation is the
    ;; system's, written by name. A code object is written once per section,
    ;; since its bytes and name cannot change.
    (define (system-code? c) (fx> (#%$generation c) (collect-maximum-generation)))
    (define (code! c)
      (cond
        [(system-code? c) (d "(syscode ") (name! (#%$code-name c)) (close!)]
        [(hashtable-ref code-numbers c #f) => (lambda (n) (open! "coderef ") (w n) (close!))]
        [else
         (hashtable-set! code-numbers c code-count)
         (set! code-count (fx+ code-count 1))
         (let* ([o (inspect/object c)] [src (o 'source-object)])
           (open! "code ") (name! (#%$code-name c))
           (sp) (if (source-object? src) (datum! src #f) (d "#f"))
           (sp) (w (#%$code-arity-mask c))
           (sp) (w (code-bytes c (canonical-shapes-code-name-offset csh)))
           (d " (relocs")
           (for-each (lambda (r) (sp) (if (#%$code? r) (code! r) (datum! r #f))) ((o 'reloc) 'value))
           (d "))"))]))
    (define (procedure! x)
      (let ([name (#%$code-name (#%$closure-code x))])
        (if (and (string? name)
                 (let ([sym (string->symbol name)])
                   (and (top-level-bound? sym (scheme-environment))
                        (eq? (top-level-value sym (scheme-environment)) x))))
            (begin (open! "prim ") (w (string->symbol name)) (close!))
            (let ([o (inspect/object x)])
              (open! "proc ") (code! (#%$closure-code x))
              (do ([i 0 (fx+ i 1)]) ((fx= i (o 'length))) (sp) (datum! (((o 'ref i) 'ref) 'value) #f))
              (close!)))))

    (define (compound! x in-syntax?)
      (cond
        [(pair? x)
         (open! (cond [(weak-pair? x) "WP "] [(ephemeron-pair? x) "EP "] [else "P "]))
         (datum! (car x) in-syntax?) (sp) (datum! (cdr x) in-syntax?) (close!)]
        [(vector? x)
         (open! (if (immutable-vector? x) "Vi" "V")) (vector-for-each (lambda (e) (sp) (datum! e in-syntax?)) x) (close!)]
        [(box? x) (open! (if (immutable-box? x) "Bi " "B ")) (datum! (unbox x) in-syntax?) (close!)]
        [(annotation? x) (open! "ann ") (datum! (annotation-expression x) in-syntax?) (close!)]
        [(source-object? x)
         (special! "src" (sfd-path (source-object-sfd x))
           (number->string (source-object-bfp x)) (number->string (source-object-efp x)))]
        [(source-file-descriptor? x) (open! "sfd ") (w (map-path (source-file-descriptor-path x))) (close!)]
        [(record-type-descriptor? x)
         (open! "rtd ") (datum! (record-type-name x) in-syntax?) (sp) (datum! (record-type-uid x) in-syntax?)
         (sp) (datum! (record-type-parent x) in-syntax?) (sp) (datum! (record-type-field-names x) in-syntax?)
         (sp) (w (list (record-type-opaque? x) (record-type-sealed? x)
                       (map (lambda (i) (record-field-mutable? x i)) (iota (vector-length (record-type-field-names x))))))
         ;; Set on the descriptor, not in its fields, and each changes what
         ;; a program sees of its records.
         (let ([writer (record-writer x)])
           (sp) (if (eq? writer default-record-writer) (d "default-writer") (datum! writer #f)))
         (sp) (datum! (record-type-equal-procedure x) #f) (sp) (datum! (record-type-hash-procedure x) #f)
         (close!)]
        [(nanopass-node? sh x) (node! x)]
        [(prelex? sh x) (lex! x)]
        [(eq? (wrap-kind csh x) 'syntax-object) (syntax-object! x)]
        [(eq? (wrap-kind csh x) 'interface)
         (open! "interface ") (datum! (wrap-ref csh x 'marks) #f) (sp) (datum! (wrap-ref csh x 'exports) #f)
         (sp) (interface-table! (wrap-ref csh x 'ht)) (close!)]
        [else
         (let ([rtd (any-record-rtd x)])
           (open! "R ") (datum! rtd in-syntax?)
           (for-each (lambda (f) (sp) (datum! ((cdr f) x) in-syntax?)) (fields-of rtd))
           (close!))]))

    ;; A walk that fails writes a refusal: the failure is never an error of
    ;; the unit, which both sides would share.
    (define (guarded-walk! thunk)
      (guard (c [#t (set! in-ct 0)
                    (refuse! (format "the walk failed: ~a"
                               (if (condition? c) (call-with-string-output-port (lambda (p) (display-condition c p))) "a non-condition")))])
        (with-canonical-printing thunk)))

    (define (tree! tree nested?)
      (set! shared (make-eq-hashtable))
      (set! printed-gensyms-read? #f)
      (set! phase (if nested? 1 0))
      (set! in-ct 0)
      (guarded-walk!
        (lambda ()
          (open! "tree ") (w phase) (sp) (canon tree) (d ")\n"))))

    (define (library! name tree)
      (guarded-walk! (lambda () (note-dependency-library! sh csh name tree))))

    (define (bypass!) (set! bypassed? #t))

    (define (error! unit c)
      (set! printed-gensyms-read? #f)
      (guarded-walk!
        (lambda ()
          (set! shared (make-eq-hashtable))
          (open! "error ") (w unit) (sp) (string! (printed-condition c)) (d ")\n"))))

    ;; The libraries the run's text requires, directly or through other
    ;; libraries, sorted by name so that a worker that loaded them in another
    ;; order writes them alike.
    (define (required-libraries)
      (let ([all (make-hashtable equal-hash equal?)])
        (let visit ([names required])
          (for-each
            (lambda (name)
              (let ([name (filter symbol? name)])
                (unless (hashtable-contains? all name)
                  (hashtable-set! all name #t)
                  (visit (guard (c [#t '()]) (library-requirements name))))))
            names))
        (list-sort (lambda (a b) (string<? (library-text a) (library-text b))) (vector->list (hashtable-keys all)))))

    ;; A later expansion can mutate data quoted earlier, and the run reads
    ;; the final value: a script's later unit mutates what an earlier unit
    ;; quoted, and any expansion of this file mutates what a library loaded
    ;; from source quotes. So that data is walked again after the last unit,
    ;; in one table, so that sharing between them is written too.
    (define (finish!)
      (set! printed-gensyms-read? #f)
      (guarded-walk!
        (lambda ()
          (set! shared (make-eq-hashtable))
          (set! plist-written (make-weak-eq-hashtable))
          (set! code-numbers (make-weak-eq-hashtable))
          (set! code-count 0)
          (set! phase 0)
          (set! in-ct 0)
          (d "(final (units")
          (for-each (lambda (x) (unless (bwp-object? x) (sp) (datum! x #f))) (reverse unit-roots))
          (d ") (libraries")
          (set! count-phase0? #f)
          (for-each
            (lambda (name)
              (let ([roots (hashtable-ref dependency-roots name '())])
                (unless (null? roots)
                  (d " (library ") (w (library-text name))
                  (for-each (lambda (x) (unless (bwp-object? x) (sp) (datum! x #f))) roots)
                  (d ")"))))
            (required-libraries))
          (set! count-phase0? #t)
          (d "))\n")
          ;; Code compiled during expansion from a tree the capture did not
          ;; see is in no tree of the text.
          (when bypassed? (refuse! "an evaluation during expansion bypassed the capture of its expansion"))))
      (flush!)
      phase0-syntax)

    (make-canonical-walk tree! library! bypass! error! finish!)))

;; Identifiers quoted in the run-time code of a library and of a script
;; reach the fixtures' known bindings only through every kind of wrap
;; record.
(define canonical-fixture-library
  "(library (chez-tools-self-test syntax)
  (export probe)
  (import (chezscheme))
  (define top 1)
  (define (probe x)
    (let ([lv 2])
      (define iv 3)
      (list #'top #'x #'lv #'iv #'car #'absent-name))))
")

(define canonical-fixture-script
  "(define sv 1)
(define (sp y) (list #'sv #'car #'unbound-in-script #'y))
")

(define canonical-fixture-files
  (list (cons "chez-tools-self-test/syntax.sls" canonical-fixture-library)
        (cons "chez-tools-self-test/syntax.ss" canonical-fixture-script)))

(define (quoted-identifiers sh csh trees)
  (let ([found (make-eq-hashtable)])
    (let walk ([x trees])
      (cond
        [(nanopass-node? sh x)
         (if (eq? (shape-kind sh x) 'quote)
             (let ([d (node-ref sh x 'd)])
               (when (eq? (wrap-kind csh d) 'syntax-object)
                 (let ([e (let strip ([e (wrap-ref csh d 'expression)]) (if (annotation? e) (strip (annotation-expression e)) e))]
                       [wr (wrap-ref csh d 'wrap)])
                   (when (and (symbol? e) (not (hashtable-contains? found e)))
                     (hashtable-set! found e (resolve-identifier csh e (car wr) (cdr wr)))))))
             (for-each (lambda (f) (walk ((cdr f) x))) (rtd-fields (record-rtd x))))]
        [(and (pair? x) (list? x)) (for-each walk x)]
        [else (void)]))
    found))

(define (resolution-problem csh found expected)
  (exists
    (lambda (e)
      (let ([r (hashtable-ref found (car e) 'absent)])
        (cond
          [(eq? r 'absent) (format "the quoted identifier ~a was not found" (car e))]
          [((cadr e) r) #f]
          [else (format "the quoted identifier ~a did not resolve to ~a" (car e) (caddr e))])))
    expected))

(define (canonical-self-test sh library-trees script-trees)
  (let ([csh (learn-canonical-shapes sh (append library-trees script-trees) code-layout)])
    (if (string? csh)
        csh
        (let ([local? (lambda (r) (eq? (wrap-kind csh r) 'local-label))]
              [script-variable? (lambda (r) (and (vector? r) (eq? (vector-ref r 0) 'script-variable)))])
          (or (resolution-problem csh (quoted-identifiers sh csh library-trees)
                `((top ,gensym? "the library's label")
                  (x ,local? "a lambda's formal")
                  (lv ,local? "a let's binding")
                  (iv ,local? "an internal definition")
                  (car ,(lambda (r) (eq? r 'car)) "the system's car")
                  (absent-name ,not "nothing, past the library's barrier")))
              (resolution-problem csh (quoted-identifiers sh csh script-trees)
                `((sv ,(lambda (r) (or (script-variable? r) (and (gensym? r) (eq? (top-label-name r) 'sv)))) "the script's variable")
                  (unbound-in-script ,script-variable? "the script's environment")
                  (car ,(lambda (r) (eq? r 'car)) "the system's car")
                  (y ,local? "a lambda's formal")))
              csh)))))
