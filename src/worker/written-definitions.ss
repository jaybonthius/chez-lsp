(define (annotation-elements x)
  (let ([seen (make-eq-hashtable)])
    (let loop ([d (annotation-expression x)])
      (cond
        [(pair? d)
         (if (hashtable-contains? seen d)
             '()
             (begin (hashtable-set! seen d #t) (cons (car d) (loop (cdr d)))))]
        [(null? d) '()]
        [(and (annotation? d) (pair? (annotation-expression d))) (loop (annotation-expression d))]
        [else (list d)]))))

(define (identifier-annotation? x) (and (annotation? x) (symbol? (annotation-stripped x))))

(define (defined-name form)
  (let ([d (annotation-expression form)])
    (and (pair? d) (pair? (cdr d)) (annotation? (cadr d))
         (let ([second (cadr d)])
           (cond
             [(identifier-annotation? second) second]
             [(and (pair? (annotation-expression second)) (identifier-annotation? (car (annotation-expression second))))
              (car (annotation-expression second))]
             [else #f])))))

;; Quoted data can be circular.
(define (written-definitions annotations)
  (let ([definitions (make-eqv-hashtable)] [seen (make-eq-hashtable)])
    (let visit ([x annotations])
      (cond
        [(annotation? x)
         (let ([d (annotation-expression x)])
           (when (pair? d)
             (let ([name (and (identifier-annotation? (car d)) (defined-name x))])
               (when name (hashtable-set! definitions (source-object-bfp (annotation-source name)) x)))
             (visit d)))]
        [(and (pair? x) (not (hashtable-contains? seen x)))
         (hashtable-set! seen x #t)
         (visit (car x))
         (visit (cdr x))]
        [else (void)]))
    definitions))

(define (written-definition definitions name-source)
  (let ([form (and name-source (hashtable-ref definitions (source-object-bfp name-source) #f))])
    (and form (eq? (source-object-sfd (annotation-source form)) (source-object-sfd name-source)) form)))

(define (source-inside? s x)
  (and (annotation? x)
       (let ([o (annotation-source x)])
         (and (eq? (source-object-sfd s) (source-object-sfd o))
              (fx<= (source-object-bfp o) (source-object-bfp s))
              (fx<= (source-object-efp s) (source-object-efp o))))))

;; Follows the value to the procedures it is or is made from. A procedure
;; inside another's body is what a call of that one gives, and a procedure
;; of no parameters given to a primitive, as delay, define-values and
;; parameterize give theirs, only runs an expression.
(define (find-procedure sh value in-primitive-calls? ok?)
  (let ([bound (make-eq-hashtable)])
    (define (bind! variables es) (for-each (lambda (p e) (hashtable-set! bound p e)) variables es))
    (define (let-clause e0 args)
      (and (eq? (shape-kind sh e0) 'case-lambda)
           (let ([clauses (node-ref sh e0 'cl)])
             (and (null? (cdr clauses)) (eqv? (node-ref sh (car clauses) 'interface) (length args)) (car clauses)))))
    (let search ([x value])
      (cond
        [(nanopass-node? sh x)
         (case (shape-kind sh x)
           [(case-lambda) (and (ok? x) x)]
           [(quote set!) #f]
           [(ref)
            (let* ([p (node-ref sh x 'x)] [e (hashtable-ref bound p #f)])
              (hashtable-delete! bound p)
              (and e (search e)))]
           [(letrec letrec*)
            (bind! (node-ref sh x 'x*) (node-ref sh x 'e*))
            (search (node-ref sh x 'body))]
           [(call)
            (let ([e0 (node-ref sh x 'e0)] [args (node-ref sh x 'e1)])
              (cond
                [(let-clause e0 args)
                 => (lambda (clause)
                      (bind! (node-ref sh clause 'x*) args)
                      (search (node-ref sh clause 'body)))]
                [else (and (or in-primitive-calls? (not (primref? sh e0))) (exists search args))]))]
           [else
            (exists (lambda (f) (and (not (eq? (car f) 'tag)) (search ((cdr f) x)))) (rtd-fields (record-rtd x)))])]
        [(and (pair? x) (list? x)) (exists search x)]
        [else #f]))))

;; The macro makes the procedure of a head form, while the author writes
;; the one of a value form; a lambda the author wrote in a head form is
;; another procedure's.
(define (head-form-procedure sh value elements formals)
  (define (written-lambda? x)
    (let ([s (preinfo-source sh (node-ref sh x 'preinfo))])
      (and s (exists (lambda (e) (source-inside? s e)) elements))))
  (define (ascending? sources)
    (or (null? sources) (null? (cdr sources))
        (and (fx< (source-object-bfp (car sources)) (source-object-bfp (cadr sources))) (ascending? (cdr sources)))))
  (define (written? sources)
    (and (for-all (lambda (s) (and s (exists (lambda (f) (source-inside? s f)) formals))) sources)
         (ascending? sources)))
  (define (complete? sources)
    (for-all (lambda (f) (exists (lambda (s) (source-inside? s f)) sources)) formals))
  (find-procedure sh value (pair? formals)
    (lambda (x)
      (let ([clauses (map (lambda (cl) (map (lambda (p) (prelex-source sh p)) (node-ref sh cl 'x*))) (node-ref sh x 'cl))])
        (and (not (written-lambda? x)) (for-all written? clauses) (exists complete? clauses))))))

(define (value-form-procedure sh value written)
  (let ([key (source-key (annotation-source written))])
    (find-procedure sh value #t
      (lambda (x) (equal? (source-key (preinfo-source sh (node-ref sh x 'preinfo))) key)))))

(define (written-documentation elements)
  (and (pair? elements) (pair? (cdr elements)) (annotation? (car elements))
       (let ([d (annotation-stripped (car elements))]) (and (string? d) d))))

;; The form alone does not tell: a macro may quote its lambda, or give it
;; other parameters.
(define (written-procedure sh form value)
  (let* ([elements (annotation-elements form)] [second (cadr elements)])
    (cond
      [(pair? (annotation-expression second))
       (let ([procedure (head-form-procedure sh value elements (cdr (annotation-elements second)))])
         (values procedure (and procedure (written-documentation (cddr elements)))))]
      [(and (fx= (length elements) 3) (annotation? (caddr elements)) (pair? (annotation-expression (caddr elements))))
       (values (value-form-procedure sh value (caddr elements)) #f)]
      [else (values #f #f)])))
