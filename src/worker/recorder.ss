(define core-definition-types '(define define-syntax $module-key alias define-property))

(define definition-kinds
  '(define meta-define define-syntax module alias property
    internal-define internal-meta-define internal-define-syntax internal-module
    internal-alias internal-property))

(define origin-kinds
  '(define define-syntax module internal-define internal-define-syntax internal-module))

;; The unit, a library or the analysed text, whose expansion an event belongs
;; to; a keyword's ordinal counts among its own unit's definitions.
(define expansion-unit (make-thread-parameter #f))

(define (syntax-source x)
  (let ([a (syntax->annotation x)])
    (and a (annotation-source a))))

(define-record-type expansion-step
  (nongenerative) (sealed #t)
  (fields serial form-source keyword-step))

(define-record-type expansion-event
  (nongenerative) (sealed #t)
  (fields kind name source label type phase marked? unit (mutable origin)))

(define (make-expansion-log)
  (let ([steps (make-eq-hashtable)]
        [serial 0]
        [last-step #f]
        [local-syntax-step #f]
        [definition-steps '()]
        [unpaired 0]
        [unit-start-unpaired 0]
        [paired-origin-events '()]
        [events '()])
    (define (origin-of step)
      (let loop ([s (and step (hashtable-ref steps step #f))] [bound (fx+ serial 1)])
        (and s
             (begin
               (assert (fx< (expansion-step-serial s) bound))
               (or (expansion-step-form-source s)
                   (let ([k (expansion-step-keyword-step s)])
                     (loop (and k (hashtable-ref steps k #f)) (expansion-step-serial s))))))))
    (define (pop-definition-step!)
      (if (null? definition-steps)
          (begin (set! unpaired (fx+ unpaired 1)) #f)
          (let ([s (car definition-steps)])
            (set! definition-steps (cdr definition-steps))
            s)))
    (define (record! kind id label type step phase origin)
      (let ([e (make-expansion-event kind (syntax->datum id) (syntax-source id) label type phase (and step #t)
                 (expansion-unit) origin)])
        (set! events (cons e events))
        e))
    (define (observe! kind id label type step phase)
      (case kind
        [(reference)
         (set! last-step step)
         (cond
           [(memq type core-definition-types)
            (set! definition-steps (cons step definition-steps))]
           [(eq? type 'local-syntax) (set! local-syntax-step step)])
         (record! kind id label type step phase #f)]
        [(bind)
         (let* ([def-step (and (memq type definition-kinds) (pop-definition-step!))]
                [positionless? (not (syntax-source id))]
                [e (record! kind id label type step phase
                     (cond
                       [(not positionless?) #f]
                       [(memq type origin-kinds) (origin-of def-step)]
                       [(eq? type 'let-syntax) (origin-of local-syntax-step)]
                       [else #f]))])
           (when (and positionless? (memq type origin-kinds))
             (set! paired-origin-events (cons e paired-origin-events))))]
        [(expand)
         (set! serial (fx+ serial 1))
         (hashtable-set! steps label (make-expansion-step serial (syntax-source id) last-step))]))
    (define (end-of-unit!)
      (let ([n (length definition-steps)])
        (unless (and (fx= n 0) (fx= unpaired unit-start-unpaired))
          (for-each (lambda (e) (expansion-event-origin-set! e #f)) paired-origin-events))
        (set! definition-steps '())
        (set! paired-origin-events '())
        (set! unit-start-unpaired unpaired)
        n))
    (values observe!
            (lambda () (reverse events))
            (lambda () unpaired)
            end-of-unit!)))

;; A thread that project code forks inherits the observer with every other
;; parameter, and its events would interleave with this thread's.
(define (make-thread-observer observe!)
  (let ([owner (get-thread-id)])
    (lambda (kind id label type step phase)
      (when (fx= (get-thread-id) owner)
        (observe! kind id label type step phase)))))

(define-record-type (expansion-log make-log expansion-log?)
  (nongenerative) (sealed #t)
  (fields observer events unpaired end-of-unit!))

(define (new-expansion-log)
  (let-values ([(observe! events unpaired end-of-unit!) (make-expansion-log)])
    (make-log (make-thread-observer observe!) events unpaired end-of-unit!)))

;; Read after the swap, never before: loading the patched expander replaces
;; it.
(define (expand-observer-parameter)
  (#%$top-level-value '$expand-observer))
