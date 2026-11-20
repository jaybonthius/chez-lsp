(library (lsp canonical)
  (export
    make-canonical-comparison
    canonical-comparison-add! canonical-comparison-end! canonical-comparison-advance!
    canonical-comparison-outcome canonical-comparison-pending
    canonical-difference? canonical-difference-refusal canonical-difference-position
    canonical-difference-before canonical-difference-after)
  (import (chezscheme))

  ;; A special token is compared by its tag, the rest of the text
  ;; literally; the worker never splits a special token between two chunks.
  (define token-start #\x1)
  (define token-end #\x2)
  (define token-separator #\x1F)

  (define-record-type side
    (nongenerative) (sealed #t)
    (fields (mutable chunks) (mutable text) (mutable index) (mutable ended?) (mutable consumed) (mutable position)))

  (define (new-side) (make-side '() #f 0 #f 0 #f))

  ;; A position before the rename is compared with the one after through
  ;; the edits, each (start old-length new-length). The pairs of names seen
  ;; for a library's definitions, and for a script's variables, must be one
  ;; to one, or two bindings would have become one.
  (define-record-type (canonical-comparison new-comparison canonical-comparison?)
    (nongenerative) (sealed #t)
    (fields old new edits before after forward backward (mutable outcome)))

  (define-record-type canonical-difference
    (nongenerative) (sealed #t)
    (fields refusal position before after))

  (define (make-canonical-comparison old new edits)
    (unless (and (string? old) (string? new)) (assertion-violationf 'make-canonical-comparison "~s and ~s are not names" old new))
    (unless (and (list? edits) (for-all (lambda (e) (and (pair? e) (string? (car e)) (list? (cdr e)))) edits))
      (assertion-violationf 'make-canonical-comparison "~s is not a list of edits by path" edits))
    (new-comparison old new edits (new-side) (new-side)
      (make-hashtable equal-hash equal?) (make-hashtable equal-hash equal?) #f))

  (define (side-of cmp which)
    (case which
      [(before) (canonical-comparison-before cmp)]
      [(after) (canonical-comparison-after cmp)]
      [else (assertion-violationf 'canonical-comparison "~s is neither before nor after" which)]))

  (define (canonical-comparison-add! cmp which text)
    (unless (string? text) (assertion-violationf 'canonical-comparison-add! "~s is not a string" text))
    (let ([s (side-of cmp which)])
      (side-chunks-set! s (append (side-chunks s) (list text)))))

  (define (canonical-comparison-end! cmp which)
    (side-ended?-set! (side-of cmp which) #t))

  (define (canonical-comparison-pending cmp which)
    (let ([s (side-of cmp which)])
      (+ (length (side-chunks s)) (if (side-text s) 1 0))))

  (define (unescape s)
    (if (not (memv #\\ (string->list s)))
        s
        (let ([out (open-output-string)] [n (string-length s)])
          (let loop ([i 0])
            (cond
              [(fx= i n) (get-output-string out)]
              [(and (char=? (string-ref s i) #\\) (fx< (fx+ i 2) n) (char=? (string-ref s (fx+ i 1)) #\x))
               (let ([semi (let f ([j (fx+ i 2)]) (cond [(fx= j n) #f] [(char=? (string-ref s j) #\;) j] [else (f (fx+ j 1))]))])
                 (let ([code (and semi (string->number (substring s (fx+ i 2) semi) 16))])
                   (if code
                       (begin (write-char (integer->char code) out) (loop (fx+ semi 1)))
                       (begin (write-char #\\ out) (loop (fx+ i 1))))))]
              [else (write-char (string-ref s i) out) (loop (fx+ i 1))])))))

  (define (read-special text index)
    (let ([n (string-length text)])
      (let loop ([i (fx+ index 1)] [start (fx+ index 1)] [parts '()])
        (cond
          [(fx= i n) (values #f #f #f)]
          [(char=? (string-ref text i) token-end)
           (let ([parts (reverse (cons (substring text start i) parts))])
             (values (car parts) (map unescape (cdr parts)) (fx+ i 1)))]
          [(char=? (string-ref text i) token-separator)
           (loop (fx+ i 1) (fx+ i 1) (cons (substring text start i) parts))]
          [else (loop (fx+ i 1) start parts)]))))

  (define (position-token? text index)
    (and (fx< (fx+ index 2) (string-length text))
         (char=? (string-ref text (fx+ index 1)) #\@)
         (memv (string-ref text (fx+ index 2)) (list token-separator token-end))
         #t))

  ;; Positions are not compared; the last one passed names the line of a
  ;; refusal.
  (define (cursor s)
    (let loop ()
      (let ([text (side-text s)])
        (cond
          [(and text (fx< (side-index s) (string-length text)))
           (let ([c (string-ref text (side-index s))])
             (cond
               [(not (char=? c token-start)) c]
               [(position-token? text (side-index s))
                (let-values ([(tag fields next) (read-special text (side-index s))])
                  (cond
                    [(not tag) 'unreadable]
                    [else
                     (when (and (fx= (length fields) 2) (string->number (cadr fields)))
                       (side-position-set! s (cons (car fields) (string->number (cadr fields)))))
                     (side-index-set! s next)
                     (loop)]))]
               [else 'special]))]
          [text
           (side-text-set! s #f)
           (side-consumed-set! s (fx+ (side-consumed s) 1))
           (loop)]
          [(pair? (side-chunks s))
           (side-text-set! s (car (side-chunks s)))
           (side-chunks-set! s (cdr (side-chunks s)))
           (side-index-set! s 0)
           (loop)]
          [(side-ended? s) 'end]
          [else 'wait]))))

  (define (snippet s)
    (let ([text (side-text s)])
      (if text
          (list->string
            (map (lambda (c) (cond [(char=? c token-start) #\{] [(char=? c token-end) #\}] [(char=? c token-separator) #\|] [else c]))
                 (string->list (substring text (side-index s) (fxmin (string-length text) (fx+ (side-index s) 160))))))
          "")))

  (define (differ! cmp refusal)
    (let ([b (canonical-comparison-before cmp)] [a (canonical-comparison-after cmp)])
      (canonical-comparison-outcome-set! cmp
        (make-canonical-difference refusal (side-position a) (snippet b) (snippet a)))))

  (define (mapped-position cmp path pos)
    (let ([edits (assoc path (canonical-comparison-edits cmp))])
      (if edits
          (fold-left (lambda (p e) (if (>= pos (+ (car e) (cadr e))) (+ p (- (caddr e) (cadr e))) p)) pos (cdr edits))
          pos)))

  (define (name-ok? cmp a b)
    (or (string=? a b) (and (string=? a (canonical-comparison-old cmp)) (string=? b (canonical-comparison-new cmp)))))

  (define (one-to-one? cmp ka kb)
    (let ([fa (hashtable-ref (canonical-comparison-forward cmp) ka #f)]
          [fb (hashtable-ref (canonical-comparison-backward cmp) kb #f)])
      (and (or (not fa) (equal? fa kb)) (or (not fb) (equal? fb ka))
           (begin
             (hashtable-set! (canonical-comparison-forward cmp) ka kb)
             (hashtable-set! (canonical-comparison-backward cmp) kb ka)
             #t))))

  (define (same-names? cmp kind lib as bs)
    (and (fx= (length as) (length bs))
         (for-all (lambda (a b) (and (name-ok? cmp a b) (one-to-one? cmp (list kind lib a) (list kind lib b)))) as bs)))

  (define (same-position? cmp path before after)
    (let ([b (string->number before)] [a (string->number after)])
      (and b a (= (mapped-position cmp path b) a))))

  (define (same-special? cmp tag fields-before fields-after)
    (let ([n (length fields-before)])
      (and (fx= n (length fields-after))
           (cond
             [(string=? tag "name") (and (fx= n 1) (name-ok? cmp (car fields-before) (car fields-after)))]
             [(string=? tag "dep")
              (and (string=? (car fields-before) (car fields-after))
                   (string=? (cadr fields-before) (cadr fields-after))
                   (or (fx= n 2)
                       (same-names? cmp 'dep (car fields-before) (cddr fields-before) (cddr fields-after))))]
             [(string=? tag "export")
              (and (fx> n 0)
                   (string=? (car fields-before) (car fields-after))
                   (same-names? cmp 'export (car fields-before) (cdr fields-before) (cdr fields-after)))]
             [(string=? tag "gvar") (and (fx= n 1) (same-names? cmp 'gvar #f fields-before fields-after))]
             [(string=? tag "src")
              (and (fx= n 3)
                   (string=? (car fields-before) (car fields-after))
                   (same-position? cmp (car fields-before) (cadr fields-before) (cadr fields-after))
                   (same-position? cmp (car fields-before) (caddr fields-before) (caddr fields-after)))]
             [(string=? tag "loc")
              (and (fx= n 2)
                   (string=? (car fields-before) (car fields-after))
                   (same-position? cmp (car fields-before) (cadr fields-before) (cadr fields-after)))]
             [else #f]))))

  (define (refusal-of tag fields) (and (string=? tag "refuse") (pair? fields) (car fields)))

  ;; Returns how many chunks of each side it consumed, so that the owner
  ;; can let each worker send more. After a difference the after side runs
  ;; on, for the error the rename would cause, and its chunks are consumed
  ;; unread, each once.
  (define (canonical-comparison-advance! cmp)
    (let ([b (canonical-comparison-before cmp)] [a (canonical-comparison-after cmp)])
      (let ([consumed-b (side-consumed b)] [consumed-a (side-consumed a)])
        (let loop ()
          (unless (canonical-comparison-outcome cmp)
            (let ([cb (cursor b)] [ca (cursor a)])
              (cond
                [(or (eq? cb 'wait) (eq? ca 'wait)) (void)]
                [(or (eq? cb 'unreadable) (eq? ca 'unreadable)) (differ! cmp "a canonical text that cannot be read")]
                [(and (eq? cb 'end) (eq? ca 'end)) (canonical-comparison-outcome-set! cmp 'equal)]
                [(and (eq? cb 'special) (eq? ca 'special))
                 (let-values ([(tag-b fields-b next-b) (read-special (side-text b) (side-index b))]
                              [(tag-a fields-a next-a) (read-special (side-text a) (side-index a))])
                   (cond
                     [(not (and tag-b tag-a)) (differ! cmp "a canonical text that cannot be read")]
                     [(or (refusal-of tag-b fields-b) (refusal-of tag-a fields-a))
                      => (lambda (what) (differ! cmp what))]
                     [(and (string=? tag-b tag-a) (same-special? cmp tag-b fields-b fields-a))
                      (side-index-set! b next-b)
                      (side-index-set! a next-a)
                      (loop)]
                     [else (differ! cmp #f)]))]
                [(and (char? cb) (char? ca) (char=? cb ca))
                 (let ([tb (side-text b)] [ib (side-index b)] [ta (side-text a)] [ia (side-index a)])
                   (let ([m (fxmin (fx- (string-length tb) ib) (fx- (string-length ta) ia))])
                     (let run ([j 1])
                       (if (and (fx< j m)
                                (let ([c (string-ref tb (fx+ ib j))])
                                  (and (char=? c (string-ref ta (fx+ ia j))) (not (char=? c token-start)))))
                           (run (fx+ j 1))
                           (begin
                             (side-index-set! b (fx+ ib j))
                             (side-index-set! a (fx+ ia j)))))))
                 (loop)]
                [(eq? ca 'special)
                 (let-values ([(tag fields next) (read-special (side-text a) (side-index a))])
                   (differ! cmp (and tag (refusal-of tag fields))))]
                [(eq? cb 'special)
                 (let-values ([(tag fields next) (read-special (side-text b) (side-index b))])
                   (differ! cmp (and tag (refusal-of tag fields))))]
                [else (differ! cmp #f)]))))
        (when (canonical-difference? (canonical-comparison-outcome cmp))
          (side-consumed-set! a (fx+ (side-consumed a) (canonical-comparison-pending cmp 'after)))
          (side-chunks-set! a '())
          (side-text-set! a #f))
        (values (fx- (side-consumed b) consumed-b) (fx- (side-consumed a) consumed-a))))))
