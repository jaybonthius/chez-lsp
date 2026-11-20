(define csug-base "https://cisco.github.io/ChezScheme/csug10.4.0/")
(define tspl-base "https://scheme.com/tspl4/")
(define text-limit 1200)

(define chapters
  '("intro" "use" "debug" "foreign" "binding" "control" "objects" "numeric" "io" "libraries" "syntax"
    "system" "smgmt" "expeditor" "threads" "compat"))

(define (read-file path) (call-with-input-file path get-string-all))

;; TeX comments run from an unescaped % to the end of the line.
(define (strip-comments s)
  (let ([out (open-output-string)] [n (string-length s)])
    (let loop ([i 0] [comment? #f])
      (cond
        [(fx= i n) (get-output-string out)]
        [comment?
         (if (char=? (string-ref s i) #\newline)
             (begin (write-char #\newline out) (loop (fx+ i 1) #f))
             (loop (fx+ i 1) #t))]
        [(and (char=? (string-ref s i) #\\) (fx< (fx+ i 1) n))
         (write-char #\\ out) (write-char (string-ref s (fx+ i 1)) out) (loop (fx+ i 2) #f)]
        [(char=? (string-ref s i) #\%) (loop (fx+ i 1) #t)]
        [else (write-char (string-ref s i) out) (loop (fx+ i 1) #f)]))))

(define (control-sequence s i)
  (let ([n (string-length s)])
    (if (and (fx< (fx+ i 1) n) (char=? (string-ref s i) #\\) (char-alphabetic? (string-ref s (fx+ i 1))))
        (let loop ([j (fx+ i 1)])
          (if (and (fx< j n) (char-alphabetic? (string-ref s j)))
              (loop (fx+ j 1))
              (values (substring s (fx+ i 1) j) j)))
        (values #f (fx+ i 1)))))

(define (skip-space s i)
  (if (and (fx< i (string-length s)) (char-whitespace? (string-ref s i))) (skip-space s (fx+ i 1)) i))

(define (group-end s i)
  (and (fx< i (string-length s)) (char=? (string-ref s i) #\{)
       (let loop ([j (fx+ i 1)] [depth 1])
         (cond
           [(fx= j (string-length s)) #f]
           [(char=? (string-ref s j) #\\) (loop (fx+ j 2) depth)]
           [(char=? (string-ref s j) #\{) (loop (fx+ j 1) (fx+ depth 1))]
           [(char=? (string-ref s j) #\}) (if (fx= depth 1) (fx+ j 1) (loop (fx+ j 1) (fx- depth 1)))]
           [else (loop (fx+ j 1) depth)]))))

(define (group-text s i) (let ([e (group-end s i)]) (and e (substring s (fx+ i 1) (fx- e 1)))))

;; The guide's HTML numbers an anchor for each \index and each entry
;; header, counting within each chapter; a macro whose body holds either
;; adds as many at each use.
(define anchor-commands '("index" "entryheader" "noskipentryheader"))

(define (macro-definitions s)
  (let ([n (string-length s)])
    (let loop ([i 0] [acc '()])
      (if (fx>= i n)
          acc
          (let-values ([(name end) (control-sequence s i)])
            (if (and name (member name '("def" "xdef" "edef" "xedef")))
                (let-values ([(defined after) (control-sequence s end)])
                  (if defined
                      (let* ([body-start (let find ([j after])
                                           (cond [(fx>= j n) n] [(char=? (string-ref s j) #\{) j] [else (find (fx+ j 1))]))]
                             [body-end (or (group-end s body-start) n)])
                        (loop body-end (cons (list defined after body-end (substring s body-start body-end)) acc)))
                      (loop end acc)))
                (loop end acc)))))))

(define (anchors-in body macros)
  (let loop ([i 0] [count 0])
    (if (fx>= i (string-length body))
        count
        (let-values ([(name end) (control-sequence body i)])
          (loop end
            (cond
              [(not name) count]
              [(member name anchor-commands) (fx+ count 1)]
              [(assoc name macros) => (lambda (m) (fx+ count (cdr m)))]
              [else count]))))))

(define (anchoring-macros definitions inherited)
  (fold-left
    (lambda (macros d)
      (let ([count (anchors-in (cadddr d) macros)])
        (if (fx> count 0) (cons (cons (car d) count) macros) macros)))
    inherited
    (reverse definitions)))

(define dropped-commands
  '("returns" "listlibraries" "nolistlibraries" "endentryheader" "endnoskipentryheader" "noindent" "medskip"
    "bigskip" "smallskip" "par" "showit" "label" "index" "hindex" "raw" "schemeinit" "endschemeinit" "generated"
    "endgenerated" "entryheader" "noskipentryheader" "suppress" "formdef"))

(define (tex->text s)
  (let ([out (open-output-string)] [n (string-length s)])
    (let loop ([i 0])
      (when (fx< i n)
        (let ([c (string-ref s i)])
          (cond
            [(let-values ([(name end) (control-sequence s i)]) name)
             (let-values ([(name end) (control-sequence s i)])
                    (cond
                      [(member name '("scheme" "var" "emph" "textit" "bf" "it" "tt" "si" "kw"))
                       (let ([g (group-text s end)])
                         (if g
                             (begin (put-string out (tex->text g)) (loop (group-end s end)))
                             (loop end)))]
                      [(member name '("schemedisplay" "endschemedisplay")) (put-string out "\n") (loop end)]
                      [(member name '("label" "index" "hindex" "ref" "pageref" "cite"))
                       (let ([e (group-end s (skip-space s end))]) (loop (or e end)))]
                      [(string=? name "ChezScheme") (put-string out "Chez Scheme") (loop end)]
                      [(string=? name "dots") (put-string out "...") (loop end)]
                      [(string=? name "Space") (put-string out " ") (loop end)]
                      [else (loop end)]))]
            [(and (char=? c #\\) (fx< (fx+ i 1) n))
             (let ([next (string-ref s (fx+ i 1))])
               (cond
                 [(char=? next #\\) (put-string out "\n")]
                 [(memv next '(#\space #\,)) (put-string out " ")]
                 [else (write-char next out)])
               (loop (fx+ i 2)))]
            [(memv c '(#\{ #\})) (loop (fx+ i 1))]
            [(char=? c #\~) (write-char #\space out) (loop (fx+ i 1))]
            [(and (char=? c #\_) (fx< (fx+ i 1) n) (not (char-whitespace? (string-ref s (fx+ i 1))))) (loop (fx+ i 1))]
            [else (write-char c out) (loop (fx+ i 1))]))))
    (collapse-space (get-output-string out))))

(define (collapse-space s)
  (let ([lines (let split ([i 0] [start 0] [acc '()])
                 (cond
                   [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
                   [(char=? (string-ref s i) #\newline) (split (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
                   [else (split (fx+ i 1) start acc)]))])
    (let loop ([lines lines] [acc '()] [blank? #t])
      (cond
        [(null? lines) (string-trim (apply string-append (reverse acc)))]
        [(string=? (string-trim (car lines)) "")
         (loop (cdr lines) (if blank? acc (cons "\n\n" acc)) #t)]
        [else (loop (cdr lines) (cons (string-append (string-trim (car lines)) " ") acc) #f)]))))

(define (string-trim s)
  (let* ([n (string-length s)]
         [start (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i))]
         [end (let loop ([i n]) (if (and (fx> i start) (char-whitespace? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
    (substring s start end)))

(define (shorten s)
  (if (fx<= (string-length s) text-limit)
      s
      (let loop ([i text-limit])
        (cond
          [(fx= i 0) (substring s 0 text-limit)]
          [(and (char=? (string-ref s i) #\space) (char=? (string-ref s (fx- i 1)) #\.)) (substring s 0 i)]
          [else (loop (fx- i 1))]))))

(define-record-type entry
  (nongenerative) (sealed #t)
  (fields (mutable names) (mutable forms) (mutable category) anchor (mutable start) (mutable end)))

(define (category-name s)
  (let ([prefix "\\category"])
    (if (and (fx> (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix))
        (let ([c (substring s (string-length prefix) (string-length s))])
          (cond
            [(string=? c "threadparameter") "thread parameter"]
            [(string=? c "globalparameter") "global parameter"]
            [else c]))
        (tex->text s))))

(define (condition-names text)
  (let ([d (guard (c [#t #f]) (read (open-string-input-port text)))])
    (if (and (list? d) (fx>= (length d) 5) (eq? (car d) 'define-condition-type))
        (append (list (symbol->string (cadr d)) (symbol->string (cadddr d)) (symbol->string (list-ref d 4)))
                (map (lambda (f) (symbol->string (cadr f))) (filter pair? (list-tail d 5))))
        '())))

(define (chapter-entries s inherited)
  (let* ([macros (anchoring-macros (macro-definitions s) inherited)]
         [n (string-length s)])
    (let loop ([i 0] [anchor 0] [current #f] [acc '()])
      (define (close acc at) (if current (begin (entry-end-set! current at) (cons current acc)) acc))
      (if (fx>= i n)
          (reverse (close acc n))
          (let-values ([(name end) (control-sequence s i)])
            (cond
              [(not name) (loop end anchor current acc)]
              [(member name '("entryheader" "noskipentryheader"))
               (let ([e (make-entry '() '() #f anchor end end)])
                 (loop end (fx+ anchor 1) e (close acc i)))]
              [(member name '("section" "chapter" "subsection"))
               (loop end anchor #f (close acc i))]
              [(and current (string=? name "formdef"))
               (let* ([a (skip-space s end)] [b (group-end s a)] [c (and b (group-end s b))] [d (and c (group-end s c))])
                 (if d
                     (begin
                       (entry-names-set! current (append (entry-names current) (list (group-text s a))))
                       (unless (entry-category current) (entry-category-set! current (category-name (group-text s b))))
                       (entry-forms-set! current (append (entry-forms current) (list (tex->text (group-text s c)))))
                       (entry-start-set! current d)
                       (loop d anchor current acc))
                     (loop end anchor current acc)))]
              [(and current (string=? name "conditionformdef"))
               (let* ([a (skip-space s end)] [b (group-end s a)])
                 (if b
                     (let ([names (condition-names (group-text s a))])
                       (entry-names-set! current (append (entry-names current) names))
                       (entry-category-set! current "condition type")
                       (entry-forms-set! current (list (tex->text (group-text s a))))
                       (entry-start-set! current b)
                       (loop b anchor current acc))
                     (loop end anchor current acc)))]
              [(member name '("endentryheader" "endnoskipentryheader"))
               (when current (entry-start-set! current end))
               (loop end anchor current acc)]
              [(member name anchor-commands) (loop end (fx+ anchor 1) current acc)]
              [(assoc name macros) => (lambda (m) (loop end (fx+ anchor (cdr m)) current acc))]
              [else (loop end anchor current acc)]))))))

(define (tspl-anchors source)
  (let ([index (call-with-input-file (string-append source "/csug/tspl4/out.hidx") read)]
        [table (make-hashtable string-hash string=?)])
    (for-each
      (lambda (e)
        (when (and (vector? e) (fx>= (vector-length e) 6) (equal? (vector-ref e 5) "emph")
                   (pair? (vector-ref e 2)) (string? (car (vector-ref e 2))))
          (let ([name (car (vector-ref e 2))] [url (vector-ref e 1)])
            (unless (hashtable-contains? table name)
              (hashtable-set! table name
                (string-append tspl-base (if (string=? (substring url 0 2) "./") (substring url 2 (string-length url)) url)))))))
      index)
    table))

;; The R6RS texts hold one page per file, each a line per paragraph; code
;; is a block from a line "CODE: text" to a line "END CODE", and an entry's
;; header is its form and its category joined by two zero-width non-joiners.
(define r6rs-pages '("r6rs/final/pages/final__html__r6rs__r6rs-Z-H-" "r6rs-lib/final/pages/final__html__r6rs-lib__r6rs-lib-Z-H-"))

(define r6rs-libraries '((rnrs) (rnrs eval) (rnrs mutable-pairs) (rnrs mutable-strings) (rnrs r5rs)))

(define r6rs-categories '("procedure" "syntax" "auxiliary syntax" "condition type"))

(define header-separator (string #\x200C #\x200C))

(define (string-search s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (cond
        [(fx> (fx+ i m) n) #f]
        [(string=? (substring s i (fx+ i m)) part) i]
        [else (loop (fx+ i 1))]))))

(define (without-zero-width s)
  (list->string (filter (lambda (c) (not (char=? c #\x200C))) (string->list s))))

(define (read-lines path)
  (call-with-input-file path
    (lambda (in) (let loop ([acc '()]) (let ([l (get-line in)]) (if (eof-object? l) (reverse acc) (loop (cons l acc))))))))

;; "syntax (expand)" is written "syntax ( expand)" once, and one header,
;; bytevector-fill!'s, has no category.
(define (r6rs-category s)
  (let* ([c (string-trim s)]
         [c (let ([at (string-search c "( ")])
              (if at (string-append (substring c 0 (fx+ at 1)) (substring c (fx+ at 2) (string-length c))) c))])
    (and (or (string=? c "") (exists (lambda (k) (or (string=? c k) (string=? c (string-append k " (expand)")))) r6rs-categories))
         c)))

(define (header-of line)
  (let ([at (string-search line header-separator)])
    (and at
         (let ([category (r6rs-category (substring line (fx+ at 2) (string-length line)))])
           (and category (cons (string-trim (substring line 0 at)) category))))))

(define (open-parens s)
  (fold-left (lambda (n c) (case c [(#\() (fx+ n 1)] [(#\)) (fx- n 1)] [else n])) 0 (string->list s)))

(define (form-name form)
  (let ([start (if (and (fx> (string-length form) 0) (char=? (string-ref form 0) #\()) 1 0)])
    (substring form start (element-end form start))))

;; A documented form names each argument by one datum of the form, a
;; metavariable such as <case clause> counting as one; an ellipsis
;; marks the arguments before it as repeatable. A < starts a
;; metavariable only at the start of an element and before a letter,
;; since names such as < and string<? hold one too.
(define (element-end form i)
  (let ([n (string-length form)])
    (define (metavariable-end i)
      (and (fx< (fx+ i 1) n) (char-alphabetic? (string-ref form (fx+ i 1)))
           (let loop ([j (fx+ i 1)])
             (cond
               [(fx= j n) #f]
               [(char=? (string-ref form j) #\>) (fx+ j 1)]
               [(memv (string-ref form j) '(#\( #\) #\[ #\] #\<)) #f]
               [else (loop (fx+ j 1))]))))
    (let loop ([i i] [depth 0] [start? #t])
      (cond
        [(fx= i n) i]
        [(and start? (char=? (string-ref form i) #\<) (metavariable-end i)) => (lambda (j) (loop j depth #f))]
        [(memv (string-ref form i) '(#\( #\[)) (loop (fx+ i 1) (fx+ depth 1) #t)]
        [(memv (string-ref form i) '(#\) #\]))
         (if (fx= depth 0) i (loop (fx+ i 1) (fx- depth 1) #f))]
        [(char-whitespace? (string-ref form i)) (if (fx= depth 0) i (loop (fx+ i 1) depth #t))]
        [else (loop (fx+ i 1) depth #f)]))))

(define (form-parameters form)
  (let ([n (string-length form)])
    (and (fx> n 1) (char=? (string-ref form 0) #\()
         (let ([head-end (element-end form 1)])
           (let loop ([i head-end] [spans '()])
             (cond
               [(fx>= i n) #f]
               [(char-whitespace? (string-ref form i)) (loop (fx+ i 1) spans)]
               [(memv (string-ref form i) '(#\) #\]))
                (let* ([spans (reverse spans)]
                       [text (lambda (span) (substring form (car span) (cdr span)))]
                       [last (and (pair? spans) (car (last-pair spans)))]
                       [rest? (and last (let ([t (text last)])
                                          (and (fx>= (string-length t) 3)
                                               (string=? (substring t (fx- (string-length t) 3) (string-length t)) "..."))))])
                  (vector (substring form 1 head-end) rest?
                    (list->vector
                      (if (and rest? (string=? (text last) "...") (pair? (cdr spans)))
                          (list-head spans (fx- (length spans) 1))
                          spans))))]
               [else (let ([end (element-end form i)]) (loop end (cons (cons i end) spans)))]))))))

(define (with-parameters entry)
  (list->vector (append (vector->list entry) (list (vector-map form-parameters (vector-ref entry 2))))))

;; A header that leaves a parenthesis open continues on the lines after
;; it, in a code block, which can hold the next header too, or on ordinary
;; lines. A form too long for one line is a code block followed by a
;; header that has only the category.
(define (r6rs-page-entries lines)
  (let loop ([lines lines] [headers '()] [text '()] [acc '()])
    (define (close) (if (null? headers) acc (cons (list (reverse headers) (reverse text)) acc)))
    (define (open-header?) (and (pair? headers) (null? text) (fx> (open-parens (caar headers)) 0)))
    (define (continue-header line)
      (cons (cons (format "~a ~a" (caar headers) line) (cdar headers)) (cdr headers)))
    (define (finish-code rest code-lines)
      (cond
        [(null? headers) (loop rest headers text acc)]
        [(open-header?)
         (loop rest (cons (cons (format "~a~{ ~a~}" (caar headers) code-lines) (cdar headers)) (cdr headers)) text acc)]
        [(null? code-lines) (loop rest headers text acc)]
        [else (loop rest headers (cons (single-spaced (format "~{~a~^ ~}" code-lines)) text) acc)]))
    (cond
      [(null? lines) (reverse (close))]
      [(string=? (car lines) "CODE: text")
       (let code ([rest (cdr lines)] [code-lines '()])
         (cond
           [(or (null? rest) (string=? (car rest) "END CODE") (header-of (car rest)))
            (let ([rest (if (and (pair? rest) (string=? (car rest) "END CODE")) (cdr rest) rest)]
                  [code-lines (reverse code-lines)])
              (cond
                [(and (pair? rest) (pair? code-lines) (header-of (car rest)))
                 => (lambda (h)
                      (if (string=? (car h) "")
                          (loop (cons (format "~{~a~^ ~}~a~a" code-lines header-separator (cdr h)) (cdr rest))
                            headers text acc)
                          (finish-code rest code-lines)))]
                [else (finish-code rest code-lines)]))]
           [(string=? (string-trim (car rest)) "") (code (cdr rest) code-lines)]
           [else (code (cdr rest) (cons (string-trim (without-zero-width (car rest))) code-lines))]))]
      [(header-of (car lines))
       => (lambda (h)
            (if (null? text)
                (loop (cdr lines) (cons h headers) text acc)
                (loop (cdr lines) (list h) '() (close))))]
      [(and (fx>= (string-length (car lines)) 8) (string=? (substring (car lines) 0 8) "SECTION "))
       (loop (cdr lines) '() '() (close))]
      [(or (string=? (string-trim (car lines)) "") (string=? (car lines) "END CODE") (null? headers))
       (loop (cdr lines) headers text acc)]
      [(open-header?) (loop (cdr lines) (continue-header (string-trim (without-zero-width (car lines)))) text acc)]
      [else (loop (cdr lines) headers (cons (string-trim (without-zero-width (car lines))) text) acc)])))


(define (single-spaced s)
  (let ([out (open-output-string)])
    (let loop ([cs (string->list s)] [space? #f])
      (cond
        [(null? cs) (get-output-string out)]
        [(char-whitespace? (car cs)) (loop (cdr cs) #t)]
        [else (when space? (write-char #\space out)) (write-char (car cs) out) (loop (cdr cs) #f)]))))

;; The chapter on the entry format shows the headers of real bindings as
;; examples of the notation.
(define (entry-format-chapter? lines)
  (let loop ([lines (filter (lambda (l) (not (string=? (string-trim l) ""))) lines)])
    (and (pair? lines) (pair? (cdr lines))
         (if (and (fx> (string-length (car lines)) 8) (string=? (substring (car lines) 0 8) "Chapter "))
             (string=? (cadr lines) "Entry format")
             (loop (cdr lines))))))

;; A name documented twice, as => is by cond and by guard, keeps its first
;; entry, so the pages are read in the reports' order.
(define (r6rs-entries dir)
  (let ([table (make-hashtable string-hash string=?)]
        [bound (let ([t (make-hashtable string-hash string=?)])
                 (for-each (lambda (s) (hashtable-set! t (symbol->string s) #t))
                   (environment-symbols (apply environment r6rs-libraries)))
                 t)])
    (for-each
      (lambda (page)
        (let ([path (string-append dir "/" page)])
          (when (file-exists? path)
            (let ([lines (read-lines path)])
              (unless (entry-format-chapter? lines)
                (for-each
                  (lambda (entry)
                    (let ([headers (car entry)]
                          [text (shorten (format "~{~a~^\n\n~}" (cadr entry)))])
                      (for-each
                        (lambda (h)
                          (let ([name (form-name (car h))])
                            (when (and (hashtable-contains? bound name) (not (hashtable-contains? table name)))
                              (hashtable-set! table name
                                (vector (cdr h)
                                  (list->vector (map (lambda (h) (without-zero-width (car h)))
                                                     (filter (lambda (o) (string=? (form-name (car o)) name)) headers)))
                                  text)))))
                        headers)))
                  (r6rs-page-entries lines)))))))
      (apply append (map (lambda (prefix) (map (lambda (n) (format "~a~a.txt" prefix n)) (iota 22))) r6rs-pages)))
    (when (fx= (hashtable-size table) 0) (errorf 'generate-docs "~a holds no R6RS entries" dir))
    (let ([compositions (hashtable-ref table "caar" #f)])
      (when compositions
        (vector-for-each
          (lambda (name)
            (when (and (composition-of-car-and-cdr? name) (not (hashtable-contains? table name)))
              (hashtable-set! table name
                (vector (vector-ref compositions 0) (vector (format "(~a pair)" name)) (vector-ref compositions 2)))))
          (hashtable-keys bound))))
    table))

;; The report documents the 28 compositions of car and cdr in one entry
;; headed by four of them.
(define (composition-of-car-and-cdr? name)
  (let ([n (string-length name)])
    (and (fx<= 4 n 6) (char=? (string-ref name 0) #\c) (char=? (string-ref name (fx- n 1)) #\r)
         (for-all (lambda (c) (memv c '(#\a #\d))) (string->list (substring name 1 (fx- n 1)))))))

;; A (chezscheme) binding takes the report's text only when it is the
;; binding the report describes; Chez's case, for one, is not.
(define (same-binding-as-r6rs? name)
  (let ([probe (lambda (env) (eval `(syntax (... ,(string->symbol name))) env))])
    (free-identifier=? (probe (environment '(chezscheme))) (probe (apply environment r6rs-libraries)))))

;; A misread page shows as a form whose parentheses do not balance or an
;; entry of the report without text, so either fails the generation rather
;; than give a wrong hover.
(define (check-entries chez rnrs)
  (define (check! entries text-required?)
    (vector-for-each
      (lambda (v)
        (vector-for-each
          (lambda (form)
            (unless (fx= (open-parens form) 0)
              (errorf 'generate-docs "the form ~s of ~a does not balance" form (vector-ref v 0))))
          (vector-ref v 2))
        (when (and text-required? (string=? (vector-ref v 3) "") (not (string=? (vector-ref v 1) "")))
          (errorf 'generate-docs "the entry of ~a has no text" (vector-ref v 0))))
      entries))
  (check! chez #f)
  (check! rnrs #t))

(define (generate source r6rs output)
  (let* ([csug (string-append source "/csug/")]
         [prep (strip-comments (read-file (string-append csug "tspl4-prep.stex")))]
         [inherited (anchoring-macros (macro-definitions prep) '())]
         [tspl (tspl-anchors source)]
         [chez (make-hashtable string-hash string=?)]
         [report (r6rs-entries r6rs)])
    (for-each
      (lambda (chapter)
        (let ([s (strip-comments (read-file (string-append csug chapter ".stex")))])
          (for-each
            (lambda (e)
              (let ([text (shorten (tex->text (substring s (entry-start e) (entry-end e))))]
                    [url (format "~a~a.html#./~a:s~a" csug-base chapter chapter (entry-anchor e))])
                (for-each
                  (lambda (name)
                    (unless (hashtable-contains? chez name)
                      (hashtable-set! chez name
                        (vector name (or (entry-category e) "") (list->vector (entry-forms e)) text url
                          (hashtable-ref tspl name #f)))))
                  (entry-names e))))
            (chapter-entries s inherited))))
      chapters)
    (let ([documented (lambda (library)
                        (let ([names (map symbol->string (environment-symbols (environment library)))]
                              [chez? (equal? library '(chezscheme))])
                          (list->vector
                            (list-sort (lambda (a b) (string<? (vector-ref a 0) (vector-ref b 0)))
                              (filter values
                                (map (lambda (name)
                                       (let ([t (hashtable-ref tspl name #f)] [r (hashtable-ref report name #f)])
                                         (cond
                                           [(and chez? (hashtable-ref chez name #f)) => values]
                                           [(and r (or (not chez?) (same-binding-as-r6rs? name)))
                                            (vector name (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) #f t)]
                                           [t (vector name "" (vector) "" #f t)]
                                           [else #f])))
                                     names))))))])
      (let ([chez-entries (documented '(chezscheme))] [rnrs-entries (documented '(rnrs))])
        (check-entries chez-entries rnrs-entries)
        (call-with-output-file output
          (lambda (out)
            (put-string out ";; Generated by tools/generate-docs.ss; edits here are lost when it runs again.\n")
            (parameterize ([print-unicode #f])
              (pretty-print
                `(library (lsp docs-data)
                   (export documentation-data)
                   (import (chezscheme))
                   (define documentation-data
                     '(((chezscheme) . ,(vector-map with-parameters chez-entries))
                       ((rnrs) . ,(vector-map with-parameters rnrs-entries)))))
                out)))
          'replace)))))

(let ([args (command-line-arguments)])
  (unless (fx= (length args) 3)
    (errorf 'generate-docs "usage: scheme --script tools/generate-docs.ss CHEZ-SOURCE R6RS OUTPUT"))
  (apply generate args))
