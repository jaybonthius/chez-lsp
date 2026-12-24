(define-record-type analyze-request
  (nongenerative) (sealed #t)
  (fields id path text kind language forms overlays verify? rename imported-names?))

;; language is #f for a file in no language, and otherwise the name of the
;; library its path makes it, empty when that is none.

;; A text the server gives for a file, which this run reads in place of the
;; file: an open document's unsaved text, or a text a rename would write.
;; The library search returns a temporary copy, since Chez reads a library
;; only from a file, and every source object read from the copy is given
;; the file's own path, so the copy's path never reaches a fact.
(define-record-type overlay
  (nongenerative) (sealed #t)
  (fields path text (mutable copy) (mutable sfd)))

(define run-overlays (make-thread-parameter '()))
(define run-overlay-directory (make-thread-parameter #f))

(define (overlay-for path)
  (and (string? path) (pair? (run-overlays))
       (let ([real (resolved-path (absolute-source-path path))])
         (find (lambda (o) (string=? (overlay-path o) real)) (run-overlays)))))

(define (overlay-of-copy path)
  (find (lambda (o) (equal? (overlay-copy o) path)) (run-overlays)))

(define (run-directory)
  (or (unbox (run-overlay-directory))
      (let ([d (temporary-directory)]) (set-box! (run-overlay-directory) d) d)))

(define (overlay-copy! o)
  (or (overlay-copy o)
      (let ([copy (join-path (join-path (run-directory) (number->string (length (filter overlay-copy (run-overlays)))))
                    (path-last (overlay-path o)))])
        (write-text-file! copy (overlay-text o))
        (overlay-copy-set! o copy)
        copy)))

(define (document-copy request)
  (join-path (join-path (run-directory) "document") (path-last (analyze-request-path request))))

;; Code a macro runs can read a source file with open-source-file, which
;; takes a file only when its checksum is that of the text the expander
;; read, and otherwise searches the source directories for one by the
;; file's name; so a copy of each text read in place of its file is placed
;; in a directory of its own at the end of them.
(define (text-copy-directories request)
  (let ([path (analyze-request-path request)] [text (analyze-request-text request)])
    (map path-parent
      (append
        (if (guard (c [#t #f]) (string=? (decode-source-bytes (read-file-bytes path)) text))
            '()
            (let ([copy (document-copy request)]) (write-text-file! copy text) (list copy)))
        (map overlay-copy! (run-overlays))))))

(define (substitute-sfd s)
  (let ([o (overlay-of-copy (source-file-descriptor-path s))])
    (if o
        (or (overlay-sfd o)
            (let ([sfd (make-source-file-descriptor (overlay-path o)
                         (open-bytevector-input-port (string->utf8 (overlay-text o))))])
              (overlay-sfd-set! o sfd)
              sfd))
        s)))

(define (with-overlays request thunk)
  (let ([dir (box #f)])
    (dynamic-wind
      void
      (lambda ()
        (parameterize ([run-overlays (map (lambda (o) (make-overlay (car o) (cdr o) #f #f))
                                          (analyze-request-overlays request))]
                       [run-overlay-directory dir])
          (thunk)))
      (lambda () (when (unbox dir) (delete-tree! (unbox dir)))))))

(define-record-type worker-settings
  (nongenerative) (sealed #t)
  (fields root library-directories library-extensions ambiguous-libraries case-sensitive?
          undefined-variable-warnings? preload documented-libraries))

;; Chez's compiler warnings are told apart only by their unformatted
;; messages, which are undocumented; the self-test checks each entry.
(define warning-rules
  '(("possible incorrect argument count in call ~a" . argument-count)
    ("~? in call to ~s" . format-string)
    ("possible attempt to reference undefined variable ~s" . undefined-variable)
    ("possible attempt to assign undefined variable ~s" . undefined-variable)))

(define (warning-only? c) (and (warning? c) (not (serious-condition? c))))

;; An unbound identifier is also a syntax violation, so it is tested first.
(define (condition-rule c)
  (cond
    [(not (condition? c)) 'expansion-error]
    [(warning-only? c)
     (cond
       [(and (message-condition? c) (assoc (condition-message c) warning-rules)) => cdr]
       [else 'compiler-warning])]
    [(lexical-violation? c) 'read-error]
    [(undefined-violation? c) 'unbound-identifier]
    [(syntax-violation? c) 'syntax-error]
    [else 'expansion-error]))

(define location-marker (string #\nul))

(define (remove-all s part)
  (let ([n (string-length part)] [out (open-output-string)])
    (let loop ([i 0])
      (cond
        [(fx> (fx+ i n) (string-length s))
         (put-string out (substring s i (string-length s)))
         (get-output-string out)]
        [(string=? (substring s i (fx+ i n)) part) (loop (fx+ i n))]
        [else (write-char (string-ref s i) out) (loop (fx+ i 1))]))))

(define (string-prefix? prefix s)
  (and (fx<= (string-length prefix) (string-length s))
       (string=? prefix (substring s 0 (string-length prefix)))))

(define (string-search s part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (cond
        [(fx> (fx+ i n) (string-length s)) #f]
        [(string=? (substring s i (fx+ i n)) part) i]
        [else (loop (fx+ i 1))]))))

(define (string-index s c start)
  (let loop ([i start])
    (cond
      [(fx>= i (string-length s)) #f]
      [(char=? (string-ref s i) c) i]
      [else (loop (fx+ i 1))])))

;; The position goes into the diagnostic's span, so the text Chez appends
;; for it, and the kind of condition, which the severity shows, are removed.
(define (condition-text printed)
  (let* ([text (remove-all (remove-all printed (string-append " at line 0, char 0 of " location-marker))
                 (string-append " near line 0, char 0 of " location-marker))])
    (cond
      [(or (string-prefix? "Exception in " text) (string-prefix? "Warning in " text))
       ;; The procedure's name before the message can hold a colon of its own.
       (let ([colon (string-search text ": ")])
         (if colon
             (substring text (fx+ colon 2) (string-length text))
             text))]
      [(string-prefix? "Exception: " text) (substring text 11 (string-length text))]
      [(string-prefix? "Warning: " text) (substring text 9 (string-length text))]
      [else text])))

(define max-message-length 8000)

(define (condition-message+source c)
  (if (not (condition? c))
      (values (parameterize ([print-level 3] [print-length 6])
                (format "non-condition value ~s was raised" c))
              #f)
      (let ([source #f])
        (let ([text (parameterize ([current-locate-source-object-source
                                    (lambda (src start? cache?)
                                      (unless source (set! source src))
                                      (values location-marker 0 0))])
                      (call-with-string-output-port (lambda (p) (display-condition c p))))])
          (let ([message (condition-text text)])
            (values (if (fx> (string-length message) max-message-length)
                        (string-append (substring message 0 max-message-length) "...")
                        (if (string=? message "") "unknown error" message))
                    source))))))

;; A form a macro built around what the file says has its place in the
;; macro's library; the parts the file wrote keep theirs.
(define (first-source own? x)
  (let ([a (syntax->annotation x)])
    (if (and a (own? (annotation-source a)))
        (annotation-source a)
        (syntax-case x ()
          [(head . rest) (or (first-source own? #'head) (first-source own? #'rest))]
          [_ #f]))))

(define (library-name-strings name)
  (and (list? name) (pair? name) (symbol? (car name))
       (map symbol->string (filter symbol? name))))

(define (library-form-name x)
  (let ([d (if (annotation? x) (annotation-stripped x) x)])
    (and (pair? d) (eq? (car d) 'library) (pair? (cdr d))
         (library-name-strings (cadr d)))))

(define (irritant-libraries c)
  (if (and (condition? c) (irritants-condition? c) (list? (condition-irritants c)))
      (filter values
        (map (lambda (x) (and (list? x) (andmap symbol? x) (pair? x) (library-name-strings x)))
             (condition-irritants c)))
      '()))

(define loading-libraries (make-thread-parameter '()))

(define-record-type run-file
  (nongenerative) (sealed #t)
  (fields index path sfd library include? (mutable stamp) (mutable hash) (mutable text)))

(define max-conditions 1000)

(define-record-type run-condition
  (nongenerative) (sealed #t)
  (fields rule message file span form dependency libraries))


(define (offset-location text offset)
  (let loop ([i 0] [line 1] [column 1])
    (cond
      [(or (fx>= i offset) (fx>= i (string-length text))) (values line column)]
      [(char=? (string-ref text i) #\newline) (loop (fx+ i 1) (fx+ line 1) 1)]
      [else (loop (fx+ i 1) line (fx+ column 1))])))

(define (compiler-parameters)
  (list optimize-level debug-level generate-inspector-information generate-procedure-source-information
        generate-profile-forms generate-interrupt-trap enable-cross-library-optimization
        enable-arithmetic-left-associative enable-error-source-expression enable-type-recovery
        enable-unsafe-application enable-unsafe-variable-reference commonization-level
        compile-interpret-simple run-cp0 cp0-effort-limit cp0-score-limit cp0-outer-unroll-limit
        print-radix print-gensym print-graph print-brackets print-unicode print-char-name
        print-precision print-vector-length print-extended-identifiers print-level print-length
        subset-mode current-expand current-eval timer-interrupt-handler keyboard-interrupt-handler
        library-search-handler current-make-source-object))

;; Project code can change any of these through eval-when or from a
;; transformer; each run restores the values the worker started with.
(define (with-restored-parameters saved thunk)
  (let loop ([ps (compiler-parameters)] [vs saved])
    (if (null? ps)
        (thunk)
        (parameterize ([(car ps) (car vs)]) (loop (cdr ps) (cdr vs))))))

(define (save-compiler-parameters) (map (lambda (p) (p)) (compiler-parameters)))

;; No run can undo a change to one of these parameters or a shared object
;; it mapped, so a later run in the same worker would see them where a
;; fresh worker would not; a worker whose fingerprint changed during a run
;; is recycled. The fingerprint misses other state a run leaves behind,
;; such as a shared object loaded again although it was already mapped,
;; or a thread left running.
(define global-parameters
  (list collect-generation-radix collect-maximum-generation collect-maximum-generation-threshold-factor
        collect-notify collect-request-handler collect-trip-bytes console-input-port console-output-port
        debug-on-exception enable-object-backreferences enable-object-counts heap-reserve-ratio
        in-place-minimum-generation release-minimum-generation))

(define (process-fingerprint)
  (cons (map (lambda (p) (p)) global-parameters)
        (mapped-files)))

(define (mapped-files)
  (let ([text (guard (c [#t ""]) (call-with-input-file "/proc/self/maps" get-string-all))])
    (let loop ([lines (split-lines text)] [acc '()])
      (if (null? lines)
          (list-sort string<? acc)
          (let ([slash (string-index (car lines) #\/ 0)])
            (loop (cdr lines)
                  (let ([file (and slash (substring (car lines) slash (string-length (car lines))))])
                    (if (and file (not (member file acc))) (cons file acc) acc))))))))

(define (split-lines s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (if (fx> i start) (cons (substring s start i) acc) acc))]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (discarding-port)
  (let-values ([(port get) (open-bytevector-output-port)]) port))

(define-record-type run-outcome
  (nongenerative) (sealed #t)
  (fields request captures log annotations library-name completed-forms leftover environment-names import-entries
          imported-bindings))

(define adapter-shapes #f)

(define expander-patched? #f)

(define (run-analysis request settings saved-parameters fingerprint)
  (let* ([path (analyze-request-path request)]
         [text (analyze-request-text request)]
         [kind (analyze-request-kind request)]
         [sfd (text-source-file-descriptor path text)]
         [files (make-eq-hashtable)]
         [file-list '()]
         [library-stamps (make-hashtable string-hash string=?)]
         [library-names (make-hashtable string-hash string=?)]
         [absent (make-hashtable string-hash string=?)]
         [conditions '()]
         [condition-count 0]
         [seen (make-hashtable equal-hash equal?)]
         [raise-contexts (make-weak-eq-hashtable)]
         [missing-contexts (make-hashtable equal-hash equal?)]
         [recycle? #f]
         [own-library #f]
         [interaction (interaction-environment-for kind)]
         [walker (and (analyze-request-verify? request)
                      (make-canonical-walker adapter-shapes verification-shapes
                        (canonical-sender (analyze-request-id request))
                        (lambda () own-library)
                        (analyze-request-rename request)
                        (let ([copy #f])
                          (lambda (p)
                            (unless copy (set! copy (document-copy request)))
                            (cond
                              [(and (string? p) (overlay-of-copy p)) => overlay-path]
                              [(equal? p copy) path]
                              [else p])))
                        (lambda (p) (run-file-text-of request p))))])
    (define (add-file! s path library include?)
      (let ([f (make-run-file (length file-list) path s library include? #f #f #f)])
        (hashtable-set! files s f)
        (set! file-list (cons f file-list))
        f))
    (define (note-sfd! s)
      (unless (hashtable-ref files s #f)
        (let ([p (absolute-source-path (source-file-descriptor-path s))])
          (let ([library (or (hashtable-ref library-descriptors s #f) (and (string? p) (hashtable-ref library-names p #f)))])
            (when library (hashtable-set! library-descriptors s library))
            (add-file! s p library (and (not library) (null? (loading-libraries))))))))
    (define (own-source? s)
      (and s (let ([f (hashtable-ref files (source-object-sfd s) #f)])
               (and f (or (fx= (run-file-index f) 0) (run-file-include? f))))))
    (define (record! c form)
      (let*-values ([(message printed-source) (condition-message+source c)]
                    [(source)
                     (values
                       (or (and printed-source (null? (loading-libraries-at c)) (syntax-violation? c)
                                (begin (note-sfd! (source-object-sfd printed-source))
                                       (not (own-source? printed-source)))
                                (first-source own-source? (syntax-violation-form c)))
                           printed-source))])
        (let* ([rule (condition-rule c)]
               [file (and source (source-object? source)
                          (begin (note-sfd! (source-object-sfd source))
                                 (hashtable-ref files (source-object-sfd source) #f)))]
               [span (and file (list (run-file-index file) (source-object-bfp source) (source-object-efp source)))]
               [stack (loading-libraries-at c)]
               [key (list rule message span)])
          (when (and walker (not (warning-only? c)))
            ((canonical-walk-error! walker) form c))
          (unless (or (hashtable-ref seen key #f) (fx>= condition-count max-conditions))
            (hashtable-set! seen key #t)
            (set! condition-count (fx+ condition-count 1))
            (set! conditions
              (cons (make-run-condition rule message file span form
                      (and (pair? stack) (car (last-pair stack)))
                      (if span '() (irritant-libraries c)))
                    conditions))))))
    (define (loading-libraries-at c)
      (let ([raised (hashtable-ref raise-contexts c '())])
        (cond
          [(pair? raised) raised]
          [(missing-context c) => values]
          [else (loading-libraries)])))
    ;; Chez's library manager catches an error while it loads a library and
    ;; raises it again outside the load, so a library that was not found
    ;; is placed by the libraries being loaded when the search failed.
    (define (note-missing! name)
      (unless (hashtable-contains? missing-contexts name)
        (hashtable-set! missing-contexts name (loading-libraries))))
    (define (missing-context c)
      (let ([names (irritant-libraries c)])
        (and (pair? names)
             (let ([stack (hashtable-ref missing-contexts (map string->symbol (car names)) #f)])
               (and (pair? stack) stack)))))
    (define (note-library! src name)
      (let ([src (absolute-source-path src)])
        (hashtable-set! library-names src (library-name-strings name))
        (hashtable-set! library-paths (library-name-strings name) src)
        (unless (overlay-for src)
          (let ([stamp (file-stamp src)])
            (when stamp (hashtable-set! library-stamps src stamp))))))
    (define (note-absent! p) (hashtable-set! absent (absolute-source-path p) #t))
    (define (source-object-wrapper previous)
      (lambda (s bfp efp)
        (let ([s (substitute-sfd s)])
          (note-sfd! s)
          (previous s bfp efp))))
    (define (read-units)
      (let loop ([forms (analyze-request-forms request)] [i 0] [acc '()])
        (if (null? forms)
            (reverse acc)
            (let ([x (guard (c [#t (record! c i) #f]) (read-form text sfd (car forms)))])
              (loop (cdr forms) (fx+ i 1) (if x (cons (cons i x) acc) acc))))))
    (add-file! sfd path #f #f)
    (dynamic-wind
      void
      (lambda ()
        (with-overlays request
          (lambda ()
            ;; A language can be read only where its library is found.
            (let* ([units (if (analyze-request-language request) '() (read-units))]
                   [outcome
                    (begin
                      (set! own-library
                        (and (string=? kind "library")
                             (or (request-language-library request)
                                 (and (pair? units) (library-form-library-name (cdar units))))))
                      (compile-units request settings saved-parameters sfd units interaction
                        (lambda (form thunk) (compiling record! raise-contexts form thunk))
                        note-library! note-absent! note-missing! source-object-wrapper
                        (lambda () (set! recycle? #t))
                        walker
                        (lambda (read)
                          (let ([read-kind (analyze-request-kind read)])
                            (set! own-library (and (string=? read-kind "library") (request-language-library read)))
                            (when (and (string=? read-kind "script") (not (string=? kind "script")))
                              (set! kind read-kind)
                              (set! interaction (interaction-environment-for kind))))
                          interaction)))]
                   [phase0-syntax (and walker ((canonical-walk-finish! walker)))])
              (finish-run request text sfd (reverse file-list) library-stamps absent (reverse conditions)
                (or recycle? (not (equal? fingerprint (process-fingerprint)))) outcome settings files phase0-syntax)))))
      (lambda () (release-interaction-environment! kind interaction)))))

(define (run-source-locator request)
  (let ([texts (make-hashtable string-hash string=?)])
    (define (text-of path)
      (or (hashtable-ref texts path #f)
          (let ([t (run-file-text-of request path)]) (hashtable-set! texts path t) t)))
    (lambda (src start? cache?)
      (let* ([path (source-file-descriptor-path (source-object-sfd src))]
             [text (and (string? path) (text-of path))]
             [fp (if start? (source-object-bfp src) (source-object-efp src))])
        (if (and text (fx<= fp (string-length text)))
            (let-values ([(line column) (offset-location text fp)]) (values path line column))
            (values))))))

(define (run-file-text-of request path)
  (cond
    [(equal? path (analyze-request-path request)) (analyze-request-text request)]
    [(overlay-for path) => overlay-text]
    [else (guard (c [#t #f]) (decode-source-bytes (read-file-bytes path)))]))

(define (compiling record! raise-contexts form thunk)
  (guard (c [#t (record! c form) #f])
    (with-exception-handler
      (lambda (c)
        (if (warning-only? c)
            (begin (record! c form) (values))
            (begin
              (when (condition? c) (hashtable-set! raise-contexts c (loading-libraries)))
              (raise-continuable c))))
      thunk)
    #t))

(define (eval-wrapper previous)
  (case-lambda
    [(x) ((eval-wrapper previous) x (interaction-environment))]
    [(x env)
     (let ([name (library-form-name x)])
       (if name
           (parameterize ([loading-libraries (cons name (loading-libraries))])
             (let ([o (and (annotation? x) (overlay-for (source-file-descriptor-path (source-object-sfd (annotation-source x)))))])
               ;; Chez puts the directory of the file it read first, which
               ;; for an overlay is the copy's, where a relative include
               ;; would find another file or none.
               (if o
                   (parameterize ([source-directories (cons (path-parent (overlay-path o)) (source-directories))])
                     (previous x env))
                   (previous x env))))
           (previous x env)))]))

(define (with-expansion-observer log thunk)
  (if log
      (parameterize ([(expand-observer-parameter) (expansion-log-observer log)]) (thunk))
      (thunk)))

;; Every environment Chez makes leaves an entry, under the environment's
;; token, on the property list of each symbol it binds, and nothing public
;; removes it; every later lookup of the symbol passes it. A program or a
;; library defines nothing in the interaction environment, so they share
;; one for the worker's life, as they share its installed libraries. A
;; script defines its names there, so it has a fresh one, whose entries are
;; removed by its token once its analysis is over; the canonical walk reads
;; them by that token too. Copying walks every symbol the process has
;; interned unless it is given the symbols to copy, and the analyses intern
;; every name they read.
(define scheme-symbols (environment-symbols (scheme-environment)))
(define shared-environment (copy-environment (scheme-environment) #t scheme-symbols))

(define (record-field-accessor x type-name field-name)
  (let* ([rtd (#%$record-type-descriptor x)] [names (vector->list (record-type-field-names rtd))])
    (unless (and (eq? (record-type-name rtd) type-name) (memq field-name names))
      (errorf 'record-field-accessor "~s is not a ~a with a field ~a" x type-name field-name))
    (record-accessor rtd (fx- (length names) (length (memq field-name names))))))

(define environment-top-ribcage (record-field-accessor shared-environment 'env 'top-ribcage))
(define top-ribcage-key (record-field-accessor (environment-top-ribcage shared-environment) 'top-ribcage 'key))
(define (environment-token environment) (top-ribcage-key (environment-top-ribcage environment)))

(define (interaction-environment-for kind)
  (if (string=? kind "script")
      (copy-environment (scheme-environment) #t scheme-symbols)
      shared-environment))

(define (release-interaction-environment! kind environment)
  (when (string=? kind "script")
    (let ([token (environment-token environment)])
      (for-each (lambda (s) (#%$sremprop s token)) (oblist)))))

(define (request-language-library request)
  (let ([name (analyze-request-language request)]) (and (pair? name) name)))

;; A language is no import of the file's forms, but a change to it changes
;; what they mean.
(define (language-entries text)
  (map (lambda (strings) (list (map string->symbol strings) #f #f))
       (language-line-libraries (substring text 0 (language-line-end text)))))

;; A path guesses that a file in a language is a library; a language with
;; scripts says whether its forms make one, and its name where no library
;; directory gives one.
(define (request-as-read request reading)
  (let ([library-name (language-reading-forms-library-name reading)])
    (if (and library-name (string=? (analyze-request-kind request) "library"))
        (let ([written (library-name (map strip (language-reading-forms reading)))])
          (make-analyze-request (analyze-request-id request) (analyze-request-path request)
            (analyze-request-text request) (if written "library" "script")
            (or (request-language-library request) written '())
            (analyze-request-forms request) (analyze-request-overlays request) (analyze-request-verify? request)
            (analyze-request-rename request) (analyze-request-imported-names? request)))
        request)))

(define (language-units request sfd)
  (let* ([reading (read-language-file (analyze-request-text request) sfd)]
         [request (request-as-read request reading)]
         [kind (analyze-request-kind request)]
         [name (request-language-library request)])
    (when (and (string=? kind "library") (not name))
      (language-problem "this file is under no library directory, so it is no library; add the directory its name starts from to library-directories in .cz"))
    (values
      (map (lambda (form) (cons 0 form))
           (cond
             [(string=? kind "library") (list (language-library-form reading name))]
             [(string=? kind "program") (list (language-program-form reading))]
             [else (language-script-forms reading name)]))
      (language-reading-forms reading)
      request)))

;; The hooks are made inside the run, after its parameters are restored, so
;; they wrap the expander in force and not one captured earlier.
;; read! is told the request as a language's file makes it, and returns the
;; environment to compile it in.
(define (compile-units request settings saved-parameters sfd units environment compiling note-library! note-absent!
                       note-missing! source-object-wrapper recycle! walker read!)
  (let* ([path (analyze-request-path request)]
         [kind (analyze-request-kind request)]
         [library? (string=? kind "library")]
         [library-name (and library?
                            (or (request-language-library request)
                                (and (pair? units) (library-form-library-name (cdar units)))))]
         [unit (cons path library-name)]
         [log (and expander-patched? adapter-shapes (new-expansion-log))]
         [directory (current-directory)]
         [completed '()]
         [leftover 0]
         [units units]
         [own-forms #f]
         [script-environment (and (string=? kind "script") environment)]
         [captures '()]
         [environment-names '()]
         [import-entries '()]
         [imported '()])
    ;; A program is one unit of all its forms.
    (define (unit-compiled! indices ok?)
      (let ([n (if log ((expansion-log-end-of-unit! log)) 0)])
        (when ok?
          (set! leftover (fx+ leftover n))
          (set! completed (append (reverse (if (list? indices) indices (list indices))) completed)))))
    (with-restored-parameters saved-parameters
      (lambda ()
        (dynamic-wind
          void
          (lambda ()
            (with-dependency-loading settings note-library! note-absent! note-missing!
              (lambda ()
                (parameterize ([source-directories
                                (append (if library? (list (path-parent path)) '())
                                        (list (worker-settings-root settings))
                                        (worker-settings-library-directories settings)
                                        (if (run-overlay-directory) (text-copy-directories request) '()))]
                               [optimize-level 2]
                               [generate-inspector-information #f]
                               ;; A verification writes a quoted procedure's
                               ;; source, which a program reads through the
                               ;; inspector.
                               [generate-procedure-source-information (and walker #t)]
                               ;; Chez places a source in a message by reading
                               ;; its file, which for a text given in its place
                               ;; is another text: the two sides of a
                               ;; verification would print one place apart.
                               [current-locate-source-object-source
                                (if walker (run-source-locator request) (current-locate-source-object-source))]
                               [undefined-variable-warnings (worker-settings-undefined-variable-warnings? settings)]
                               [case-sensitive (worker-settings-case-sensitive? settings)]
                               [interaction-environment environment]
                               [current-make-source-object (source-object-wrapper (current-make-source-object))])
                  (let-values ([(expand-hook eval-hook captured) (capture-hooks unit walker)])
                    (parameterize ([current-eval (eval-wrapper eval-hook)]
                                   [current-expand expand-hook]
                                   [expansion-unit unit])
                      (with-expansion-observer log
                        (lambda ()
                          (when (analyze-request-language request)
                            (compiling 0
                              (lambda ()
                                (let-values ([(language-units forms read) (language-units request sfd)])
                                  (set! request read)
                                  (set! kind (analyze-request-kind read))
                                  (set! library? (string=? kind "library"))
                                  (set! library-name (and library? (request-language-library read)))
                                  (set-cdr! unit library-name)
                                  (interaction-environment (read! read))
                                  (when (string=? kind "script")
                                    (set! script-environment (interaction-environment)))
                                  (set! units language-units)
                                  (set! own-forms forms)))))
                          (cond
                            [(string=? kind "program")
                             (when (fx= (length units) (length (analyze-request-forms request)))
                               (let ([forms (map cdr units)])
                                 (unit-compiled! (map car units)
                                   (compiling 0
                                     (lambda ()
                                       (compile-to-port
                                         (if (and (fx= (length forms) 1)
                                                  (let ([d (strip (car forms))])
                                                    (and (pair? d) (eq? (car d) 'top-level-program))))
                                             forms
                                             (list (cons 'top-level-program forms)))
                                         (discarding-port) sfd))))))]
                            [(and library? (not (fx= (length units) (length (analyze-request-forms request))))) (void)]
                            [else
                             (for-each
                               (lambda (u)
                                 (let ([installed? (and library? (library-installed-with-dependents? (cdr u)))]
                                       [reinstalled? (and library? (member (library-form-library-name (cdr u)) (library-list)) #t)])
                                   (unit-compiled! (car u)
                                     (compiling (car u)
                                       (lambda () (compile-to-port (list (cdr u)) (discarding-port) sfd))))
                                   (when reinstalled? (forget-import-environments!))
                                   (when library?
                                     (if (or installed? (shadows-another-file? path (cdr u)))
                                         (recycle!)
                                         (let ([name (library-form-library-name (cdr u))])
                                           ;; Its importers in later runs find it installed,
                                           ;; without a search that would say where it is.
                                           (when name
                                             (hashtable-set! library-descriptors sfd (library-name-strings name))
                                             (hashtable-set! library-paths (library-name-strings name) path)))))))
                               units)]))))
                    (set! captures (captured))
                    (unless walker
                      (set! import-entries
                        (append (import-entries-of kind (map cdr units))
                                (if (analyze-request-language request) (language-entries (analyze-request-text request)) '())))
                      (when (analyze-request-imported-names? request)
                        (set! imported
                          (imported-bindings kind (map cdr units) own-forms (worker-settings-documented-libraries settings))))
                      (set! environment-names
                        (guard (c [(serious-condition? c) '()])
                          (analysis-environment-names kind (map cdr units) script-environment
                            (worker-settings-documented-libraries settings))))))))))
          (lambda ()
            (set-timer 0)
            (current-directory directory)))))
    (make-run-outcome request captures log (or own-forms (map cdr units)) library-name (reverse completed) leftover
      environment-names import-entries imported)))

;; Chez opens a path that starts with ./ or ../, or one the library search
;; found in a relative library directory that project code set, relative to
;; the current directory, and keeps it so in the file's descriptor; the
;; server and the linter resolve paths against their own directories.
(define (absolute-source-path p)
  (if (and (string? p) (not (path-absolute? p)))
      (let loop ([parts (split-path (string-append (current-directory) "/" p))] [kept '()])
        (cond
          [(null? parts) (apply string-append (map (lambda (part) (string-append "/" part)) (reverse kept)))]
          [(member (car parts) '("" ".")) (loop (cdr parts) kept)]
          [(string=? (car parts) "..") (loop (cdr parts) (if (null? kept) kept (cdr kept)))]
          [else (loop (cdr parts) (cons (car parts) kept))]))
      p))

(define (split-path p)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(fx= i (string-length p)) (reverse (cons (substring p start i) parts))]
      [(char=? (string-ref p i) #\/) (loop (fx+ i 1) (fx+ i 1) (cons (substring p start i) parts))]
      [else (loop (fx+ i 1) start parts)])))

;; Compiling a library installs it in the worker, which changes what later
;; analyses in this worker import. When the library search would find
;; another file for its name, as for a variant written for another Scheme,
;; they would import this one instead of the file Chez loads; when the
;; library was already installed and other installed libraries require it,
;; they keep the old one, and a library importing both then sees two
;; bindings for one name. Either way the result says so and the worker is
;; recycled.
(define (library-form-library-name form)
  (let ([d (if (annotation? form) (annotation-stripped form) form)])
    (and (pair? d) (eq? (car d) 'library) (pair? (cdr d)) (list? (cadr d))
         (let ([name (filter symbol? (cadr d))])
           (and (pair? name) name)))))

(define (library-installed-with-dependents? form)
  (let ([name (library-form-library-name form)])
    (and name
         (member name (library-list))
         (exists
           (lambda (other)
             (and (not (equal? other name))
                  (exists (lambda (required) (equal? (filter symbol? required) name))
                          (guard (c [#t '()]) (library-requirements other)))))
           (library-list)))))

(define (stamp->json s) (if s (list->vector (file-stamp->list s)) 'null))

(define (span-location file span)
  (and file (fx> (run-file-index file) 0) (run-file-text file)
       (let-values ([(line column) (offset-location (run-file-text file) (cadr span))])
         (format "~a:~a:~a" (run-file-path file) line column))))

;; Where the library search found each library this worker loaded; a
;; library loaded in an earlier run is not searched for again.
(define library-paths (make-hashtable equal-hash equal?))

;; Code a macro makes is placed in the macro's library, which may have been
;; loaded in an earlier run. A file read as a library can later be included,
;; so the descriptor of that reading tells them apart, and its path does not.
(define library-descriptors (make-weak-eq-hashtable))

;; A key can name a file this run did not read: a library a warm worker
;; loaded in an earlier run, which it reports with the hash and stamp of
;; that load.
(define known-files (make-hashtable string-hash string=?))

(define (form-spans request indices)
  (let ([forms (list->vector (analyze-request-forms request))])
    (list->vector
      (map (lambda (i) (let ([f (vector-ref forms i)]) (vector (form-span-start f) (form-span-end f)))) indices))))

(define (imported-names-json import)
  (vector (if (car import) (list->vector (map symbol->string (car import))) 'null)
    (list->vector
      (map (lambda (b)
             (let ([variable (hashtable-ref variable-definitions (cdr b) #f)])
               (vector (car b)
                 (if (and (not variable) (keyword-definition-of (cdr b))) "keyword" "variable")
                 (signature-json (and variable (definition-parameters variable))))))
           (cdr import)))))

(define (facts-json outcome file-list files)
  (let ([extra '()] [by-path (make-hashtable string-hash string=?)])
    (define (file-index source)
      (let ([f (hashtable-ref files (source-object-sfd source) #f)])
        (and f (or (fx= (run-file-index f) 0) (run-file-include? f)) (run-file-hash f) (run-file-index f))))
    (define (path-index path)
      (or (hashtable-ref by-path path #f)
          (let ([known (hashtable-ref known-files path #f)])
            (and known
                 (let ([i (fx+ (length file-list) (length extra))])
                   (set! extra (cons (vector path (vector-ref known 0) (vector-ref known 1) (vector-ref known 2)) extra))
                   (hashtable-set! by-path path i)
                   i)))))
    ;; A library the worker already holds is not read, and is still a file
    ;; whose change makes this analysis out of date.
    (define (imported-path strings)
      (let ([path (hashtable-ref library-paths strings #f)])
        (when path (path-index path))
        (or path 'null)))
    (for-each (lambda (f) (when (and (string? (run-file-path f)) (run-file-hash f))
                            (hashtable-set! by-path (run-file-path f) (run-file-index f))))
      file-list)
    (let ([c (collect-facts adapter-shapes (run-outcome-captures outcome) (run-outcome-log outcome)
               (string=? (analyze-request-kind (run-outcome-request outcome)) "script")
               (cons (analyze-request-path (run-outcome-request outcome)) (run-outcome-library-name outcome))
               (run-outcome-annotations outcome)
               (lambda (s) (file-index s)))])
      (let* ([json (collected->json c file-index path-index (run-outcome-library-name outcome))]
             ;; An import outside the header, in a script or a body
             ;; or an included file, shows only as a requirement of
             ;; the compiled code; a warm worker finds such a library
             ;; installed, so the files it read do not show it.
             [imports
              (let ([entries (run-outcome-import-entries outcome)])
                (append
                  (map (lambda (entry)
                         (let ([strings (map symbol->string (car entry))]
                               [span (let ([s (and (annotation? (cadr entry)) (annotation-source (cadr entry)))])
                                       (and s (eqv? (file-index s) 0) s))])
                           (vector (list->vector strings) (imported-path strings)
                             (if span (source-object-bfp span) 'null) (if span (source-object-efp span) 'null)
                             (if (caddr entry) (list->vector (caddr entry)) 'null))))
                       entries)
                  (map (lambda (name)
                         (let ([strings (map symbol->string name)])
                           (vector (list->vector strings) (imported-path strings) 'null 'null 'null)))
                       (filter (lambda (name) (not (assoc name entries))) (collected-imports c)))))])
        (values
          (append json
            (list (cons 'completedForms (form-spans (run-outcome-request outcome) (run-outcome-completed-forms outcome)))
                  (cons 'imports (list->vector imports))
                  (cons 'includes
                    (list->vector (map run-file-index (filter run-file-include? (cdr file-list)))))
                  (cons 'environment
                    (list->vector
                      (map (lambda (e)
                             (vector (car e) (if (cdr e) (list->vector (map symbol->string (cdr e))) 'null)))
                           (run-outcome-environment-names outcome))))
                  (cons 'importedNames
                    (list->vector (map imported-names-json (run-outcome-imported-bindings outcome))))))
          (reverse extra)
          (collected-unresolved-labels c)
          (collected-unknown-records c)
          (fx+ (collected-unpaired c) (run-outcome-leftover outcome)))))))

(define (finish-run request text sfd file-list library-stamps absent conditions recycle? outcome settings files
                    phase0-syntax)
  (let ([changed? #f])
    (for-each
      (lambda (f)
        (if (fx= (run-file-index f) 0)
            (begin
              (run-file-hash-set! f (source-text-hash text))
              (run-file-text-set! f text)
              (run-file-stamp-set! f (file-stamp (run-file-path f))))
            ;; Chez's include reads the file, never an overlay, so only a
            ;; library the search gave as a copy has the overlay's text.
            (let* ([path (run-file-path f)]
                   [o (let ([o (overlay-for path)]) (and o (eq? (overlay-sfd o) (run-file-sfd f)) o))]
                   [stamp (and (not o)
                               (or (and (string? path) (hashtable-ref library-stamps path #f))
                                   (and (string? path) (file-stamp path))))]
                   [bytes (and stamp (guard (c [(i/o-error? c) #f]) (read-file-bytes path)))])
              (if (and bytes
                       (let ([check (make-source-file-descriptor path (open-bytevector-input-port bytes))])
                         (= (source-file-descriptor-checksum check) (source-file-descriptor-checksum (run-file-sfd f))))
                       (or (not (run-file-library f))
                           (let ([now (file-stamp path)]) (and now (file-stamp=? now stamp)))))
                  (let ([decoded (decode-source-bytes bytes)])
                    (run-file-stamp-set! f stamp)
                    (run-file-text-set! f decoded)
                    (run-file-hash-set! f (source-text-hash decoded)))
                  (if o
                      (begin
                        (run-file-text-set! f (overlay-text o))
                        (run-file-hash-set! f (source-text-hash (overlay-text o))))
                      (set! changed? #t))))))
      file-list)
    (let ([file-json
           (lambda (f)
             (let ([path (run-file-path f)])
               (vector (if (string? path) path (format "~a" path))
                       (or (run-file-hash f) 'null)
                       (stamp->json (run-file-stamp f))
                       (let ([name (run-file-library f)])
                         (if name (list->vector name) 'null)))))])
      (let-values ([(facts extra unresolved unknown unpaired)
                    (if (and adapter-shapes (not changed?) (not (analyze-request-verify? request)))
                        (facts-json outcome file-list files)
                        (values 'null '() 0 0 0))])
        (unless changed?
          (for-each
            (lambda (f)
              (when (and (string? (run-file-path f)) (run-file-hash f))
                (let ([j (file-json f)])
                  (hashtable-set! known-files (run-file-path f) (vector (vector-ref j 1) (vector-ref j 2) (vector-ref j 3))))))
            file-list))
        (list (cons 'type "result")
              (cons 'id (analyze-request-id request))
              (cons 'status (if changed? "failed" "complete"))
              (cons 'failure (if changed? "file-changed" 'null))
              (cons 'conditions
                (list->vector
                  (map (lambda (c)
                         (let ([file (run-condition-file c)] [span (run-condition-span c)])
                           (list (cons 'rule (symbol->string (run-condition-rule c)))
                                 (cons 'message (run-condition-message c))
                                 (cons 'span (if span (list->vector span) 'null))
                                 (cons 'form (or (run-condition-form c) 'null))
                                 (cons 'dependency (if (run-condition-dependency c) (list->vector (run-condition-dependency c)) 'null))
                                 (cons 'location (or (and span (span-location file span)) 'null))
                                 (cons 'libraries (list->vector (map list->vector (run-condition-libraries c)))))))
                       conditions)))
              (cons 'files (list->vector (append (map file-json file-list) extra)))
              (cons 'includes
                (list->vector (map run-file-index (filter run-file-include? (cdr file-list)))))
              (cons 'absent (list->vector (vector->list (hashtable-keys absent))))
              (cons 'recycle recycle?)
              (cons 'facts facts)
              (cons 'unresolvedLabels unresolved)
              (cons 'unknownRecords unknown)
              (cons 'unpairedDefinitions unpaired)
              (cons 'phase0Syntax (or phase0-syntax 'null))
              (cons 'heapBytes (heap-bytes-after-collection)))))))

;; collect raises while a thread that project code forked is still running;
;; a rendezvous stops every thread first.
(define (heap-bytes-after-collection)
  (parameterize ([collect-request-handler (lambda () (collect (collect-maximum-generation)))])
    (collect-rendezvous))
  (bytes-allocated))

(define warning-fixtures
  '(("(library (cz-self-test arity) (export f) (import (chezscheme)) (define (f x) (car x 1)))"
     . argument-count)
    ("(library (cz-self-test format) (export f) (import (chezscheme)) (define (f x) (format \"~a ~a\" x)))"
     . format-string)
    ("(library (cz-self-test undefined) (export f) (import (chezscheme)) (define (f) (letrec* ([a (b)] [b (lambda () 1)]) a)))"
     . undefined-variable)))

;; A Chez release that rewords a warning in the table is noticed here.
(define (warning-table-self-test saved-parameters)
  (let loop ([fixtures warning-fixtures])
    (if (null? fixtures)
        'ok
        (let* ([source (caar fixtures)] [expected (cdar fixtures)]
               [sfd (text-source-file-descriptor "self-test.sls" source)]
               [rules '()])
          (with-restored-parameters saved-parameters
            (lambda ()
              (parameterize ([undefined-variable-warnings #t] [optimize-level 2])
                (guard (c [#t (set! rules (cons 'error rules))])
                  (with-exception-handler
                    (lambda (c)
                      (if (warning-only? c)
                          (begin (set! rules (cons (condition-rule c) rules)) (values))
                          (raise-continuable c)))
                    (lambda ()
                      (compile-to-port
                        (list (read-form source sfd (make-form-span 0 (string-length source) #t #f)))
                        (discarding-port) sfd)))))))
          (if (memq expected rules)
              (loop (cdr fixtures))
              (format "the fixture for ~a gave ~s" expected (reverse rules)))))))

;; The owner removes the directory it gives when it reaps the worker, so
;; nothing written there outlives a worker killed before its own cleanup.
(define worker-directory #f)

(define (temporary-directory)
  (make-temporary-directory (string-append worker-directory "/run-")))

(define (write-text-file! path text)
  (ensure-directory! (path-parent path))
  (call-with-output-file path (lambda (out) (put-string out text))))

;; That import accepts a library its compile handler installed without
;; writing the object file is how Chez works, not what its guide says.
(define (library-loading-self-test)
  (let ([dir (temporary-directory)] [text "(library (cz-self-test loaded) (export x) (import (chezscheme)) (define x 'loaded))\n"])
    (dynamic-wind
      void
      (lambda ()
        (guard (c [#t (format "the self-test raised: ~a" (printed-condition c))])
          (write-text-file! (join-path dir "cz-self-test/loaded.sls") text)
          (let ([value (with-dependency-loading (make-worker-settings dir (list dir) '(".sls") '() #t #f '() '())
                         (lambda (src name) (void)) (lambda (p) (void)) (lambda (name) (void))
                         (lambda () (eval '(let () (import (cz-self-test loaded)) x) (scheme-environment))))])
            (if (eq? value 'loaded) 'ok (format "the imported library gave ~s" value)))))
      (lambda () (delete-tree! dir)))))

(define (adapter-self-test saved-parameters)
  (guard (c [#t (set! adapter-shapes #f) (format "the self-test raised: ~a" (printed-condition c))])
    (run-adapter-self-test saved-parameters)))

(define (fixture-request dir name kind)
  (let ([path (join-path dir name)] [text (cdr (assoc name (append adapter-fixture-files canonical-fixture-files)))])
    (make-analyze-request 0 path text kind #f
      (let loop ([forms (read-annotated text path)] [acc '()])
        (if (null? forms)
            (reverse acc)
            (let ([s (annotation-source (car forms))])
              (loop (cdr forms) (cons (make-form-span (source-object-bfp s) (source-object-efp s) #t #f) acc)))))
      '() #f #f #f)))

(define (fixture-outcome request settings saved-parameters)
  (let* ([text (analyze-request-text request)]
         [sfd (text-source-file-descriptor (analyze-request-path request) text)]
         [failure #f]
         ;; The self-tests resolve the fixtures' identifiers after they
         ;; compile, by their environments' entries, so these are kept; the
         ;; fixtures are compiled once.
         [outcome (compile-units request settings saved-parameters sfd
                    (map (lambda (form i) (cons i (read-form text sfd form)))
                         (analyze-request-forms request) (iota (length (analyze-request-forms request))))
                    (interaction-environment-for (analyze-request-kind request))
                    (lambda (form thunk)
                      (guard (c [#t (set! failure (printed-condition c)) #f]) (thunk) #t))
                    (lambda (src name) (void)) (lambda (p) (void)) (lambda (name) (void)) (lambda (previous) previous)
                    void #f #f)])
    (if failure
        (format "the fixture ~a did not compile: ~a" (path-last (analyze-request-path request)) failure)
        outcome)))

;; The libraries the first expansion loaded stay installed, so their
;; definitions are registered as an analysis would register them.
(define (register-fixture-definitions! shapes outcome)
  (collect-facts shapes (run-outcome-captures outcome) #f #f
    (cons (analyze-request-path (run-outcome-request outcome)) (run-outcome-library-name outcome))
    (run-outcome-annotations outcome) (lambda (s) #f)))

(define (run-adapter-self-test saved-parameters)
  (let ([dir (temporary-directory)])
    (dynamic-wind
      void
      (lambda ()
        (for-each
          (lambda (f)
            (let ([path (join-path dir (car f))])
              (write-text-file! path (cdr f))
              (hashtable-set! known-files path
                (vector (source-text-hash (cdr f)) (stamp->json (file-stamp path)) 'null))))
          (append adapter-fixture-files canonical-fixture-files))
        (let* ([settings (make-worker-settings dir (list dir) '(".sls") '() #t #f '() '())]
               [library (fixture-request dir "cz-self-test/one.sls" "library")]
               [program (fixture-request dir "cz-self-test/main.sps" "program")]
               [library-outcome (fixture-outcome library settings saved-parameters)]
               [program-outcome (if (string? library-outcome) library-outcome (fixture-outcome program settings saved-parameters))])
          (cond
            [(string? library-outcome) library-outcome]
            [(string? program-outcome) program-outcome]
            [else
             (let ([shapes (learn-shapes (map capture-tree (append (run-outcome-captures library-outcome)
                                                                            (run-outcome-captures program-outcome))))])
               (if (string? shapes)
                   shapes
                   (begin
                     (register-fixture-definitions! shapes library-outcome)
                     (register-fixture-definitions! shapes program-outcome)
                     (set! adapter-shapes shapes)
                     (let* ([result (run-analysis library settings saved-parameters (process-fingerprint))]
                            [problem (or (and (fx> (vector-length (json-field result 'conditions)) 0)
                                              "the fixture gave compiler conditions")
                                         (and (not (eqv? (json-field result 'unknownRecords) 0))
                                              "an unknown record type was reached")
                                         (and (not (eqv? (json-field result 'unresolvedLabels) 0))
                                              "a global reference was not resolved")
                                         (adapter-facts-problem (json-field result 'facts)))])
                       (if problem
                           (set! adapter-shapes #f)
                           (run-canonical-self-test dir settings saved-parameters shapes))
                       (or problem 'ok)))))])))
      (lambda () (delete-tree! dir)))))

;; Verification is unavailable when this fails, and the worker's other work
;; goes on.
(define (run-canonical-self-test dir settings saved-parameters shapes)
  (let* ([trees (lambda (name kind)
                  (let ([outcome (fixture-outcome (fixture-request dir name kind) settings saved-parameters)])
                    (if (string? outcome) outcome (map capture-tree (run-outcome-captures outcome)))))]
         [library (trees "cz-self-test/syntax.sls" "library")]
         [script (if (string? library) library (trees "cz-self-test/syntax.ss" "script"))]
         [outcome (cond
                    [(string? library) library]
                    [(string? script) script]
                    [else (guard (c [#t (format "the self-test raised: ~a" (printed-condition c))])
                            (canonical-self-test shapes library script))])])
    (if (string? outcome)
        (begin (set! verification-shapes #f) (set! verification-failure outcome))
        (begin (set! verification-shapes outcome) (set! verification-failure #f)))))
