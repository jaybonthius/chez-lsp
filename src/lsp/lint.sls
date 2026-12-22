(library (lsp lint)
  (export
    ;; rules
    rule? rule-name rule-category rule-source rule-severity rule-enabled? rule-suppressible?
    rule-summary rule-rationale rule-bad-example rule-good-example
    lint-category lint-category-set fact-source fact-source-set
    all-rules find-rule check-lint-settings
    ;; running
    make-lint-input lint-input? lint-findings unused-import-candidates
    ;; suppression
    suppressions-of apply-suppressions suppression? suppression-rules suppression-start suppression-end
    ;; reports
    make-file-report file-report? file-report-path file-report-text file-report-status
    file-report-reason file-report-missing-sources file-report-findings
    write-text-report write-json-report report-schema-version)
  (import (chezscheme) (analysis reader) (analysis diagnostic) (analysis config)
          (lsp json) (analysis text) (analysis path) (lsp facts) (lsp docs))

  (define-enumeration lint-category (correctness suspicious style restriction) lint-category-set)
  (define-enumeration fact-source (reader compiler expansion) fact-source-set)

  (define-record-type rule
    (nongenerative) (sealed #t)
    (fields name category source severity enabled? suppressible?
            summary rationale bad-example good-example check)
    (protocol
      (lambda (new)
        (lambda (name category source severity enabled? suppressible?
                 summary rationale bad-example good-example check)
          (define (check-field ok? x what)
            (unless ok? (assertion-violationf 'make-rule "~s: ~s is not ~a" name x what)))
          (check-field (symbol? name) name "a symbol")
          (check-field (enum-set-member? category (enum-set-universe (lint-category-set)))
                       category "a lint category")
          (check-field (enum-set-member? source (enum-set-universe (fact-source-set)))
                       source "a fact source")
          (check-field (enum-set-member? severity (enum-set-universe (severity-set)))
                       severity "a severity")
          (check-field (boolean? enabled?) enabled? "a boolean")
          (check-field (boolean? suppressible?) suppressible? "a boolean")
          (for-each
            (lambda (s)
              (check-field (and (string? s) (fx> (string-length s) 0)) s "a non-empty string"))
            (list summary rationale bad-example good-example))
          (check-field (procedure? check) check "a procedure")
          (new name category source severity enabled? suppressible?
               summary rationale bad-example good-example check)))))

  ;; The clause keywords are matched as literals, so rules are made only in
  ;; this library, which binds none of them. A rule is a value, not a
  ;; variable named after it, because Chez already binds names such as
  ;; syntax-error.
  (define-syntax lint-rule
    (syntax-rules (category source default-severity enabled suppressible
                   summary rationale bad-example good-example check)
      [(_ name
          (category c) (source s) (default-severity v) (enabled e) (suppressible u)
          (summary sm) (rationale r) (bad-example b) (good-example g)
          (check proc))
       (make-rule 'name (lint-category c) (fact-source s) (severity v) e u sm r b g proc)]))

  ;; drops is #f until the import-drop test has run, so no import is
  ;; reported unused before it.
  (define-record-type (lint-input new-lint-input lint-input?)
    (nongenerative) (sealed #t)
    (fields path cst compiler-diagnostics sources config facts kind drops))

  (define (compiler-findings rule-name)
    (lambda (input)
      (filter (lambda (d) (eq? (diagnostic-rule d) rule-name))
              (lint-input-compiler-diagnostics input))))

  (define (reader-findings rule-name input)
    (filter (lambda (d) (eq? (diagnostic-rule d) rule-name))
            (vector->list (cst-diagnostics (lint-input-cst input)))))

  ;; The expansion rules use only facts that a stock worker gives as a
  ;; patched one does, so a finding never depends on which ran: a builtin
  ;; target is a keyword only a patched worker reports.
  (define (variable-target? t)
    (or (binder? t)
        (and (symbol? t) (not (eq? t 'builtin)))
        (and (definition-key? t) (eq? (definition-key-kind t) 'variable))))

  (define (header-identifiers c)
    (let-values ([(header specs) (cst-file-header c)])
      (filter token?
        (append
          (if header
              (apply append (map (lambda (e) (list (export-spec-internal e) (export-spec-external e))) (library-header-exports header)))
              '())
          (apply append (map import-spec-identifiers specs))))))

  (define (accounted-starts input)
    (let ([f (lint-input-facts input)] [path (lint-input-path input)] [t (make-eqv-hashtable)])
      (vector-for-each
        (lambda (start)
          (when (exists (lambda (x)
                          (cond
                            [(binder? x) (string=? (binder-path x) path)]
                            [(reference? x) (and (string=? (reference-path x) path) (variable-target? (reference-target x)))]
                            [(assignment? x) (string=? (assignment-path x) path)]
                            [else #f]))
                        (hashtable-ref (facts-at f) start '()))
            (hashtable-set! t start #t)))
        (hashtable-keys (facts-at f)))
      (for-each (lambda (tok) (hashtable-set! t (token-start tok) #t)) (header-identifiers (lint-input-cst input)))
      t))

  (define (tokens-by-name c)
    (let ([t (make-hashtable string-hash string=?)])
      (vector-for-each
        (lambda (tok)
          (when (memq (token-kind tok) '(symbol gensym))
            (hashtable-update! t (symbol-token-name c tok) (lambda (l) (cons tok l)) '())))
        (cst-tokens c))
      t))

  ;; A token that reads as the binder's name and that nothing accounts for
  ;; may be a use the expansion leaves no trace of, such as a name in an
  ;; exported macro's template, so the finding is suppressed.
  (define (every-token-accounted? c by-name accounted name)
    (for-all (lambda (tok) (or (hashtable-contains? accounted (token-start tok)) (cst-quoted-data? c tok)))
             (hashtable-ref by-name name '())))

  (define (intentionally-unused? input name)
    (exists (lambda (pattern) (wildcard-match? pattern name))
            (lint-settings-unused-names (config-lint (lint-input-config input)))))

  ;; A macro can copy one identifier into several binding positions, so a
  ;; span is reported only when every binder there qualifies.
  (define (binder-findings input rule qualifies? message)
    (let ([f (lint-input-facts input)] [path (lint-input-path input)] [c (lint-input-cst input)])
      (if (not f)
          '()
          (let ([groups (make-hashtable equal-hash equal?)] [accounted (accounted-starts input)] [by-name (tokens-by-name c)])
            (for-each
              (lambda (b)
                (when (and (binder-start b) (string=? (binder-path b) path))
                  (hashtable-update! groups (cons (binder-start b) (binder-end b)) (lambda (l) (cons b l)) '())))
              (facts-binders f))
            (filter values
              (map (lambda (span)
                     (let ([group (hashtable-ref groups span '())])
                       (and (for-all (lambda (b)
                                       (and (qualifies? b)
                                            (not (intentionally-unused? input (binder-name b)))
                                            (every-token-accounted? c by-name accounted (binder-name b))))
                                     group)
                            (make-diagnostic rule (severity warning) (car span) (cdr span)
                              (message (car group)) '() (diagnostic-tag-set unnecessary)))))
                   (list-sort (lambda (a b) (fx< (car a) (car b))) (vector->list (hashtable-keys groups)))))))))

  (define (unread? b) (and (fx= (binder-reads b) 0) (fx= (binder-writes b) 0)))

  (define (role-in? b roles) (and (memq (binder-role b) roles) #t))

  ;; A definition in a name position of a body form is one the user wrote
  ;; as such; a name a definition macro made inside its form, such as a
  ;; record's accessor, is not judged.
  (define (name-position-starts c)
    (let* ([forms (map top-level-form-node (vector->list (cst-top-level-forms c)))]
           [header (and (pair? forms) (cst-library-header c (car forms)))]
           [body (if header (list-tail (vector->list (node-data (car forms))) 4) forms)])
      (filter values
        (map (lambda (form)
               (and (node? form) (eq? (node-kind form) 'list) (fx> (vector-length (node-data form)) 1)
                    (let ([second (vector-ref (node-data form) 1)])
                      (cond
                        [(token? second) (token-start second)]
                        [(and (node? second) (eq? (node-kind second) 'list) (fx> (vector-length (node-data second)) 0)
                              (token? (vector-ref (node-data second) 0)))
                         (token-start (vector-ref (node-data second) 0))]
                        [else #f]))))
             body))))

  (define (exported-names c)
    (let-values ([(header specs) (cst-file-header c)])
      (if header
          (filter values (map (lambda (e) (let ([x (export-spec-internal e)]) (and (token? x) (symbol-token-name c x))))
                              (library-header-exports header)))
          '())))

  ;; A language decides what a library in it exports, and may do so under
  ;; other names, so nothing in the text tells.
  (define (exports-in-text? input)
    (let ([c (lint-input-cst input)])
      (or (eq? (lint-input-kind input) 'program)
          (not (cst-language-line c))
          (let-values ([(header specs) (cst-file-header c)]) (and header #t)))))

  (define (unused-definition-findings input)
    (if (and (memq (lint-input-kind input) '(library program))
             (lint-input-facts input)
             (exports-in-text? input)
             (not (exports-identifier-maker? input)))
        (let* ([c (lint-input-cst input)] [exported (exported-names c)] [positions (name-position-starts c)])
          (binder-findings input 'unused-definition
            (lambda (b)
              (and (eq? (binder-role b) 'definition) (unread? b)
                   (not (member (binder-name b) exported))
                   (memq (binder-init b) '(procedure constant reference))
                   (memv (binder-start b) positions)))
            (lambda (b) (format "~a is defined but never used" (binder-name b)))))
        '()))

  ;; A file with an error is not judged: a name the error leaves
  ;; unresolved may be the one an import was meant to provide. Nor is a
  ;; library that exports a name of its own written nowhere in it outside
  ;; the export clause: that definition comes from text the analysis does
  ;; not see, such as a body include/resolve reads, where an exported
  ;; macro's template may name what an import provides, which neither the
  ;; tokens nor the analysis without the import would show.
  (define (unused-import-candidates input)
    (let ([f (lint-input-facts input)] [c (lint-input-cst input)])
      (if (and f (memq (lint-input-kind input) '(library program))
               (not (exists (lambda (d) (eq? (diagnostic-severity d) (severity error))) (lint-input-compiler-diagnostics input)))
               (every-export-written? c (facts-imports f)))
          (let* ([imports (filter (lambda (i) (and (library-import-spec-start i) (library-import-names i))) (facts-imports f))]
                 [in-spec? (lambda (tok) (exists (lambda (i) (and (library-import-spec-start i)
                                                                  (fx<= (library-import-spec-start i) (token-start tok) (library-import-spec-end i))))
                                                 (facts-imports f)))]
                 [named (let ([t (make-hashtable string-hash string=?)])
                          (vector-for-each
                            (lambda (tok)
                              (when (and (memq (token-kind tok) '(symbol gensym)) (not (in-spec? tok)))
                                (hashtable-set! t (symbol-token-name c tok) #t)))
                            (cst-tokens c))
                          t)])
            (map (lambda (i) (cons (library-import-spec-start i) (library-import-spec-end i)))
                 (filter (lambda (i) (not (exists (lambda (n) (hashtable-contains? named n)) (library-import-names i)))) imports)))
          '())))

  (define (every-export-written? c imports)
    (let-values ([(header specs) (cst-file-header c)])
      (or (not header)
          (let* ([clause (vector-ref (node-data (top-level-form-node (vector-ref (cst-top-level-forms c) 0))) 2)]
                 [written (let ([t (make-hashtable string-hash string=?)])
                            (vector-for-each
                              (lambda (tok)
                                (when (and (memq (token-kind tok) '(symbol gensym))
                                           (not (fx<= (node-start clause) (token-start tok) (node-end clause))))
                                  (hashtable-set! t (symbol-token-name c tok) #t)))
                              (cst-tokens c))
                            t)]
                 [imported (lambda (name) (exists (lambda (i) (member name (or (library-import-names i) '()))) imports))])
            (for-all (lambda (name) (or (imported name) (hashtable-contains? written name)))
                     (exported-names c))))))

  (define (unused-import-findings input)
    (let ([drops (lint-input-drops input)] [c (lint-input-cst input)])
      (if drops
          (map (lambda (span)
                 (make-diagnostic 'unused-import (severity warning) (car span) (cdr span)
                   (format "~a is not needed: the file analyses the same without it" (text-substring (cst-text c) (car span) (cdr span)))
                   '() (diagnostic-tag-set unnecessary)))
               (filter (lambda (span) (member span drops)) (unused-import-candidates input)))
          '())))

  (define (signature-admits? clauses n)
    (exists (lambda (c) (let ([k (length (car c))]) (if (cdr c) (fx>= n k) (fx= n k)))) clauses))

  (define (accepted-counts clauses)
    (format "~{~a~^ or ~}"
      (map (lambda (c) (if (cdr c) (format "at least ~a" (length (car c))) (length (car c)))) clauses)))

  (define (call-text t start end)
    (let ([s (text-substring t start end)])
      (if (or (fx> (string-length s) 60) (exists (lambda (ch) (memv ch '(#\newline #\return))) (string->list s)))
          (let ([head (let loop ([i 0]) (if (or (fx= i (string-length s)) (fx>= i 40) (memv (string-ref s i) '(#\newline #\return))) i (loop (fx+ i 1))))])
            (string-append (substring s 0 head) " ...)"))
          s)))

  ;; A call a macro built has no head of its own, so only calls the user
  ;; wrote are judged.
  (define (fact-argument-count-findings input)
    (let ([f (lint-input-facts input)] [c (lint-input-cst input)] [path (lint-input-path input)])
      (if (not f)
          '()
          (let ([reported (map (lambda (d) (cons (diagnostic-start d) (diagnostic-end d)))
                               (filter (lambda (d) (eq? (diagnostic-rule d) 'argument-count)) (lint-input-compiler-diagnostics input)))]
                [seen (make-hashtable equal-hash equal?)])
            (filter values
              (map (lambda (k)
                     (let ([b (call-callee k)])
                       (and (binder? b) (not (eq? (binder-role b) 'top-level)) (fx= (binder-writes b) 0) (binder-signature b)
                            (call-head-start k) (string=? (call-path k) path)
                            (let ([node (cst-node-at-span c (call-start k) (call-end k))])
                              (and node (node? node) (eq? (node-kind node) 'list)
                                   (fx= (fx- (vector-length (node-data node)) 1) (call-argument-count k))))
                            (not (signature-admits? (binder-signature b) (call-argument-count k)))
                            (not (member (cons (call-start k) (call-end k)) reported))
                            (let ([message (format "incorrect argument count in call ~a: ~a accepts ~a"
                                             (call-text (cst-text c) (call-start k) (call-end k)) (binder-name b)
                                             (accepted-counts (binder-signature b)))])
                              (and (not (hashtable-ref seen (list (call-start k) (call-end k) message) #f))
                                   (begin
                                     (hashtable-set! seen (list (call-start k) (call-end k) message) #t)
                                     (make-diagnostic 'argument-count (severity warning) (call-start k) (call-end k)
                                       message '() (diagnostic-tag-set))))))))
                   (facts-calls f)))))))

  (include "lsp/lint/forms.ss")

  (define all-rules
    (list
      (lint-rule read-error
        (category correctness) (source reader) (default-severity error) (enabled #t) (suppressible #f)
        (summary "The text does not read as Scheme data.")
        (rationale "Chez cannot read the file, so nothing in it can be compiled or checked further.")
        (bad-example "(define (f x) (+ x 1)")
        (good-example "(define (f x) (+ x 1))")
        (check (lambda (input)
                 (append (reader-findings 'read-error input)
                         ((compiler-findings 'read-error) input)))))

      (lint-rule missing-closer
        (category correctness) (source reader) (default-severity information) (enabled #t) (suppressible #f)
        (summary "A closing parenthesis or bracket is probably missing before this line.")
        (rationale "When a form is not closed, the indentation of the lines after it shows where the closer was most likely meant to go.")
        (bad-example "(define (f x)\n  (g x)\n(define (h) 1)")
        (good-example "(define (f x)\n  (g x))\n(define (h) 1)")
        (check (lambda (input) (reader-findings 'missing-closer input))))

      (lint-rule syntax-error
        (category correctness) (source compiler) (default-severity error) (enabled #t) (suppressible #f)
        (summary "Chez's expander rejects a form.")
        (rationale "A syntax violation ends the expansion of the form it is in, so the form never runs.")
        (bad-example "(lambda (x x) x)")
        (good-example "(lambda (x y) x)")
        (check (compiler-findings 'syntax-error)))

      (lint-rule unbound-identifier
        (category correctness) (source compiler) (default-severity error) (enabled #t) (suppressible #f)
        (summary "A name is used where nothing binds it.")
        (rationale "Chez refuses to compile a reference to an unbound identifier in a library or a program.")
        (bad-example "(library (a) (export f) (import (chezscheme)) (define (f) (undefined-x 1)))")
        (good-example "(library (a) (export f) (import (chezscheme)) (define (f) (car '(1))))")
        (check (compiler-findings 'unbound-identifier)))

      (lint-rule expansion-error
        (category correctness) (source compiler) (default-severity error) (enabled #t) (suppressible #f)
        (summary "Expanding or compiling a form failed for another reason.")
        (rationale "A missing library, a cyclic import or an error raised by a macro stops the form from compiling.")
        (bad-example "(import (no such library))")
        (good-example "(import (chezscheme))")
        (check (compiler-findings 'expansion-error)))

      (lint-rule ambiguous-library
        (category correctness) (source compiler) (default-severity error) (enabled #t) (suppressible #f)
        (summary "An imported library is supplied by more than one library root of the project.")
        (rationale "Chez would load whichever root comes first in its library directories, with no message; the tools do not guess, and treat the library as not found until library-directories in .cz gives the order or exclude removes the other copies.")
        (bad-example "src/a/b.sls and tests/a/b.sls both define (a b), and a file imports (a b)")
        (good-example "(library-directories \"src\" \"tests\") in the project's .cz")
        (check (compiler-findings 'ambiguous-library)))

      (lint-rule argument-count
        (category correctness) (source compiler) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A procedure is called with a number of arguments it does not accept.")
        (rationale "Chez's compiler can prove that the call fails when it runs, and reports it when the call is in code it keeps; a call in a procedure nothing uses is found from the expansion, but only one written in the source, never one a macro built.")
        (bad-example "(define (f x) x) (f 1 2)")
        (good-example "(define (f x) x) (f 1)")
        (check (lambda (input) (append ((compiler-findings 'argument-count) input) (fact-argument-count-findings input)))))

      (lint-rule format-string
        (category correctness) (source compiler) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A format control string and its arguments disagree.")
        (rationale "Too few or too many arguments, or an unknown directive, make the call fail when it runs.")
        (bad-example "(errorf 'f \"bad ~s ~s\" x)")
        (good-example "(errorf 'f \"bad ~s\" x)")
        (check (compiler-findings 'format-string)))

      (lint-rule undefined-variable
        (category suspicious) (source compiler) (default-severity warning) (enabled #f) (suppressible #t)
        (summary "A variable might be read before it is defined.")
        (rationale "Chez reports a reference that may run before its definition; references from inside a procedure called later are usually safe, so the rule is off by default. It also needs (lint (undefined-variable-warnings #t)).")
        (bad-example "(define a (b)) (define (b) 1)")
        (good-example "(define (b) 1) (define a (b))")
        (check (compiler-findings 'undefined-variable)))

      (lint-rule compiler-warning
        (category correctness) (source compiler) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "Chez's compiler warns about something no other rule names.")
        (rationale "Any warning Chez raises while compiling the file is shown, so none is lost.")
        (bad-example "a form Chez warns about")
        (good-example "the same form without the problem")
        (check (compiler-findings 'compiler-warning)))

      (lint-rule unused-local
        (category correctness) (source expansion) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A local binding is never used.")
        (rationale "A let, letrec or internal definition that nothing reads is dead code or a misspelled use.")
        (bad-example "(let ([n (length xs)] [m 0]) n)")
        (good-example "(let ([n (length xs)]) n)")
        (check (lambda (input)
                 (binder-findings input 'unused-local
                   (lambda (b) (and (role-in? b '(let letrec)) (unread? b)))
                   (lambda (b) (format "~a is bound but never used" (binder-name b)))))))

      (lint-rule unused-definition
        (category correctness) (source expansion) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A definition of a library or a program is never used and not exported.")
        (rationale "Nothing can reach it; a definition made for its effect, one a macro made, and one the library exports are not reported. Scripts are not checked, because files that load them use their definitions, nor is a library in a language that gives it its exports.")
        (bad-example "(library (a) (export f) (import (chezscheme)) (define (hex x) x) (define (f) 1))")
        (good-example "(library (a) (export f) (import (chezscheme)) (define (f) 1))")
        (check unused-definition-findings))

      (lint-rule set-but-unread
        (category correctness) (source expansion) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A local variable is assigned but never read.")
        (rationale "The assignments have no effect, so the variable and its set! forms are dead code or a misspelled use.")
        (bad-example "(let ([y 1]) (set! y 2) x)")
        (good-example "x")
        (check (lambda (input)
                 (binder-findings input 'set-but-unread
                   (lambda (b) (and (role-in? b '(let letrec parameter values)) (fx= (binder-reads b) 0) (fx> (binder-writes b) 0)))
                   (lambda (b) (format "~a is assigned but never read" (binder-name b)))))))

      (lint-rule unused-import
        (category correctness) (source expansion) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "An import spec provides nothing the library or program needs.")
        (rationale "Removing it changes nothing: no token names a binding it provides, and the text analyses with no new diagnostic and every reference keeping its binding without it. Scripts are not checked, because a script's import changes what the interaction environment holds.")
        (bad-example "(import (chezscheme) (only (rnrs) car))")
        (good-example "(import (chezscheme))")
        (check unused-import-findings))

      (lint-rule unused-parameter
        (category style) (source expansion) (default-severity hint) (enabled #f) (suppressible #t)
        (summary "A procedure's parameter is never used.")
        (rationale "Often deliberate, for a callback's arity; name it _ or ignore to say so.")
        (bad-example "(lambda (x y) x)")
        (good-example "(lambda (x _) x)")
        (check (lambda (input)
                 (binder-findings input 'unused-parameter
                   (lambda (b) (and (role-in? b '(parameter)) (unread? b)))
                   (lambda (b) (format "the parameter ~a is never used" (binder-name b)))))))

      (lint-rule unused-values-binding
        (category style) (source expansion) (default-severity hint) (enabled #f) (suppressible #t)
        (summary "A binding of one of several values is never used.")
        (rationale "Taking a set of values apart needs a name for each, so this is usually deliberate.")
        (bad-example "(let-values ([(start end) (bounds)]) start)")
        (good-example "(let-values ([(start _) (bounds)]) start)")
        (check (lambda (input)
                 (binder-findings input 'unused-values-binding
                   (lambda (b) (and (role-in? b '(values)) (unread? b)))
                   (lambda (b) (format "~a is bound but never used" (binder-name b)))))))

      (lint-rule unused-macro
        (category suspicious) (source expansion) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A macro is defined but its name appears nowhere else.")
        (rationale "A define-syntax whose name no other token of the file, of a file it includes, or of its export clause mentions is never used. The definition-forms and syntax-binding-forms of .cz say which forms define a macro. Scripts are not checked, because files that load them use their macros, nor is a library in a language that gives it its exports.")
        (bad-example "(library (a) (export f) (import (chezscheme)) (define-syntax swap! (syntax-rules () [(_ a b) (let ([t a]) (set! a b) (set! b t))])) (define (f) 1))")
        (good-example "(library (a) (export f) (import (chezscheme)) (define (f) 1))")
        (check unused-macro-findings))

      (lint-rule error-format-directive
        (category correctness) (source expansion) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A message passed to error, assertion-violation, warning or syntax-violation holds a format directive.")
        (rationale "These procedures do not format their message: \"bad ~a\" is shown with the ~a as written, followed by the irritants. errorf, assertion-violationf and warningf format it.")
        (bad-example "(error 'parse \"expected a symbol: ~s\" x)")
        (good-example "(errorf 'parse \"expected a symbol: ~s\" x) or (error 'parse \"expected a symbol\" x)")
        (check error-format-directive-findings))

      (lint-rule literal-mutation
        (category correctness) (source expansion) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A literal constant is mutated.")
        (rationale "A quoted list, a string literal or a vector literal is one object that every run of the code shares; Chez does not stop a change to it, so the change persists into later calls.")
        (bad-example "(define (fresh) (let ([s \"abc\"]) (string-set! \"abc\" 0 #\\x) s))")
        (good-example "(define (fresh) (let ([s (string-copy \"abc\")]) (string-set! s 0 #\\x) s))")
        (check literal-mutation-findings))

      (lint-rule eq-on-literal
        (category correctness) (source expansion) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A string, flonum, bignum, pair, vector or bytevector literal is compared by identity.")
        (rationale "eq?, memq, assq, remq and eq hashtables compare identity, and two equal strings or numbers need not be the same object, so the result is unspecified. Fixnums and characters are not reported, as Chez compares them by value with eq?.")
        (bad-example "(eq? command \"quit\")")
        (good-example "(string=? command \"quit\")")
        (check eq-on-literal-findings))

      (lint-rule duplicate-case-datum
        (category correctness) (source expansion) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A key of a case clause is a key of an earlier clause too.")
        (rationale "case chooses the first clause that holds the key, so the later clause is never chosen for it; R6RS's case compares keys with eqv? and Chez's with equal?, and the rule follows the case the file imports. A case in a macro's transformer and a case keyword some form of the file rebinds are not judged.")
        (bad-example "(case x [(a b) 1] [(a) 2])")
        (good-example "(case x [(a b) 1] [(c) 2])")
        (check duplicate-case-datum-findings))

      (lint-rule top-level-redefinition
        (category suspicious) (source expansion) (default-severity warning) (enabled #t) (suppressible #t)
        (summary "A script defines a name a second time, or defines a name Chez Scheme binds.")
        (rationale "At the top level a define assigns the interaction environment, so a second definition silently replaces the first, and defining car replaces Chez's car for all code that runs after it. Chez rejects both in a library or a top-level program, so only scripts are checked; a file meant to be reloaded can suppress the rule.")
        (bad-example "(define (g x) x)\n(define (g x) (+ x 1))")
        (good-example "(define (g x) (+ x 1))")
        (check top-level-redefinition-findings))

      (lint-rule shadowed-standard-name
        (category suspicious) (source expansion) (default-severity warning) (enabled #f) (suppressible #t)
        (summary "A local binding shadows a standard procedure.")
        (rationale "Inside the binding's scope a call of the standard procedure calls the local value instead, which fails only when it runs. Deliberate shadowing is common, so the rule is off by default.")
        (bad-example "(define (f list) (list 1 2))")
        (good-example "(define (f items) (list 1 2))")
        (check shadowed-standard-name-findings))

      (lint-rule catch-all-guard
        (category suspicious) (source expansion) (default-severity warning) (enabled #f) (suppressible #t)
        (summary "A guard clause catches every condition.")
        (rationale "A clause whose test is #t or else turns a bug into a default value. It is right at a boundary that reports and carries on, so the rule is off by default.")
        (bad-example "(guard (e [#t default-config]) (load-config path))")
        (good-example "(guard (e [(i/o-file-does-not-exist-error? e) default-config]) (load-config path))")
        (check catch-all-guard-findings))

      (lint-rule if-to-when
        (category style) (source expansion) (default-severity hint) (enabled #f) (suppressible #t)
        (summary "An if has no else branch.")
        (rationale "when says that only the true case does anything, and takes several expressions.")
        (bad-example "(if (dirty? b) (save! b))")
        (good-example "(when (dirty? b) (save! b))")
        (check if-to-when-findings))

      (lint-rule if-boolean
        (category style) (source expansion) (default-severity hint) (enabled #f) (suppressible #t)
        (summary "An if returns #t and #f.")
        (rationale "(if c #t #f) is c when c is a boolean, and (if c #f #t) is (not c).")
        (bad-example "(if (null? xs) #t #f)")
        (good-example "(null? xs)")
        (check if-boolean-findings))

      (lint-rule if-begin
        (category style) (source expansion) (default-severity hint) (enabled #f) (suppressible #t)
        (summary "An arm of an if is a begin.")
        (rationale "cond takes several expressions in each clause, so the begin is not needed.")
        (bad-example "(if (dirty? b) (begin (save! b) (log! b)) (skip b))")
        (good-example "(cond [(dirty? b) (save! b) (log! b)] [else (skip b)])")
        (check if-begin-findings))

      (lint-rule old-define-record
        (category style) (source expansion) (default-severity hint) (enabled #f) (suppressible #t)
        (summary "A record type is defined with Chez's define-record.")
        (rationale "define-record-type is the R6RS form, with sealed, nongenerative and protocol clauses.")
        (bad-example "(define-record point (x y))")
        (good-example "(define-record-type point (fields x y))")
        (check old-define-record-findings))

      (lint-rule mutex-pairing
        (category restriction) (source expansion) (default-severity warning) (enabled #f) (suppressible #t)
        (summary "A mutex is taken with mutex-acquire.")
        (rationale "with-mutex releases the mutex when the body exits by an error; a mutex taken with mutex-acquire stays held, and the next thread to take it waits for ever.")
        (bad-example "(mutex-acquire m) (update!) (mutex-release m)")
        (good-example "(with-mutex m (update!))")
        (check mutex-pairing-findings))

      (lint-rule thread-hazards
        (category restriction) (source expansion) (default-severity warning) (enabled #f) (suppressible #t)
        (summary "A construct that behaves differently with threads: make-parameter, call/1cc, or a foreign procedure without __collect_safe.")
        (rationale "A parameter made with make-parameter is shared by every thread; a one-shot continuation must not cross threads; a foreign call that is not __collect_safe holds up every other thread's collection while it blocks. Whether each matters depends on the program, so the rule is off by default.")
        (bad-example "(define current-buffer (make-parameter #f))")
        (good-example "(define current-buffer (make-thread-parameter #f))")
        (check thread-hazards-findings))

      (lint-rule unused-suppression
        (category correctness) (source reader) (default-severity warning) (enabled #t) (suppressible #f)
        (summary "A suppression comment covers no finding, or names a rule that cannot be suppressed.")
        (rationale "A suppression that does nothing hides nothing today but will hide a real finding later.")
        (bad-example "(define x 1) ; czlint: ignore argument-count")
        (good-example "(define x 1)")
        (check (lambda (input) '())))

      ;; The three rules below are reported by the tools themselves, not by
      ;; a check, so that every diagnostic code has an explanation.
      (lint-rule analysis-failed
        (category correctness) (source reader) (default-severity information) (enabled #t) (suppressible #f)
        (summary "Chez could not check the file, so only the reader's findings are shown.")
        (rationale "An analysis that ends without a result, because the analysed code crashed, hung, exited or ran out of memory, or a file changed while it was read, leaves the file unchecked; the note says why, so the file is never silently unchecked.")
        (bad-example "(define-syntax m (lambda (x) (let loop () (loop)))) (m)")
        (good-example "(define-syntax m (lambda (x) #'1)) (m)")
        (check (lambda (input) '())))

      (lint-rule configuration-error
        (category correctness) (source reader) (default-severity error) (enabled #t) (suppressible #f)
        (summary "A .cz file cannot be read as a configuration.")
        (rationale "The project's files are checked with the default configuration until the file is fixed, which may not be what the project needs.")
        (bad-example "(lint (disable no-such-rule))")
        (good-example "(lint (disable argument-count))")
        (check (lambda (input) '())))

      (lint-rule out-of-sync
        (category correctness) (source reader) (default-severity error) (enabled #t) (suppressible #f)
        (summary "The language server's copy of a document no longer matches the editor's.")
        (rationale "The editor sent a change the server could not apply, so every position the server reports for the document could be wrong; closing and reopening the document sends its whole text again.")
        (bad-example "a change whose range lies outside the document")
        (good-example "a change within the document")
        (check (lambda (input) '())))))


  (define (find-rule name)
    (find (lambda (r) (eq? (rule-name r) name)) all-rules))

  ;; These keep a file from being silently unchecked or wrongly checked,
  ;; so no configuration may hide them.
  (define tool-reported-rules '(analysis-failed configuration-error out-of-sync))

  ;; A rule name in the configuration that no rule has, or one that cannot
  ;; be configured, is a configuration error at the name, so a setting
  ;; never silently does nothing.
  (define (check-lint-settings config)
    (for-each
      (lambda (m)
        (let ([name (rule-mention-name m)])
          (define (fail! message)
            (raise (condition (make-config-error (rule-mention-path m) (rule-mention-start m) (rule-mention-end m))
                     (make-who-condition 'cz)
                     (make-message-condition message))))
          (cond
            [(not (find-rule name)) (fail! (format "there is no rule named ~a" name))]
            [(memq name tool-reported-rules)
             (fail! (format "~a is reported by the tools and cannot be switched off or re-graded" name))])))
      (lint-settings-mentions (config-lint config))))

  (define make-lint-input
    (case-lambda
      [(path cst compiler-diagnostics sources config)
       (make-lint-input path cst compiler-diagnostics sources config #f #f #f)]
      [(path cst compiler-diagnostics sources config facts kind drops)
       (lint-input-for path cst compiler-diagnostics sources config facts kind drops)]))

  (define (lint-input-for path cst compiler-diagnostics sources config facts kind drops)
    (unless (or (not facts) (facts? facts)) (assertion-violationf 'make-lint-input "~s is not facts" facts))
    (unless (or (not drops) (list? drops)) (assertion-violationf 'make-lint-input "~s is not a list of spans" drops))
    (unless (cst? cst) (assertion-violationf 'make-lint-input "~s is not a CST" cst))
    (unless (and (list? compiler-diagnostics) (andmap diagnostic? compiler-diagnostics))
      (assertion-violationf 'make-lint-input "~s is not a list of diagnostics" compiler-diagnostics))
    (unless (config? config) (assertion-violationf 'make-lint-input "~s is not a configuration" config))
    (unless (and (enum-set? sources) (enum-set-subset? sources (enum-set-universe (fact-source-set))))
      (assertion-violationf 'make-lint-input "~s is not a fact-source set" sources))
    (new-lint-input path cst compiler-diagnostics sources config facts kind drops))

  (define (rule-on? config path r)
    (let ([settings (config-lint config)])
      (and (cond
             [(assq (rule-name r) (lint-settings-switches settings)) => cdr]
             [else (rule-enabled? r)])
           (not (exists (lambda (ignore)
                          (and (memq (rule-name r) (lint-ignore-rules ignore))
                               (string? path)
                               (glob-match? (lint-ignore-glob ignore) path)))
                        (lint-settings-ignores settings))))))

  (define (configured-severity config r original)
    (cond
      [(assq (rule-name r) (lint-settings-severities (config-lint config))) => cdr]
      [(eq? original (severity information)) original]
      [else (rule-severity r)]))

  (define (with-severity d s)
    (if (eq? s (diagnostic-severity d))
        d
        (make-diagnostic (diagnostic-rule d) s (diagnostic-start d) (diagnostic-end d)
          (diagnostic-message d) (diagnostic-related d) (diagnostic-tags d))))

  (define (position<? a b)
    (or (fx< (diagnostic-start a) (diagnostic-start b))
        (and (fx= (diagnostic-start a) (diagnostic-start b)) (fx< (diagnostic-end a) (diagnostic-end b)))))

  (define (lint-findings input)
    (unless (lint-input? input) (assertion-violationf 'lint-findings "~s is not a lint input" input))
    (let* ([config (lint-input-config input)] [path (lint-input-path input)]
           [findings (apply append
                       (map (lambda (r)
                              (if (and (rule-on? config path r) (enum-set-member? (rule-source r) (lint-input-sources input)))
                                  (map (lambda (d) (with-severity d (configured-severity config r (diagnostic-severity d))))
                                       ((rule-check r) input))
                                  '()))
                            all-rules))])
      (let-values ([(kept unused) (apply-suppressions findings (suppressions-of (lint-input-cst input))
                                    (lint-input-sources input))])
        (list-sort position<?
          (append kept
                  (let ([r (find-rule 'unused-suppression)])
                    (if (rule-on? config path r)
                        (map (lambda (d) (with-severity d (configured-severity config r (diagnostic-severity d))))
                             unused)
                        '())))))))

  (define-record-type suppression
    (nongenerative) (sealed #t)
    (fields comment-start comment-end start end rules problems))

  (define (blank? c) (or (char=? c #\space) (char=? c #\tab)))

  (define (words s)
    (let loop ([i 0] [start #f] [acc '()])
      (cond
        [(fx= i (string-length s))
         (reverse (if start (cons (cons start i) acc) acc))]
        [(blank? (string-ref s i)) (loop (fx+ i 1) #f (if start (cons (cons start i) acc) acc))]
        [else (loop (fx+ i 1) (or start i) acc)])))

  (define suppression-prefix "czlint:")

  (define (parse-suppression text)
    (let* ([n (string-length text)]
           [body-start (let loop ([i 0]) (if (and (fx< i n) (char=? (string-ref text i) #\;)) (loop (fx+ i 1)) i))]
           [ws (words (substring text body-start n))])
      (and (pair? ws)
           (string=? (substring text (fx+ body-start (caar ws)) (fx+ body-start (cdar ws))) suppression-prefix)
           (pair? (cdr ws))
           (let ([directive (substring text (fx+ body-start (caadr ws)) (fx+ body-start (cdadr ws)))])
             (and (member directive '("ignore" "ignore-file"))
                  (let loop ([ws (cddr ws)] [names '()])
                    (if (or (null? ws)
                            (string=? (substring text (fx+ body-start (caar ws)) (fx+ body-start (cdar ws))) "--"))
                        (cons (string->symbol directive) (reverse names))
                        (loop (cdr ws)
                              (cons (list (substring text (fx+ body-start (caar ws)) (fx+ body-start (cdar ws)))
                                          (fx+ body-start (caar ws)) (fx+ body-start (cdar ws)))
                                    names)))))))))

  (define (datum-start x) (if (token? x) (token-start x) (node-start x)))
  (define (datum-end x) (if (token? x) (token-end x) (node-end x)))

  (define (line-of t offset) (text-offset-line t offset))

  (define (own-line? c tokens i)
    (let loop ([j (fx- i 1)])
      (or (fx< j 0)
          (let ([tok (vector-ref tokens j)])
            (cond
              [(and (eq? (token-kind tok) 'whitespace)
                    (exists (lambda (ch) (memv ch '(#\newline #\return))) (string->list (token-text c tok))))
               #t]
              [(eq? (token-kind tok) 'whitespace) (loop (fx- j 1))]
              [else #f])))))

  (define (next-datum c comment)
    (let* ([path (cst-path-at c (token-start comment))]
           [parent (car (last-pair path))])
      (find (lambda (x) (fx>= (datum-start x) (token-end comment)))
            (vector->list (node-data parent)))))

  (define (suppressions-of c)
    (unless (cst? c) (assertion-violationf 'suppressions-of "~s is not a CST" c))
    (let ([tokens (cst-tokens c)] [t (cst-text c)])
      (let loop ([i 0] [acc '()])
        (if (fx= i (vector-length tokens))
            (reverse acc)
            (let ([tok (vector-ref tokens i)])
              (if (eq? (token-kind tok) 'line-comment)
                  (let ([parsed (parse-suppression (token-text c tok))])
                    (if (not parsed)
                        (loop (fx+ i 1) acc)
                        (let* ([names (map (lambda (n)
                                             (list (string->symbol (car n))
                                                   (fx+ (token-start tok) (cadr n))
                                                   (fx+ (token-start tok) (caddr n))))
                                           (cdr parsed))]
                               [depth (length (cst-path-at c (token-start tok)))])
                          (let-values ([(start end)
                                        (cond
                                          [(eq? (car parsed) 'ignore-file)
                                           (if (fx= depth 1) (values 0 (text-length t)) (values #f #f))]
                                          [(own-line? c tokens i)
                                           (let ([d (next-datum c tok)])
                                             (if d (values (datum-start d) (datum-end d)) (values #f #f)))]
                                          [else
                                           (let ([line (line-of t (token-start tok))])
                                             (values (text-line-start t line) (text-line-end t line)))])])
                            (loop (fx+ i 1)
                                  (cons (make-suppression (token-start tok) (token-end tok) start end names
                                          (cond
                                            [(null? names) "a suppression must name the rules it covers"]
                                            [(not start)
                                             (if (eq? (car parsed) 'ignore-file)
                                                 "ignore-file works only at the top level of a file"
                                                 "there is no form after this suppression")]
                                            [else #f]))
                                        acc))))))
                  (loop (fx+ i 1) acc)))))))

  (define (apply-suppressions findings suppressions sources)
    (let ([used (make-eq-hashtable)])
      (define (covered? d)
        (exists (lambda (s)
                  (and (suppression-start s)
                       (fx<= (suppression-start s) (diagnostic-start d))
                       (fx< (diagnostic-start d) (fxmax (suppression-end s) (fx+ (suppression-start s) 1)))
                       (let ([r (find-rule (diagnostic-rule d))])
                         (and r (rule-suppressible? r)
                              (exists (lambda (n)
                                        (and (eq? (car n) (diagnostic-rule d))
                                             (begin (hashtable-set! used n #t) #t)))
                                      (suppression-rules s))))))
                suppressions))
      (let ([kept (filter (lambda (d) (not (covered? d))) findings)])
        (values kept
          (apply append
            (map (lambda (s)
                   (define (unused start end message)
                     (make-diagnostic 'unused-suppression (severity warning) start end message '() (diagnostic-tag-set unnecessary)))
                   (cond
                     [(suppression-problems s)
                      (list (unused (suppression-comment-start s) (suppression-comment-end s) (suppression-problems s)))]
                     [else
                      (filter values
                        (map (lambda (n)
                               (let ([r (find-rule (car n))])
                                 (cond
                                   [(not r) (unused (cadr n) (caddr n) (format "there is no rule named ~a" (car n)))]
                                   [(not (rule-suppressible? r)) (unused (cadr n) (caddr n) (format "~a cannot be suppressed" (car n)))]
                                   [(not (enum-set-member? (rule-source r) sources)) #f]
                                   [(hashtable-ref used n #f) #f]
                                   [else (unused (cadr n) (caddr n) (format "this suppression of ~a covers no finding" (car n)))])))
                             (suppression-rules s)))]))
                 suppressions))))))

  (define report-schema-version 1)

  (define-record-type file-report
    (nongenerative) (sealed #t)
    (fields path text status reason missing-sources findings))

  (define (line-column t offset)
    (let ([line (text-offset-line t offset)])
      (values (fx+ line 1) (fx+ 1 (fx- offset (text-line-start t line))))))

  (define (file-report<? a b) (string<? (file-report-path a) (file-report-path b)))

  (define (write-text-report reports port)
    (for-each
      (lambda (r)
        (when (eq? (file-report-status r) 'blocked)
          (fprintf port "~a: blocked: ~a\n" (file-report-path r) (file-report-reason r)))
        (for-each
          (lambda (d)
            (let-values ([(line column) (line-column (file-report-text r) (diagnostic-start d))])
              (fprintf port "~a:~a:~a: ~a: ~a [~a]\n" (file-report-path r) line column
                (diagnostic-severity d) (one-line (diagnostic-message d)) (diagnostic-rule d))))
          (file-report-findings r)))
      (list-sort file-report<? reports)))

  (define (one-line s)
    (list->string (map (lambda (c) (if (memv c '(#\newline #\return)) #\space c)) (string->list s))))

  (define (position->json t offset)
    (let-values ([(line column) (line-column t offset)])
      (list (cons 'line line) (cons 'column column) (cons 'offset offset))))

  ;; environment lists the variables configuration files read, with the
  ;; values used, and layouts the library layout of each project, because
  ;; both change what is analysed.
  (define (write-json-report reports environment layouts tool-version port)
    (json-write
      (list (cons 'schemaVersion report-schema-version)
            (cons 'toolVersion tool-version)
            (cons 'chezVersion (call-with-values scheme-version-number (lambda (a b c) (format "~a.~a.~a" a b c))))
            (cons 'environment
              (map (lambda (e) (cons (string->symbol (car e)) (or (cdr e) 'null))) environment))
            (cons 'layouts (list->vector layouts))
            (cons 'files
              (list->vector
                (map (lambda (r)
                       (let ([t (file-report-text r)])
                         (list (cons 'path (file-report-path r))
                               (cons 'status (symbol->string (file-report-status r)))
                               (cons 'reason (or (file-report-reason r) 'null))
                               (cons 'missingSources (list->vector (map symbol->string (file-report-missing-sources r))))
                               (cons 'findings
                                 (list->vector
                                   (map (lambda (d)
                                          (list (cons 'rule (symbol->string (diagnostic-rule d)))
                                                (cons 'severity (symbol->string (diagnostic-severity d)))
                                                (cons 'message (diagnostic-message d))
                                                (cons 'start (position->json t (diagnostic-start d)))
                                                (cons 'end (position->json t (diagnostic-end d)))
                                                (cons 'related
                                                  (list->vector
                                                    (map (lambda (x)
                                                           (list (cons 'path (related-path x))
                                                                 (cons 'start (related-start x))
                                                                 (cons 'end (related-end x))
                                                                 (cons 'message (related-message x))))
                                                         (diagnostic-related d))))))
                                        (file-report-findings r)))))))
                     (list-sort file-report<? reports)))))
      port)
    (newline port)))
