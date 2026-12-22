(import (chezscheme) (check) (programs) (hazards) (lsp lint) (analysis reader) (analysis text) (analysis posix)
        (analysis diagnostic) (analysis config) (lsp json))

(define linter (string-append (current-directory) "/build/bin/czlint.so"))
(define fixtures (string-append (current-directory) "/tests/fixtures/diagnostics"))

(define (cst-of s) (read-cst (make-text s) (make-reader-mode (syntax-mode chezscheme) (fold-mode no-fold))))

(define config (default-project-config "/tmp"))

(define (compiler rule start end)
  (make-diagnostic rule (severity warning) start end (format "~a here" rule) '() (diagnostic-tag-set)))

(define (findings s compiler-diagnostics)
  (map (lambda (d) (list (diagnostic-rule d) (diagnostic-start d) (diagnostic-message d)))
       (lint-findings (make-lint-input "/tmp/x.ss" (cst-of s) compiler-diagnostics
                        (fact-source-set reader compiler) config))))

(define (position-of needle s)
  (let ([n (string-length needle)])
    (let loop ([i 0])
      (if (string=? (substring s i (fx+ i n)) needle) i (loop (fx+ i 1))))))

(test "a suppression at the end of a line covers findings that start on that line"
  (let ([s "(f 1 2) ; czlint: ignore argument-count -- known\n(f 1 2)\n"])
    (check-equal? '((argument-count 52 "argument-count here"))
      (findings s (list (compiler 'argument-count 0 7) (compiler 'argument-count 52 59))))))

(test "a suppression on its own line covers the next datum"
  (let ([s ";; czlint: ignore argument-count\n(define (g)\n  (f 1 2))\n(f 1 2)\n"])
    (let ([inside (position-of "(f 1 2))" s)] [after (position-of "(f 1 2)\n" (substring s 50 (string-length s)))])
      (check-equal? (list (list 'argument-count (+ 50 after) "argument-count here"))
        (findings s (list (compiler 'argument-count inside (+ inside 7))
                          (compiler 'argument-count (+ 50 after) (+ 50 after 7))))))))

(test "ignore-file covers the whole file"
  (check-equal? '()
    (findings "(f)\n;; czlint: ignore-file argument-count format-string\n(g)\n"
      (list (compiler 'argument-count 0 3) (compiler 'format-string 56 59)))))

(test "suppressions that cover nothing, name no rule or name an error rule are reported"
  (let ([s "(f) ; czlint: ignore argument-count\n(g) ; czlint: ignore no-such-rule\n(h) ; czlint: ignore unbound-identifier\n(i) ; czlint: ignore\n"])
    (check-equal?
      '((unused-suppression 21 "this suppression of argument-count covers no finding")
        (unused-suppression 57 "there is no rule named no-such-rule")
        (unbound-identifier 70 "unbound-identifier here")
        (unused-suppression 91 "unbound-identifier cannot be suppressed")
        (unused-suppression 114 "a suppression must name the rules it covers"))
      (findings s (list (make-diagnostic 'unbound-identifier (severity error) 70 73 "unbound-identifier here" '() (diagnostic-tag-set)))))))

(test "a suppression of a rule whose source is missing is not reported unused"
  (check-equal? '()
    (map diagnostic-rule
      (lint-findings (make-lint-input "/tmp/x.ss" (cst-of "(f) ; czlint: ignore argument-count\n") '()
                       (fact-source-set reader) config)))))

(test "rules are switched, given severities and ignored by the configuration"
  (let* ([dir "/tmp/cz-lint-test"]
         [_ (begin (system (format "rm -rf ~a; mkdir -p ~a/tests" dir dir))
                   (call-with-output-file (string-append dir "/.cz")
                     (lambda (out) (put-string out "(lint (disable argument-count) (severity format-string error) (ignore \"tests/**\" compiler-warning))"))
                     'truncate))]
         [c (find-project-config (string-append dir "/x.ss") dir)]
         [run (lambda (path)
                (map (lambda (d) (list (diagnostic-rule d) (diagnostic-severity d)))
                     (lint-findings (make-lint-input path (cst-of "(f)") (list (compiler 'argument-count 0 3) (compiler 'format-string 0 3)
                                                                                (compiler 'compiler-warning 0 3))
                                      (fact-source-set reader compiler) c))))])
    (check-equal? '((format-string error) (compiler-warning warning)) (run (string-append dir "/x.ss")))
    (check-equal? '((format-string error)) (run (string-append dir "/tests/y.ss")))
    (call-with-output-file (string-append dir "/.cz") (lambda (out) (put-string out "(lint (enable no-such-rule))")) 'truncate)
    (check-raises config-error? (check-lint-settings (find-project-config (string-append dir "/x.ss") dir)))
    (system (format "rm -rf ~a" dir))))

(define (project-config-of lint-form)
  (let ([dir "/tmp/cz-lint-test"])
    (system (format "rm -rf ~a; mkdir -p ~a" dir dir))
    (call-with-output-file (string-append dir "/.cz") (lambda (out) (put-string out lint-form)) 'truncate)
    (let ([c (find-project-config (string-append dir "/x.ss") dir)])
      (system (format "rm -rf ~a" dir))
      c)))

(test "missing-closer is switched and given a severity by the configuration"
  (let ([run (lambda (c)
               (map (lambda (d) (list (diagnostic-rule d) (diagnostic-severity d)))
                    (lint-findings (make-lint-input "/tmp/x.ss" (cst-of "(define (f x)\n  (g x)\n(define (h) 1)\n") '()
                                     (fact-source-set reader) c))))])
    (check-equal? '((read-error error) (missing-closer information)) (run config))
    (check-equal? '((read-error error)) (run (project-config-of "(lint (disable missing-closer))")))
    (check-equal? '((read-error error) (missing-closer warning))
      (run (project-config-of "(lint (severity missing-closer warning))")))))

(test "a rule the tools report themselves cannot be configured"
  (for-each
    (lambda (form)
      (let ([c (project-config-of form)])
        (check-raises config-error? (check-lint-settings c))
        (check-equal? (list form "out-of-sync is reported by the tools and cannot be switched off or re-graded")
          (list form (guard (e [(config-error? e) (condition-message e)]) (check-lint-settings c))))))
    '("(lint (disable out-of-sync))" "(lint (severity out-of-sync hint))" "(lint (ignore \"*.ss\" out-of-sync))"))
  (for-each
    (lambda (rule)
      (check-raises config-error? (check-lint-settings (project-config-of (format "(lint (disable ~a))" rule)))))
    '(analysis-failed configuration-error)))

(test "every rule has a name, a category, a source and explanations"
  (check (for-all (lambda (r) (and (symbol? (rule-name r)) (string? (rule-summary r)) (string? (rule-rationale r)))) all-rules))
  (check-equal? #f (rule-enabled? (find-rule 'undefined-variable)))
  (check-equal? #f (rule-suppressible? (find-rule 'syntax-error))))

(define (lint . arguments)
  (run-program linter arguments fixtures 120))

(define (output r) (utf8->string (program-output r)))

(define (strip-fixtures s)
  (let ([n (string-length fixtures)])
    (let loop ([i 0] [acc '()])
      (cond
        [(fx> (fx+ i n) (string-length s)) (apply string-append (reverse (cons (substring s i (string-length s)) acc)))]
        [(string=? (substring s i (fx+ i n)) fixtures) (loop (fx+ i n) (cons "FIXTURES" acc))]
        [else (loop (fx+ i 1) (cons (string (string-ref s i)) acc))]))))

(test "the error, warning and reader-error fixtures give Chez's spans"
  (let ([r (lint "--format" "json" fixtures)])
    (check-equal? 1 (exit-status-code (program-status r)))
    (let ([report (json-read-bytevector (program-output r))])
      (define (spans name)
        (let ([f (find (lambda (f) (equal? (cdr (assq 'path f)) (string-append fixtures "/" name)))
                       (vector->list (cdr (assq 'files report))))])
          (map (lambda (d) (list (cdr (assq 'rule d))
                                 (cdr (assq 'offset (cdr (assq 'start d))))
                                 (cdr (assq 'offset (cdr (assq 'end d))))))
               (vector->list (cdr (assq 'findings f))))))
      (check-equal? '(("unbound-identifier" 71 82)) (spans "err.sls"))
      (check-equal? '(("argument-count" 67 76) ("argument-count" 120 125) ("argument-count" 126 130)) (spans "warn.sls"))
      (check-equal? '(("read-error" 37 39)) (spans "readerr.ss")))))

(test "the text and JSON reports match the stored ones"
  (let ([text (lint fixtures)] [json (lint "--format" "json" fixtures)])
    (check-equal? (call-with-input-file "tests/fixtures/diagnostics/expected.txt" get-string-all)
      (strip-fixtures (output text)))
    (check-equal? (call-with-input-file "tests/fixtures/diagnostics/expected.json" get-string-all)
      (strip-fixtures (output json)))))

(test "czlint started from two directories gives the same output"
  (let ([here (output (lint fixtures))]
        [there (output (run-program linter (list fixtures) "/" 120))])
    (check-equal? here there)))

(test "exit codes follow the fail level, and usage errors give 2"
  (check-equal? 1 (exit-status-code (program-status (lint (string-append fixtures "/warn.sls")))))
  (check-equal? 0 (exit-status-code (program-status (lint "--fail-level" "error" (string-append fixtures "/warn.sls")))))
  (check-equal? 2 (exit-status-code (program-status (lint "--no-such-option"))))
  (check-equal? 2 (exit-status-code (program-status (lint "/nonexistent/file.ss")))))

(test "every code a diagnostic can carry has a rule that explain describes"
  (for-each
    (lambda (code)
      (check-equal? (list code #t) (list code (rule? (find-rule code))))
      (check-equal? (list code 0) (list code (exit-status-code (program-status (lint "explain" (symbol->string code)))))))
    '(read-error missing-closer syntax-error unbound-identifier expansion-error ambiguous-library argument-count
      format-string undefined-variable compiler-warning unused-suppression analysis-failed configuration-error
      out-of-sync unused-local unused-definition set-but-unread unused-import unused-parameter unused-values-binding
      unused-macro error-format-directive literal-mutation eq-on-literal duplicate-case-datum top-level-redefinition
      shadowed-standard-name catch-all-guard if-to-when if-boolean if-begin old-define-record mutex-pairing
      thread-hazards)))

(test "explain and rules describe the rules"
  (let ([r (lint "explain" "argument-count")])
    (check-equal? 0 (exit-status-code (program-status r)))
    (check (fx> (string-length (output r)) 100)))
  (check-equal? 2 (exit-status-code (program-status (lint "explain" "no-such-rule"))))
  (let ([r (lint "rules")])
    (check-equal? (length all-rules)
      (length (filter (lambda (c) (char=? c #\newline)) (string->list (output r)))))))

(define (contains? needle haystack)
  (let ([n (string-length needle)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) (string-length haystack))
           (or (string=? needle (substring haystack i (fx+ i n))) (loop (fx+ i 1)))))))

(define (strip-root s root)
  (let ([n (string-length root)])
    (let loop ([i 0] [acc '()])
      (cond
        [(fx> (fx+ i n) (string-length s)) (apply string-append (reverse (cons (substring s i (string-length s)) acc)))]
        [(string=? (substring s i (fx+ i n)) root) (loop (fx+ i n) (cons "ROOT" acc))]
        [else (loop (fx+ i 1) (cons (string (string-ref s i)) acc))]))))

(define clashing-project
  (list (cons ".cz" "(root)\n")
        (cons "src/a.sls" "(library (a) (export x) (import (chezscheme)) (define x 1))\n")
        (cons "test/a.sls" "(library (a) (export x) (import (chezscheme)) (define x 2))\n")
        (cons "lib/x.sls" "(library (y) (export) (import (chezscheme)))\n")
        (cons "src/main.sls" "(library (main) (export y)\n  (import (chezscheme) (a))\n  (define y x))\n")
        (cons "prog.sps" "(import (chezscheme) (y))\n")))

(test "--print-layout prints each project's layout and checks nothing"
  (let ([p (make-project "print-layout" clashing-project)])
    (let ([r (run-program linter (list "--print-layout" "." "src/main.sls") (project-root p) 120)])
      (check-equal? 0 (exit-status-code (program-status r)))
      (check-equal?
        (list (format "project ~a (found by its .cz file)" (project-root p))
              (format "library directories (inferred from library headers): ~a ~a" (project-file p "src") (project-file p "test"))
              "library extensions: .chezscheme.sls .ss .sls .scm .sch"
              (format "ambiguous (a): ~a in root ~a, ~a in root ~a"
                (project-file p "src/a.sls") (project-file p "src") (project-file p "test/a.sls") (project-file p "test"))
              "")
        (let loop ([s (output r)] [start 0] [i 0] [acc '()])
          (cond
            [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
            [(char=? (string-ref s i) #\newline) (loop s (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
            [else (loop s start (fx+ i 1) acc)]))))
    (remove-project! p)))

(test "an import of a name two roots supply is an ambiguous-library error listing each file"
  (let* ([p (make-project "ambiguous-import" clashing-project)]
         [r (run-program linter (list "--format" "json" "src/main.sls") (project-root p) 120)])
    (check-equal? 1 (exit-status-code (program-status r)))
    (let* ([report (json-read-bytevector (program-output r))]
           [finding (vector-ref (cdr (assq 'findings (vector-ref (cdr (assq 'files report)) 0))) 0)])
      (check-equal? "ambiguous-library" (cdr (assq 'rule finding)))
      (check-equal? 50 (cdr (assq 'offset (cdr (assq 'start finding)))))
      (check-equal? (list (project-file p "src/a.sls") (project-file p "test/a.sls"))
        (map (lambda (x) (cdr (assq 'path x))) (vector->list (cdr (assq 'related finding)))))
      (check-equal? 1 (vector-length (cdr (assq 'layouts report)))))
    (remove-project! p)))

(define (findings-in r)
  (map (lambda (x) (list (cdr (assq 'rule x)) (cdr (assq 'offset (cdr (assq 'start x)))) (cdr (assq 'message x))))
       (vector->list (cdr (assq 'findings (vector-ref (cdr (assq 'files (json-read-bytevector (program-output r)))) 0))))))

(define two-clashes
  (list (cons ".cz" "(root)\n")
        (cons "src/a.sls" "(library (a) (export x) (import (chezscheme)) (define x 1))\n")
        (cons "test/a.sls" "(library (a) (export x) (import (chezscheme)) (define x 2))\n")
        (cons "src/b.sls" "(library (b) (export z) (import (chezscheme)) (define z 1))\n")
        (cons "test/b.sls" "(library (b) (export z) (import (chezscheme)) (define z 2))\n")
        (cons "src/m.sls" "(library (m) (export y) (import (chezscheme) (a)) (define y x))\n")
        (cons "src/both.sls" "(library (both) (export) (import (chezscheme) (a) (b)))\n")
        (cons "src/user.sls" "(library (user) (export) (import (chezscheme) (m)))\n")))

(test "each import of an ambiguous name is an ambiguous-library error, also the second"
  (let* ([p (make-project "ambiguous-twice" two-clashes)]
         [r (run-program linter (list "--format" "json" "src/both.sls") (project-root p) 120)])
    (check-equal? '(("ambiguous-library" 46) ("ambiguous-library" 50))
      (map (lambda (f) (list (car f) (cadr f))) (findings-in r)))
    (remove-project! p)))

(test "an ambiguous import inside an imported library is reported as such at the import of that library"
  (let* ([p (make-project "ambiguous-inside" two-clashes)]
         [r (run-program linter (list "--format" "json" "src/user.sls") (project-root p) 120)])
    (let ([fs (findings-in r)])
      (check-equal? '(("ambiguous-library" 46)) (map (lambda (f) (list (car f) (cadr f))) fs))
      (check (contains? "error in imported library (m): (a) is supplied by more than one library root" (caddr (car fs)))))
    (remove-project! p)))

(test "an import Chez cannot find says which project file defines it"
  (let* ([p (make-project "unresolved-import" clashing-project)]
         [r (run-program linter (list "prog.sps") (project-root p) 120)])
    (check-equal? (format "~a:1:22: error: library (y) not found; (y) is defined in ~a, whose path does not end in y with a library extension, so Chez cannot find it by name [expansion-error]\n"
                    (project-file p "prog.sps") (project-file p "lib/x.sls"))
      (output r))
    (remove-project! p)))

(test "an include written relative to the project root is reported under its full path, from any directory"
  (let ([p (make-project "relative-include"
             (list (cons ".cz" "(root)\n")
                   (cons "src/a/b.sls" "(library (a b) (export f) (import (chezscheme)) (include \"./src/a/inc.ss\"))\n")
                   (cons "src/a/inc.ss" "(define (f) (car 1 2))\n")))])
    (let ([inside (run-program linter (list (project-file p "src/a/b.sls")) (project-root p) 120)]
          [outside (run-program linter (list (project-file p "src/a/b.sls")) "/" 120)])
      (check-equal? (format "~a:1:13: warning: possible incorrect argument count in call (car 1 2) [argument-count]\n"
                      (project-file p "src/a/inc.ss"))
        (output inside))
      (check-equal? (output inside) (output outside))
      (check-equal? 1 (exit-status-code (program-status outside))))
    (remove-project! p)))

(test "a shared object a macro loads does not reach a later file in a warm worker"
  (let* ([files (list (cons "a.sls" "(library (a) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (load-shared-object \"libz.so.1\") #'1))\n  (define v (m)))\n")
                      (cons "b.sls" "(library (b) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) ((foreign-procedure \"zlibVersion\" () string)) #'1))\n  (define v (m)))\n"))]
         [warm (make-project "shared-object-warm" (cons (cons ".cz" "(root)\n") files))]
         [fresh (make-project "shared-object-fresh" (cons (cons ".cz" "(root) (worker (analyses 1))\n") files))])
    (define (findings p)
      (let ([s (output (run-program linter (list "--jobs" "1" (project-root p)) "/" 120))])
        (strip-root s (project-root p))))
    (let ([w (findings warm)])
      (check-equal? (findings fresh) w)
      (check (contains? "no entry for \"zlibVersion\"" w)))
    (remove-project! warm)
    (remove-project! fresh)))

(test "a global parameter a macro sets does not reach a later file in a warm worker"
  (let* ([files (list (cons "a.sls" "(library (a) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (collect-trip-bytes 12345) #'1))\n  (define v (m)))\n")
                      (cons "b.sls" "(library (b) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (if (= (collect-trip-bytes) 12345) (syntax-violation 'm \"leaked\" x) #'1)))\n  (define v (m)))\n"))]
         [warm (make-project "global-parameter-warm" (cons (cons ".cz" "(root)\n") files))]
         [fresh (make-project "global-parameter-fresh" (cons (cons ".cz" "(root) (worker (analyses 1))\n") files))])
    (define (findings p)
      (let ([s (output (run-program linter (list "--jobs" "1" (project-root p)) "/" 120))])
        (strip-root s (project-root p))))
    (let ([w (findings warm)])
      (check-equal? (findings fresh) w)
      (check (not (contains? "leaked" w))))
    (remove-project! warm)
    (remove-project! fresh)))

(test "a directory that cannot be read is noted, and the rest of the project is checked"
  (let ([p (make-project "unreadable-directory"
             (list (cons ".cz" "(root)\n")
                   (cons "a.sls" "(library (a) (export f) (import (chezscheme)) (define (f) (car 1 2)))\n")
                   (cons "locked/b.sls" "(library (b) (export) (import (chezscheme)))\n")))])
    (chmod (project-file p "locked") 0)
    (let ([r (run-program linter (list ".") (project-root p) 120)])
      (check-equal? (format "~a:1:59: warning: possible incorrect argument count in call (car 1 2) [argument-count]\n"
                      (project-file p "a.sls"))
        (output r))
      (check-equal? (format "czlint: note: ~a could not be read (permission denied); libraries under it are not inferred\n"
                      (project-file p "locked"))
        (utf8->string (program-error-output r)))
      (check-equal? 1 (exit-status-code (program-status r))))
    (chmod (project-file p "locked") #o755)
    (remove-project! p)))

(test "a directory walk follows no symbolic link below the named directory, out of the tree or round a cycle"
  (let ([p (make-project "walk-links"
             (list (cons "project/.cz" "(root)\n")
                   (cons "project/a.sls" "(library (a) (export f) (import (chezscheme)) (define (f) (car 1 2)))\n")
                   (cons "outside/o.sls" "(library (o) (export g) (import (chezscheme)) (define (g) (car 1 2)))\n")))])
    (system (format "cd ~a && ln -s ../outside ext && ln -s ../outside/o.sls o.sls && ln -s . l1 && ln -s . l2"
              (project-file p "project")))
    (let ([r (run-program linter (list "--jobs" "1" ".") (project-file p "project") 60)])
      (check-equal? "ROOT/project/a.sls:1:59: warning: possible incorrect argument count in call (car 1 2) [argument-count]\n"
        (strip-root (output r) (project-root p)))
      (check-equal? 1 (exit-status-code (program-status r))))
    (remove-project! p)))

(test "a library that a script loads from a relative library directory keeps its own analysis"
  (let ([p (make-project "relative-library-directory"
             (list (cons ".cz" "(root)\n")
                   (cons "lib/a.sls" "(library (lib a) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (if (equal? (map car (library-directories)) '(\".\")) #'1 (syntax-violation 'm \"analysed alone\" x))))\n  (define v (m)))\n")
                   (cons "s.ss" "(let-syntax ([_ (begin (library-directories '((\".\" . \"/dev/null\"))) void)]) (void))\n(import (lib a))\n")))])
    (let ([r (run-program linter (list "--jobs" "1" "s.ss" "lib/a.sls") (project-root p) 120)])
      (check (contains? "lib/a.sls:3:13: error: analysed alone" (output r))))
    (remove-project! p)))

(test "files are analysed after those they import, in one worker, and their findings are printed by path"
  (let* ([log (format "/tmp/cz-lint-order-log-~a" (process-id))]
         [library (lambda (name imports)
                    (cons (format "lib/~a.sls" name)
                          (format "(library (lib ~a) (export f) (import (chezscheme)~{ (only (lib ~a))~})
  (define-syntax logged
    (lambda (x) (call-with-output-file ~s (lambda (out) (write (list (get-process-id) '~a) out)) 'append) #'1))
  (define (f) (car (logged) 2)))\n" name imports log name)))]
         [p (make-project "lint-order"
              (list (cons ".cz" "(root)\n(lint (disable unused-import))\n") (library 'a '(b)) (library 'b '(c)) (library 'c '())
                    (cons "main.sps" "(import (chezscheme) (lib a))\n(display (f 1))\n")))]
         [run (lambda files
                (let ([r (run-program linter (cons* "--jobs" "1" files) (project-root p) 120)])
                  (let ([entries (call-with-input-file log
                                   (lambda (in)
                                     (let loop ([acc '()])
                                       (let ([x (read in)])
                                         (cond [(eof-object? x) (reverse acc)] [(member x acc) (loop acc)] [else (loop (cons x acc))])))))])
                    (delete-file log)
                    (cons entries (strip-root (output r) (project-root p))))))]
         [finding (lambda (name)
                    (format "ROOT/lib/~a.sls:4:15: warning: possible incorrect argument count in call (car 1 2) [argument-count]\n" name))])
    (let ([given (run "lib/b.sls" "main.sps" "lib/a.sls" "lib/c.sls")] [by-path (string-append (finding "a") (finding "b") (finding "c"))])
      (check-equal? '(c b a) (map cadr (car given)))
      (check-equal? (map car (car given)) (make-list 3 (caaar given)))
      (check-equal? by-path (cdr given))
      (check-equal? by-path (cdr (run "lib"))))
    (remove-project! p)))

(test "an error in a file that a script includes is not blamed on the library the file also is"
  (let ([p (make-project "included-library"
             (list (cons ".cz" "(root)\n")
                   (cons "a.sls" "(library (a) (export f) (import (chezscheme)) (define (f) (none)))\n")
                   (cons "b.sls" "(library (b) (export f) (import (chezscheme)) (define (f x) (car x x)))\n")
                   (cons "all.ss" "(include \"a.sls\")\n(include \"b.sls\")\n")))])
    (check-equal?
      (string-append
        "ROOT/a.sls:1:60: error: attempt to reference unbound identifier none [unbound-identifier]\n"
        "ROOT/b.sls:1:61: warning: possible incorrect argument count in call (car x x) [argument-count]\n")
      (strip-root (output (run-program linter (list "--jobs" "1" "a.sls" "b.sls" "all.ss") (project-root p) 120)) (project-root p)))
    (remove-project! p)))

(test "a file headed by import is checked as a script unless its configuration or a #! line makes it a program"
  (let* ([body "(import (lib a))\n(define (show) (list (x) 'shown))\n(display (show))\n"]
         [p (make-project "import-headed"
              (list (cons ".cz" "(root)\n(file-kind \"configured.ss\" program)\n")
                    (cons "lib/a.sls" "(library (lib a) (export x) (import (chezscheme)) (define (x) 1))\n")
                    (cons "guessed.ss" body)
                    (cons "base.ss" "(import (chezscheme))\n(define (twice n) (* 2 n))\n(define (twice n) (* 3 n))\n(display (twice 2))\n")
                    (cons "configured.ss" body)
                    (cons "env.ss" (string-append "#! /usr/bin/env scheme-script\n" body))
                    (cons "option.ss" (string-append "#!/usr/bin/scheme --program\n" body))
                    (cons "script-option.ss" (string-append "#!/usr/bin/scheme --script\n" body))))]
         [r (run-program linter (list "--jobs" "1" "guessed.ss" "base.ss" "configured.ss" "env.ss" "option.ss" "script-option.ss")
              (project-root p) 120)])
    (check-equal?
      (string-append
        "ROOT/base.ss:3:10: warning: twice is defined again, replacing its definition at line 2 [top-level-redefinition]\n"
        "ROOT/configured.ss:2:2: error: attempt to reference unbound identifier define [unbound-identifier]\n"
        "ROOT/env.ss:3:2: error: attempt to reference unbound identifier define [unbound-identifier]\n"
        "ROOT/option.ss:3:2: error: attempt to reference unbound identifier define [unbound-identifier]\n")
      (strip-root (output r) (project-root p)))
    (remove-project! p)))

(test "a file outside the current directory, in no project, is checked as from its own directory"
  (let ([p (make-project "outside-cwd"
             (list (cons "q/r.sls" "(library (q r) (export r1) (import (chezscheme)) (define r1 1))\n")
                   (cons "main.sps" "(import (chezscheme) (q r))\n(display r1)\n")))]
        [elsewhere (make-project "outside-cwd-elsewhere" (list (cons "x" "")))])
    (let ([inside (run-program linter (list (project-file p "main.sps")) (project-root p) 120)]
          [outside (run-program linter (list (project-file p "main.sps")) (project-root elsewhere) 120)])
      (check-equal? "" (output inside))
      (check-equal? (output inside) (output outside))
      (check-equal? 0 (exit-status-code (program-status outside))))
    (remove-project! p)
    (remove-project! elsewhere)))

(test-exit)
