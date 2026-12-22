(import (chezscheme) (check) (programs) (hazards) (languages) (analysis reader) (analysis text))

;; What chez-lang's own loader makes of a file is the reference for what
;; the worker makes of it, each in a process of its own.

(define pages
  (append prefixed-project
    (list
      (cons "src/named/doc.sls" "#!test/doc\n(import (pages greet))\n(define here (this-library))\n(greet ^\"x\")\nhere\n")
      (cons "src/inner/deep/doc.chezscheme.sls" "#!test/doc\n(this-library)\n")
      (cons "src/shape.sls" "#!test/shape\n(define a (shape-of (x)))\n(define-syntax b (identifier-syntax (shape-of [x])))\n(define-record-type r (fields v))\n")
      (cons "src/quoted.sls" "#!test/quote test/doc\n(define s '$x)\n(list $y ^\"z\")\n")
      (cons "src/quoted-lines.sls" "#!test/quote test/lines\na\n")
      (cons "src/two.sls" "#!test/plain\n(library (two) (export) (import (rnrs)))\n(library (three) (export) (import (rnrs)))\n")
      (cons "src/none.sls" "#!test/plain\n")
      (cons "src/unknown.sls" "#!test/unknown\n")
      (cons "src/unread.sls" "#!prefixed\n(define a\n")
      (cons "main.sps" "#!prefixed\n(import (shapes))\n(define p (shapes:make-point 3 4))\n(display (shapes:area p))\n(define-syntax m (syntax-rules () [(_ e) (list e e)]))\n(write (m 'end))\n")
      (cons "doc.sps" "#!test/doc\n(define x (this-library))\n(write x)\n")
      (cons "plain.sps" "#!test/plain\n(import (rnrs) (pages plain))\n(display plain)\n"))))

(define uses
  '(((shapes) (list (shapes:area (shapes:make-point 3 4)) (shapes:double 4) (shapes:twice (shapes:double 5))))
    ((drawing board) (call-with-string-output-port
                       (lambda (out)
                         (parameterize ([current-output-port out])
                           (write (board:draw ((let () (import (shapes)) shapes:make-point) 3 4)) out)))))
    ((pages hello) (list doc (up 1)))
    ((pages lines) doc)
    ((pages plain) plain)
    ((named doc) (list doc here))
    ((deep doc) doc)
    ((shape) (list a b (r-v (make-r 1))))
    ((quoted) (list s doc))
    ((quoted-lines) #f)
    ((two) #f)
    ((none) #f)
    ((unknown) #f)
    ((unread) #f)))

(define programs '("main.sps" "doc.sps" "plain.sps"))

;; A page that fails is reported as failed only, since the two word their
;; errors differently.
(define (report directories)
  `((define directories ',directories)
    (define uses ',uses)
    (define programs ',programs)
    (define (attempt thunk) (guard (c [#t 'failed]) (thunk)))
    (define (describe-library name expression)
      (attempt
        (lambda ()
          (eval (list 'let '() (list 'import (list 'only name)) #f))
          (list (list-sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) (library-exports name))
                (eval (list 'let '() (list 'import name) expression))))))
    (define (report-all with-loading run-program)
      (for-each
        (lambda (use) (write (list (car use) (with-loading (lambda () (describe-library (car use) (cadr use)))))) (newline))
        uses)
      (for-each
        (lambda (program)
          (write (list program (with-loading (lambda () (attempt (lambda () (with-output-to-string (lambda () (run-program program)))))))))
          (newline))
        programs))))

(define reference-script
  '((define objects (string-append (current-directory) "/objects"))
    (library-directories (map (lambda (d) (cons d (string-append objects "/" (path-last d)))) directories))
    (eval '(import (lang loader)))
    (compile-imported-libraries #t)
    (compile-file-message #f)
    (eval '(install-loader!))
    (report-all (lambda (thunk) (thunk))
      (lambda (path)
        ((eval 'compile-lang-program) path (string-append objects "/program.so"))
        (load-program (string-append objects "/program.so"))))))

(define (worker-script analysis)
  `((source-directories '("." ,(string-append (current-directory) "/src") ,(string-append analysis "/src")))
    ,@(map (lambda (file) (list 'include file))
           '("include/json.ss" "include/framing.ss" "analysis/include/posix.ss" "analysis/include/threads.ss"
             "analysis/include/text-identity.ss" "analysis/include/language-line.ss"
             "analysis/include/language-library-name.ss" "include/expander-cache.ss"
             "worker/bridge.ss" "worker/dependencies.ss" "worker/languages.ss" "worker/recorder.ss"
             "worker/written-definitions.ss" "worker/expansion.ss" "worker/canonical.ss" "worker/environment.ss" "worker/run.ss"))
    (define settings
      (make-worker-settings (current-directory) directories '(".chezscheme.sls" ".sls") '() #t #f '() '()))
    (define (loading thunk)
      (with-dependency-loading settings (lambda (src name) (void)) (lambda (p) (void)) (lambda (name) (void)) thunk))
    (report-all loading
      (lambda (path)
        (let* ([bytes (read-file-bytes path)] [text (decode-source-bytes bytes)])
          (eval (language-program-form
                  (read-language-file text (make-source-file-descriptor path (open-bytevector-input-port bytes))))))))))

(define (run-script p name forms)
  (write-project-file! p name
    (call-with-string-output-port
      (lambda (out)
        (parameterize ([print-gensym #f]) (for-each (lambda (form) (write form out) (newline out)) forms)))))
  (let ([r (run-scheme (list "--script" name) (project-root p) 120)])
    (check-equal? "" (utf8->string (program-error-output r)))
    (read-lines (utf8->string (program-output r)))))

(define (read-lines text)
  (let ([in (open-input-string text)])
    (let loop ([acc '()])
      (let ([x (read in)]) (if (eof-object? x) (reverse acc) (loop (cons x acc)))))))

(test "each file has the exports and the behaviour in the worker that chez-lang's loader gives it"
  (let* ([p (make-project "language-forms" pages)]
         [directories (list (project-file p "src") (project-file p "src/inner") (chez-lang-source) (chez-lang-test-languages))]
         [reference (run-script p "reference.ss" (append (report directories) reference-script))]
         [ours (run-script p "worker.ss" (append (report directories) (worker-script (getenv "ANALYSIS_DIR"))))])
    (check-equal? (append (map car uses) programs) (map car reference))
    (check-equal? '((quoted-lines) (two) (none) (unknown) (unread))
      (map car (filter (lambda (entry) (eq? (cadr entry) 'failed)) reference)))
    (for-each (lambda (expected actual) (check-equal? expected actual)) reference ours)
    (check-equal? (length reference) (length ours))
    (remove-project! p)))

(define first-lines
  '("" "#" "#!" "#!doc" "#!doc\n" "#!doc x" "#!doc\tx" "#!doc\rx" "#!doc\x85;x" "#!doc\x2028;x" "#!doc;c" "#!doc(x)" "#!doc.x"
    "#!a/b" "#!a/b/" "#!a//b" "#!/a" "#! a" "#!a_b-c+1" "#!1" "#!-" "#!\x3BB;" "#!d\x3BB;" "#!r6rs" "#!r6rsfoo" "#!r6r" "#!chezscheme"
    "#!chezschemes" "#!fold-case" "#!fold-cases" "#!no-fold-case" "#!eof" "#!eofs" "#!bwp" "#!bwps" "#!base-rtd" "#!base-rt"
    " #!doc" "\n#!doc" "x #!doc" "#!DOC" "#!doc\x0;" "#!doc\xC;x"))

;; A name chez-lang accepts and has no library for is a &language-error;
;; what it does not take for a language's name does not read.
(test "a text starts with a language line for the reader exactly when it does for chez-lang"
  (let* ([p (make-project "language-lines" (list (cons "empty" "")))]
         [reference
          (run-script p "lines.ss"
            `((library-directories '(,(chez-lang-source)))
              (import (lang language))
              (for-each
                (lambda (text)
                  (write (guard (c [(language-error? c) #t] [(lexical-violation? c) #f])
                           (read-language (open-string-input-port text) #f)))
                  (newline))
                ',first-lines)))])
    (check-equal? (length first-lines) (length reference))
    (for-each
      (lambda (text expected)
        (check-equal? (list text expected)
          (list text (and (cst-language-line (read-cst (make-text text) (make-reader-mode (syntax-mode chezscheme) (fold-mode no-fold)))) #t))))
      first-lines reference)
    (remove-project! p)))

(test-exit)
