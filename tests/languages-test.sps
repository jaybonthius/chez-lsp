(import (chezscheme) (check) (programs) (hazards) (languages) (analysis posix) (analysis threads) (analysis config)
        (analysis project) (lsp worker) (lsp json))

(define linter (string-append (current-directory) "/build/bin/czlint.so"))

;; A worker's threads log to this port.
(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

(define (output r) (utf8->string (program-output r)))

(define (replaced s old new)
  (let ([n (string-length old)] [out (open-output-string)])
    (let loop ([i 0])
      (cond
        [(fx> (fx+ i n) (string-length s)) (put-string out (substring s i (string-length s))) (get-output-string out)]
        [(string=? old (substring s i (fx+ i n))) (put-string out new) (loop (fx+ i n))]
        [else (write-char (string-ref s i) out) (loop (fx+ i 1))]))))

(define (contains? needle haystack) (not (string=? haystack (replaced haystack needle ""))))

(define (lint p . files)
  (let ([r (run-program linter (append '("--jobs" "1") files) (project-root p) 120)])
    (check-equal? "" (utf8->string (program-error-output r)))
    (replaced (output r) (project-root p) "ROOT")))

(define-syntax with-project
  (syntax-rules ()
    [(_ (p name entries) body ...)
     (let ([p (make-project name entries)])
       (dynamic-wind void (lambda () body ...) (lambda () (remove-project! p))))]))

(define (files-below directory)
  (apply append
    (map (lambda (name)
           (let ([path (string-append directory "/" name)])
             (if (file-directory? path) (files-below path) (list path))))
         (list-sort string<? (directory-list directory)))))

(test "files in a language, what they import in it and what imports them are checked with no false finding, and nothing is written"
  (with-project (p "languages-clean" prefixed-project)
    (let ([before (files-below (project-root p))])
      (check-equal? "" (lint p "src/shapes.sls" "src/drawing/board.sls" "src/plain.sls"))
      (check-equal? before (files-below (project-root p))))))

(test "findings in a file in a language are at their places in it"
  (with-project (p "languages-findings"
                  (append prefixed-project
                    (list (cons "src/faulty.sls"
                                "#!prefixed\n(import (shapes) (no such))\n(define (f) 1)\n")
                          (cons "src/unbound.sls"
                                "#!prefixed\n(import (shapes))\n(define (f) (shapes:none))\n")
                          (cons "src/counts.sls"
                                "#!prefixed\n(import (shapes))\n(define (f p) (let ([unused 1]) (car p p)))\n(define (g) (f 1 2))\n"))))
    (check-equal? "ROOT/src/faulty.sls:2:18: error: library (no such) not found [expansion-error]\n" (lint p "src/faulty.sls"))
    (check-equal? "ROOT/src/unbound.sls:3:14: error: attempt to reference unbound identifier shapes:none [unbound-identifier]\n"
      (lint p "src/unbound.sls"))
    (check-equal?
      (string-append
        "ROOT/src/counts.sls:3:22: warning: unused is bound but never used [unused-local]\n"
        "ROOT/src/counts.sls:3:33: warning: possible incorrect argument count in call (car p p) [argument-count]\n"
        "ROOT/src/counts.sls:4:13: warning: possible incorrect argument count in call (f 1 2) [argument-count]\n")
      (lint p "src/counts.sls"))))

(test "an error in an imported file in a language is reported at its import, with its place"
  (with-project (p "languages-imported-error"
                  (append prefixed-project
                    (list (cons "src/bad.sls" "#!prefixed\n(define (f) (none))\n")
                          (cons "src/unread.sls" "#!prefixed\n(define (f) #<)\n")
                          (cons "src/user.sls" "#!prefixed\n(import (bad))\n(define x 1)\n")
                          (cons "src/user2.sls" "(library (user2) (export) (import (chezscheme) (unread)))\n"))))
    (check-equal?
      "ROOT/src/user.sls:2:9: error: error in imported library (bad): attempt to reference unbound identifier none (at ROOT/src/bad.sls:2:14) [unbound-identifier]\n"
      (lint p "src/user.sls"))
    (let ([unread (lint p "src/user2.sls")])
      (check (contains? "ROOT/src/user2.sls:1:48: error: error in imported library (unread): " unread))
      (check (contains? "(at ROOT/src/unread.sls:2:13) [read-error]" unread)))))

(test "a plain imported file is read in R6RS mode, as Chez reads it"
  (with-project (p "languages-plain-import"
                  (append prefixed-project
                    (list (cons "src/extended.sls" "(library (extended) (export f) (import (chezscheme)) (define (f) (#%car '(1))))\n")
                          (cons "src/user.sls" "#!prefixed\n(import (extended))\n"))))
    (check-equal?
      "ROOT/src/user.sls:2:9: error: error in imported library (extended): #% primitive syntax is not allowed in #!r6rs mode (at ROOT/src/extended.sls:1:67) [read-error]\n"
      (lint p "src/user.sls"))))

(test "a language no library directory has, chez-lang missing and a file under no library directory are one error at the language line"
  (with-project (p "languages-missing"
                  (append prefixed-project
                    (list (cons "src/x.sls" "#!no/such\n(import (shapes))\n(define y 1)\n")
                          (cons "src/user.sls" "#!prefixed\n(import (x))\n")
                          (cons "elsewhere/z.sls" "#!prefixed\n(define y 1)\n"))))
    (check-equal?
      "ROOT/src/x.sls:1:1: error: no library directory has the language no/such, which is the library (no such lang); add the directory that holds it to library-directories in .cz [expansion-error]\n"
      (lint p "src/x.sls"))
    (check-equal?
      "ROOT/src/user.sls:2:9: error: error in imported library (x): no library directory has the language no/such, which is the library (no such lang); add the directory that holds it to library-directories in .cz [expansion-error]\n"
      (lint p "src/user.sls"))
    (check-equal?
      "ROOT/elsewhere/z.sls:1:1: error: this file is under no library directory, so it is no library; add the directory its name starts from to library-directories in .cz [expansion-error]\n"
      (lint p "elsewhere/z.sls")))
  (with-project (p "languages-no-chez-lang" (cons (language-configuration "src") (cdr prefixed-project)))
    (check-equal?
      "ROOT/src/shapes.sls:1:1: error: this file names a language, which needs chez-lang: no library directory has its library (lang language); add chez-lang's source directory to library-directories in .cz [expansion-error]\n"
      (lint p "src/shapes.sls"))))

;; Paths reach the tools with their links resolved.
(test "a file in a language that a link puts under a library directory is the library the link names"
  (with-project (p "languages-linked"
                  (append
                    (map (lambda (entry)
                           (if (string=? (car entry) ".cz")
                               entry
                               (cons (string-append "real" (substring (car entry) 3 (string-length (car entry)))) (cdr entry))))
                         prefixed-project)
                    (list (cons "elsewhere/geometry.sls" "#!prefixed\n(import (shapes))\n(define (volume p) (shapes:area p))\n")
                          (cons "elsewhere/deep/er.sls" "#!prefixed\n(define here 1)\n")
                          (cons "elsewhere/unlinked.sls" "#!prefixed\n(define here 1)\n")
                          (cons "real/user.sls" "#!prefixed\n(import (solids) (linked er))\n(define (f) (solids:volume er:here))\n"))))
    (system (format "cd '~a' && ln -s real src && ln -s ../elsewhere/geometry.sls real/solids.sls && ln -s ../elsewhere/deep real/linked && ln -s . real/round"
              (project-root p)))
    (for-each
      (lambda (file) (check-equal? (list file "") (list file (lint p file))))
      '("src/shapes.sls" "real/shapes.sls" "src/drawing/board.sls" "src/user.sls" "src/solids.sls" "elsewhere/geometry.sls"
        "src/linked/er.sls" "elsewhere/deep/er.sls"))
    (check (contains? "under no library directory" (lint p "elsewhere/unlinked.sls")))))

(test "a definition in the wrong place is reported where it is written, not in the library whose macro met it"
  (with-project (p "languages-misplaced"
                  (append prefixed-project
                    splicing-language
                    (list (cons "src/late.sls" "#!splicing\n(define (early) 1)\n(display (early))\n(define (late b) b)\n"))))
    (let ([found (lint p "src/late.sls")])
      (check (contains? "ROOT/src/late.sls:4:10: error: invalid context for definition (define late " found))
      (check (not (contains? "imported library" found))))))

(test "a language that two inferred roots supply is ambiguous, not missing"
  (with-project (p "languages-ambiguous"
                  (append (cons (cons ".cz" "(root)\n") prefixed-language)
                    (list (cons "other/prefixed/lang.sls" (cdr (assoc "src/prefixed/lang.sls" prefixed-language)))
                          (cons "src/x.sls" "#!prefixed\n(define y 1)\n"))))
    (system (format "cp -R '~a' '~a'" (chez-lang-source) (project-file p "lib")))
    (let ([found (lint p "src/x.sls")])
      (check (contains? "ROOT/src/x.sls:1:1: error: (prefixed lang) is supplied by more than one library root" found))
      (check (contains? "[ambiguous-library]\n" found)))))

(define (raising-language name reader body)
  (list
    (cons (format "src/~a/lang.sls" name)
          (format "(library (~a lang) (export language) (import (chezscheme) (lang language))
  (define language (make-parser-language (lambda (port sfd) ~a) '((chezscheme) (~a)) 'body)))\n" name reader name))
    (cons (format "src/~a.sls" name)
          (format "(library (~a) (export body) (import (chezscheme)) (define-syntax body (lambda (x) ~a)))\n" name body))
    (cons (format "src/in-~a.sls" name) (format "#!~a\nanything\n" name))))

(test "a language that raises while it reads or expands, or gives no language, is an error at the language line, and the next file is checked"
  (with-project (p "languages-raising"
                  (append prefixed-project
                    (raising-language "reads" "(error 'reads \"no reading today\")" "#'(begin)")
                    (raising-language "throws" "(raise 'thrown)" "#'(begin)")
                    (raising-language "expands" "'()" "(car '())")
                    (raising-language "lists" "'not-a-list" "#'(begin)")
                    (raising-language "nameless" "'()" "#'(begin)")
                    (list (cons "src/nameless.sls" "(library (nameless) (export) (import (chezscheme)))\n")
                          (cons "src/empty/lang.sls" "(library (empty lang) (export) (import (chezscheme)))\n")
                          (cons "src/in-empty.sls" "#!empty\n")
                          (cons "src/broken/lang.sls" "(library (broken lang) (export language) (import (chezscheme)) (define language (undefined)))\n")
                          (cons "src/in-broken.sls" "#!broken\n")
                          (cons "src/last.sls" "#!prefixed\n(define (f) (car))\n"))))
    (for-each
      (lambda (name expected)
        (let ([found (lint p (format "src/in-~a.sls" name))])
          (check (contains? (format "ROOT/src/in-~a.sls:1:~a: error: " name (if (string=? name "empty") 3 1)) found))
          (check-equal? (list name expected #t) (list name expected (contains? expected found)))
          (check-equal? (list name 1) (list name (length (filter (lambda (c) (char=? c #\newline)) (string->list found)))))))
      '("reads" "throws" "expands" "lists" "nameless" "empty" "broken")
      '("no reading today" "non-condition value thrown was raised" "() is not a pair" "not a list" "body"
        "does not export a language" "error in imported library (broken lang): attempt to reference unbound identifier undefined"))
    (check (contains? "ROOT/src/last.sls:2:13: " (lint p "src/in-reads.sls" "src/last.sls")))))

(test "a program in a language is checked as one"
  (with-project (p "languages-program"
                  (append prefixed-project
                    (list (cons "main.sps" "#!prefixed\n(import (shapes))\n(define (f) (shapes:double 1))\n(define (never) 1)\n(display (f) 2 3 4)\n"))))
    (check-equal?
      (string-append
        "ROOT/main.sps:4:10: warning: never is defined but never used [unused-definition]\n"
        "ROOT/main.sps:5:1: warning: possible incorrect argument count in call (display (f) 2 3 4) [argument-count]\n")
      (lint p "main.sps"))))

(test "chez-lang's own languages are read by themselves, those that read only Chez's syntax without a finding"
  (with-project (p "languages-own"
                  (list (language-configuration "src" (chez-lang-source) (chez-lang-test-languages))
                        (cons "src/shape.sls" "#!test/shape\n(define a (shape-of (x)))\n(define b (shape-of [x]))\na\n")
                        (cons "src/quoted.sls" "#!test/quote test/shape\n(define c $x)\n")
                        (cons "src/own/doc.sls" "#!test/doc\n(define here (this-library))\nhere\n")
                        (cons "src/own/plain.sls" "#!test/plain\n(library (own plain) (export f) (import (rnrs)) (define (f) (car 1 2)))\n")
                        (cons "src/user.sls"
                              "(library (user) (export) (import (chezscheme) (shape) (quoted) (prefix (own doc) d:) (own plain)) (define x (list a c d:here d:doc f)))\n")
                        (cons "src/page.sls" "(library (page) (export) (import (chezscheme) (pages lines) (prefix (pages hello) h:)) (define x (list doc h:doc (h:up 1))))\n")))
    (check-equal? "" (lint p "src/shape.sls" "src/own/doc.sls"))
    (check-equal? "ROOT/src/own/plain.sls:2:61: warning: possible incorrect argument count in call (car 1 2) [argument-count]\n"
      (lint p "src/own/plain.sls"))
    (check-equal? "" (lint p "src/page.sls"))
    (check-equal?
      "ROOT/src/user.sls:1:86: information: warning in imported library (own plain): possible incorrect argument count in call (car 1 2) (at ROOT/src/own/plain.sls:2:61) [argument-count]\n"
      (lint p "src/user.sls"))))

(define (hello-with p arguments)
  (let* ([events (make-mailbox)] [log (make-mailbox)]
         [config (find-project-config (project-file p "x") (project-root p))]
         [w (start-worker (string-append (current-directory) "/build/bin/czlsp-worker.so") config
              (compute-project-layout config #f) #f events (lambda (line) (mailbox-post! log line)) arguments)])
    (let loop ([hello #f])
      (let* ([e (mailbox-take! events (deadline-after 20))]
             [hello (if (eq? (worker-event-kind e) 'hello) (worker-event-payload e) hello)])
        (when (eq? (worker-event-kind e) 'hello) (worker-handle-event! e) (worker-recycle! w))
        (unless (eq? (worker-event-kind e) 'hello) (worker-handle-event! e))
        (if (eq? (worker-state w) 'dead)
            (values hello
              (let drain ([acc '()])
                (let ([line (mailbox-take! log (deadline-after 0))])
                  (if (mailbox-timeout? line) (reverse acc) (drain (cons line acc))))))
            (loop hello))))))

(test "a worker checks as it starts that Chez accepts a library installed without an object file, and says so when it does not"
  (with-project (p "languages-self-test" prefixed-project)
    (let-values ([(hello log) (hello-with p '())])
      (check-equal? "ok" (cdr (assq 'libraryLoading hello)))
      (check-equal? '() (filter (lambda (line) (contains? "loading libraries" line)) log)))
    (let-values ([(hello log) (hello-with p '("--test-uninstalled-libraries"))])
      (let ([failed (cdr (assq 'libraryLoading hello))])
        (check (and (pair? failed) (contains? "did not define library (cz-self-test loaded)" (cdr (assq 'failed failed))))))
      (check (exists (lambda (line) (contains? "the self-test of loading libraries failed" line)) log)))))

(test-exit)
