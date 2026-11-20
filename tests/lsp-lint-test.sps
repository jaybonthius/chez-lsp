(import (chezscheme) (check) (hazards) (programs) (lsp-client) (analysis path))

(define (read-file path) (call-with-input-file path get-string-all))

(define linter (string-append (current-directory) "/build/bin/chez-lint.so"))

(define imports-project
  (list (cons ".chez-tools" "(root)\n")
        (cons "a.sls" "(library (a)\n  (export f)\n  (import (chezscheme) (only (rnrs) car) (h))\n  (include \"body.ss\")\n  (define (unused-helper) 1)\n  (define (f) (g)))\n")
        (cons "body.ss" "(define (g) (helper 1))\n")
        (cons "h.sls" "(library (h) (export helper) (import (chezscheme)) (define (helper x) x))\n")))

(test "the server reports unused imports once the import-drop test has run, and its settled diagnostics are chez-lint's"
  (let* ([p (make-project "lsp-lint-imports" imports-project)] [c (start-server)])
    (initialize! c '((general (positionEncodings . #("utf-32")))))
    (let ([uri (path->uri (project-file p "a.sls"))])
      (open-document! c uri 1 (read-file (project-file p "a.sls")))
      (sync c)
      (let ([published (map (lambda (d) (list (+ 1 (field d 'range 'start 'line)) (+ 1 (field d 'range 'start 'character))
                                                (field d 'code)))
                            (vector->list (field (car (last-pair (publications c uri))) 'diagnostics)))]
            [linted (let ([r (run-program linter (list (project-file p "a.sls")) (project-root p) 120)])
                      (utf8->string (program-output r)))])
        (check-equal? '((3 24 "unused-import") (5 12 "unused-definition")) published)
        (check-equal?
          (format "~a:3:24: warning: (only (rnrs) car) is not needed: the file analyses the same without it [unused-import]\n~a:5:12: warning: unused-helper is defined but never used [unused-definition]\n"
            (project-file p "a.sls") (project-file p "a.sls"))
          linted)))
    (stop-server! c)
    (remove-project! p)))

(define rules-project
  (list (cons ".chez-tools" "(root)\n")
        (cons "a.sls" "(library (a)\n  (export f)\n  (import (chezscheme))\n  (define-syntax never-used (syntax-rules () [(_ x) x]))\n  (define (f x)\n    (list (case x [(a) 1] [(a) 2])\n          (error 'f \"bad ~a\" x)\n          (string-set! \"abc\" 0 #\\x)\n          (eq? x \"s\"))))\n")))

;; A patched worker's keyword facts are not what the rules read, so the
;; server, whichever expander its workers run, finds what chez-lint finds.
(test "the server reports the rules about standard forms and procedures as chez-lint does"
  (let* ([p (make-project "lsp-lint-rules" rules-project)] [c (start-server)])
    (initialize! c '((general (positionEncodings . #("utf-32")))))
    (let ([uri (path->uri (project-file p "a.sls"))])
      (open-document! c uri 1 (read-file (project-file p "a.sls")))
      (sync c)
      (let ([published (map (lambda (d) (format "~a:~a:~a: warning: ~a [~a]" (project-file p "a.sls")
                                          (+ 1 (field d 'range 'start 'line)) (+ 1 (field d 'range 'start 'character))
                                          (field d 'message) (field d 'code)))
                            (vector->list (field (car (last-pair (publications c uri))) 'diagnostics)))]
            [linted (let ([r (run-program linter (list (project-file p "a.sls")) (project-root p) 120)])
                      (utf8->string (program-output r)))])
        (check-equal? '("unused-macro" "duplicate-case-datum" "error-format-directive" "literal-mutation" "eq-on-literal")
          (map (lambda (d) (field d 'code)) (vector->list (field (car (last-pair (publications c uri))) 'diagnostics))))
        (check-equal? linted (apply string-append (map (lambda (line) (string-append line "\n")) published)))))
    (stop-server! c)
    (remove-project! p)))

(test-exit)
