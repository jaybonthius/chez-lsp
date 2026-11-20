(import (chezscheme) (check) (hazards) (programs) (analysis posix))

(define linter (string-append (current-directory) "/build/bin/czlint.so"))

;; The source imports the libraries of chez-analysis and chez-fmt, which
;; live outside this repository.
(define project
  (make-project "self-lint"
    (list (cons ".cz"
            (format "(root) (library-directories ~s ~s ~s)\n" (string-append (current-directory) "/src")
              (string-append (getenv "ANALYSIS_DIR") "/src") (string-append (getenv "FMT_DIR") "/src"))))))

(test "czlint finds nothing in chez-lsp's own source"
  (let ([r (run-program linter (list "--fail-level" "hint" "--config" (project-file project ".cz") "src")
             (current-directory) 240)])
    (check-equal? "" (utf8->string (program-output r)))
    (check-equal? "" (utf8->string (program-error-output r)))
    (check-equal? 0 (exit-status-code (program-status r)))))

(remove-project! project)

(test-exit)
