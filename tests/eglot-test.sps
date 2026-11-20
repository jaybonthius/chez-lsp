(import (chezscheme) (check) (analysis posix) (analysis threads))

(define (find-executable name)
  (let loop ([dirs (let split ([s (or (getenv "PATH") "")])
                     (let ([i (let find ([i 0])
                                (cond
                                  [(fx= i (string-length s)) #f]
                                  [(char=? (string-ref s i) #\:) i]
                                  [else (find (fx+ i 1))]))])
                       (if i
                           (cons (substring s 0 i) (split (substring s (fx+ i 1) (string-length s))))
                           (list s))))])
    (cond
      [(null? dirs) #f]
      [(file-exists? (string-append (car dirs) "/" name)) (string-append (car dirs) "/" name)]
      [else (loop (cdr dirs))])))

(define (run-program exe argv seconds)
  (let-values ([(ours theirs) (make-socket-pair)])
    (let ([pid (spawn-process exe argv (list (cons 1 theirs) (cons 2 theirs)) (current-directory))]
          [output (make-mailbox)]
          [status (make-mailbox)])
      (close-fd theirs)
      (fork-thread
        (lambda ()
          (let ([port (open-fd-input-port ours)])
            (let ([bv (get-bytevector-all port)])
              (mailbox-post! output (if (eof-object? bv) "" (utf8->string bv)))))))
      (fork-thread (lambda () (mailbox-post! status (process-wait-exit pid))))
      (let ([s (mailbox-take! status (deadline-after seconds))])
        (when (mailbox-timeout? s)
          (process-group-signal! pid signal-kill))
        (let ([s (if (mailbox-timeout? s) (mailbox-take! status) s)])
          (process-reap! pid)
          (values s (mailbox-take! output (deadline-after 5))))))))

(define (contains? needle haystack)
  (let ([n (string-length needle)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) (string-length haystack))
           (or (string=? needle (substring haystack i (fx+ i n))) (loop (fx+ i 1)))))))

(define skipped-status 77)

(define (run-smoke emacs fixture . options)
  (let-values ([(status output)
                (run-program emacs
                  (append (list "emacs" "-Q" "--batch") options
                          (list "-l" "tests/eglot-smoke.el"
                                (self-executable-path)
                                (string-append (current-directory) "/build/bin/chez-lsp.so")
                                fixture))
                  60)])
    (unless (memv (exit-status-code status) (list 0 skipped-status)) (display output))
    (values status output)))

(define (check-smoke emacs fixture expected)
  (let-values ([(status output) (run-smoke emacs fixture)])
    (if (eqv? skipped-status (exit-status-code status))
        (printf "eglot smoke test: skipped, this Emacs has no Eglot\n")
        (begin
          (check-equal? 0 (exit-status-code status))
          (check (contains? expected output))))))

(let ([emacs (find-executable "emacs")])
  (if (not emacs)
      (printf "eglot smoke test: skipped, emacs is not on the path\n")
      (begin
        (test "Eglot shows a reader error in a fixture"
          (check-smoke emacs "tests/fixtures/eglot/broken.ss"
            "eglot: eglot-error at line 4: chez-lint [read-error]: unexpected end-of-file reading list"))
        (test "Eglot shows an argument-count warning from Chez's compiler"
          (check-smoke emacs "tests/fixtures/eglot/arity.sls"
            "eglot: eglot-warning at line 4: chez-lint [argument-count]: possible incorrect argument count in call (car 1 2)"))
        (test "Eglot shows an unbound identifier from Chez's expander"
          (check-smoke emacs "tests/fixtures/eglot/unbound.sls"
            "eglot: eglot-error at line 4: chez-lint [unbound-identifier]: attempt to reference unbound identifier undefined-thing"))
        (test "Eglot jumps to a procedure's and a macro's definition in another file"
          (let-values ([(status output)
                        (run-program emacs
                          (list "emacs" "-Q" "--batch" "-l" "tests/eglot-definition.el"
                                (self-executable-path)
                                (string-append (current-directory) "/build/bin/chez-lsp.so")
                                "tests/fixtures/eglot/navigation/main.sps" "area" "my-when")
                          60)])
            (if (eqv? skipped-status (exit-status-code status))
                (printf "eglot definition test: skipped, this Emacs has no Eglot\n")
                (begin
                  (check-equal? 0 (exit-status-code status))
                  (check (contains? "eglot: area -> shapes.sls:5" output))
                  (check (contains? "eglot: my-when -> shapes.sls:7" output))))))
        (test "Eglot formats a buffer and indents the line after Enter"
          (let-values ([(status output)
                        (run-program emacs
                          (list "emacs" "-Q" "--batch" "-l" "tests/eglot-format.el"
                                (self-executable-path)
                                (string-append (current-directory) "/build/bin/chez-lsp.so")
                                "tests/fixtures/eglot/unformatted.ss")
                          60)])
            (if (eqv? skipped-status (exit-status-code status))
                (printf "eglot format test: skipped, this Emacs has no Eglot\n")
                (begin
                  (check-equal? 0 (exit-status-code status))
                  (check (contains? "eglot: formatted:\n(define (f x)\n  (let ([y 1])\n    (g x\n      y)))\n" output))
                  (check (contains? "eglot: after Enter:\n(define (f x)\n  (let ([y 1])\n    \n    (g x\n      y)))\n" output))))))
        (test "the smoke test reports an Emacs without Eglot as skipped"
          (let-values ([(status output) (run-smoke emacs "tests/fixtures/eglot/broken.ss" "--eval" "(setq load-path nil)")])
            (check-equal? skipped-status (exit-status-code status)))))))

(test-exit)
