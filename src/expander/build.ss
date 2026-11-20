(define (fill-machine-template src dest architecture)
  (let ([template (call-with-input-file (join-path src "s" "tunix.def") get-string-all)]
        [fields (list (cons "$(March)" architecture) (cons "$(M)" (symbol->string (machine-type))))])
    (call-with-output-file dest
      (lambda (out)
        (let loop ([i 0])
          (when (fx< i (string-length template))
            (let ([field (find (lambda (f)
                                 (let ([n (string-length (car f))])
                                   (and (fx<= (fx+ i n) (string-length template))
                                        (string=? (substring template i (fx+ i n)) (car f)))))
                               fields)])
              (if field
                  (begin (put-string out (cdr field)) (loop (fx+ i (string-length (car field)))))
                  (begin (write-char (string-ref template i) out) (loop (fx+ i 1)))))))))))

;; Chez's own build compiles syntax.ss this way; the preamble loaded first
;; defines the system macros and primitive tables syntax.ss is written in,
;; which is why the build runs in a process of its own and never in a tool
;; that keeps running.
(define (compile-expander! src work out-dir)
  (let ([s (join-path src "s")])
    (define (in-s name) (join-path s name))
    (define (in-work name) (join-path work name))
    (parameterize ([source-directories (list work s)]
                   [library-directories (list (cons (join-path src "nanopass") work))]
                   [compile-imported-libraries #f]
                   [compile-file-message #f]
                   [subset-mode 'system])
      (compile-file (in-s "cmacros.ss") (in-work "cmacros.so"))
      (load (in-work "cmacros.so"))
      (compile-file (in-s "priminfo.ss") (in-work "priminfo.so"))
      (load (in-work "priminfo.so"))
      (compile-file (in-s "primvars.ss") (in-work "primvars.so"))
      (compile-file (in-s "env.ss") (join-path out-dir "env.so"))
      (compile-file (in-s "setup.ss") (in-work "setup.so"))
      (load (in-work "primvars.so"))
      (load (join-path out-dir "env.so"))
      (load (in-work "setup.so"))
      (parameterize ([optimize-level 3] [debug-level 0] [generate-inspector-information #f]
                     [fasl-compressed #t] [run-cp0 (lambda (cp0 x) (cp0 (cp0 x)))])
        (compile-file (in-s "syntax.ss") (join-path out-dir "syntax-observer.so"))))))

(define (random-suffix)
  (let ([bv (guard (c [(i/o-error? c) #f])
              (call-with-port (open-file-input-port "/dev/urandom") (lambda (p) (get-bytevector-n p 8))))])
    (if (bytevector? bv) (bytevector-hash bv) (number->string (random 1000000000)))))

(define (build-failure fmt . args)
  (let ([err (console-error-port)])
    (fprintf err "chez-lsp-build-expander: ~?\n" fmt args)
    (flush-output-port err)
    (exit 1)))

;; Concurrent builds of one key are not prevented: each builds in a
;; directory of its own beside the entry, and the first rename wins.
(define (build-entry! src expander-dir key architecture)
  (let* ([tmp (join-path expander-dir (format "~a.tmp-~a-~a" key (process-id) (random-suffix)))]
         [work (join-path tmp "work")])
    (mkdir tmp #o700)
    (mkdir work #o700)
    (dynamic-wind
      void
      (lambda ()
        (fill-machine-template src (join-path work "machine.def") architecture)
        (compile-expander! src work tmp)
        (delete-tree! work)
        (write-expander-manifest! tmp key)
        (rename-path! tmp (join-path expander-dir key)))
      (lambda () (delete-tree! tmp)))))

(define (build-expander src expander-dir)
  (let ([missing (missing-expander-sources src)] [architecture (expander-architecture)])
    (unless (null? missing)
      (build-failure "the expander's sources are incomplete; missing ~{~a~^, ~}" missing))
    (unless architecture
      (build-failure "machine type ~a is not supported" (machine-type)))
    (ensure-directory! expander-dir)
    (let* ([key (expander-key src (self-executable-path))]
           [entry (join-path expander-dir key)])
      (unless (file-directory? entry) (build-entry! src expander-dir key architecture))
      (let ([problem (expander-manifest-problem entry key)])
        (when problem (build-failure "the entry ~a is not usable: ~a" entry problem)))
      key)))

(define (run-expander-build arguments)
  (unless (and (equal? (call-with-values scheme-version-number list) '(10 4 1)) (threaded?))
    (build-failure "needs threaded Chez Scheme 10.4.1, not ~a" (scheme-version)))
  (let loop ([arguments arguments] [memory #f] [paths '()])
    (cond
      [(and (pair? arguments) (string=? (car arguments) "--memory") (pair? (cdr arguments))
            (string->number (cadr arguments) 10))
       (loop (cddr arguments) (string->number (cadr arguments) 10) paths)]
      [(pair? arguments) (loop (cdr arguments) memory (cons (car arguments) paths))]
      [(fx= (length paths) 2)
       (when memory (set-address-space-limit! memory))
       (disable-core-dumps!)
       (let ([key (build-expander (cadr paths) (car paths))])
         (display key)
         (newline)
         (exit 0))]
      [else (build-failure "usage: chez-lsp-build-expander [--memory BYTES] SRC EXPANDER-DIRECTORY")])))
