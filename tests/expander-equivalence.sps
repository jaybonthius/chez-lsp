(import (chezscheme))

(include "worker/recorder.ss")

(define arguments
  (let ([arguments (command-line-arguments)])
    (unless (and (fx>= (length arguments) 4) (member (car arguments) '("stock" "patched" "recorded")))
      (errorf 'expander-equivalence "usage: expander-equivalence stock|patched|recorded ENTRY LIBRARY-DIRECTORIES PRELOAD|- FILE ..."))
    arguments))
(define mode (string->symbol (car arguments)))
(define entry (cadr arguments))
(define directories (caddr arguments))
(define preload (cadddr arguments))
(define files (cddddr arguments))

(unless (eq? mode 'stock)
  (load (string-append entry "/syntax-observer.so"))
  (load (string-append entry "/env.so")))

(define (split s c)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
      [else (loop (fx+ i 1) start parts)])))

;; A gensym's unique name has a random length, which would move the
;; pretty printer's line breaks; the suffix printed instead is the name's
;; serial number, the same in every run that names the same gensyms in the
;; same order.
(print-gensym 'pretty/suffix)

(library-directories (map (lambda (d) (cons d "/dev/null")) (filter (lambda (d) (not (string=? d ""))) (split directories #\:))))
(compile-imported-libraries #f)

(define recording (and (eq? mode 'recorded) (new-expansion-log)))

(define (read-forms path)
  (let* ([bip (open-file-input-port path)]
         [sfd (make-source-file-descriptor path bip #t)]
         [ip (transcoded-port bip (native-transcoder))])
    (let loop ([pos 0] [acc '()])
      (let-values ([(x end) (get-datum/annotations ip sfd pos)])
        (if (eof-object? x) (begin (close-port ip) (reverse acc)) (loop end (cons x acc)))))))

(define (printed c) (call-with-string-output-port (lambda (p) (display-condition c p))))

(define (head x) (let ([d (syntax->datum x)]) (and (pair? d) (car d))))

(define units-compiled 0)
(define units-failed 0)
(define leftover-compiled 0)

(define (compile-unit forms out)
  (let ([expanded (open-output-string)] [ok? #t])
    (guard (c [#t (set! ok? #f) (fprintf out "ERROR ~a\n" (printed c))])
      (with-exception-handler
        (lambda (c)
          (if (warning? c)
              (begin (fprintf out "WARNING ~a\n" (printed c)) (values))
              (raise-continuable c)))
        (lambda ()
          (parameterize ([expand-output expanded] [print-graph #t])
            (let-values ([(port get) (open-bytevector-output-port)])
              (compile-to-port forms port))))))
    (let ([leftover (if recording ((expansion-log-end-of-unit! recording)) 0)])
      (if ok?
          (begin (set! units-compiled (+ units-compiled 1)) (set! leftover-compiled (+ leftover-compiled leftover)))
          (set! units-failed (+ units-failed 1))))
    (put-string out (get-output-string expanded))))

(define (run path out)
  (fprintf out "FILE ~a\n" path)
  (guard (c [#t (fprintf out "READ-ERROR ~a\n" (printed c))])
    (let ([forms (read-forms path)])
      (parameterize ([source-directories (cons (path-parent path) (source-directories))])
        (cond
          [(and (pair? forms) (eq? (head (car forms)) 'import))
           (compile-unit (list (cons 'top-level-program forms)) out)]
          [else (for-each (lambda (f) (compile-unit (list f) out)) forms)])))))

(unless (string=? preload "-") (load preload))

(let ([out (open-output-string)])
  (if recording
      (parameterize ([(expand-observer-parameter) (expansion-log-observer recording)])
        (for-each (lambda (f) (run f out)) files))
      (for-each (lambda (f) (run f out)) files))
  (put-string (current-output-port) (get-output-string out))
  (fprintf (current-error-port) "units ~a compiled ~a failed; events ~a; unpaired binds ~a; leftover in compiled units ~a\n"
    units-compiled units-failed (if recording (length ((expansion-log-events recording))) 0)
    (if recording ((expansion-log-unpaired recording)) 0) leftover-compiled))
