(library (languages)
  (export chez-lang-source chez-lang-test-languages language-configuration prefixed-language prefixed-project splicing-language
          wrapping-project noted-language)
  (import (chezscheme))

  (define (chez-lang-directory)
    (or (getenv "LANG_DIR") (errorf 'chez-lang-directory "LANG_DIR does not name chez-lang's checkout")))

  (define (chez-lang-source) (string-append (chez-lang-directory) "/src"))

  (define (chez-lang-test-languages) (string-append (chez-lang-directory) "/tests/lib"))

  (define (language-configuration . directories)
    (cons ".cz" (format "(root)\n(library-directories~{ ~s~})\n" directories)))

  ;; Its body macro exports each definition under the library's own name,
  ;; as area of (shapes) is shapes:area to the libraries that import it.
  (define prefixed-language
    (list
      (cons "src/prefixed/lang.sls"
            "(library (prefixed lang)
  (export language)
  (import (chezscheme) (lang reader) (lang language))
  (define language
    (make-s-exp-language default-readtable (read-mode chez) '((chezscheme) (prefixed)) 'prefixed-body)))
")
      (cons "src/prefixed.sls"
            "(library (prefixed)
  (export prefixed-body)
  (import (chezscheme) (lang body))
  (define-syntax prefixed-body
    (lambda (x)
      (define (prefixed library)
        (lambda (id)
          (datum->syntax id
            (string->symbol (format \"~a:~a\" (car (last-pair (syntax->datum library))) (syntax->datum id))))))
      ;; A program has no name, and exports nothing.
      (lambda (lookup)
        (syntax-case x ()
          [(_ library) #'(begin)]
          [(k library (b form ...) rest ...)
           (and (identifier? #'b) (free-identifier=? #'b #'begin))
           #'(k library form ... rest ...)]
          [(k library form rest ...)
           (and (definition-form? #'form lookup) (not (syntax->datum #'library)))
           #'(begin form (k library rest ...))]
          [(k library form rest ...)
           (definition-form? #'form lookup)
           (with-syntax ([(name ...) (form-defined-names #'form lookup)])
             (with-syntax ([(external ...) (map (prefixed #'library) #'(name ...))])
               #'(begin form (export (rename (name external) ...)) (k library rest ...))))]
          [(k library form rest ...)
           #'(begin (define ignored form) (k library rest ...))])))))
")))

  ;; Its body macro makes each procedure's definition with a macro of its
  ;; own, so the form Chez sees is the library's and only its parts are the
  ;; file's.
  (define splicing-language
    (list
      (cons "src/splicing/lang.sls"
            "(library (splicing lang) (export language) (import (chezscheme) (lang reader) (lang language))
  (define language (make-s-exp-language default-readtable (read-mode chez) '((chezscheme) (splicing)) 'splicing-body)))\n")
      (cons "src/splicing.sls"
            "(library (splicing) (export splicing-body) (import (chezscheme))
  (define-syntax define-procedure (syntax-rules () [(_ (name . formals) e ...) (define name (lambda formals e ...))]))
  (define-syntax splicing-body
    (lambda (x)
      (define (spliced form)
        (syntax-case form () [(d (n . f) e ...) (eq? (syntax->datum #'d) 'define) #'(define-procedure (n . f) e ...)] [_ form]))
      (syntax-case x () [(_ name form ...) (with-syntax ([(form ...) (map spliced #'(form ...))]) #'(begin form ...))]))))\n")))

  ;; A language that lets a definition be replaced while the program runs
  ;; wraps each value in a call as this one does.
  (define wrapping-language
    (list
      (cons "src/wrapping/lang.sls"
            "(library (wrapping lang) (export language) (import (chezscheme) (lang reader) (lang language))
  (define language
    (make-s-exp-language default-readtable (read-mode chez) '((except (chezscheme) define) (wrapping)) 'wrapping-body)))\n")
      (cons "src/wrapping.sls"
            "(library (wrapping)
  (export define define-command define-task wrapping-body)
  (import (rename (chezscheme) (define chez:define)))
  (chez:define (kept p) p)
  (define-syntax define
    (syntax-rules ()
      [(_ (name a [b e]) documentation e1 e2 ...)
       (chez:define name (kept (case-lambda [(a) (name a e)] [(a b) e1 e2 ...])))]
      [(_ (name . formals) e1 e2 ...) (chez:define name (kept (lambda formals e1 e2 ...)))]
      [(_ name e) (chez:define name (kept e))]))
  (define-syntax define-command
    (syntax-rules () [(_ (name . formals) documentation e1 e2 ...) (define (name . formals) e1 e2 ...)]))
  (define-syntax define-task
    (syntax-rules () [(_ (name . formals) e1 e2 ...) (chez:define name (kept '(lambda formals e1 e2 ...)))]))
  (define-syntax wrapping-body
    (lambda (x)
      (chez:define (defined form)
        (syntax-case form ()
          [(d (name . formals) . rest) (memq (syntax->datum #'d) '(define define-command define-task)) (list #'name)]
          [(d name e) (eq? (syntax->datum #'d) 'define) (list #'name)]
          [_ '()]))
      (syntax-case x ()
        [(_ library form ...)
         (with-syntax ([(name ...) (apply append (map defined #'(form ...)))])
           #'(begin form ... (export name ...)))]))))\n")))

;; Its files are scripts or libraries: one whose first form is
  ;; (named name) is the library (name). (named name form ...) makes a
  ;; library in a script.
  (define noted-language
    (list
      (cons "src/noted/lang.sls"
            "(library (noted lang) (export language) (import (chezscheme) (lang reader) (lang language))
  (define language
    (language-with-scripts
      (make-s-exp-language default-readtable (read-mode chez) '((chezscheme) (noted)) 'noted-body)
      '((noted script))
      (lambda (forms)
        (let ([first (and (pair? forms) (car forms))])
          (and (list? first) (fx= (length first) 2) (eq? (car first) 'named) (list (cadr first))))))))\n")
      (cons "src/noted.sls"
            "(library (noted) (export noted-body named) (import (chezscheme))
  (meta define (defined forms)
    (fold-right (lambda (form names)
                  (syntax-case form () [(d (n . f) . b) (eq? (syntax->datum #'d) 'define) (cons #'n names)] [_ names]))
      '() forms))
  (define-syntax named
    (lambda (x)
      (syntax-case x ()
        [(_ name form ...)
         (with-syntax ([(exported ...) (defined #'(form ...))]
                       [imports (datum->syntax #'name '(import (chezscheme)))])
           #'(library (name) (export exported ...) imports form ...))])))
  (define-syntax noted-body
    (lambda (x)
      (syntax-case x (named)
        [(_ library (named name) form ...)
         (if (equal? (syntax->datum #'library) (list (syntax->datum #'name)))
             (with-syntax ([(exported ...) (defined #'(form ...))]) #'(begin (export exported ...) form ...))
             (syntax-violation 'named \"this file is found by another name\" #'name))]))))\n")
      (cons "src/noted/script.sls"
            "(library (noted script) (export shout named) (import (chezscheme) (noted)) (define (shout x) x))\n")))

  (define wrapping-project
    (append
      (list (language-configuration "src" (chez-lang-source)))
      wrapping-language
      (list
        (cons "src/text.sls"
              "#!wrapping
;; Leaves the point where it was.
(define (insert! buffer position . contents)
  \"Puts the contents at the position.\"
  (let ([joined (apply string-append contents)])
    (set-box! buffer
      (string-append (substring (unbox buffer) 0 position) joined
        (substring (unbox buffer) position (string-length (unbox buffer)))))))

(define (go buffer [count 1])
  \"Moves by count.\"
  (list buffer count))

(define pick (case-lambda [(a) a] [(a b) b]))

(define limit (max 1 2))

(define-command (save path) \"Saves.\" (list path))

(define-task (index files emit) (for-each emit files))

(define (local-use b) (insert! b 0 \"x\"))
")
        (cons "src/user.sls"
              "#!wrapping
(import (text))
(define (use b)
  (insert! b 0 \"a\")
  (go b 2)
  (pick 1 2)
  (list limit (index '() b)))
"))))

  (define prefixed-project
    (append
      (list (language-configuration "src" (chez-lang-source)))
      prefixed-language
      (list
        (cons "src/shapes.sls"
              "#!prefixed
(define-record-type point (fields x y))

;; The area of the rectangle from the origin to p.
(define (area p) (* (point-x p) (point-y p)))

(define-syntax twice (syntax-rules () [(_ e) (begin e e)]))

(define (double n) (* 2 n))
")
        (cons "src/drawing/board.sls"
              "#!prefixed
(import (shapes))

(define (draw p)
  (shapes:twice (display (shapes:area p)))
  (shapes:point-x p))
")
        (cons "src/plain.sls"
              "(library (plain)
  (export f)
  (import (chezscheme) (shapes) (drawing board))
  (define (f) (board:draw (shapes:make-point 1 (shapes:double 2)))))
")))))
