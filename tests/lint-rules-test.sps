(import (chezscheme) (check) (programs) (hazards))

(define linter (string-append (current-directory) "/build/bin/czlint.so"))

(define (output r) (utf8->string (program-output r)))

(define (findings name entries . options)
  (let* ([p (make-project name (cons (cons ".cz" "(root)\n") entries))]
         [r (run-program linter (append options (list (project-root p))) (project-root p) 240)]
         [lines (let loop ([s (output r)] [acc '()])
                  (let ([nl (let find ([i 0]) (cond [(= i (string-length s)) #f] [(char=? (string-ref s i) #\newline) i] [else (find (+ i 1))]))])
                    (if nl (loop (substring s (+ nl 1) (string-length s)) (cons (substring s 0 nl) acc)) (reverse acc))))])
    (remove-project! p)
    (map (lambda (line)
           (let ([prefix (string-append (project-root p) "/")])
             (if (and (>= (string-length line) (string-length prefix)) (string=? prefix (substring line 0 (string-length prefix))))
                 (substring line (string-length prefix) (string-length line))
                 line)))
         lines)))

(test "unused locals, definitions and assignments are reported, and names meant to be unused are not"
  (check-equal?
    '("a.sls:4:12: warning: hex is defined but never used [unused-definition]"
      "a.sls:6:12: warning: unused is bound but never used [unused-local]"
      "a.sls:6:23: warning: k is assigned but never read [set-but-unread]")
    (findings "lint-unused"
      (list (cons "a.sls"
                  "(library (a)
  (export f)
  (import (chezscheme))
  (define (hex x) x)
  (define (f n)
    (let ([unused 1] [k 2] [_ignored 3] [ignore 4])
      (set! k 3)
      (let loop ([i 0]) (if (< i n) (loop (+ i 1)) i)))))
")))))

(test "required silences: a datum->syntax use, record procedures, helpers used only from exported macros' templates, a binding a macro copies twice, and a definition made for its effect"
  (check-equal? '()
    (findings "lint-silences"
      (list (cons "t.sls"
                  "(library (t)
  (export m m2 g)
  (import (chezscheme))
  (define (helper e) e)
  (define (helper2 e) e)
  (define-syntax m (lambda (x) (syntax-case x () [(_ e) #'(helper e)])))
  (define-syntax m2 (syntax-rules () [(_ e) (helper2 e)]))
  (define-syntax get-x (lambda (x) (syntax-case x () [(k) (datum->syntax #'k 'x)])))
  (define-syntax twice-bound (syntax-rules () [(_ v) (list (let ([v 1]) v) (let ([v 2]) 0))]))
  (define-record-type point (fields px))
  (define effect (display \"loaded\"))
  (define (g) (list (let ([x 5]) (get-x)) (twice-bound w))))
")))))

(test "a library that exports a macro making identifiers in its own scope is not judged for unused definitions"
  (check-equal? '()
    (findings "lint-identifier-maker"
      (list (cons "internal.sls"
                  "(library (internal)
  (export import-internal)
  (import (chezscheme))
  (define (throw x) (raise x))
  (define-syntax import-internal
    (lambda (x)
      (syntax-case x ()
        [(_ id ...) (with-syntax ([(rhs ...) (datum->syntax #'import-internal (syntax->datum #'(id ...)))])
                      #'(begin (alias id rhs) ...))]))))
")
            (cons "user.sls" "(library (user) (export f) (import (chezscheme) (internal)) (import-internal throw) (define (f) (throw 1)))\n")))))

(test "a helper an exported macro reaches through datum->syntax of a quoted name is not unused, whether the transformer or a helper of it makes the name"
  (check-equal? '()
    (findings "lint-quoted-maker"
      (list (cons "chk/a.sls"
                  "(library (chk a) (export m) (import (chezscheme))
  (define-syntax m (lambda (x) (syntax-case x () [(k) (datum->syntax #'here 'helper)])))
  (define (helper) 'from-a))
")
            (cons "chk/b.sls"
                  "(library (chk b) (export n) (import (chezscheme))
  (meta define (name-of) (datum->syntax #'here 'helper))
  (define-syntax n (lambda (x) (syntax-case x () [(k) (name-of)])))
  (define (helper) 'from-b))
")
            (cons "main.sps" "(import (chezscheme) (chk a) (chk b))\n(display (list ((m)) (n)))\n")))))

(test "a helper an exported macro reaches through datum->syntax imported under another name, or through a procedure the transformer imports, is not unused"
  (check-equal? '()
    (findings "lint-other-maker"
      (list (cons "chk/a.sls"
                  "(library (chk a) (export m) (import (rename (chezscheme) (datum->syntax d->s)))
  (define-syntax m (lambda (x) (syntax-case x () [(k) (d->s #'here 'helper)])))
  (define (helper) 'from-a))
")
            (cons "chk/maker.sls" "(library (chk maker) (export make-id) (import (chezscheme))\n  (define (make-id ctx name) (datum->syntax ctx name)))\n")
            (cons "chk/b.sls"
                  "(library (chk b) (export n) (import (chezscheme) (for (chk maker) expand))
  (define-syntax n (lambda (x) (syntax-case x () [(k) (make-id #'here 'helper)])))
  (define (helper) 'from-b))
")
            (cons "main.sps" "(import (chezscheme) (chk a) (chk b))\n(display (list ((m)) (n)))\n")))))

(test "a library whose exported macro only expands to a call of an imported procedure is still judged for unused definitions"
  (check-equal?
    '("chk/a.sls:3:12: warning: unused is defined but never used [unused-definition]")
    (findings "lint-template-call"
      (list (cons "chk/util.sls" "(library (chk util) (export twice) (import (chezscheme))\n  (define (twice x) (* 2 x)))\n")
            (cons "chk/a.sls"
                  "(library (chk a) (export m) (import (chezscheme) (chk util))
  (define-syntax m (syntax-rules () [(_ e) (twice e)]))
  (define (unused) 1))
")
            (cons "main.sps" "(import (chezscheme) (chk a))\n(display (m 1))\n")))))

(test "scripts are not judged for unused definitions, and a script variable only assigned is not set-but-unread"
  (check-equal? '()
    (findings "lint-script"
      (list (cons "s.ss" "(define never 1)\n(define assigned 1)\n(set! assigned 2)\n")))))

(test "a procedure that a macro wraps, and that may accept other arguments than those written, is not judged by its argument count"
  (check-equal?
    '("a.sls:9:43: warning: possible incorrect argument count in call (proved 1) [argument-count]")
    (findings "lint-wrapped"
      (list (cons "a.sls"
                  "(library (a)
  (export f)
  (import (chezscheme))
  (define (partly p) (case-lambda [(a) (lambda (b) (p a b))] [(a b) (p a b)]))
  (define-syntax define-partial
    (syntax-rules () [(_ (name . formals) e ...) (define name (partly (lambda formals e ...)))]))
  (define-partial (add a b) (+ a b))
  (define (proved a b) (+ a b))
  (define (f) (list ((add 1) 2) (add 1 2) (proved 1))))
")))))

(test "argument-count from the facts: calls in code Chez discards, never those a macro built, a script's or an assigned callee's, or one bound to another value, and none Chez reported"
  (check-equal?
    '("a.sls:5:18: warning: incorrect argument count in call (two 1): two accepts 2 [argument-count]"
      "a.sls:6:21: warning: incorrect argument count in call (k 1 2): k accepts 1 [argument-count]"
      "a.sls:14:41: warning: possible incorrect argument count in call (helper 1 1) [argument-count]"
      "a.sls:14:54: warning: possible incorrect argument count in call (helper 3 3) [argument-count]"
      "a.sls:14:83: warning: possible incorrect argument count in call (other 1 2) [argument-count]")
    (filter (lambda (line) (let loop ([i 0]) (and (<= (+ i 16) (string-length line)) (or (string=? (substring line i (+ i 16)) "[argument-count]") (loop (+ i 1))))))
      (findings "lint-arity"
        (list (cons "a.sls"
                    "(library (a)
  (export f)
  (import (chezscheme))
  (define (two x y) (list x y))
  (define (dead) (two 1))
  (define (h) (list (k 1 2) (helper 1)))
  (define (k x) x)
  (define (helper x) x)
  (define-syntax m (syntax-rules () [(_ v) (helper v v)]))
  (define-syntax m2 (syntax-rules () [(_ v) (list (helper v v))]))
  (define-syntax m3 (syntax-rules () [(_ f v) (f v v)]))
  (define assigned (lambda (x) x))
  (define other (let ([p (lambda (x) x)]) p))
  (define (f) (set! assigned car) (list (m 1) (m2 2) (m3 helper 3) (assigned 1 2) (other 1 2))))
")
              (cons "s.ss" "(define (p x) x)\n(p 1 2)\n"))))))

(test "an import is unused only when nothing names it and the text analyses the same without it"
  (check-equal?
    '("a.sls:3:24: warning: (only (rnrs) car) is not needed: the file analyses the same without it [unused-import]")
    (findings "lint-imports"
      (list (cons "a.sls" "(library (a)\n  (export f)\n  (import (chezscheme) (only (rnrs) car) (h))\n  (include \"body.ss\")\n  (define (f) (g)))\n")
            (cons "body.ss" "(define (g) (helper 1))\n")
            (cons "h.sls" "(library (h) (export helper) (import (chezscheme)) (define (helper x) x))\n")
            (cons "s.ss" "(define z 1)\n(import (only (rnrs) car))\n(display z)\n")))))

(test "an import is not judged in a library whose exports are written in text the analysis cannot see, nor a definition made for its effect"
  (check-equal? '()
    (findings "lint-unseen"
      (list (cons "a.sls" "(library (a)\n  (export check)\n  (import (chezscheme) (b))\n  (define-syntax include-body (lambda (x) (syntax-case x () [(k) (datum->syntax #'k (read (open-input-file \"body.ss\")))])))\n  (include-body)\n  (define checked (begin (unless (= 1 1) (error 'a \"layout\")) #t)))\n")
            (cons "body.ss" "(define-syntax check (syntax-rules () [(_ e) (bv e)]))\n")
            (cons "b.sls" "(library (b) (export bv) (import (chezscheme)) (define (bv x) x))\n")))))

(test "unused parameters and values bindings are reported only when switched on"
  (let ([entries (list (cons "a.sls" "(library (a)\n  (export f)\n  (import (chezscheme))\n  (define (f x y) (let-values ([(p q) (values 1 2)]) (list x p))))\n"))])
    (check-equal? '() (findings "lint-parameters-off" entries))
    (check-equal?
      '("a.sls:4:16: hint: the parameter y is never used [unused-parameter]"
        "a.sls:4:36: hint: q is bound but never used [unused-values-binding]")
      (findings "lint-parameters-on"
        (cons (cons ".cz" "(root)\n(lint (enable unused-parameter unused-values-binding))\n") entries)))))

(test "error, assertion-violation, warning and syntax-violation are reported with a format directive in a message the user wrote"
  (check-equal?
    '("a.sls:5:15: warning: error does not format its message, so ~a is shown as written; use errorf or pass the value as an irritant [error-format-directive]"
      "a.sls:6:29: warning: assertion-violation does not format its message, so ~s is shown as written; use assertion-violationf or pass the value as an irritant [error-format-directive]"
      "a.sls:7:17: warning: warning does not format its message, so ~10,2f is shown as written; use warningf or pass the value as an irritant [error-format-directive]"
      "a.sls:10:26: warning: syntax-violation does not format its message, so ~s is shown as written; build the message with format [error-format-directive]")
    (findings "lint-error-format"
      (list (cons "a.sls"
                  "(library (a)
  (export f)
  (import (chezscheme))
  (define (f x msg)
    (error 'f \"bad ~a\" x)
    (assertion-violation 'f \"bad ~s\")
    (warning 'f \"took ~10,2f s\" x)
    (error 'f \"cannot open ~/x\" x)
    (error 'format \"~F needs a number\" x)
    (syntax-violation 'f \"bad ~s\" x)
    (errorf 'f \"bad ~a\" x)
    (error 'f msg x)
    (let ([error list]) (error 'f \"bad ~a\" x))
    (m x))
  (define-syntax m (syntax-rules () [(_ v) (error 'f \"bad ~a\" v)])))
")))))

(test "a mutation of a literal the user wrote is reported, and one of a fresh object or a macro's constant is not"
  (check-equal?
    '("a.sls:5:18: warning: string-set! changes a literal string, a constant that every run of this code shares; build a fresh one instead [literal-mutation]"
      "a.sls:6:15: warning: set-car! changes a literal pair, a constant that every run of this code shares; build a fresh one instead [literal-mutation]"
      "a.sls:7:18: warning: vector-set! changes a literal vector, a constant that every run of this code shares; build a fresh one instead [literal-mutation]"
      "a.sls:8:25: warning: bytevector-u8-set! changes a literal bytevector, a constant that every run of this code shares; build a fresh one instead [literal-mutation]")
    (findings "lint-literal-mutation"
      (list (cons "a.sls"
                  "(library (a)
  (export f)
  (import (chezscheme))
  (define (f)
    (string-set! \"abc\" 0 #\\x)
    (set-car! '(0) 5)
    (vector-set! '#(1 2) 0 3)
    (bytevector-u8-set! #vu8(1) 0 2)
    (string-set! (string-copy \"abc\") 0 #\\x)
    (set-car! (list 0) 5)
    (string-set! (lit) 0 #\\x))
  (define-syntax lit (syntax-rules () [(_) \"abc\"])))
")))))

(test "an identity comparison with a literal string, flonum, bignum or list is reported, and one with a fixnum, character or symbol is not"
  (check-equal?
    '("a.sls:5:12: warning: eq? compares a literal string by identity, which is unspecified; compare with equal? or eqv? [eq-on-literal]"
      "a.sls:6:12: warning: eq? compares a literal flonum by identity, which is unspecified; compare with equal? or eqv? [eq-on-literal]"
      "a.sls:7:11: warning: memq compares a literal bignum by identity, which is unspecified; compare with equal? or eqv? [eq-on-literal]"
      "a.sls:8:11: warning: assq compares a literal pair by identity, which is unspecified; compare with equal? or eqv? [eq-on-literal]"
      "a.sls:9:25: warning: eq-hashtable-ref compares a literal string by identity, which is unspecified; compare with equal? or eqv? [eq-on-literal]")
    (findings "lint-eq-literal"
      (list (cons "a.sls"
                  "(library (a)
  (export f)
  (import (chezscheme))
  (define (f x t)
    (eq? x \"quit\")
    (eq? x 1.5)
    (memq 100000000000000000000 x)
    (assq '(a) x)
    (eq-hashtable-ref t \"k\" #f)
    (eq? x 1) (eq? x #\\a) (eq? x 'a) (memq x '(\"a\")) (eq? x (lit)) (eq? x \"\") (eq? x '#())
    (equal? x \"quit\"))
  (define-syntax lit (syntax-rules () [(_) \"abc\"])))
")))))

(test "a key of an earlier case clause is reported by the comparison of the case imported, and never in a template, a rebound case or data"
  (check-equal?
    '("a.sls:5:25: warning: a is a key of an earlier clause of this case, so this clause is never chosen for it [duplicate-case-datum]"
      "a.sls:5:43: warning: \"s\" is a key of an earlier clause of this case, so this clause is never chosen for it [duplicate-case-datum]"
      "a.sls:5:59: warning: c is a key of an earlier clause of this case, so this clause is never chosen for it [duplicate-case-datum]"
      "a.sls:6:31: warning: #\\x61 is a key of an earlier clause of this case, so this clause is never chosen for it [duplicate-case-datum]"
      "r.sls:5:43: warning: 1 is a key of an earlier clause of this case, so this clause is never chosen for it [duplicate-case-datum]")
    (findings "lint-case"
      (list (cons "a.sls"
                  "(library (a)
  (export f)
  (import (chezscheme))
  (define (f x)
    (case x [(a b) 1] [(a) 2] [(\"s\") 3] [(\"s\") 4] [c 5] [(c) 6] [else 7])
    (case x [(1 #\\a) 1] [(1.0 #\\x61) 2])
    (m x)
    '(case x [(a) 1] [(a) 2]))
  (define-syntax m (syntax-rules () [(_ v (k ...) (j ...)) (case v [(k ...) 1] [(j ...) 2])] [(_ v) 0])))
")
            (cons "r.sls"
                  "(library (r)
  (export g)
  (import (rnrs))
  (define (g x)
    (case x [(\"s\") 1] [(\"s\") 2] [(1) 3] [(1) 4])))
")
            (cons "rebound.sls"
                  "(library (rebound)
  (export h k)
  (import (chezscheme))
  (define (h x) (let-syntax ([case (syntax-rules () [(_ e c ...) e])]) (case x [(a) 1] [(a) 2])))
  (define (k case) (case 1 '(a) '(a))))
")))))

(test "a script that defines a name twice or defines a Chez Scheme name is reported, and an assignment or a macro's definition is not"
  (check-equal?
    '("s.ss:2:10: warning: g is defined again, replacing its definition at line 1 [top-level-redefinition]"
      "s.ss:3:9: warning: this definition replaces Chez Scheme's car for all code that runs after it [top-level-redefinition]")
    (findings "lint-redefinition"
      (list (cons "s.ss"
                  "(define (g x) x)\n(define (g x) (+ x 1))\n(define car 5)\n(define y 1)\n(set! y 2)\n(define-syntax def (syntax-rules () [(_ n) (define n 1)]))\n(def z)\n(def z)\n(define list-of (lambda (x) (list x)))\n")
            (cons "p.sps" "(import (chezscheme))\n(define (g x) x)\n(display (g 1))\n")))))

(test "a macro whose name no other token mentions is reported, and one exported, used in an include, quoted, or in a script is not"
  (check-equal?
    '("a.sls:4:18: warning: never-used is defined but never used [unused-macro]")
    (findings "lint-unused-macro"
      (list (cons "a.sls"
                  "(library (a)
  (export f exported)
  (import (chezscheme))
  (define-syntax never-used (syntax-rules () [(_ x) x]))
  (define-syntax used (lambda (x) (syntax-case x () [(_ e) #'e])))
  (define-syntax exported (syntax-rules () [(_ x) x]))
  (define-syntax in-body (syntax-rules () [(_ x) x]))
  (define-syntax named-in-data (syntax-rules () [(_ x) x]))
  (define-syntax _ignored (syntax-rules () [(_ x) x]))
  (define (f) (list (used 1) 'named-in-data (g)))
  (include \"body.ss\"))
")
            (cons "body.ss" "(define (g) (in-body 2))\n")
            (cons "s.ss" "(define-syntax for-loaders (syntax-rules () [(_ x) x]))\n")))))

(test "the rules that are off by default report nothing until they are switched on"
  (let ([entries (list (cons "a.sls"
                             "(library (a)
  (export f)
  (import (chezscheme))
  (define-record point (x y))
  (define (f x list)
    (when (null? x) (mutex-acquire (make-mutex)))
    (make-parameter 1)
    (make-thread-parameter 1)
    (with-mutex (make-mutex) 1)
    (if x (begin 1 2) 3)
    (if (null? x) #t #f)
    (if (pair? x) #f #t)
    (if x 1)
    (if x 1 2)
    (let ([string 2]) string)
    (guard (e [else 1]) 2)
    (guard (e [#t 1]) 2)
    (guard (e [(error? e) 1]) 2)
    (foreign-procedure \"getpid\" () int)
    (foreign-procedure __collect_safe \"getpid\" () int)))
")
                       (cons "b.sls"
                             "(library (b)
  (export g with-if)
  (import (chezscheme))
  (define-syntax with-if (syntax-rules () [(_ c) (if c #t #f)]))
  (define (g if) (if 1 2)))
"))])
    (check-equal? '() (findings "lint-off-default" entries))
    (check-equal?
      '("a.sls:4:4: hint: define-record is Chez's older form; define-record-type is the R6RS one [old-define-record]"
        "a.sls:5:16: warning: list shadows the standard procedure list, so a call of list in its scope calls this binding instead [shadowed-standard-name]"
        "a.sls:6:21: warning: a mutex taken with mutex-acquire stays held when the code before mutex-release raises; use with-mutex [mutex-pairing]"
        "a.sls:7:5: warning: a parameter made with make-parameter is shared by every thread; use make-thread-parameter [thread-hazards]"
        "a.sls:10:5: hint: a begin in an arm of an if is clearer as cond [if-begin]"
        "a.sls:11:5: hint: (if c #t #f) is c, when c is a boolean [if-boolean]"
        "a.sls:12:5: hint: (if c #f #t) is (not c) [if-boolean]"
        "a.sls:13:5: hint: an if without an else branch is clearer as when [if-to-when]"
        "a.sls:15:12: warning: string shadows the standard procedure string, so a call of string in its scope calls this binding instead [shadowed-standard-name]"
        "a.sls:16:15: warning: this clause catches every condition, so a bug becomes a default; name the conditions it can handle [catch-all-guard]"
        "a.sls:17:15: warning: this clause catches every condition, so a bug becomes a default; name the conditions it can handle [catch-all-guard]"
        "a.sls:19:5: warning: a foreign call without __collect_safe holds up every other thread's garbage collection until it returns; declare it __collect_safe if it may block [thread-hazards]")
      (findings "lint-off-default-on"
        (cons (cons ".cz"
                    "(root)\n(lint (enable shadowed-standard-name catch-all-guard if-to-when if-boolean if-begin old-define-record mutex-pairing thread-hazards))\n")
              entries)))))

(test-exit)
