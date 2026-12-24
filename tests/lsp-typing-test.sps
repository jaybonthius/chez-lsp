(import (chezscheme) (check) (hazards) (languages) (lsp-client) (analysis path))

(define (read-file path) (call-with-input-file path get-string-all))

(define (without-cursor marked)
  (let loop ([i 0] [line 0] [column 0])
    (cond
      [(char=? (string-ref marked i) #\^)
       (values (string-append (substring marked 0 i) (substring marked (+ i 1) (string-length marked)))
         (list (cons 'line line) (cons 'character column)))]
      [(char=? (string-ref marked i) #\newline) (loop (+ i 1) (+ line 1) 0)]
      [else (loop (+ i 1) line (+ column 1))])))

(define (ask c uri method position)
  (response-result (request c method (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position position)))))

(define (signatures c uri position)
  (let ([help (ask c uri "textDocument/signatureHelp" position)])
    (if (pair? help) (map (lambda (s) (field s 'label)) (vector->list (field help 'signatures))) '())))

(define (items c uri position label)
  (map (lambda (i) (list (field i 'kind) (or (field i 'detail) 'none)))
    (filter (lambda (i) (string=? (field i 'label) label))
      (vector->list (field (ask c uri "textDocument/completion" position) 'items)))))

(define version 1)
(define (change! c uri text)
  (set! version (+ version 1))
  (change-document! c uri version (full-change text)))

(define-syntax with-server
  (syntax-rules ()
    [(_ (c p name entries folders) body ...) (with-server (c p name entries folders '("--test")) body ...)]
    [(_ (c p name entries folders arguments) body ...)
     (let* ([p (make-project name entries)] [c (start-server arguments)])
       (dynamic-wind
         (lambda () (initialize! c '((general (positionEncodings . #("utf-32")))) (folders p)))
         (lambda () body ...)
         (lambda () (stop-server! c) (remove-project! p))))]))

(define (indexed p) (list (path->uri (project-root p))))
(define (unindexed p) '())

(define (open! c p name)
  (let ([uri (path->uri (project-file p name))])
    (open-document! c uri 1 (read-file (project-file p name)))
    uri))

(define (check-signatures c uri settle! cases)
  (for-each
    (lambda (case)
      (let-values ([(text position) (without-cursor (car case))])
        (change! c uri text)
        (settle! c)
        (check-equal? case (cons (car case) (signatures c uri position)))))
    cases))

(define (at-once c) (void))

(define plain-project
  (list (cons ".cz" "(root)\n")
        (cons "lib/l.sls"
              "(library (lib l)
  (export area (rename (hidden shown)) list-twice when-ready limit)
  (import (chezscheme))
  (define (area w h) (* w h))
  (define (hidden a . more) (cons a more))
  (define list-twice (case-lambda [(a) (list a a)] [(a b) (list a b a b)]))
  (define-syntax when-ready (syntax-rules () [(_ (x e) b) (let ([x e]) b)]))
  (define (private q) q)
  (define limit 3))
")
        (cons "lib/other.sls" "(library (lib other) (export volume) (import (chezscheme)) (define (volume w h d) (* w h d)))\n")
        (cons "main.sls" "(library (main)
  (export go)
  (import (chezscheme) (prefix (lib l) l:) (only (lib other) volume))
  (define (go x) x))
")))

(define (main . forms)
  (format "(library (main)\n  (export go)\n  (import (chezscheme) (prefix (lib l) l:) (only (lib other) volume))\n  (define (go x) x)\n~{~a~}" forms))

(define imported-calls
  '(("(l:area ^)" "(l:area w h)")
    ("(l:shown 1 ^)" "(l:shown a . more)")
    ("(l:list-twice ^)" "(l:list-twice a)" "(l:list-twice a b)")
    ("(volume ^)" "(volume w h d)")
    ("(car ^)" "(car pair)")
    ("(l:limit ^)")
    ("(l:hidden ^)")
    ("(l:private ^)")
    ("'(volume ^)")))

(define (in-file wrap cases) (map (lambda (case) (cons (wrap (car case)) (cdr case))) cases))

(test "a call typed since the last analysis has the parameters of the import it names, before any index is made"
  (with-server (c p "typing-plain" plain-project unindexed '())
    (let ([uri (open! c p "main.sls")])
      ;; Without --test an analysis starts a quarter of a second after a
      ;; change, too late for these answers; hover waits for the first one.
      (check (pair? (ask c uri "textDocument/hover" '((line . 3) (character . 11)))))
      (check-signatures c uri at-once
        (in-file (lambda (call) (main "  (define (new y) " call "))\n")) imported-calls)))))

(test "it has them in a file with an unbound name, and in one whose last form is not closed"
  (with-server (c p "typing-broken" plain-project unindexed)
    (let ([uri (open! c p "main.sls")])
      (sync c)
      (check-signatures c uri sync
        (in-file (lambda (call) (main "  (define (new y) (nowhere y) " call "))\n")) imported-calls))
      (check-signatures c uri sync
        (list (list (main "  (define (new y)\n    (let ([z 1])\n      (l:area ^") "(l:area w h)")
              (list (main "  (define (new y)\n    (let ([z 1])\n      (volume z ^") "(volume w h d)"))))))

(test "a file opened with its last form not closed has them as soon as its repaired copy is analysed"
  (with-server (c p "typing-opened-unclosed" plain-project unindexed)
    (let-values ([(text position) (without-cursor (main "  (define (new y)\n    (l:area ^"))]
                 [(uri) (path->uri (project-file p "main.sls"))])
      (open-document! c uri 1 text)
      (check-equal? '("(l:area w h)") (signatures c uri position)))))

(define shadowed
  '("(define (new volume) (volume ^))"
    "(define (new . volume) (volume ^))"
    "(define new (lambda (a volume) (volume ^)))"
    "(define new (lambda volume (volume ^)))"
    "(define new (case-lambda [(a) a] [(a volume) (volume ^)]))"
    "(define new (case-lambda [(a) a] [volume (volume ^)]))"
    "(define-syntax new (lambda (x) (syntax-case x () [volume (volume ^)])))"
    "(define (new) (let ([volume 1]) (volume ^)))"
    "(define (new) (let* ([volume car] [b (volume ^)]) b))"
    "(define (new) (let volume ([i 0]) (volume ^)))"
    "(define (new) (let loop ([a 1] [volume 0]) (display a) (volume ^)))"
    "(define (new) (let-values ([(a volume) (values 1 2)]) (volume ^)))"
    "(define (new) (do ([volume 0 1]) (#t) (volume ^)))"
    "(define (new) (define volume 1) (volume ^))"
    "(define (new) (define-values (a volume) (values 1 2)) (volume ^))"
    "(define (new) (begin (define volume car)) (volume ^))"
    "(define (new) (module (volume) (define volume car)) (volume ^))"
    "(define-syntax new (lambda (x) (syntax-case x () [(_ volume) (volume ^)])))"
    "(define (new) (l:when-ready (volume car) (volume ^)))"
    "(define (new) (let ([volume ^]) 1))"
    "(define (new) (let ([(volume ^)]) 1))"
    "(define (volume ^) 1)"))

(define not-shadowed
  '("(define (new a) (let ([b (volume 1 2 3)]) (volume ^)))"
    "(define (new a) (cond [(volume 1 2 3) a] [(volume ^) 2]))"
    "(define (new a) (when (volume 1 2 3) (volume ^)))"
    "(define (new a) (let ([volume 1]) volume) (volume ^))"
    "(define (new a) (apply volume a) (volume ^))"
    "(define (new a) (syntax-case (volume ^) () [_ a]))"
    "(define (old volume) volume) (define (new a) (volume ^))"
    "(define (new a) (case-lambda [(b) (volume b)] [(b c) (volume ^)]))"))

(test "a name the text binds around the call is not taken for an import, and the same name used elsewhere is"
  (with-server (c p "typing-shadowed" plain-project unindexed)
    (let ([uri (open! c p "main.sls")])
      (sync c)
      (for-each
        (lambda (broken)
          (check-signatures c uri (if (string=? broken "") at-once sync)
            (append
              (map (lambda (form) (list (main broken form ")\n"))) shadowed)
              (map (lambda (form) (list (main broken form ")\n") "(volume w h d)")) not-shadowed))))
        '("" "  (define broken nowhere)\n")))))

(test "completion offers a name the text binds around the cursor without the parameters of the import it hides"
  (with-server (c p "typing-shadowed-completion" plain-project unindexed)
    (let ([uri (open! c p "main.sls")])
      (define (check-item marked name expected)
        (let-values ([(text position) (without-cursor marked)])
          (change! c uri text)
          (sync c)
          (check-equal? (list marked expected) (list marked (items c uri position name)))))
      (sync c)
      (for-each
        (lambda (form) (check-item (main "  (define bad (if))\n" form) "volume" '((6 none))))
        '("  (define (h volume) (vol^)))\n"
          "  (define (volume mine) 1)\n  (vol^))\n"
          "  (define (h volume) (^"))
      (check-item (main "  (define bad (if))\n  (define (h car) (ca^)))\n") "car" '((6 none)))
      (check-item (main "  (define bad (if))\n  (define (old volume) volume)\n  (define (h a) (vol^)))\n") "volume"
        '((3 "(volume w h d)"))))))

(test "a script's own definition is not given the parameters of the import it replaces, whatever file it is in"
  (with-server (c p "typing-script"
                 (append plain-project
                   (list (cons "own.ss" "(display 1)\n(import (only (lib other) volume))\n(define volume (vector-ref (vector car) 0))\n(volume 1)\n")
                         (cons "part.ss" "(define volume (vector-ref (vector car) 0))\n")
                         (cons "including.ss" "(display 1)\n(import (only (lib other) volume))\n(include \"part.ss\")\n(volume 1)\n")
                         (cons "using.ss" "(display 1)\n(import (only (lib other) volume))\n(display 2)\n(volume 1)\n")))
                 unindexed)
    (for-each
      (lambda (file expected)
        (let ([uri (open! c p file)])
          (sync c)
          (check-equal? (cons file expected) (cons file (signatures c uri '((line . 3) (character . 8)))))))
      '("own.ss" "including.ss" "using.ss") '(() () ("(volume w h d)")))))

(test "quoted data written with quote, and the data of a case clause, have no parameters"
  (with-server (c p "typing-quoted" plain-project unindexed)
    (let ([uri (open! c p "main.sls")])
      (sync c)
      (check-signatures c uri at-once
        (list (list (main "  (quote (volume ^)))\n"))
              (list (main "  (quote (a (volume ^))))\n"))
              (list (main "  (case 1 [(volume ^) 1]))\n"))
              (list (main "  (case (volume ^) [(1) 1]))\n") "(volume w h d)")
              (list (main "  (case 1 [(1) (volume ^)]))\n") "(volume w h d)"))))))

(test "a call of the file's own definition has its parameters as the text writes them, and an unknown shape none"
  (with-server (c p "typing-own" plain-project unindexed)
    (let ([uri (open! c p "main.sls")])
      (sync c)
      (check-signatures c uri sync
        (list
          (list (main "  (define (fresh a . b) nowhere)\n  (fresh ^))\n") "(fresh a . b)")
          (list (main "  (define (new a) (define (inner b c) nowhere) (inner ^)))\n") "(inner b c)")
          (list (main "  (define (volume mine) nowhere)\n  (volume ^))\n") "(volume mine)")
          (list (main "  (module (inside) (define (inside a) a) (define (private b) b))\n  (nowhere (inside ^)))\n") "(inside a)")
          (list (main "  (module (inside) (define (inside a) a) (define (private b) b))\n  (nowhere (private ^)))\n"))
          (list (main "  (l:define-something (volume a) nowhere)\n  (volume ^))\n"))))
      (let ([made "  (define-syntax make-two (syntax-rules () [(_ n) (define (n a b) a)]))\n  (make-two two)\n"])
        (check-signatures c uri sync (list (list (main made "  (go ^))\n") "(go x)")))
        (check-signatures c uri at-once
          (list (list (main made "  (go 1)\n  (two ^))\n") "(two a b)") (list (main "  (go 1)\n  (two ^))\n"))))))))

(test "completion offers what the imports bring, with kinds and parameters, and nothing private, unimported or no longer imported"
  (with-server (c p "typing-completion" plain-project unindexed)
    (let ([uri (open! c p "main.sls")])
      (define (check-items marked expected)
        (let-values ([(text position) (without-cursor marked)])
          (change! c uri text)
          (sync c)
          (for-each
            (lambda (e) (check-equal? (list marked e) (list marked (cons (car e) (items c uri position (car e))))))
            expected)))
      (sync c)
      (for-each
        (lambda (marked)
          (check-items marked
            '(("l:area" (3 "(l:area w h)")) ("l:shown" (3 "(l:shown a . more)")) ("l:limit" (6 none))
              ("l:when-ready" (14 none)) ("l:private") ("l:hidden") ("area"))))
        (list (main "  (define (new y) (l:^)))\n")
              (main "  (define (new y) (nowhere) (l:^)))\n")
              (main "  (define (new y) (let ([z 1]) (l:^")))
      (check-items (main "  (define (new y) (nowhere) (vol^)))\n") '(("volume" (3 "(volume w h d)"))))
      (let ([without "(library (main) (export go) (import (chezscheme) (prefix (lib l) l:)) (define (go x) (~a^)))) )"])
        (check-items (format without "vol") '(("volume")))
        (check-items (format without "l:ar") '(("l:area" (3 "(l:area w h)"))))
        (check-signatures c uri sync (list (list (format without "volume "))))))))

(define (completing marked)
  (let loop ([i 0])
    (if (char=? (string-ref marked (+ i 1)) #\^)
        (string-append (substring marked 0 i) "^ " (substring marked (+ i 2) (string-length marked)))
        (loop (+ i 1)))))

(define language-user "#!prefixed\n(import (shapes))\n(define (draw p) p)\n")

(test "in a language, the names its libraries export and its own imports are known by hint and completion"
  (for-each
    (lambda (folders)
      (with-server (c p "typing-language" (cons (cons "src/user.sls" language-user) prefixed-project) folders)
        (let ([uri (open! c p "src/user.sls")])
          (sync c)
          (for-each
            (lambda (settle! tail)
              (check-signatures c uri settle! (list (list (string-append language-user tail) "(shapes:area p)")))
              (let-values ([(text position) (without-cursor (string-append language-user (completing tail)))])
                (check-equal? '((3 "(shapes:area p)")) (items c uri position "shapes:area"))
                (check-equal? '() (items c uri position "area"))
                (check-equal? '() (items c uri position "board:draw"))))
            (list at-once sync sync)
            '("(shapes:area ^)\n" "(define (g) (nowhere))\n(shapes:area ^)\n" "(define (g)\n  (let ([a 1])\n    (shapes:area ^")))))
    (list unindexed indexed)))

(define plain-start "(library (main)\n  (export)\n  (import (chezscheme))\n")

(define own-definitions
  "  (define-record-type point (fields x))
  (define (measure a) (define inside a) inside)
")

(define macro-definitions
  "  (define-syntax make-two (syntax-rules () [(_ n) (begin (define hidden 1) (define (n a b) hidden))]))
  (make-two two)
")

(define (check-own-name c uri marked name expected)
  (let-values ([(text position) (without-cursor marked)])
    (change! c uri text)
    (sync c)
    (check-equal? (list marked name expected) (list marked name (pair? (items c uri position name))))))

(test "a file's own definitions are offered while a half-typed name keeps the file from compiling"
  (with-server (c p "typing-own-names"
                 (cons* (cons "src/user.sls" language-user) (cons "src/main.sls" (string-append plain-start ")\n"))
                        (cons "src/program.sps" "(import (chezscheme))\n") (cons "src/script.ss" "(display 1)\n")
                   prefixed-project)
                 unindexed)
    (for-each
      (lambda (file before after)
        (let ([uri (open! c p file)])
          (define (check-offered marked name expected)
            (check-own-name c uri (string-append before marked after) name expected))
          (sync c)
          (for-each
            (lambda (typed name) (check-offered (string-append own-definitions typed) name #t))
            '("  meas^" "  (make-p^)" "  (define (new) (poi^))" "  (nowhere) (meas^)" "  (define (new) (meas^")
            '("measure" "make-point" "point-x" "measure" "measure"))
          (check-offered (string-append own-definitions "  (nowhere) (^)") "inside" #f)
          (check-offered "  meas^" "measure" #f)))
      '("src/main.sls" "src/user.sls" "src/program.sps" "src/script.ss")
      (list plain-start language-user "(import (chezscheme))\n" "(display 1)\n")
      '(")\n" "\n" "\n" "\n"))
    (let ([uri (open! c p "src/main.sls")])
      (define (check-offered marked name expected)
        (check-own-name c uri (string-append plain-start macro-definitions marked ")\n") name expected))
      (check-offered "  (tw^)" "two" #t)
      (check-offered "  (hid^)" "hidden" #f))))

(test "a procedure a language's macro wraps has the parameters its library's text gives it"
  (with-server (c p "typing-wrapped" wrapping-project unindexed)
    (let ([uri (open! c p "src/user.sls")])
      (sync c)
      (check-signatures c uri at-once
        '(("#!wrapping\n(import (text))\n(insert! ^)\n" "(insert! buffer position . contents)")
          ("#!wrapping\n(import (text))\n(save ^)\n" "(save path)")
          ("#!wrapping\n(import (text))\n(pick ^)\n" "(pick a)" "(pick a b)")
          ("#!wrapping\n(import (text))\n(index ^)\n")
          ("#!wrapping\n(import (text))\n(define (use insert!) (insert! ^))\n"))))))

(test "a name known only this way is not navigated to, hovered or renamed"
  (with-server (c p "typing-exact" plain-project indexed)
    (let ([uri (open! c p "main.sls")])
      (sync c)
      (let-values ([(text position) (without-cursor (main "  (define (new y) (nowhere) (volu^me 1)))\n"))])
        (change! c uri text)
        (sync c)
        (check-equal? 'null (ask c uri "textDocument/hover" position))
        (check-equal? #t (and (member (ask c uri "textDocument/definition" position) '(null #())) #t))
        (check-equal? 'null (ask c uri "textDocument/prepareRename" position))))))

(test-exit)
