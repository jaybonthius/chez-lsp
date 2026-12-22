(import (chezscheme) (check) (hazards) (lsp-client) (analysis path))

(define (read-file path) (call-with-input-file path get-string-all))

(define navigation-project
  (list (cons ".cz" "(root)\n")
        (cons "lib/base.sls"
              "(library (lib base)
  (export unless*)
  (import (chezscheme))
  ;; Evaluates the body when the test is false.
  (define-syntax unless*
    (syntax-rules ()
      [(_ c e ...) (if c (void) (begin e ...))])))
")
        (cons "lib/shapes.sls"
              "(library (lib shapes)
  (export make-point point? point-x point-y area my-when def-getter double unless*)
  (import (chezscheme) (lib base))

  (define-record-type point (fields x y))

  ;; The area of the rectangle from the origin to p.
  (define (area p) (* (point-x p) (point-y p)))

  (define-syntax my-when
    (syntax-rules ()
      [(_ c e ...) (if c (begin e ...) (void))]))

  (define-syntax def-getter
    (lambda (x)
      (syntax-case x ()
        [(k name) (with-syntax ([get (datum->syntax #'k (string->symbol (format \"get-~a\" (syntax->datum #'name))))])
                    #'(define-syntax get (identifier-syntax 'name)))])))

  (define (double n) (* 2 n)))
")
        (cons "main.sps"
              "(import (chezscheme) (lib shapes))

(define (f n)
  (let ([p (make-point n 2)])
    (my-when (> n 0) (area p))))

(define-syntax twice
  (syntax-rules ()
    [(_ e) (begin e e)]))

(def-getter color)

(define counter 0)
(define-syntax count!
  (make-variable-transformer
    (lambda (x)
      (syntax-case x (set!)
        [(set! _ v) #'(set! counter v)]
        [_ #'counter]))))

(define (g)
  (define-syntax inner (syntax-rules () [(_) 1]))
  (let-syntax ([local (syntax-rules () [(_ v) (list v)])])
    (list (inner) (local 2))))

(define-values (v1 v2) (values 1 2))

(twice (display (f 3)))
(display (point-x (make-point 1 2)))
(set! count! 5)
(display (list get-color count! (g) v1 v2 (double 4)))
(unless* #f (display 1))
")))

(define (position text needle k)
  (let ([at (let loop ([i 0])
              (cond
                [(> (+ i (string-length needle)) (string-length text)) (errorf 'position "~s is not in the text" needle)]
                [(string=? (substring text i (+ i (string-length needle))) needle) i]
                [else (loop (+ i 1))]))])
    (let loop ([i 0] [line 0] [column 0])
      (if (= i (+ at k))
          (list (cons 'line line) (cons 'character column))
          (if (char=? (string-ref text i) #\newline)
              (loop (+ i 1) (+ line 1) 0)
              (loop (+ i 1) line (+ column 1)))))))

(define (offset-of text needle)
  (let loop ([i 0])
    (if (string=? (substring text i (+ i (string-length needle))) needle) i (loop (+ i 1)))))

(define-syntax with-workspace
  (syntax-rules ()
    [(_ (c p uri text) name entries body ...)
     (let* ([p (make-project name entries)]
            [c (start-server)])
       (dynamic-wind
         (lambda () (initialize! c '((general (positionEncodings . #("utf-32"))))))
         (lambda ()
           (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
             (open-document! c uri 1 text)
             (sync c)
             body ...))
         (lambda () (stop-server! c) (remove-project! p))))]))

(define (at-position c uri method position)
  (request c method (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position position))))

(define (ask c uri text method needle k)
  (response-result (at-position c uri method (position text needle k))))

(define (location-text location)
  (let* ([uri (field location 'uri)] [path (uri->path uri)] [text (read-file path)]
         [start (field location 'range 'start)] [end (field location 'range 'end)])
    (define (offset line character)
      (let loop ([i 0] [l 0])
        (if (= l line) (+ i character) (loop (+ i 1) (if (char=? (string-ref text i) #\newline) (+ l 1) l)))))
    (list (path-last path) (substring text (offset (field start 'line) (field start 'character))
                             (offset (field end 'line) (field end 'character))))))

(define (definitions c uri text needle k)
  (let ([r (ask c uri text "textDocument/definition" needle k)])
    (if (vector? r) (map location-text (vector->list r)) r)))

(define (hover-text c uri text needle k)
  (let ([r (ask c uri text "textDocument/hover" needle k)])
    (and (pair? r) (field r 'contents 'value))))

(define (contains? needle haystack)
  (and (string? haystack)
       (let ([n (string-length needle)])
         (let loop ([i 0])
           (and (<= (+ i n) (string-length haystack))
                (or (string=? needle (substring haystack i (+ i n))) (loop (+ i 1))))))))

(test "definition goes to variables, procedures and macros, local and imported, and to what macros made"
  (with-workspace (c p uri text) "navigation-definition" navigation-project
    (check-equal? '(("main.sps" "p")) (definitions c uri text "p))))" 0))
    (check-equal? '(("main.sps" "f")) (definitions c uri text "f 3)" 0))
    (check-equal? '(("shapes.sls" "area")) (definitions c uri text "area p)" 1))
    (check-equal? '(("shapes.sls" "my-when")) (definitions c uri text "my-when (>" 2))
    (check-equal? '(("main.sps" "twice")) (definitions c uri text "twice (display" 2))
    (check-equal? '(("shapes.sls" "(define-record-type point (fields x y))")) (definitions c uri text "point-x (make" 3))
    (check-equal? '(("main.sps" "(def-getter color)")) (definitions c uri text "get-color" 2))
    (check-equal? '(("main.sps" "count!")) (definitions c uri text "count! 5" 2))
    (check-equal? '(("main.sps" "count!")) (definitions c uri text "count! (g)" 2))
    (check-equal? '(("main.sps" "inner")) (definitions c uri text "inner) (local" 2))
    (check-equal? '(("main.sps" "local")) (definitions c uri text "local 2" 2))
    (check-equal? '(("main.sps" "v1")) (definitions c uri text "v1 v2 (double" 1))
    (check-equal? '(("shapes.sls" "")) (definitions c uri text "lib shapes))" 2))
    (check-equal? '(("base.sls" "unless*")) (definitions c uri text "unless* #f" 2))
    (check (contains? "Evaluates the body" (hover-text c uri text "unless* #f" 2)))
    (check-equal? 'null (ask c uri text "textDocument/definition" "display (f" 2))))

(test "a client with link support gets links whose origin is the token"
  (let* ([p (make-project "navigation-links" navigation-project)] [c (start-server)])
    (initialize! c '((textDocument (definition (linkSupport . #t)))))
    (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
      (open-document! c uri 1 text)
      (sync c)
      (let ([r (ask c uri text "textDocument/definition" "area p)" 1)])
        (check (vector? r))
        (when (vector? r)
          (check-equal? (path->uri (project-file p "lib/shapes.sls")) (field (vector-ref r 0) 'targetUri))
          (check (field (vector-ref r 0) 'originSelectionRange)))))
    (stop-server! c)
    (remove-project! p)))

(define (highlights c uri text needle k)
  (let ([r (ask c uri text "textDocument/documentHighlight" needle k)])
    (if (vector? r)
        (map (lambda (h)
               (let ([line (field h 'range 'start 'line)] [character (field h 'range 'start 'character)])
                 (list line character (field h 'kind))))
             (vector->list r))
        r)))

(test "highlight marks a binding's definition as a write and its uses as reads, for variables and macros"
  (with-workspace (c p uri text) "navigation-highlight" navigation-project
    (check-equal? '((3 9 3) (4 27 2)) (highlights c uri text "p))))" 0))
    (check-equal? '((6 15 3) (27 1 2)) (highlights c uri text "twice (display" 1))
    (check-equal? 'null (highlights c uri text "display (f" 1))))

(test "hover shows a definition's library, form and comments, a macro's origin, and Chez's documentation with its links"
  (with-workspace (c p uri text) "navigation-hover" navigation-project
    (let ([area (hover-text c uri text "area p)" 1)])
      (check (contains? "(lib shapes)" area))
      (check (contains? "The area of the rectangle" area))
      (check (contains? "(define (area p)" area)))
    (check (contains? "made by the form" (hover-text c uri text "point-x (make" 2)))
    (check (contains? "(define-syntax my-when" (hover-text c uri text "my-when (>" 2)))
    (let ([display (hover-text c uri text "display (f" 2)])
      (check (contains? "https://scheme.com/tspl4/" display)))
    (let ([format (hover-text c uri text "(define (f n)" 9)])
      (check (contains? "(f n)" format)))
    (check (contains? (project-file p "lib/shapes.sls") (hover-text c uri text "lib shapes))" 2)))))

(define forms-library
  "(library (lib forms)
  (export four five make-made fenced)
  (import (chezscheme))
  (define-syntax define-made (syntax-rules () [(_ name documentation e ...) (define name (list documentation e ...))]))

  ;; Fits.
  (define-made four
    \"Its *text*.\"
      'deeper
\t'tab)

  (define (five a)
    \"Its *documentation*.\"
    (let ([b a])
      (list a
        b)))
  (define-made fenced \"
```` a fence\")
  (define-record-type made
    (fields
      a
      b)))
")

(test "hover shows a form of four lines whole and without its indentation, a longer one by its first line, and documentation once"
  (for-each
    (lambda (capabilities documentation fenced)
      (let* ([p (make-project "navigation-forms"
                  (list (cons ".cz" "(root)\n") (cons "lib/forms.sls" forms-library)
                        (cons "main.sps" "(import (chezscheme) (lib forms))\n(display (list four five make-made fenced))\n")))]
             [c (start-server)])
        (initialize! c capabilities (list (path->uri (project-root p))))
        (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
          (define (shown? parts hovered) (contains? (format "~{~a~^\n~}" parts) hovered))
          (open-document! c uri 1 text)
          (sync c)
          (check (shown? fenced (hover-text c uri text "fenced))" 1)))
          (let ([four (hover-text c uri text "four five" 1)])
            (check (shown? '("(define-made four" "  \"Its *text*.\"" "    'deeper" "\t'tab)") four))
            (check (contains? "Fits." four)))
          (let ([five (hover-text c uri text "five make" 1)])
            (check (contains? "(five a)" five))
            (check (contains? "(define (five a) ..." five))
            (check (contains? documentation five)))
          (check (shown? '("(define-record-type made" "  (fields" "    a" "    b))") (hover-text c uri text "make-made fenced" 1))))
        (stop-server! c)
        (remove-project! p)))
    '(() ((textDocument (hover (contentFormat . #("markdown" "plaintext"))))))
    '("\nIts *documentation*.\n" "\nIts \\*documentation\\*.\n")
    '(("(define-made fenced \"" "```` a fence\")")
      ("`````scheme" "(define-made fenced \"" "```` a fence\")" "`````"))))

(test "hover links a binding Chez documents to its entry in the user's guide"
  (let* ([p (make-project "navigation-csug"
             (list (cons ".cz" "(root)\n")
                   (cons "main.sps" "(import (chezscheme))\n(define ht (make-eq-hashtable))\n(eq-hashtable-set! ht 'a 1)\n")))]
         [c (start-server)])
    (initialize! c '((textDocument (hover (contentFormat . #("markdown" "plaintext"))))))
    (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
      (open-document! c uri 1 text)
      (sync c)
      (let ([r (ask c uri text "textDocument/hover" "eq-hashtable-set!" 3)])
        (check-equal? "markdown" (field r 'contents 'kind))
        (check (contains? "https://cisco.github.io/ChezScheme/csug10.4.0/objects.html#./objects:s169" (field r 'contents 'value)))
        (check (contains? "(eq-hashtable-set! hashtable key value)" (field r 'contents 'value)))))
    (stop-server! c)
    (remove-project! p)))

(define (completion-kind c uri text label needle k)
  (let ([items (vector->list (field (response-result (at-position c uri "textDocument/completion" (position text needle k))) 'items))])
    (field (find (lambda (i) (equal? (field i 'label) label)) items) 'kind)))

(test "hover shows the report's text for a binding R6RS documents, escaped for Markdown"
  (let* ([p (make-project "navigation-r6rs"
             (list (cons ".cz" "(root)\n")
                   (cons "main.sps" "(import (rnrs))\n(display (car '(1)))\n(display (case 1 [(1) 2] [else 3]))\n(define-syntax m (lambda (x) (syntax-case x () [(_ e) #'e])))\n(display (char->integer #\\a))\n")))]
         [c (start-server)])
    (initialize! c '((textDocument (hover (contentFormat . #("markdown" "plaintext"))))))
    (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
      (open-document! c uri 1 text)
      (sync c)
      (check (contains? "Returns the contents of the car field of pair." (hover-text c uri text "car '(1)" 1)))
      (let ([case (hover-text c uri text "case 1" 1)])
        (check (contains? "(case <key> <case clause1> <case clause2> ...)" case))
        (check (contains? "Syntax: \\<Key\\> must be an expression." case)))
      (check (contains? "(syntax-case <expression> (<literal> ...) <syntax-case clause> ...)"
               (hover-text c uri text "syntax-case x" 1)))
      (let ([doc (hover-text c uri text "char->integer" 1)])
        (check (contains? "(char->integer char)" doc))
        (check (contains? "returns its Unicode scalar value as an exact integer object" doc)))
      (check-equal? 14 (completion-kind c uri text "else" "[else" 2))
      (check-equal? 14 (completion-kind c uri text "case" "(case" 2))
      (check-equal? 3 (completion-kind c uri text "cons" "(case" 2)))
    (stop-server! c)
    (remove-project! p)))

(define (symbol-names c uri)
  (let ([r (response-result (request c "textDocument/documentSymbol" (list (cons 'textDocument (list (cons 'uri uri))))))])
    (map (lambda (s) (field s 'name)) (vector->list r))))

(test "the outline lists definitions, and what macros made only when it is used"
  (with-workspace (c p uri text) "navigation-outline" navigation-project
    (let ([names (symbol-names c uri)])
      (for-each (lambda (name) (check-equal? name (find (lambda (n) (equal? n name)) names)))
        '("f" "twice" "counter" "count!" "g" "v1" "v2" "get-color"))
      (check (not (exists (lambda (n) (member n '("t" "tmp"))) names))))))

(define (completion-labels c uri position)
  (let ([r (response-result (at-position c uri "textDocument/completion" position))])
    (map (lambda (i) (field i 'label)) (vector->list (field r 'items)))))

(test "completion offers locals in scope, definitions and imported names, and library names in an import"
  (with-workspace (c p uri text) "navigation-completion" navigation-project
    (let ([labels (completion-labels c uri (position text "(area p)" 3))])
      (check (member "area" labels))
      (check (not (member "display" labels))))
    (let ([labels (completion-labels c uri (position text "(area p)" 7))])
      (check (member "p" labels))
      (check (member "point-x" labels)))
    (let ([labels (completion-labels c uri (position text "(list (inner)" 7))])
      (check (member "inner" labels)))
    (check (member "lib shapes" (completion-labels c uri (position text "(lib shapes)" 1))))))

(test "completion in a form left open offers the locals typed in it"
  (with-workspace (c p uri text) "navigation-repaired" navigation-project
    (let ([broken (string-append text "\n(define (h alpha)\n  (let ([beta 1])\n    (+ al")])
      (change-document! c uri 2 (full-change broken))
      (sync c)
      (let ([labels (completion-labels c uri (position broken "(+ al" 5))])
        (check (member "alpha" labels)))
      (let ([labels (completion-labels c uri (position broken "(+ al" 3))])
        (check (member "beta" labels))))))

(test "an edit elsewhere keeps the answers, and an edit at the token removes them"
  (with-workspace (c p uri text) "navigation-stale" navigation-project
    ;; The edit's own analysis takes seconds, so the earlier one answers.
    (let ([edited (string-append "(define-syntax slow (lambda (x) (sleep (make-time 'time-duration 0 3)) #'(void))) (slow)\n" text)])
      (change-document! c uri 2 (full-change edited))
      (check-equal? '(("shapes.sls" "area")) (definitions c uri edited "area p)" 1))
      (check (contains? "(from an earlier version of this file)" (hover-text c uri edited "area p)" 1))))
    (let* ([edited (string-append ";; a comment\n" text)]
           [at (offset-of edited "area p)")]
           [touched (string-append (substring edited 0 at) "areax" (substring edited (+ at 4) (string-length edited)))])
      (change-document! c uri 3 (full-change touched))
      (sync c)
      (check-equal? 'null (ask c uri touched "textDocument/definition" "areax p)" 1)))))

;; A client that names no position encoding counts UTF-16 code units, two
;; for each character outside the Basic Multilingual Plane.
(define (utf-16-position text needle k)
  (let ([at (+ (offset-of text needle) k)])
    (let loop ([i 0] [line 0] [column 0])
      (cond
        [(= i at) (list (cons 'line line) (cons 'character column))]
        [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ line 1) 0)]
        [else (loop (+ i 1) line (+ column (if (> (char->integer (string-ref text i)) #xFFFF) 2 1)))]))))

(define (range-at text needle k n)
  (list (cons 'start (utf-16-position text needle k)) (cons 'end (utf-16-position text needle (+ k n)))))

(test "ranges count UTF-16 code units when the client names no encoding"
  (let* ([p (make-project "navigation-utf-16"
              (list (cons ".cz" "(root)\n")
                    (cons "main.sps" "(import (chezscheme))\n(define (g) \"\x1F600;\x1F600;\") (define value 1) (display (list \"\x1F600;\" value))\n")))]
         [c (start-server)])
    (initialize! c)
    (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
      (open-document! c uri 1 text)
      (sync c)
      (let ([use (utf-16-position text "value))" 2)])
        (let ([r (response-result (at-position c uri "textDocument/definition" use))])
          (check-equal? (range-at text "value 1" 0 5) (and (vector? r) (field (vector-ref r 0) 'range))))
        (let ([r (response-result (at-position c uri "textDocument/documentHighlight" use))])
          (check-equal? (list (range-at text "value 1" 0 5) (range-at text "value))" 0 5))
            (and (vector? r) (map (lambda (h) (field h 'range)) (vector->list r)))))
        (let ([r (response-result (at-position c uri "textDocument/hover" use))])
          (check-equal? (range-at text "value))" 0 5) (and (pair? r) (field r 'range))))))
    (stop-server! c)
    (remove-project! p)))

;; Identity is the name the reader decodes, not the spelling.
(test "definition follows identifiers in bars, with hex escapes and under #!fold-case"
  (with-workspace (c p uri text) "navigation-identifiers"
    (list (cons ".cz" "(root)\n")
          (cons "main.sps"
                "#!chezscheme
(import (chezscheme))
(define (h x) (let ([|x| 2]) (list x |x|)))
(define Ab 1)
(define |a b| 2)
(define value 3)
(display (list \\x41;b a\\x20;b (h 1)))
#!fold-case
(display VALUE)
"))
    (check-equal? '(("main.sps" "|x|")) (definitions c uri text "|x|)))" 1))
    (check-equal? '(("main.sps" "|x|")) (definitions c uri text "x |x|)))" 0))
    (check-equal? '(("main.sps" "Ab")) (definitions c uri text "\\x41;b" 1))
    (check-equal? '(("main.sps" "|a b|")) (definitions c uri text "a\\x20;b" 1))
    (check-equal? '(("main.sps" "value")) (definitions c uri text "VALUE)" 1))))

(test "a request sent before the first analysis waits for it"
  (let* ([p (make-project "navigation-parked" navigation-project)] [c (start-server)])
    (initialize! c)
    (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
      (open-document! c uri 1 text)
      (check-equal? '(("shapes.sls" "area")) (definitions c uri text "area p)" 1)))
    (stop-server! c)
    (remove-project! p)))

(test-exit)
