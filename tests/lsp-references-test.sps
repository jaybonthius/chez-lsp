(import (chezscheme) (check) (hazards) (lsp-client) (analysis path))

(define (read-file path) (call-with-input-file path get-string-all))

(define references-project
  (list (cons ".chez-tools" "(root)\n")
        (cons "lib/base.sls"
              "(library (lib base)
  (export unless* helper)
  (import (chezscheme))
  (define-syntax unless*
    (syntax-rules ()
      [(_ c e ...) (if c (void) (begin e ...))]))
  (define (helper x) (* x 2)))
")
        (cons "lib/shapes.sls"
              "(library (lib shapes)
  (export area unless* helper)
  (import (chezscheme) (lib base))
  (define (area n) (helper n))
  (define (twice n) (unless* #f (helper (helper n)))))
")
        (cons "main.sps"
              "(import (chezscheme) (lib shapes))
(display (area 3))
(display (helper 4))
(unless* #f (display 1))
(define (f n) (let ([k n]) (+ k k)))
(display (f 2))
(define (my-helper) (helper 1))
(define (helper-of n) n)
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

(define (text-at text start end)
  (define (offset p)
    (let loop ([i 0] [l 0])
      (if (= l (field p 'line)) (+ i (field p 'character)) (loop (+ i 1) (if (char=? (string-ref text i) #\newline) (+ l 1) l)))))
  (substring text (offset start) (offset end)))

(define (location-entries locations texts)
  (list-sort
    (lambda (a b) (or (string<? (car a) (car b)) (and (string=? (car a) (car b)) (< (cadr a) (cadr b)))))
    (map (lambda (l)
           (let* ([uri (field l 'uri)] [path (uri->path uri)]
                  [text (cond [(assoc uri texts) => cdr] [else (read-file path)])])
             (list (path-last path) (+ 1 (field l 'range 'start 'line))
                   (text-at text (field l 'range 'start) (field l 'range 'end)))))
         (vector->list locations))))

(define-syntax with-workspace
  (syntax-rules ()
    [(_ (c p uri text) name entries capabilities body ...)
     (let* ([p (make-project name entries)]
            [c (start-server)])
       (dynamic-wind
         (lambda () (initialize! c capabilities (list (path->uri (project-root p)))))
         (lambda ()
           (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
             (open-document! c uri 1 text)
             (sync c)
             body ...))
         (lambda () (stop-server! c) (remove-project! p))))]))

(define (references c uri text needle k declaration?)
  (let ([r (request c "textDocument/references"
             (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text needle k))
                   (cons 'context (list (cons 'includeDeclaration declaration?)))))])
    (if (vector? (response-result r))
        (location-entries (response-result r) (list (cons uri text)))
        (response-result r))))

(test "references of an imported procedure come from the open document and the index of the closed files"
  (with-workspace (c p uri text) "references-variable" references-project '()
    (check-equal?
      '(("base.sls" 2 "helper") ("main.sps" 3 "helper") ("main.sps" 7 "helper") ("shapes.sls" 2 "helper")
        ("shapes.sls" 4 "helper") ("shapes.sls" 5 "helper") ("shapes.sls" 5 "helper"))
      (references c uri text "helper 4" 2 #f))
    (check-equal?
      '(("base.sls" 2 "helper") ("base.sls" 7 "helper") ("main.sps" 3 "helper") ("main.sps" 7 "helper")
        ("shapes.sls" 2 "helper") ("shapes.sls" 4 "helper") ("shapes.sls" 5 "helper") ("shapes.sls" 5 "helper"))
      (references c uri text "helper 4" 2 #t))))

(test "references of a macro keyword reach every file that uses or exports it"
  (with-workspace (c p uri text) "references-macro" references-project '()
    (check-equal?
      '(("base.sls" 2 "unless*") ("base.sls" 4 "unless*") ("main.sps" 4 "unless*") ("shapes.sls" 2 "unless*")
        ("shapes.sls" 5 "unless*"))
      (references c uri text "unless* #f (display" 2 #t))))

(test "references of a local stay in its document"
  (with-workspace (c p uri text) "references-local" references-project '()
    (check-equal? '(("main.sps" 5 "k") ("main.sps" 5 "k")) (references c uri text "(+ k k" 3 #f))
    (check-equal? '(("main.sps" 5 "k") ("main.sps" 5 "k") ("main.sps" 5 "k")) (references c uri text "(+ k k" 3 #t))
    (check-equal? 'null (references c uri text "(display (area" 2 #f))))

(test "references from a library edited to define a name twice omit its importers' uses of that name"
  (with-workspace (c p uri text) "references-edited" references-project '()
    (let* ([base-uri (path->uri (project-file p "lib/base.sls"))]
           [base (read-file (project-file p "lib/base.sls"))]
           [edited (string-append (substring base 0 (- (string-length base) 2))
                     "\n  (define-syntax def-helper (syntax-rules () [(_) (define helper 0)]))\n  (def-helper))\n")])
      (open-document! c base-uri 1 edited)
      (sync c)
      (let ([found (references c base-uri edited "helper x" 0 #f)])
        (check (not (exists (lambda (e) (member (car e) '("main.sps" "shapes.sls"))) found))))
      (let ([found (references c base-uri edited "unless*\n    (syntax" 0 #f)])
        (check (exists (lambda (e) (string=? (car e) "shapes.sls")) found))
        (check (exists (lambda (e) (string=? (car e) "main.sps")) found))))))

(test "references report progress on the request's own token"
  (with-workspace (c p uri text) "references-progress" references-project '()
    (let ([id (send-request c "textDocument/references"
                (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text "helper 4" 2))
                      (cons 'context (list (cons 'includeDeclaration #f))) (cons 'workDoneToken "refs-1")))])
      (await-response c id)
      (let ([kinds (map (lambda (m) (field m 'params 'value 'kind))
                        (filter (lambda (m) (and (pair? m) (equal? (field m 'method) "$/progress")
                                                 (equal? (field m 'params 'token) "refs-1")))
                                (client-received c)))])
        (check-equal? '("begin" "end") kinds)))))

(define (symbols c query)
  (map (lambda (s) (list (field s 'name) (path-last (uri->path (field s 'location 'uri)))))
       (vector->list (response-result (request c "workspace/symbol" (list (cons 'query query)))))))

(test "workspace symbols list definitions and macros of open and closed files, exact matches first"
  (with-workspace (c p uri text) "references-symbols" references-project '()
    (check-equal? '(("helper" "base.sls") ("helper-of" "main.sps") ("my-helper" "main.sps")) (symbols c "helper"))
    (check-equal? '(("unless*" "base.sls")) (symbols c "unless"))
    (check-equal? '(("area" "shapes.sls")) (symbols c "are"))
    (check-equal? '() (symbols c "Helper"))))

(define (at c method uri text needle k . more)
  (response-result
    (request c method (append (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text needle k))) more))))

(test "a file that is not open is answered from its text on disk and the index's summary of that text"
  (let* ([p (make-project "references-closed" references-project)] [c (start-server)])
    (initialize! c '((textDocument (rename (prepareSupport . #t)))) (list (path->uri (project-root p))))
    (sync c)
    (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))]
           [shapes-uri (path->uri (project-file p "lib/shapes.sls"))] [shapes (read-file (project-file p "lib/shapes.sls"))])
      (check-equal? '(("shapes.sls" 4 "area"))
        (location-entries (at c "textDocument/definition" uri text "area 3" 1) '()))
      (check-equal? '(("main.sps" 2 "area") ("shapes.sls" 2 "area") ("shapes.sls" 4 "area"))
        (references c shapes-uri shapes "area n" 1 #t))
      (check-equal? '(("main.sps" 5 "k") ("main.sps" 5 "k") ("main.sps" 5 "k")) (references c uri text "(+ k k" 3 #t))
      (check-equal? '(("main.sps" 5 "k")) (location-entries (at c "textDocument/definition" uri text "(+ k k" 3) '()))
      (check-equal? '(3 2 2)
        (map (lambda (h) (field h 'kind)) (vector->list (at c "textDocument/documentHighlight" uri text "(+ k k" 3))))
      (check (string? (field (at c "textDocument/hover" uri text "area 3" 1) 'contents 'value)))
      (check-equal? "(area n)"
        (field (vector-ref (field (at c "textDocument/signatureHelp" uri text "area 3" 5) 'signatures) 0) 'label))
      (let ([names (map (lambda (x) (field x 'name))
                        (vector->list (response-result (request c "textDocument/documentSymbol" (list (cons 'textDocument (list (cons 'uri shapes-uri))))))))])
        (check (member "area" names))
        (check (member "twice" names)))
      (check-equal? 'null (at c "textDocument/prepareRename" uri text "(+ k k" 3))
      (check-equal? 'null (at c "textDocument/definition" (path->uri (project-file p "missing.sps")) "" "" 0)))
    (stop-server! c)
    (remove-project! p)))

(test-exit)
