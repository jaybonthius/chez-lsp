(import (chezscheme) (check) (hazards) (lsp-client) (programs) (analysis path)
        (only (analysis posix) exit-status-code exit-status-signal))

(define (read-file path) (call-with-input-file path get-string-all))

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

(define (offset-of text p)
  (let loop ([i 0] [l 0])
    (if (= l (field p 'line)) (+ i (field p 'character)) (loop (+ i 1) (if (char=? (string-ref text i) #\newline) (+ l 1) l)))))

;; The last edit first, so the earlier edits' offsets stay valid.
(define (apply-edits text edits)
  (fold-left
    (lambda (text e)
      (let ([start (offset-of text (field e 'range 'start))] [end (offset-of text (field e 'range 'end))])
        (string-append (substring text 0 start) (field e 'newText) (substring text end (string-length text)))))
    text
    (list-sort (lambda (a b) (> (offset-of text (field a 'range 'start)) (offset-of text (field b 'range 'start))))
               (vector->list edits))))

(define (edited-files p result)
  (map (lambda (entry)
         (let ([path (uri->path (symbol->string (car entry)))])
           (cons (path-last path) (apply-edits (read-file path) (cdr entry)))))
       (field result 'changes)))

(define (rename-at c uri text needle k new-name)
  (request c "textDocument/rename"
    (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text needle k)) (cons 'newName new-name))))

;; A lone surrogate escape can only be written as JSON text.
(define (raw-request c id method params)
  (let ([body (string->utf8 (format "{\"jsonrpc\":\"2.0\",\"id\":~s,\"method\":~s,\"params\":~a}" id method params))])
    (send-bytes! c (bytevector-append (string->utf8 (format "Content-Length: ~a\r\n\r\n" (bytevector-length body))) body))
    (await-response c id)))

(define (bytevector-append a b)
  (let ([out (make-bytevector (+ (bytevector-length a) (bytevector-length b)))])
    (bytevector-copy! a 0 out 0 (bytevector-length a))
    (bytevector-copy! b 0 out (bytevector-length a) (bytevector-length b))
    out))

(define (refusal r) (and (eqv? (response-error-code r) -32803) (field r 'error 'message)))

(define (contains? needle haystack)
  (and (string? haystack)
       (let loop ([i 0])
         (and (<= (+ i (string-length needle)) (string-length haystack))
              (or (string=? (substring haystack i (+ i (string-length needle))) needle) (loop (+ i 1)))))))

(define-syntax with-workspace-at
  (syntax-rules ()
    [(_ (c p uri text) name main entries body ...)
     (let* ([p (make-project name entries)]
            [c (start-server)])
       (dynamic-wind
         (lambda () (initialize! c '((textDocument (rename (prepareSupport . #t)))) (list (path->uri (project-root p)))))
         (lambda ()
           (let* ([uri (path->uri (project-file p main))] [text (read-file (project-file p main))])
             (open-document! c uri 1 text)
             (sync c)
             body ...))
         (lambda () (stop-server! c) (remove-project! p))))]))

(define-syntax with-workspace
  (syntax-rules ()
    [(_ (c p uri text) name entries body ...)
     (with-workspace-at (c p uri text) name "main.sps" entries body ...)]))

(define (run-output p file)
  (let ([r (run-scheme (list (if (equal? (path-extension file) "sps") "--program" "--script") file) (project-root p) 60)])
    (list (exit-status-code (program-status r)) (exit-status-signal (program-status r))
          (utf8->string (program-output r)) (utf8->string (program-error-output r)))))

;; A rename that is answered must leave every program printing what it
;; printed, which a refusal trivially does.
(define (refused-or-unchanged p r programs)
  (or (refusal r)
      (let ([before (map (lambda (file) (run-output p file)) programs)])
        (for-each
          (lambda (entry)
            (let ([path (uri->path (symbol->string (car entry)))])
              (write-project-file! p (path-relative-to path (project-root p)) (apply-edits (read-file path) (cdr entry)))))
          (field (response-result r) 'changes))
        (let ([after (map (lambda (file) (run-output p file)) programs)])
          (and (equal? before after) 'unchanged)))))

(define three-files
  (list (cons ".chez-tools" "(root)\n")
        (cons "lib/a.sls"
              "(library (lib a)
  (export f unless*)
  (import (chezscheme))
  (include \"part.ss\")
  (define (f n) (+ n part))
  (define-syntax unless*
    (syntax-rules () [(_ c e ...) (if c (void) (begin e ...))])))
")
        (cons "lib/part.ss" "(define part 1)\n")
        (cons "part.ss" "(define unrelated 2)\n")
        (cons "lib/b.sls"
              "(library (lib b)
  (export h)
  (import (chezscheme) (rename (lib a) (unless* when-not)) (only (lib a) f))
  (define (h n) (when-not #f (f n))))
")
        (cons "main.sps"
              "(import (chezscheme) (lib a) (lib b))
(display (f 1))
(display (h 2))
(unless* #f (display 3))
")))

(test "a rename of an exported procedure across three files verifies and edits every use, export and import spec"
  (with-workspace (c p uri text) "rename-procedure" three-files
    (let* ([r (rename-at c uri text "f 1" 0 "add")] [files (edited-files p (response-result r))])
      (check-equal? '("a.sls" "b.sls" "main.sps") (list-sort string<? (map car files)))
      (check (contains? "(export add unless*)" (cdr (assoc "a.sls" files))))
      (check (contains? "(define (add n)" (cdr (assoc "a.sls" files))))
      (check (contains? "(only (lib a) add)" (cdr (assoc "b.sls" files))))
      (check (contains? "(when-not #f (add n))" (cdr (assoc "b.sls" files))))
      (check (contains? "(display (add 1))" (cdr (assoc "main.sps" files)))))))

(test "a rename of a macro edits its export, its uses and a rename import spec's old name"
  (with-workspace (c p uri text) "rename-macro" three-files
    (let* ([r (rename-at c uri text "unless* #f" 0 "unless2")] [files (edited-files p (response-result r))])
      (check (contains? "(export f unless2)" (cdr (assoc "a.sls" files))))
      (check (contains? "(define-syntax unless2" (cdr (assoc "a.sls" files))))
      (check (contains? "(rename (lib a) (unless2 when-not))" (cdr (assoc "b.sls" files))))
      (check (contains? "(when-not #f (f n))" (cdr (assoc "b.sls" files))))
      (check (contains? "(unless2 #f (display 3))" (cdr (assoc "main.sps" files)))))))

(test "prepare rename gives the token and its name, null where nothing is renameable, and the edit uses the document's version"
  (with-workspace (c p uri text) "rename-prepare" three-files
    (let ([r (response-result (request c "textDocument/prepareRename"
                                (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text "f 1" 0)))))])
      (check-equal? "f" (field r 'placeholder))
      (check-equal? (position text "f 1" 0) (field r 'range 'start)))
    (check-equal? 'null (response-result (request c "textDocument/prepareRename"
                                           (list (cons 'textDocument (list (cons 'uri uri)))
                                                 (cons 'position (position text "display (f" 0))))))
    (check-equal? 'null (response-result (rename-at c uri text "f 1" 0 "f")))))

(test "a local used through an escaped spelling of its name is renamed at every spelling, and capture is refused"
  (with-workspace (c p uri text) "rename-local"
    (list (cons ".chez-tools" "(root)\n")
          (cons "main.sps" "#!chezscheme\n(import (chezscheme))\n(define x 1)\n(define y 5)\n(define (f) (let ([x 2]) |x|))\n(define (g x) (+ x y))\n(display (list (f) (g 1) x))\n"))
    (let* ([r (response-result (rename-at c uri text "x 2" 0 "z"))] [new (apply-edits text (cdar (field r 'changes)))])
      (check (contains? "(define (f) (let ([z 2]) z))" new))
      (check (contains? "(define x 1)" new))
      (check (contains? "(display (list (f) (g 1) x))" new)))
    (check (contains? "renaming would change the expanded program of" (refusal (rename-at c uri text "x) (+ x y" 0 "y"))))))

(test "refusals: a built-in, a definition a macro made, one macro use binding twice, a new name that is no identifier or holds a lone surrogate, and a template that names the old name"
  (with-workspace (c p uri text) "rename-refusals"
    (list (cons ".chez-tools" "(root)\n")
          (cons "main.sps"
                "(import (chezscheme))
(define-record-type point (fields x))
(define-syntax dup (syntax-rules () [(_ a) (let ([a 1]) (let ([a 2]) a))]))
(define (k e)
  (define-syntax local-m (lambda (s) (syntax-case s () [(_) #'(list e)])))
  e)
(define-syntax other (lambda (s) (syntax-case s () [(_ e) #'(car e)])))
(define (j e) e)
(display (list (car '(1)) (point-x (make-point 1)) (dup w) (k 1) (j 2)))
"))
    (check-equal? "no variable or macro here" (refusal (rename-at c uri text "car '(1)" 0 "kar")))
    (check (contains? "is bound by a macro, not in the source" (refusal (rename-at c uri text "point-x (make" 0 "px"))))
    (check (contains? "is defined several times by one macro use" (refusal (rename-at c uri text "dup w" 4 "v"))))
    (check (contains? "is not an identifier" (refusal (rename-at c uri text "j e" 2 "1x"))))
    (check (contains? "is not an identifier" (refusal (rename-at c uri text "j e" 2 "a b"))))
    (check (contains? "is not resolved by the expander" (refusal (rename-at c uri text "k e" 2 "e2"))))
    (check (vector? (field (response-result (rename-at c uri text "j e" 2 "e2")) 'changes (string->symbol uri))))
    (check-equal? -32602 (response-error-code (raw-request c "rename-lone" "textDocument/rename"
                                                (format "{\"textDocument\":{\"uri\":~s},\"position\":{\"line\":7,\"character\":11},\"newName\":\"e\\uD800\"}" uri))))
    (check-equal? '#() (response-result (raw-request c "symbols-lone" "workspace/symbol" "{\"query\":\"j\\uDC00\"}")))
    (check (vector? (field (response-result (rename-at c uri text "j e" 2 "e\xFFFD;")) 'changes (string->symbol uri))))))


(test "refusals: a use through an import alias, an importer whose analysis failed, and a definition outside the workspace"
  (with-workspace (c p uri text) "rename-alias"
    (list (cons ".chez-tools" "(root)\n")
          (cons "lib/a.sls" "(library (lib a) (export f) (import (chezscheme)) (define (f) 1))\n")
          (cons "other.sps" "(import (chezscheme) (prefix (lib a) a:))\n(display (a:f))\n")
          (cons "main.sps" "(import (chezscheme) (lib a))\n(display (f))\n"))
    (check (contains? "is used through an import alias" (refusal (rename-at c uri text "f))" 0 "f2")))))
  (with-workspace (c p uri text) "rename-broken"
    (list (cons ".chez-tools" "(root)\n")
          (cons "lib/a.sls" "(library (lib a) (export g) (import (chezscheme)) (define (g) 2))\n")
          (cons "broken.sps" "(import (chezscheme) (lib a))\n(display (g)\n")
          (cons "main.sps" "(import (chezscheme) (lib a))\n(display (g))\n"))
    (check (contains? "has been analysed yet" (refusal (rename-at c uri text "g))" 0 "g2")))))
  (let* ([p (make-project "rename-outside" (list (cons ".chez-tools" "(root)\n")
                                                 (cons "lib/a.sls" "(library (lib a) (export f) (import (chezscheme)) (define (f) 1))\n")
                                                 (cons "main.sps" "(import (chezscheme) (lib a))\n(display (f))\n")))]
         [c (start-server)])
    (initialize! c)
    (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
      (open-document! c uri 1 text)
      (sync c)
      (check (contains? "is defined outside the workspace" (refusal (rename-at c uri text "f))" 0 "f2")))))
    (stop-server! c)
    (remove-project! p)))

(test "renaming an exported name to one an importer that never mentions it also imports is refused by verification"
  (with-workspace (c p uri text) "rename-conflict"
    (list (cons ".chez-tools" "(root)\n")
          (cons "lib/a.sls" "(library (lib a) (export x) (import (chezscheme)) (define x 1))\n")
          (cons "lib/other.sls" "(library (lib other) (export y) (import (chezscheme)) (define y 2))\n")
          (cons "user.sps" "(import (chezscheme) (lib a) (lib other))\n(display y)\n")
          (cons "main.sps" "(import (chezscheme) (lib a))\n(display x)\n"))
    (check (contains? "renaming would" (refusal (rename-at c uri text "x)" 0 "y"))))))

(test "the analysis of a document must be current"
  (with-workspace (c p uri text) "rename-stale"
    (list (cons ".chez-tools" "(root)\n")
          (cons "main.sps" "(import (chezscheme))\n(define (f q) q)\n(display (f 1))\n"))
    (let ([edited (string-append "(define-syntax slow (lambda (x) (sleep (make-time 'time-duration 0 3)) #'(void)))\n(slow)\n" text)])
      (change-document! c uri 2 (full-change edited))
      (check (contains? "is not current" (refusal (rename-at c uri edited "q) q" 0 "r")))))))

(define slow-library
  (list (cons ".chez-tools" "(root)\n")
        (cons "lib/a.sls"
              "(library (lib a) (export f) (import (chezscheme))
  (define-syntax slow (lambda (x) (sleep (make-time 'time-duration 0 2)) #'(void)))
  (define (f) (slow) 1))
")
        (cons "main.sps" "(import (chezscheme) (lib a))\n(display (f))\n")))

(define (worker-children pid)
  (define (read-proc file)
    (guard (c [#t ""]) (let ([s (call-with-input-file file get-string-all)]) (if (eof-object? s) "" s))))
  (define (parent-of child)
    (let* ([stat (read-proc (format "/proc/~a/stat" child))]
           [close (let loop ([i (- (string-length stat) 1)]) (cond [(< i 0) #f] [(char=? (string-ref stat i) #\)) i] [else (loop (- i 1))]))])
      (and close (let ([fields (let loop ([i (+ close 2)] [start (+ close 2)] [acc '()])
                                 (cond
                                   [(>= i (string-length stat)) (reverse (cons (substring stat start i) acc))]
                                   [(char=? (string-ref stat i) #\space) (loop (+ i 1) (+ i 1) (cons (substring stat start i) acc))]
                                   [else (loop (+ i 1) start acc)]))])
                   (and (>= (length fields) 2) (string->number (cadr fields)))))))
  (filter (lambda (child) (and (eqv? (parent-of child) pid) (contains? "chez-lsp-worker.so" (read-proc (format "/proc/~a/cmdline" child)))))
          (filter values (map string->number (directory-list "/proc")))))

(test "a rename cancelled during its verification is answered at once and its worker is gone"
  (with-workspace (c p uri text) "rename-cancel" slow-library
    (let* ([before (worker-children (client-pid c))]
           [id (send-request c "textDocument/rename"
                 (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text "f))" 0)) (cons 'newName "g")))]
           [new (lambda () (filter (lambda (pid) (not (memv pid before))) (worker-children (client-pid c))))])
      (check (wait-until 5 (lambda () (pair? (new)))))
      (let ([verifying (new)] [start (current-time 'time-monotonic)])
        (notify c "$/cancelRequest" (list (cons 'id id)))
        (check-equal? -32800 (response-error-code (await-response c id)))
        (check (< (seconds-since start) 0.5))
        (check (wait-until 1 (lambda () (not (exists (lambda (pid) (memv pid (worker-children (client-pid c)))) verifying)))))))))

(test "a document that changes while its rename is verified gives ContentModified, and progress is reported on the request's token"
  (with-workspace (c p uri text) "rename-modified" slow-library
    (let ([id (send-request c "textDocument/rename"
                (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text "f))" 0))
                      (cons 'newName "g") (cons 'workDoneToken "rename-1")))])
      (sleep (make-time 'time-duration 500000000 0))
      (change-document! c uri 2 (full-change (string-append text ";; edited\n")))
      (check-equal? -32801 (response-error-code (await-response c id)))
      (check-equal? '("begin" "end")
        (map (lambda (m) (field m 'params 'value 'kind))
             (filter (lambda (m) (and (pair? m) (equal? (field m 'method) "$/progress") (equal? (field m 'params 'token) "rename-1")))
                     (client-received c)))))))

(test "with three documents open, one a library with unsaved edits, indexing completes and a rename verifies"
  (with-workspace (c p uri text) "rename-open" three-files
    (let ([a (path->uri (project-file p "lib/a.sls"))] [b (path->uri (project-file p "lib/b.sls"))])
      (open-document! c b 1 (read-file (project-file p "lib/b.sls")))
      (open-document! c a 1 (read-file (project-file p "lib/a.sls")))
      (change-document! c a 2 (full-change (string-append (read-file (project-file p "lib/a.sls")) ";; unsaved\n")))
      (sync c)
      (check-equal? #t (field (response-result (request c "chez-tools/test/index" '())) 'complete))
      (let* ([r (response-result (rename-at c uri text "f 1" 0 "add"))])
        (check (vector? (field r 'changes (string->symbol a))))
        (check (vector? (field r 'changes (string->symbol b))))))))

(define (one-program name text)
  (list (cons ".chez-tools" "(root)\n") (cons name text)))

(test "a local that a macro-built reference reaches is not renamed away from it"
  (with-workspace (c p uri text) "rename-built-read"
    (one-program "main.sps"
      "(import (chezscheme))
(define x 1)
(define-syntax get-x (lambda (s) (syntax-case s () [(k) (datum->syntax #'k 'x)])))
(define (f) (let ([x 2]) (get-x)))
(display (f))
")
    (check (refused-or-unchanged p (rename-at c uri text "x 2" 0 "z") '("main.sps")))))

(test "a new name that a macro-built reference would then reach is refused"
  (with-workspace (c p uri text) "rename-built-capture"
    (one-program "main.sps"
      "(import (chezscheme))
(define y 10)
(define-syntax get-y (lambda (s) (syntax-case s () [(k) (datum->syntax #'k 'y)])))
(define (f) (let ([x 2]) (+ x (get-y))))
(display (f))
")
    (check (refused-or-unchanged p (rename-at c uri text "x 2" 0 "y") '("main.sps")))))

(test "a local that a macro-built assignment reaches is not renamed away from it"
  (with-workspace (c p uri text) "rename-built-write"
    (one-program "main.sps"
      "(import (chezscheme))
(define x 1)
(define-syntax bump (lambda (s) (syntax-case s () [(k) (datum->syntax #'k '(set! x 5))])))
(define (f) (let ([x 2]) (bump) x))
(display (list (f) x))
")
    (check (refused-or-unchanged p (rename-at c uri text "x 2" 0 "z") '("main.sps")))))

(test "a script variable used only through a macro-built call is not renamed away from it"
  (with-workspace-at (c p uri text) "rename-built-script" "main.ss"
    (one-program "main.ss"
      "(define (x-proc) 1)
(define-syntax call-x (lambda (s) (syntax-case s () [(k) (datum->syntax #'k '(x-proc))])))
(display (call-x))
")
    (check (refused-or-unchanged p (rename-at c uri text "x-proc) 1" 0 "zz") '("main.ss")))))

(test "a macro that a macro-built use reaches is not renamed away from it"
  (with-workspace (c p uri text) "rename-built-keyword"
    (one-program "main.sps"
      "(import (chezscheme))
(define-syntax m (syntax-rules () [(_) 1]))
(define-syntax call-m (lambda (s) (syntax-case s () [(k) (datum->syntax #'k '(m))])))
(define (f) (let-syntax ([m (syntax-rules () [(_) 2])]) (call-m)))
(display (f))
")
    (check (refused-or-unchanged p (rename-at c uri text "m (syntax-rules () [(_) 2" 0 "n") '("main.sps")))))

(test "a use in a file that an importer includes is renamed and verified, or the rename is refused"
  (with-workspace (c p uri text) "rename-included-use"
    (list (cons ".chez-tools" "(root)\n")
          (cons "lib/a.sls" "(library (lib a) (export f) (import (chezscheme)) (define (f) 1))\n")
          (cons "user.sps" "(import (chezscheme) (lib a))\n(include \"user-body.ss\")\n")
          (cons "user-body.ss" "(display (f))\n")
          (cons "main.sps" "(import (chezscheme) (lib a))\n(display (f))\n"))
    (let ([r (rename-at c uri text "f))" 0 "g")])
      (check (contains? "user-body.ss, which" (refusal r)))
      (check (contains? "user.sps includes" (refusal r)))
      (check (refused-or-unchanged p r '("main.sps" "user.sps"))))))

(test "a use in a file the defining program includes is renamed and verified, or the rename is refused"
  (with-workspace (c p uri text) "rename-included-local"
    (list (cons ".chez-tools" "(root)\n")
          (cons "body.ss" "(display x)\n")
          (cons "main.sps" "(import (chezscheme))\n(define x 1)\n(include \"body.ss\")\n"))
    (let ([r (rename-at c uri text "x 1" 0 "y")])
      (check (contains? "`x` is used in" (refusal r)))
      (check (contains? "main.sps includes" (refusal r)))
      (check (refused-or-unchanged p r '("main.sps"))))))

(test "a definition in an included file is renamed only where it is analysed, so the rename is refused"
  (with-workspace (c p uri text) "rename-included-definition"
    (list (cons ".chez-tools" "(root)\n")
          (cons "body.ss" "(define (helper) 1)\n")
          (cons "main.sps" "(import (chezscheme))\n(include \"body.ss\")\n(display (helper))\n"))
    (let ([r (rename-at c uri text "helper))" 0 "aide")])
      (check (contains? "`helper` is defined in" (refusal r)))
      (check (contains? "main.sps includes" (refusal r))))))

(test "a closed file that changes on disk while the rename is verified gives ContentModified"
  (with-workspace (c p uri text) "rename-disk-modified"
    (append slow-library (list (cons "user.sps" "(import (chezscheme) (lib a))\n(display (f))\n")))
    (let ([id (send-request c "textDocument/rename"
                (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text "f))" 0)) (cons 'newName "g")))])
      (sleep (make-time 'time-duration 500000000 0))
      (write-project-file! p "user.sps" (string-append ";; edited\n" (read-file (project-file p "user.sps"))))
      (check-equal? -32801 (response-error-code (await-response c id))))))

(test "an open document the rename does not edit, whose text verification read, that changes meanwhile gives ContentModified"
  (with-workspace (c p uri text) "rename-overlay-modified"
    (append slow-library (list (cons "other.sps" "(import (chezscheme))\n(display 1)\n")))
    (let ([other (path->uri (project-file p "other.sps"))])
      (open-document! c other 1 (read-file (project-file p "other.sps")))
      (sync c)
      (let ([id (send-request c "textDocument/rename"
                  (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text "f))" 0)) (cons 'newName "g")))])
        (sleep (make-time 'time-duration 500000000 0))
        (change-document! c other 2 (full-change "(import (chezscheme))\n(display 2)\n"))
        (check-equal? -32801 (response-error-code (await-response c id)))))))

(test "renaming from a name an import gives the definition refuses, naming both and the import"
  (with-workspace (c p uri text) "rename-from-alias"
    (list (cons ".chez-tools" "(root)\n")
          (cons "lib/a.sls" "(library (lib a) (export f) (import (chezscheme)) (define (f) 1))\n")
          (cons "main.sps" "(import (chezscheme)\n  (rename (lib a) (f g)))\n(display (g))\n"))
    (let ([message (refusal (rename-at c uri text "(g))" 1 "h"))])
      (check (contains? "`f` is imported as `g` at" message))
      (check (contains? "main.sps:2" message)))))

(test "an importer in another project refuses the rename"
  (let* ([p (make-project "rename-projects"
              (list (cons "lib-project/.chez-tools" "(root)\n")
                    (cons "lib-project/lib/a.sls" "(library (lib a) (export f) (import (chezscheme)) (define (f) 1))\n")
                    (cons "lib-project/main.sps" "(import (chezscheme) (lib a))\n(display (f))\n")
                    (cons "app/.chez-tools" "(root)\n(library-directories \"../lib-project\")\n")
                    (cons "app/main.sps" "(import (chezscheme) (lib a))\n(display (f))\n")))]
         [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (let* ([uri (path->uri (project-file p "lib-project/main.sps"))] [text (read-file (project-file p "lib-project/main.sps"))])
      (open-document! c uri 1 text)
      (sync c)
      (check (contains? "which belongs to another project" (refusal (rename-at c uri text "f))" 0 "g")))))
    (stop-server! c)
    (remove-project! p)))

(test "a verification whose worker is replaced after a file changed under it never holds more workers than the budget's slots"
  (let ([slow-c (lambda (note)
                  (format "(library (lib c) (export k) (import (chezscheme))\n  (define-syntax slow (lambda (x) (sleep (make-time 'time-duration 0 3)) #'2))\n  (define k (slow)))\n;; ~a\n" note))])
    (with-workspace (c p uri text) "rename-replaced"
      (list (cons ".chez-tools" "(root)\n(worker (memory-limit 1024) (memory-budget 512))\n")
            (cons "lib/a.sls" "(library (lib a) (export f) (import (chezscheme)) (define (f) 1))\n")
            (cons "lib/c.sls" (slow-c "first"))
            (cons "main.sps" "(import (chezscheme) (lib a) (lib c))\n(display (list (f) k))\n"))
      (let* ([id (send-request c "textDocument/rename"
                   (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text "f) k" 0)) (cons 'newName "g")))]
             [start (current-time 'time-monotonic)]
             [answered? (lambda () (exists (lambda (m) (and (pair? m) (equal? (field m 'id) id) (or (assq 'result m) (assq 'error m))))
                                           (client-received c)))])
        (let loop ([most 0] [written? #f])
          (cond
            [(answered?)
             (check (> most 0))
             (check (<= most 2))]
            [else
             (when (and (not written?) (> (seconds-since start) 1.5))
               (write-project-file! p "lib/c.sls" (slow-c "second")))
             (loop (max most (field (response-result (request c "chez-tools/test/index" '())) 'workers))
                   (or written? (> (seconds-since start) 1.5)))]))))))

(define (captured-by-a-script config)
  (list (cons ".chez-tools" config)
        (cons "lib/a.sls" "(library (lib a) (export x) (import (chezscheme)) (define (x) 'a))\n")
        (cons "main.sps" "(import (chezscheme) (lib a))\n(display (x))\n")
        (cons "user.ss" "(import (lib a))\n(include \"frag.ss\")\n(eval '(define (y) 'top-y))\n(display (show))\n")
        (cons "frag.ss" "(define (show) (y))\n")))

;; Run as a program, user.ss has no define, so it fails to expand.
(define hidden-by-an-error (captured-by-a-script "(root)\n(file-kind \"user.ss\" program)\n"))

(test "a rename is refused while an importer it would change has an error, which hides the importer's uses from verification"
  (with-workspace (c p uri text) "rename-error-closed" hidden-by-an-error
    (check (contains? "user.ss has an error" (refusal (rename-at c uri text "x))" 0 "y")))))
  (with-workspace (c p uri text) "rename-error-open" hidden-by-an-error
    (let ([user (path->uri (project-file p "user.ss"))])
      (open-document! c user 1 (read-file (project-file p "user.ss")))
      (sync c)
      (check (contains? "user.ss has an error" (refusal (rename-at c uri text "x))" 0 "y")))))))

(test "a rename that would capture a script's top-level variable with an import is refused by verification"
  (with-workspace (c p uri text) "rename-script-capture" (captured-by-a-script "(root)\n")
    (let ([r (rename-at c uri text "x))" 0 "y")])
      (check (contains? "renaming would change the expanded program of" (refusal r)))
      (check (contains? "user.ss" (refusal r))))))

(test "the refusal for an importer with an error names the importer and the error, whether the importer is open or closed"
  (let ([files (list (cons ".chez-tools" "(root)\n")
                     (cons "lib/a.sls" "(library (lib a) (export x) (import (chezscheme)) (define (x) 'a))\n")
                     (cons "main.sps" "(import (chezscheme) (lib a))\n(display (x))\n")
                     (cons "user.sps" "(import (chezscheme) (lib a))\n(display (x))\n(display zz)\n"))])
    (with-workspace (c p uri text) "rename-error-message-closed" files
      (let ([message (refusal (rename-at c uri text "x))" 0 "y"))])
        (check (contains? "user.sps has an error" message))
        (check (contains? "unbound identifier zz" message))
        (check (contains? "user.sps:3:" message))))
    (with-workspace (c p uri text) "rename-error-message-open" files
      (open-document! c (path->uri (project-file p "user.sps")) 1 (read-file (project-file p "user.sps")))
      (sync c)
      (let ([message (refusal (rename-at c uri text "x))" 0 "y"))])
        (check (contains? "user.sps has an error" message))
        (check (contains? "unbound identifier zz" message))
        (check (contains? "user.sps:3:" message))))))

(test "a new name that a macro in the renamed local's scope may match as a literal is refused by verification"
  (with-workspace (c p uri text) "rename-literal-capture"
    (one-program "main.sps"
      "(import (chezscheme))
(define-syntax pick
  (lambda (s)
    (define (build e tag) (with-syntax ([e e] [tag tag]) #'(cons 'tag e)))
    (syntax-case s (fast)
      [(_ fast e) (build #'e #'fast)]
      [(_ other e) (build #'e #'slow)])))
(define (f) (let ([x 1]) (pick fast x)))
(display (f))
")
    (let ([r (rename-at c uri text "x 1" 0 "fast")])
      (check (contains? "renaming would change the expanded program of" (refusal r)))
      (check (contains? "main.sps:" (refusal r)))
      (check (refused-or-unchanged p r '("main.sps"))))))

(define (hidden-namesake order)
  (list (cons ".chez-tools" "(root)\n")
        (cons "lib/a.sls"
              (format "(library (lib a) (export x get-hidden) (import (chezscheme))
  (define-syntax define-hidden (syntax-rules () [(_ g) (begin (define y 'hidden) (define (g) y))]))
  ~a)
" (if (eq? order 'before) "(define-hidden get-hidden)\n  (define (x) 'a)" "(define (x) 'a)\n  (define-hidden get-hidden)")))
        (cons "main.sps" "(import (chezscheme) (lib a))\n(display (list (x) (get-hidden)))\n")))

(test "a definition renamed to the name of a definition a macro made, before or after it, is renamed"
  (for-each
    (lambda (order)
      (with-workspace (c p uri text) (format "rename-hidden-~a" order) (hidden-namesake order)
        (let ([r (rename-at c uri text "x) (get" 0 "y")])
          (check-equal? #f (refusal r))
          (check-equal? 'unchanged (refused-or-unchanged p r '("main.sps"))))))
    '(before after)))

(define slow-dependency
  (list (cons ".chez-tools" "(root)\n")
        (cons "lib/a.sls" "(library (lib a) (export f) (import (chezscheme) (lib c)) (define (f) k))\n")
        (cons "lib/c.sls" "(library (lib c) (export k) (import (chezscheme)) (define k 2))\n")
        (cons "main.sps"
              "(import (chezscheme) (lib a))
(define-syntax slow (lambda (x) (sleep (make-time 'time-duration 0 5)) #'1))
(display (list (f) (slow)))
")))

;; Verification analyses the library first, reading (lib c), and then the
;; slow program, during which (lib c) changes.
(test "a library the rename does not edit, which verification read from disk, that changes meanwhile gives ContentModified"
  (with-workspace (c p uri text) "rename-dependency-modified" slow-dependency
    (let ([id (send-request c "textDocument/rename"
                (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text "f) (slow" 0)) (cons 'newName "g")))])
      (sleep (make-time 'time-duration 0 3))
      (write-project-file! p "lib/c.sls" (string-append (read-file (project-file p "lib/c.sls")) ";; edited\n"))
      (check-equal? -32801 (response-error-code (await-response c id))))))

(test "a library created where verification searched for one in vain gives ContentModified"
  (with-workspace (c p uri text) "rename-dependency-created" slow-dependency
    (let ([id (send-request c "textDocument/rename"
                (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text "f) (slow" 0)) (cons 'newName "g")))])
      (sleep (make-time 'time-duration 0 3))
      (write-project-file! p "lib/c.chezscheme.sls" (read-file (project-file p "lib/c.sls")))
      (check-equal? -32801 (response-error-code (await-response c id))))))

(define (accepted? r) (and (not (response-error-code r)) (pair? (field (response-result r) 'changes))))

(define guessed-script
  "(import (chezscheme))\n(define (helper) 1)\n(define (other) 2)\n(define (f) (let ([n 3]) n))\n(display (list (helper) (other) (f)))\n")

(test "renaming a top-level definition of a file guessed to be a script to a name it imports is refused"
  (with-workspace-at (c p uri text) "rename-guessed-imported" "main.ss" (one-program "main.ss" guessed-script)
    (let ([message (refusal (rename-at c uri text "helper) 1" 0 "vector"))])
      (check (contains? "`vector` is imported by" message))
      (check (contains? "breaks" message))
      (check (contains? "if it is run with `--program`; set its `file-kind` to `script` in `.chez-tools` to allow it" message)))
    (check (accepted? (rename-at c uri text "helper) 1" 0 "assist")))
    (check (accepted? (rename-at c uri text "n 3" 0 "vector")))
    (check (not (contains? "is imported by" (refusal (rename-at c uri text "helper) 1" 0 "other")))))))

(test "a file whose kind is configured or given by a #! line may rename a definition to a name it imports"
  (with-workspace-at (c p uri text) "rename-configured-imported" "main.ss"
    (list (cons ".chez-tools" "(root)\n(file-kind \"main.ss\" script)\n") (cons "main.ss" guessed-script))
    (check (accepted? (rename-at c uri text "helper) 1" 0 "vector"))))
  (with-workspace-at (c p uri text) "rename-script-line-imported" "main.ss"
    (one-program "main.ss" (string-append "#!/usr/bin/scheme --script\n" guessed-script))
    (check (accepted? (rename-at c uri text "helper) 1" 0 "vector")))))

(test "a script that imports a library after its first form is an importer, so a rename edits or refuses it"
  (with-workspace (c p uri text) "rename-script-importer"
    (list (cons ".chez-tools" "(root)\n")
          (cons "lib/a.sls" "(library (lib a) (export f) (import (chezscheme)) (define (f) 1))\n")
          (cons "user.ss" "(define dummy 0)\n(import (lib a))\n(include \"frag.ss\")\n")
          (cons "frag.ss" "(display (f))\n")
          (cons "main.sps" "(import (chezscheme) (lib a))\n(display (f))\n"))
    (check (refused-or-unchanged p (rename-at c uri text "f))" 0 "g") '("main.sps" "user.ss")))))

(test "a rename that would make a script read as a library it cannot be is refused"
  (with-workspace-at (c p uri text) "rename-unreadable" "main.ss"
    (one-program "main.ss" "(foo)\n(define (foo) '#3(1))\n")
    (check (contains? "main.ss unreadable" (refusal (rename-at c uri text "foo) '" 0 "library"))))))

(test "a rename whose verification includes an open file with unsaved changes is refused until the file is saved"
  (with-workspace (c p uri text) "rename-unsaved-include"
    (list (cons ".chez-tools" "(root)\n")
          (cons "frag.ss" "(define (g) 1)\n")
          (cons "main.sps" "(import (chezscheme))\n(define (f) 1)\n(include \"frag.ss\")\n(display (list (f) (g)))\n"))
    (let ([frag (path->uri (project-file p "frag.ss"))])
      (open-document! c frag 1 (read-file (project-file p "frag.ss")))
      (change-document! c frag 2 (full-change "(define (g) (h))\n"))
      (sync c)
      (check (contains? "frag.ss first" (refusal (rename-at c uri text "f) 1" 0 "h")))))))

(test-exit)
