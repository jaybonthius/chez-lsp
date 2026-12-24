(import (chezscheme) (check) (hazards) (languages) (lsp-client) (analysis path))

(define (read-file path) (call-with-input-file path get-string-all))

(define (offset-of text needle)
  (let loop ([i 0])
    (cond
      [(> (+ i (string-length needle)) (string-length text)) (errorf 'offset-of "~s is not in the text" needle)]
      [(string=? (substring text i (+ i (string-length needle))) needle) i]
      [else (loop (+ i 1))])))

(define (contains? needle haystack)
  (and (string? haystack)
       (let ([n (string-length needle)])
         (let loop ([i 0])
           (and (<= (+ i n) (string-length haystack))
                (or (string=? needle (substring haystack i (+ i n))) (loop (+ i 1))))))))

(define (position text needle k)
  (let ([at (+ (offset-of text needle) k)])
    (let loop ([i 0] [line 0] [column 0])
      (cond
        [(= i at) (list (cons 'line line) (cons 'character column))]
        [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ line 1) 0)]
        [else (loop (+ i 1) line (+ column 1))]))))

(define (at-position c uri text method needle k . more)
  (response-result
    (request c method
      (append (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text needle k))) more))))

(define (places locations texts)
  (if (vector? locations)
      (list-sort (lambda (a b) (or (string<? (car a) (car b)) (and (string=? (car a) (car b)) (< (cadr a) (cadr b)))))
        (map (lambda (l)
               (let* ([uri (field l 'uri)] [text (cond [(assoc uri texts) => cdr] [else (read-file (uri->path uri))])]
                      [start (field l 'range 'start)] [end (field l 'range 'end)])
                 (define (offset p)
                   (let loop ([i 0] [line 0])
                     (if (= line (field p 'line))
                         (+ i (field p 'character))
                         (loop (+ i 1) (if (char=? (string-ref text i) #\newline) (+ line 1) line)))))
                 (list (path-last (uri->path uri)) (+ 1 (field start 'line)) (substring text (offset start) (offset end)))))
             (vector->list locations)))
      locations))

(define (definitions c uri text needle k)
  (places (at-position c uri text "textDocument/definition" needle k) '()))

(define (hover-text c uri text needle k)
  (field (at-position c uri text "textDocument/hover" needle k) 'contents 'value))

(define (lines . strings) (format "~{~a~^\n~}" strings))

(define (signatures c uri text needle k)
  (let ([help (at-position c uri text "textDocument/signatureHelp" needle k)])
    (if (pair? help)
        (list (map (lambda (s) (field s 'label)) (vector->list (field help 'signatures)))
              (field help 'activeSignature) (field help 'activeParameter))
        help)))

(define (references c uri text needle k)
  (at-position c uri text "textDocument/references" needle k (list 'context (cons 'includeDeclaration #t))))

(define (messages c uri)
  (let ([ps (publications c uri)])
    (if (null? ps)
        'unpublished
        (map (lambda (d) (field d 'message)) (vector->list (field (car (last-pair ps)) 'diagnostics))))))

(define-syntax with-server
  (syntax-rules ()
    [(_ (c p name entries) body ...)
     (let* ([p (make-project name entries)] [c (start-server)])
       (dynamic-wind
         (lambda ()
           (initialize! c '((general (positionEncodings . #("utf-32")))) (list (path->uri (project-root p)))))
         (lambda () body ...)
         (lambda () (stop-server! c) (remove-project! p))))]))

(define (open! c p name)
  (let ([uri (path->uri (project-file p name))] [text (read-file (project-file p name))])
    (open-document! c uri 1 text)
    (values uri text)))

(test "a name a language exports under another leads to its definition, and hover shows its library, form and comments"
  (with-server (c p "languages-definition" prefixed-project)
    (let-values ([(uri text) (open! c p "src/drawing/board.sls")] [(plain-uri plain-text) (open! c p "src/plain.sls")])
      (sync c)
      (check-equal? '() (messages c uri))
      (check-equal? '() (messages c plain-uri))
      (check-equal? '(("shapes.sls" 5 "area")) (definitions c uri text "shapes:area" 3))
      (check-equal? '(("shapes.sls" 7 "twice")) (definitions c uri text "shapes:twice" 3))
      (check-equal? '(("shapes.sls" 2 "(define-record-type point (fields x y))")) (definitions c uri text "shapes:point-x" 3))
      (check-equal? '(("board.sls" 4 "p")) (definitions c uri text "p)))" 0))
      (check-equal? '(("shapes.sls" 1 "")) (definitions c uri text "(shapes)" 2))
      (check-equal? '(("board.sls" 4 "draw")) (definitions c plain-uri plain-text "board:draw" 3))
      (let ([area (hover-text c uri text "shapes:area" 3)])
        (check (contains? "in (shapes)" area))
        (check (contains? "(define (area p)" area))
        (check (contains? "The area of the rectangle" area)))
      (check (contains? "display" (hover-text c uri text "display (" 2)))
      (check-equal? 'null (at-position c uri text "textDocument/hover" "#!prefixed" 4)))))

(test "a definition the language makes, with no place in the file, is the file's library's and is at its language line"
  (with-server (c p "languages-made"
                 (list (language-configuration "src" (chez-lang-source) (chez-lang-test-languages))
                       (cons "src/note.sls" "#!test/doc\n\"text\"\n")
                       (cons "src/reader.sls" "#!test/doc\n(import (prefix (note) note:))\nnote:doc\n")))
    (let-values ([(uri text) (open! c p "src/reader.sls")])
      (sync c)
      (check-equal? '() (messages c uri))
      (check (contains? "variable in (note)" (hover-text c uri text "note:doc" 5)))
      (check-equal? '(("note.sls" 1 "#!test/doc")) (definitions c uri text "note:doc" 5)))))

(test "references of a definition include its uses under the exported name, in files that are open and in files that are not"
  (with-server (c p "languages-references" prefixed-project)
    (let-values ([(uri text) (open! c p "src/shapes.sls")])
      (sync c)
      (check-equal? '(("board.sls" 5 "shapes:area") ("shapes.sls" 5 "area"))
        (places (references c uri text "area p)" 1) '()))
      (check-equal? '(("plain.sls" 4 "shapes:double") ("shapes.sls" 9 "double"))
        (places (references c uri text "double" 1) '()))
      (check-equal? '(("board.sls" 5 "shapes:twice") ("shapes.sls" 7 "twice"))
        (places (references c uri text "twice" 1) '())))
    (let-values ([(uri text) (open! c p "src/drawing/board.sls")])
      (sync c)
      (check-equal? '(("board.sls" 5 "shapes:area") ("shapes.sls" 5 "area"))
        (places (references c uri text "shapes:area" 1) '())))))

(test "an open file's unsaved text is read in place of the file, under the name of the file"
  (with-server (c p "languages-overlay" prefixed-project)
    (let-values ([(shapes-uri shapes-text) (open! c p "src/shapes.sls")] [(uri text) (open! c p "src/drawing/board.sls")]
                 [(plain-uri plain-text) (open! c p "src/plain.sls")])
      (sync c)
      (check-equal? '() (messages c plain-uri))
      (let ([edited (string-append "#!prefixed\n(define (grown) 2)\n"
                      (substring shapes-text 11 (string-length shapes-text)))]
            [user "#!prefixed\n(import (shapes))\n(define (draw p) (shapes:grown) (shapes:area p))\n"])
        (change-document! c shapes-uri 2 (full-change edited))
        (change-document! c uri 2 (full-change user))
        (sync c)
        (check-equal? '() (messages c uri))
        (check-equal? '() (messages c plain-uri))
        (check-equal? '(("shapes.sls" 2 "grown"))
          (places (at-position c uri user "textDocument/definition" "shapes:grown" 3) (list (cons shapes-uri edited))))
        (check-equal? '(("shapes.sls" 6 "area"))
          (places (at-position c uri user "textDocument/definition" "shapes:area" 3) (list (cons shapes-uri edited))))
        (change-document! c shapes-uri 3 (full-change "#!prefixed\n(define (area p) p)\n"))
        (sync c)
        (check-equal? '("attempt to reference unbound identifier shapes:grown") (messages c uri))
        (close-document! c shapes-uri)
        (change-document! c uri 3 (full-change text))
        (sync c)
        (check-equal? '() (messages c uri))
        (check-equal? '() (messages c plain-uri))))))

;; Its path in an analysis is the link's, so only its name tells that the
;; open document is the library.
(test "an open library in a language, behind a linked directory and read by no analysis yet, is imported with its unsaved text"
  (with-server (c p "languages-overlay-new" (append prefixed-project (list (cons "src/fresh.sls" "#!prefixed\n(define old 1)\n"))))
    (system (format "cd '~a' && mv src real && ln -s real src" (project-root p)))
    (let-values ([(uri text) (open! c p "src/drawing/board.sls")] [(fresh-uri fresh-text) (open! c p "src/fresh.sls")])
      (change-document! c fresh-uri 2 (full-change "#!prefixed\n(define unsaved 1)\n"))
      (sync c)
      (change-document! c uri 2 (full-change "#!prefixed\n(import (fresh))\n(define (draw p) fresh:unsaved)\n"))
      (sync c)
      (check-equal? '() (messages c uri)))))

(test "a library reached through a link is known by the link's name"
  (with-server (c p "languages-linked"
                 (append prefixed-project
                   (list (cons "elsewhere/geometry.sls" "#!prefixed\n(import (shapes))\n(define (volume p) (shapes:area p))\n")
                         (cons "src/user.sls" "#!prefixed\n(import (solids))\n(define (f p) (solids:volume p))\n"))))
    (system (format "cd '~a' && ln -s ../elsewhere/geometry.sls src/solids.sls && mv src real && ln -s real src" (project-root p)))
    (let-values ([(uri text) (open! c p "elsewhere/geometry.sls")] [(shapes-uri shapes-text) (open! c p "src/shapes.sls")]
                 [(user-uri user-text) (open! c p "src/user.sls")])
      (sync c)
      (for-each (lambda (u) (check-equal? (list u '()) (list u (messages c u)))) (list uri shapes-uri user-uri))
      (check-equal? '(("shapes.sls" 5 "area")) (definitions c uri text "shapes:area" 3))
      (check (contains? "in (solids)" (hover-text c uri text "volume" 1)))
      (check-equal? '(("solids.sls" 3 "volume")) (definitions c user-uri user-text "solids:volume" 3)))))

(test "an error with no place in a file in a language is at its whole language line, and shows the file's forms as written"
  (with-server (c p "languages-line-range"
                 (append prefixed-project
                   (list (cons "src/failing/lang.sls"
                               "(library (failing lang) (export language) (import (chezscheme) (lang reader) (lang language))
  (define language (make-s-exp-language default-readtable (read-mode chez) '((chezscheme) (failing)) 'failing-body)))\n")
                         (cons "src/failing.sls"
                               "(library (failing) (export failing-body) (import (chezscheme))
  (define-syntax failing-body (lambda (x) (syntax-violation #f \"no body\" x))))\n")
                         (cons "src/a.sls" "#!failing\n(define (f) 1)\n")
                         (cons "src/b.sls" "#!no/such\n(define (f) 1)\n"))))
    (let-values ([(a-uri a) (open! c p "src/a.sls")] [(b-uri b) (open! c p "src/b.sls")])
      (sync c)
      (check-equal? '("no body (failing-body (a) (define (f) 1))") (messages c a-uri))
      (for-each
        (lambda (uri)
          (let ([range (field (vector-ref (field (car (last-pair (publications c uri))) 'diagnostics) 0) 'range)])
            (check-equal? '(0 0 0 9)
              (list (field range 'start 'line) (field range 'start 'character) (field range 'end 'line) (field range 'end 'character)))))
        (list a-uri b-uri)))))

(test "a definition in the wrong place is reported in its file, and not in the library whose macro met it, when an edit puts it there"
  (with-server (c p "languages-misplaced" (append prefixed-project splicing-language
                                            (list (cons "src/late.sls" "#!splicing\n(define (early) 1)\n(display (early))\n"))))
    (let-values ([(uri text) (open! c p "src/late.sls")])
      (sync c)
      (check-equal? '() (messages c uri))
      (change-document! c uri 2 (full-change (string-append text "(define (late b) b)\n")))
      (sync c)
      (let ([found (field (car (last-pair (publications c uri))) 'diagnostics)])
        (check-equal? 1 (vector-length found))
        (check (contains? "invalid context for definition" (field (vector-ref found 0) 'message)))
        (check-equal? '(3 9) (list (field (vector-ref found 0) 'range 'start 'line) (field (vector-ref found 0) 'range 'start 'character))))
      (check-equal? 'unpublished (messages c (path->uri (project-file p "src/splicing.sls")))))))

(define (completion-items c uri text needle k)
  (vector->list (field (at-position c uri text "textDocument/completion" needle k) 'items)))

(define (completion-labels c uri text needle k)
  (map (lambda (i) (field i 'label)) (completion-items c uri text needle k)))

(test "completion in a file in a language offers what the language gives it, and nothing of what surrounds it"
  (with-server (c p "languages-completion"
                 (list (language-configuration "src" (chez-lang-source) (chez-lang-test-languages))
                       (cons "src/lines.sls" "#!test/lines\nmine\n")))
    (let-values ([(uri text) (open! c p "src/lines.sls")])
      (sync c)
      (check-equal? '("doc" "line" "lines-begin") (list-sort string<? (completion-labels c uri text "mine" 0))))))

(define (workspace-symbol c name)
  (let ([s (find (lambda (s) (equal? (field s 'name) name))
                 (vector->list (response-result (request c "workspace/symbol" (list (cons 'query name))))))])
    (list (field s 'name) (field s 'kind))))

(define (without-root p s)
  (let* ([root (project-root p)] [n (string-length root)])
    (let loop ([i 0])
      (cond
        [(> (+ i n) (string-length s)) s]
        [(string=? (substring s i (+ i n)) root)
         (string-append (substring s 0 i) "ROOT" (substring s (+ i n) (string-length s)))]
        [else (loop (+ i 1))]))))

(test "a procedure a language wraps shows its parameters and documentation in its file and in one that imports it"
  (with-server (c p "languages-wrapped" wrapping-project)
    (let-values ([(uri text) (open! c p "src/user.sls")])
      (define (hover needle) (without-root p (hover-text c uri text needle 1)))
      (sync c)
      (check-equal? '() (messages c uri))
      (check-equal?
        (lines "(insert! buffer position . contents)" "" "variable in (text)" ""
          "(define (insert! buffer position . contents) ..." "" "Leaves the point where it was." ""
          "Puts the contents at the position." "" "defined at ROOT/src/text.sls:3")
        (hover "insert!"))
      (check-equal?
        (lines "(go buffer)" "(go buffer count)" "" "variable in (text)" ""
          "(define (go buffer [count 1])" "  \"Moves by count.\"" "  (list buffer count))" "" "defined at ROOT/src/text.sls:10")
        (hover "go b 2"))
      (check-equal?
        (lines "limit" "" "variable in (text)" "" "(define limit (max 1 2))" "" "defined at ROOT/src/text.sls:16")
        (hover "limit"))
      (check-equal?
        (lines "index" "" "variable in (text)" "" "(define-task (index files emit) (for-each emit files))" ""
          "defined at ROOT/src/text.sls:20")
        (hover "index"))
      (check-equal? '(("(insert! buffer position . contents)") 0 1) (signatures c uri text "(insert! b 0" 12))
      (check-equal? '(("(go buffer)" "(go buffer count)") 1 1) (signatures c uri text "(go b 2" 7))
      (check-equal? '(("(pick a)" "(pick a b)") 1 1) (signatures c uri text "(pick 1 2" 9))
      (check-equal? 'null (signatures c uri text "(index '() b" 11)))
    (let-values ([(uri text) (open! c p "src/text.sls")])
      (sync c)
      (check-equal?
        (lines "(insert! buffer position . contents)" "" "definition in (text)" ""
          "(define (insert! buffer position . contents) ..." "" "Leaves the point where it was." ""
          "Puts the contents at the position." "" "defined at ROOT/src/text.sls:3")
        (without-root p (hover-text c uri text "insert! b 0" 1)))
      (check-equal? '(("(insert! buffer position . contents)") 0 0) (signatures c uri text "(insert! b 0" 9))
      (let ([items (completion-items c uri text "insert! b 0" 0)])
        (check-equal? '((3 "(insert! buffer position . contents)") (3 "(go buffer) | (go buffer count)") (3 "(save path)") (6 #f) (6 #f))
          (map (lambda (name)
                 (let ([i (find (lambda (i) (equal? (field i 'label) name)) items)]) (list (field i 'kind) (field i 'detail))))
               '("insert!" "go" "save" "limit" "index"))))
      (check-equal? '(("insert!" 12) ("go" 12) ("pick" 12) ("limit" 13) ("save" 12) ("index" 13) ("local-use" 12))
        (map (lambda (s) (list (field s 'name) (field s 'kind)))
             (vector->list (response-result
                             (request c "textDocument/documentSymbol" (list (cons 'textDocument (list (cons 'uri uri)))))))))
      (check-equal? '("insert!" 12) (workspace-symbol c "insert!"))
      (close-document! c uri)
      (sync c)
      (check-equal? '("insert!" 12) (workspace-symbol c "insert!")))))

(test "a language changed on disk is read again"
  (with-server (c p "languages-changed" prefixed-project)
    (let-values ([(uri text) (open! c p "src/drawing/board.sls")])
      (sync c)
      (let* ([macro (cdr (assoc "src/prefixed.sls" prefixed-project))] [at (offset-of macro "~a:~a")]
             [edited "#!prefixed\n(import (shapes))\n(define (draw p) (shapes/area p))\n"])
        (write-project-file! p "src/prefixed.sls"
          (string-append (substring macro 0 at) "~a/~a" (substring macro (+ at 5) (string-length macro))))
        (change-document! c uri 2 (full-change edited))
        (sync c)
        (check-equal? '() (messages c uri))
        (check-equal? '(("shapes.sls" 5 "area")) (definitions c uri edited "shapes/area" 3))))))

;; A worker that has analysed the file before holds the language and does
;; not read it again, so the edits come before the change.
(define (check-language-change name file broken how message)
  (with-server (c p name prefixed-project)
    (let-values ([(uri text) (open! c p "src/drawing/board.sls")]
                 [(changed) (path->uri (project-file p file))])
      (when (eq? how 'unsaved) (open! c p file))
      (sync c)
      (change-document! c uri 2 (full-change (string-append text "\n")))
      (sync c)
      (change-document! c uri 3 (full-change (string-append text "\n\n")))
      (sync c)
      (check-equal? (list name how '()) (list name how (messages c uri)))
      (if (eq? how 'unsaved)
          (change-document! c changed 2 (full-change broken))
          (begin
            (write-project-file! p file broken)
            (notify c "workspace/didChangeWatchedFiles"
              (list (cons 'changes (vector (list (cons 'uri changed) (cons 'type 2))))))))
      (sync c)
      (check-equal? (list name how 1 #t)
        (list name how (length (messages c uri)) (exists (lambda (m) (contains? message m)) (messages c uri))))
      (if (eq? how 'unsaved)
          (close-document! c changed)
          (begin
            (write-project-file! p file (cdr (assoc file prefixed-project)))
            (notify c "workspace/didChangeWatchedFiles"
              (list (cons 'changes (vector (list (cons 'uri changed) (cons 'type 2))))))))
      (sync c)
      (check-equal? (list name how '()) (list name how (messages c uri))))))

(define broken-language "(library (prefixed lang) (export language) (import (chezscheme)) (define language (undefined-language)))\n")
(define broken-macros
  "(library (prefixed) (export prefixed-body) (import (chezscheme)) (define-syntax prefixed-body (lambda (x) (syntax-violation #f \"broken macros\" x))))\n")

(test "a language or its macros changed after its file was edited are seen without another edit, on disk and unsaved"
  (check-language-change "languages-changed-reader" "src/prefixed/lang.sls" broken-language 'saved "undefined-language")
  (check-language-change "languages-changed-reader" "src/prefixed/lang.sls" broken-language 'unsaved "undefined-language")
  (check-language-change "languages-changed-macros" "src/prefixed.sls" broken-macros 'saved "broken macros")
  (check-language-change "languages-changed-macros" "src/prefixed.sls" broken-macros 'unsaved "broken macros"))

(test "a file opened while its language's macros have unsaved text is read with that text"
  (with-server (c p "languages-changed-before" prefixed-project)
    (let-values ([(macros-uri macros) (open! c p "src/prefixed.sls")])
      (change-document! c macros-uri 2 (full-change broken-macros))
      (sync c)
      (let-values ([(uri text) (open! c p "src/drawing/board.sls")])
        (sync c)
        (check-equal? '(#t) (map (lambda (m) (contains? "broken macros" m)) (messages c uri)))))))

(test "a file that does not read is still analysed in its language"
  (with-server (c p "languages-unread" prefixed-project)
    (let-values ([(uri text) (open! c p "src/shapes.sls")])
      (sync c)
      (let ([broken "#!prefixed\n(define-syntax only-here (syntax-rules () [(_) 1]))\n(define (first-one) (undefined-yet))\n(define (h alpha)\n  (let ([beta 1])\n    (+ a"])
        (change-document! c uri 2 (full-change broken))
        (sync c)
        (check (exists (lambda (m) (contains? "unexpected end-of-file" m)) (messages c uri)))
        (let ([labels (completion-labels c uri broken "(+ a" 4)])
          (check (member "alpha" labels))
          (check (member "assertion-violation" labels)))
        (for-each
          (lambda (name) (check (member name (completion-labels c uri broken "(+ a" 3))))
          '("beta" "first-one" "only-here" "prefixed-body" "car"))))))

(test "a language that raises, exits or never ends is reported, and the server goes on"
  (with-server (c p "languages-escaping"
                 (append (cons (cons ".cz" (string-append (cdar prefixed-project) "(worker (timeout 2))\n")) (cdr prefixed-project))
                   (list (cons "src/escaping/lang.sls"
                               "(library (escaping lang)
  (export language)
  (import (chezscheme) (lang language))
  (define language
    (make-parser-language
      (lambda (port sfd)
        (let ([what (read port)])
          (case what [(raise) (raise 'thrown)] [(exit) (exit 3)] [else (let loop () (loop))])))
      '((chezscheme)) 'begin)))
")
                         (cons "src/a.sls" "#!escaping\nraise\n")
                         (cons "src/b.sls" "#!escaping\nexit\n")
                         (cons "src/c.sls" "#!escaping\nloop\n")
                         (cons "src/d.sls" "#!prefixed\n(import (shapes))\n(define (f p) (shapes:area p) (car p p))\n"))))
    (let-values ([(a-uri a) (open! c p "src/a.sls")] [(b-uri b) (open! c p "src/b.sls")] [(c-uri c-text) (open! c p "src/c.sls")])
      (await-message c (lambda (m) (and (equal? (field m 'params 'uri) c-uri)
                                        (exists (lambda (d) (contains? "could not check" (field d 'message)))
                                                (vector->list (field m 'params 'diagnostics)))))
        60)
      (check-equal? '("non-condition value thrown was raised") (messages c a-uri))
      (check (exists (lambda (m) (contains? "called exit with 3" m)) (messages c b-uri)))
      (let-values ([(uri text) (open! c p "src/d.sls")])
        (await-message c (lambda (m) (and (equal? (field m 'params 'uri) uri)
                                          (positive? (vector-length (field m 'params 'diagnostics)))))
          60)
        (check-equal? '(("shapes.sls" 5 "area")) (definitions c uri text "shapes:area" 3))))))

(test "a definition private to a file in a language is renamed in it, and one other files use under another name is refused"
  (with-server (c p "languages-rename"
                 (append prefixed-project (list (cons "main.sps" "#!prefixed\n(define (own n) n)\n(display (own 1))\n"))))
    (let-values ([(uri text) (open! c p "main.sps")] [(shapes-uri shapes-text) (open! c p "src/shapes.sls")])
      (sync c)
      (let ([edit (at-position c uri text "textDocument/rename" "own n" 1 (cons 'newName "mine"))])
        (check-equal? 1 (length (field edit 'changes)))
        (check-equal? '("mine" "mine") (map (lambda (e) (field e 'newText)) (vector->list (cdar (field edit 'changes))))))
      (let ([r (request c "textDocument/rename"
                 (list (cons 'textDocument (list (cons 'uri shapes-uri))) (cons 'position (position shapes-text "area p)" 1))
                       (cons 'newName "surface")))])
        (check (contains? "alias" (field r 'error 'message)))))))

(test "formatting leaves the language line as written"
  (with-server (c p "languages-formatting" (cons (cons "src/loose.sls" "#!at-exp   prefixed  \n(define (f x)\n(g x))\n") prefixed-project))
    (let-values ([(uri text) (open! c p "src/loose.sls")])
      (let ([edits (response-result
                     (request c "textDocument/formatting"
                       (list (cons 'textDocument (list (cons 'uri uri))) (cons 'options '((tabSize . 2) (insertSpaces . #t))))))])
        (check-equal? '((2 0 2 0 "  "))
          (map (lambda (e)
                 (list (field e 'range 'start 'line) (field e 'range 'start 'character)
                       (field e 'range 'end 'line) (field e 'range 'end 'character) (field e 'newText)))
               (vector->list edits)))))))

(define noted-project
  (append
    (list (language-configuration "src" (chez-lang-source)))
    noted-language
    (list
      (cons "src/greet.sls" "#!noted\n(named greet)\n(define (hello) 1)\n")
      (cons "src/other.sls" "#!noted\n(named wrong)\n(define (h) 1)\n")
      (cons "loose.ss" "#!noted\n(named loose)\n(define (f) 1)\n(f)\n")
      (cons "script.ss" "#!noted
(define (go) (shout 1))
(named tally
  (import (greet))
  (define (bump n) (+ n (hello))))
(import (tally))
(bump (go))
"))))

(test "a file a language calls a script is analysed form by form with the script's names, and one its forms name is that library"
  (with-server (c p "lsp-languages-noted" noted-project)
    (for-each
      (lambda (name)
        (open-document! c (path->uri (project-file p name)) 1 (read-file (project-file p name))))
      '("script.ss" "loose.ss" "src/greet.sls" "src/other.sls"))
    (sync c)
    (let* ([script (path->uri (project-file p "script.ss"))] [text (read-file (project-file p "script.ss"))])
      (check-equal? '() (messages c script))
      (check-equal? '() (messages c (path->uri (project-file p "loose.ss"))))
      (check-equal? '() (messages c (path->uri (project-file p "src/greet.sls"))))
      (check-equal? '("this file is found by another name wrong") (messages c (path->uri (project-file p "src/other.sls"))))
      (check-equal? '(("script.ss" 5 "bump")) (definitions c script text "(bump (go" 1))
      (check-equal? '(("greet.sls" 3 "hello")) (definitions c script text "(hello" 1))
      (check (contains? "(define (bump n)" (hover-text c script text "(bump (go" 1)))
      (check-equal? '(("(bump n)") 0 0) (signatures c script text "(bump (go" 6))
      (check (exists (lambda (i) (string=? (field i 'label) "hello"))
               (vector->list (field (at-position c script text "textDocument/completion" "(hello))" 3) 'items)))))))

(test-exit)
