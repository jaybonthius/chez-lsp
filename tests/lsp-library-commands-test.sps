(import (chezscheme) (check) (hazards) (lsp-client) (programs) (analysis path) (analysis posix))

;; git's global ignore file is found under these, so no user's own file
;; reaches the servers these tests start.
(putenv "HOME" (format "/tmp/cz-commands-home-~a" (process-id)))
(putenv "XDG_CONFIG_HOME" (format "/tmp/cz-commands-home-~a/.config" (process-id)))

(define importer "(import (chezscheme) (far))\n(far)\n")

(define cz "(root)\n(library-directories (command \"./folders.sh\"))\n")

(define prints-far "echo '(library-directories \"far\")'")

;; The scripts keep their files hidden, so that they are none of the
;; project's own, and so is far, a repository of its own.
(define (command-project name script . more)
  (let ([p (make-project name
             (append more
               (list (cons ".cz" cz) (cons "main.sps" importer)
                     (cons "far/.git/HEAD" "ref: refs/heads/main\n")
                     (cons "far/far.sls" "(library (far) (export far) (import (chezscheme)) (define (far) 1))\n"))))])
    (behave! p script)
    p))

(define (behave! p script)
  (write-project-file! p "folders.sh" (string-append "#!/bin/sh\necho run >> .runs\n" script "\n"))
  (chmod (project-file p "folders.sh") #o755))

(define (runs p)
  (if (file-exists? (project-file p ".runs"))
      (call-with-input-file (project-file p ".runs")
        (lambda (in) (let loop ([n 0]) (if (eof-object? (get-line in)) n (loop (+ n 1))))))
      0))

(define (uri-of p name) (path->uri (project-file p name)))

(define (open! c p name)
  (open-document! c (uri-of p name) 1 (call-with-input-file (project-file p name) get-string-all)))

(define (messages c p name)
  (let ([ps (publications c (uri-of p name))])
    (if (null? ps)
        'unpublished
        (map (lambda (d) (field d 'message)) (vector->list (field (car (last-pair ps)) 'diagnostics))))))

(define (definition-names c p name line)
  (let ([r (response-result
             (request c "textDocument/definition"
               (list (list 'textDocument (cons 'uri (uri-of p name)))
                     (list 'position (cons 'line line) (cons 'character 1)))))])
    (if (vector? r) (map (lambda (l) (path-last (uri->path (field l 'uri)))) (vector->list r)) r)))

(define (with-server p run)
  (let ([c (start-server)])
    (dynamic-wind void (lambda () (run c)) (lambda () (stop-server! c) (remove-project! p)))))

(test "files opened together and a workspace to be indexed share one run, whose directories resolve their imports, and a save runs nothing"
  (let ([p (command-project "lsp-command-once" (string-append "sleep 0.5\n" prints-far) (cons "a.sps" importer) (cons "b.sps" importer))])
    (with-server p
      (lambda (c)
        (initialize! c '() (list (path->uri (project-root p))))
        (for-each (lambda (name) (open! c p name)) '("main.sps" "a.sps" "b.sps"))
        (sync c)
        (check-equal? 1 (runs p))
        (check-equal? '(() () ()) (map (lambda (name) (messages c p name)) '("main.sps" "a.sps" "b.sps")))
        (check-equal? '("far.sls") (definition-names c p "main.sps" 1))
        (write-project-file! p "a.sps" (string-append importer "(far)\n"))
        (change-document! c (uri-of p "a.sps") 2 (full-change (string-append importer "(far)\n")))
        (notify c "textDocument/didSave" (list (list 'textDocument (cons 'uri (uri-of p "a.sps")))))
        (sync c)
        (let ([analyses (analyses-sent c)])
          (check-equal? analyses (analyses-after-polls c 3)))
        (check-equal? 1 (runs p))))))

(test "a library directory that the command prints once a source file is added reaches open documents without a restart"
  (let ([p (command-project "lsp-command-added" "[ -e new.sls ] && echo '(library-directories \"far\")' || echo '(library-directories)'")])
    (with-server p
      (lambda (c)
        (initialize! c '() (list (path->uri (project-root p))))
        (open! c p "main.sps")
        (sync c)
        (check-equal? 1 (length (messages c p "main.sps")))
        (write-project-file! p "new.sls" "(library (new) (export) (import (chezscheme)))\n")
        (analyses-after-polls c 2)
        (check-equal? 2 (runs p))
        (check-equal? '() (messages c p "main.sps"))))))

(test "while a command runs, requests are answered and an edit in another project is analysed"
  (let ([p (command-project "lsp-command-slow" (string-append "while [ ! -e .go ]; do sleep 0.05; done\n" prints-far)
             (cons "a.sps" importer) (cons "b.sps" importer))]
        [other (make-project "lsp-command-other" (list (cons ".cz" "(root)\n") (cons "x.sps" "(import (chezscheme))\n(car '(1))\n")))])
    (with-server p
      (lambda (c)
        (initialize! c '())
        (open! c other "x.sps")
        (sync c)
        (for-each (lambda (name) (open! c p name)) '("main.sps" "a.sps" "b.sps"))
        (check (wait-until 10 (lambda () (= 1 (runs p)))))
        (check (assq 'result (request c "textDocument/documentSymbol" (list (list 'textDocument (cons 'uri (uri-of p "main.sps")))))))
        (change-document! c (uri-of other "x.sps") 2 (full-change "(import (chezscheme))\n(car 1 2)\n"))
        (check
          (await-message c
            (lambda (m) (and (pair? m) (equal? (field m 'params 'uri) (uri-of other "x.sps")) (equal? (field m 'params 'version) 2)
                             (= 1 (vector-length (field m 'params 'diagnostics)))))))
        (check-equal? 'unpublished (messages c p "main.sps"))
        (remove-project! other)
        (write-project-file! p ".go" "")
        (sync c)
        (check-equal? '() (messages c p "main.sps"))
        (check-equal? 1 (runs p))))))

(test "a command that fails is one diagnostic at its entry, the directories are inferred, and it runs again only when the .cz changes"
  (let ([p (command-project "lsp-command-fails" "echo 'the store is empty' >&2\nexit 4"
             (cons "one/near.sls" "(library (near) (export near) (import (chezscheme)) (define (near) 1))\n")
             (cons "two/near.sls" "(library (near) (export near) (import (chezscheme)) (define (near) 2))\n")
             (cons "one/single.sls" "(library (single) (export single) (import (chezscheme)) (define (single) 1))\n")
             (cons "user.sps" "(import (chezscheme) (single))\n(single)\n")
             (cons "both.sps" "(import (chezscheme) (near))\n(near)\n"))])
    (with-server p
      (lambda (c)
        (initialize! c '((textDocument (codeAction (codeActionLiteralSupport (codeActionKind (valueSet . #("quickfix"))))))))
        (for-each (lambda (name) (open! c p name)) '("user.sps" "both.sps"))
        (analyses-after-polls c 3)
        (check-equal? 1 (runs p))
        (check-equal? '("./folders.sh failed with status 4: the store is empty") (messages c p ".cz"))
        (check-equal? '((start (line . 1) (character . 21)) (end (line . 1) (character . 45)))
          (field (vector-ref (field (car (publications c (uri-of p ".cz"))) 'diagnostics) 0) 'range))
        (check-equal? '("single.sls") (definition-names c p "user.sps" 1))
        ;; A second library-directories in the file would be an error.
        (check-equal? '("Exclude one from library inference" "Exclude two from library inference")
          (map (lambda (a) (field a 'title))
               (vector->list
                 (response-result
                   (request c "textDocument/codeAction"
                     (list (list 'textDocument (cons 'uri (uri-of p "both.sps")))
                           (list 'range (list 'start (cons 'line 0) (cons 'character 22)) (list 'end (cons 'line 0) (cons 'character 22)))
                           (list 'context (cons 'diagnostics '#()))))))))
        (behave! p "echo '(library-directories \"one\")'")
        (analyses-after-polls c 2)
        (check-equal? 1 (runs p))
        (write-project-file! p ".cz" (string-append cz "; mended\n"))
        (analyses-after-polls c 3)
        (check-equal? 2 (runs p))
        (check-equal? '() (messages c p ".cz"))))))

(test "a failed command's diagnostic goes when the last document of its project closes"
  (let ([p (command-project "lsp-command-closed" "exit 4" (cons "a.sps" importer))])
    (with-server p
      (lambda (c)
        (initialize! c '())
        (for-each (lambda (name) (open! c p name)) '("main.sps" "a.sps"))
        (sync c)
        (close-document! c (uri-of p "main.sps"))
        (sync c)
        (check-equal? 1 (length (messages c p ".cz")))
        (close-document! c (uri-of p "a.sps"))
        (sync c)
        (check-equal? '() (messages c p ".cz"))))))

(define (sleepers p)
  (filter (lambda (pid) (string=? (project-root p) (or (guard (e [(posix-error? e) #f]) (real-path (format "/proc/~a/cwd" pid))) "")))
    (processes-matching "sleep 65[12]")))

(test "a command that runs when the server ends is killed"
  (for-each
    (lambda (end!)
      (let ([p (command-project "lsp-command-ends" "sleep 651 &\nsleep 652")])
        (with-server p
          (lambda (c)
            (initialize! c '())
            (open! c p "main.sps")
            (check (wait-until 5 (lambda () (= 2 (length (sleepers p))))))
            (end! c)
            (await-exit c)
            (check (wait-until 5 (lambda () (null? (sleepers p)))))))))
    (list (lambda (c) (request c "shutdown" 'null) (notify c "exit" 'null)) close-client-input!)))

(define linter (string-append (current-directory) "/build/bin/czlint.so"))

(define (lint p . arguments)
  (let ([r (run-program linter (append arguments (list (project-root p))) "/" 60)])
    (list (exit-status-code (program-status r)) (utf8->string (program-output r)) (utf8->string (program-error-output r)))))

(test "czlint runs a project's command once and reports its failure at its entry"
  (let ([p (command-project "lint-command" prints-far (cons "a.sps" importer))])
    (check-equal? '(0 "" "") (lint p))
    (check-equal? 1 (runs p))
    (behave! p "echo no >&2\nexit 3")
    (write-project-file! p "main.sps" "(import (chezscheme))\n(display 1)\n")
    (delete-file (project-file p "a.sps"))
    (let ([note "czlint: note: library-directories is ignored: ./folders.sh failed with status 3: no\n"])
      (check-equal? (list 1 (format "~a:2:22: error: ./folders.sh failed with status 3: no [configuration-error]\n" (project-file p ".cz")) note)
        (lint p))
      (check-equal? (list 0 note) (let ([r (lint p "--print-layout")]) (list (car r) (caddr r)))))
    (check-equal? 3 (runs p))
    (write-project-file! p "main.sps" "(import (chezscheme))\n(define-syntax m (lambda (x) (exit 7)))\n(m)\n")
    (check-equal? 2 (car (lint p)))
    (remove-project! p)))

(test "the help of both programs says that a project's command is run"
  (for-each
    (lambda (program)
      (let ([r (run-program (format "~a/build/bin/~a.so" (current-directory) program) '("--help") "/" 20)])
        (check-equal? 0 (exit-status-code (program-status r)))
        (check (let ([help (utf8->string (program-output r))] [entry "(command \"PROGRAM\" \"ARGUMENT\" ...)"])
                 (let loop ([i 0])
                   (and (<= (+ i (string-length entry)) (string-length help))
                        (or (string=? entry (substring help i (+ i (string-length entry)))) (loop (+ i 1)))))))))
    '("czlsp" "czlint")))

(test-exit)
