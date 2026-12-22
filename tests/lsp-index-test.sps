(import (chezscheme) (check) (hazards) (lsp-client) (analysis path) (analysis posix))

;; git's global ignore file is found under these, so no user's own file
;; reaches the servers these tests start.
(putenv "HOME" (format "/tmp/cz-index-home-~a" (process-id)))
(putenv "XDG_CONFIG_HOME" (format "/tmp/cz-index-home-~a/.config" (process-id)))

(define (read-file path) (call-with-input-file path get-string-all))

(define layered-project
  (list (cons ".cz" "(root)\n")
        (cons "lib/a.sls" "(library (lib a) (export x) (import (chezscheme)) (define x 1))\n")
        (cons "lib/b.sls" "(library (lib b) (export x y) (import (chezscheme) (lib a)) (define y 2))\n")
        (cons "lib/c.sls" "(library (lib c) (export z) (import (chezscheme) (lib b)) (define z (+ x y)))\n")
        (cons "lib/d.sls" "(library (lib d) (export w) (import (chezscheme)) (define w 4))\n")
        (cons "main.sps" "(import (chezscheme) (lib c))\n(display z)\n")))

(define (index-state c library)
  (response-result (request c "czlsp/test/index" (list (cons 'library library)))))

(define (names paths) (map path-last (vector->list paths)))

(test "indexing summarises every file of the workspace, and the importers of a library include those through re-exports"
  (let* ([p (make-project "index-closure" layered-project)] [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (let ([state (index-state c (project-file p "lib/a.sls"))])
      (check-equal? #t (field state 'complete))
      (check-equal? '("a.sls" "b.sls" "c.sls" "d.sls" "main.sps") (names (field state 'files)))
      (check-equal? '("b.sls" "c.sls" "main.sps") (names (field state 'importers))))
    (check-equal? '("main.sps") (names (field (index-state c (project-file p "lib/c.sls")) 'importers)))
    (check-equal? '() (names (field (index-state c (project-file p "lib/d.sls")) 'importers)))
    (stop-server! c)
    (remove-project! p)))

(test "a file created or changed on disk is indexed again without any event from the client"
  (let* ([p (make-project "index-poll" layered-project)] [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (write-project-file! p "lib/e.sls" "(library (lib e) (export v) (import (chezscheme) (lib d)) (define v w))\n")
    (write-project-file! p "lib/c.sls" "(library (lib c) (export z) (import (chezscheme) (lib b) (lib d)) (define z (+ x y w)))\n")
    (check (wait-until 20
             (lambda ()
               (sync c)
               (equal? '("c.sls" "e.sls" "main.sps") (names (field (index-state c (project-file p "lib/d.sls")) 'importers))))))
    (stop-server! c)
    (remove-project! p)))

(test "a directory created on disk is walked, and a file created deep in the workspace is indexed, without any event from the client"
  (let* ([p (make-project "index-poll-directories" (cons (cons "deep/er/still/x.sls" "(library (x) (export) (import (chezscheme)))\n") layered-project))]
         [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (write-project-file! p "lib/sub/f.sls" "(library (lib sub f) (export) (import (chezscheme)))\n")
    (write-project-file! p "deep/er/still/y.sls" "(library (y) (export) (import (chezscheme)))\n")
    (check (wait-until 20
             (lambda ()
               (sync c)
               (let ([files (names (field (index-state c (project-file p "lib/d.sls")) 'files))])
                 (and (member "f.sls" files) (member "y.sls" files) #t)))))
    (stop-server! c)
    (remove-project! p)))

(define (symbol-names c query)
  (map (lambda (s) (field s 'name)) (vector->list (response-result (request c "workspace/symbol" (list (cons 'query query)))))))

(test "a file that did not read is indexed again once it is changed on disk, without any event from the client"
  (let* ([p (make-project "index-unread"
              (list (cons ".cz" "(root)\n")
                    (cons "lib/bad.sls" "(library (lib bad) (export qq) (import (chezscheme)) (define qq 1)\n")
                    (cons "lib/good.sls" "(library (lib good) (export gg) (import (chezscheme)) (define gg 1))\n")))]
         [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (write-project-file! p "lib/bad.sls" "(library (lib bad) (export qqnew) (import (chezscheme)) (define qqnew 1))\n")
    (write-project-file! p "lib/good.sls" "(library (lib good) (export ggnew) (import (chezscheme)) (define ggnew 1))\n")
    (check (wait-until 20 (lambda () (sync c) (equal? '("ggnew") (symbol-names c "ggnew")))))
    (check (wait-until 20 (lambda () (sync c) (equal? '("qqnew") (symbol-names c "qqnew")))))
    (stop-server! c)
    (remove-project! p)))

(define (server-request-named c method)
  (await-message c (lambda (m) (and (pair? m) (equal? (field m 'method) method) (field m 'id)))))

(test "a client that watches files gets watchers registered, and its events update the index"
  (let* ([p (make-project "index-watch" layered-project)] [c (start-server)])
    (initialize! c '((workspace (didChangeWatchedFiles (dynamicRegistration . #t)))) (list (path->uri (project-root p))))
    (let ([r (server-request-named c "client/registerCapability")])
      (let ([watchers (field (vector-ref (field r 'params 'registrations) 0) 'registerOptions 'watchers)])
        (check (exists (lambda (w) (equal? (field w 'globPattern) "**/*.sls")) (vector->list watchers)))
        (check (exists (lambda (w) (equal? (field w 'globPattern) "**/.cz")) (vector->list watchers))))
      (respond-to! c (field r 'id) 'null))
    (sync c)
    (write-project-file! p "lib/c.sls" "(library (lib c) (export z) (import (chezscheme) (lib b) (lib d)) (define z (+ x y w)))\n")
    (notify c "workspace/didChangeWatchedFiles"
      (list (cons 'changes (vector (list (cons 'uri (path->uri (project-file p "lib/c.sls"))) (cons 'type 2))))))
    (sync c)
    (check-equal? '("c.sls" "main.sps") (names (field (index-state c (project-file p "lib/d.sls")) 'importers)))
    (stop-server! c)
    (remove-project! p)))

(test "a saved document is read again from disk, without a watched-file event"
  (let* ([p (make-project "index-save" layered-project)] [c (start-server)])
    (initialize! c '((workspace (didChangeWatchedFiles (dynamicRegistration . #t)))) (list (path->uri (project-root p))))
    (let ([r (server-request-named c "client/registerCapability")])
      (respond-to! c (field r 'id) 'null))
    (sync c)
    (let ([uri (path->uri (project-file p "lib/c.sls"))]
          [text "(library (lib c) (export z) (import (chezscheme) (lib b) (lib d)) (define z (+ x y w)))\n"])
      (open-document! c uri 1 (call-with-input-file (project-file p "lib/c.sls") get-string-all))
      (change-document! c uri 2 (full-change text))
      (write-project-file! p "lib/c.sls" text)
      (notify c "textDocument/didSave" (list (cons 'textDocument (list (cons 'uri uri)))))
      (sync c)
      (check-equal? '("c.sls" "main.sps") (names (field (index-state c (project-file p "lib/d.sls")) 'importers))))
    (stop-server! c)
    (remove-project! p)))

(test "indexing reports its progress on a token the client accepted"
  (let* ([p (make-project "index-progress" layered-project)] [c (start-server)])
    (initialize! c '((window (workDoneProgress . #t))) (list (path->uri (project-root p))))
    (let* ([r (server-request-named c "window/workDoneProgress/create")] [token (field r 'params 'token)])
      (respond-to! c (field r 'id) 'null)
      (let ([end (await-message c (lambda (m) (and (pair? m) (equal? (field m 'method) "$/progress")
                                                   (equal? (field m 'params 'token) token)
                                                   (equal? (field m 'params 'value 'kind) "end"))))])
        (check (find (lambda (m) (and (pair? m) (equal? (field m 'method) "$/progress")
                                      (equal? (field m 'params 'value 'kind) "begin")
                                      (equal? (field m 'params 'value 'cancellable) #t)))
                     (client-received c)))
        (check-equal? "5 files" (field end 'params 'value 'message))))
    (stop-server! c)
    (remove-project! p)))

(test "indexing leaves out the repositories nested in a workspace folder and keeps the project's own submodules"
  (let* ([p (make-project "index-nested"
              (list (cons ".cz" "(root)\n")
                    (cons ".git/HEAD" "ref: refs/heads/main\n")
                    (cons ".gitmodules" "[submodule \"member\"]\n\tpath = member\n")
                    (cons "lib/own.sls" "(library (lib own) (export) (import (chezscheme)))\n")
                    (cons "member/.git" "gitdir: ../.git/modules/member\n")
                    (cons "member/kept.sls" "(library (member kept) (export) (import (chezscheme)))\n")
                    (cons "checkouts/other/.git/HEAD" "ref: refs/heads/main\n")
                    (cons "checkouts/other/repository.sls" "(library (other repository) (export) (import (chezscheme)))\n")
                    (cons "inner/.cz" "(root)\n")
                    (cons "inner/configured.sls" "(library (inner configured) (export) (import (chezscheme)))\n")))]
         [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (check-equal? '("configured.sls" "own.sls" "kept.sls") (names (field (index-state c (project-file p "lib/own.sls")) 'files)))
    (stop-server! c)
    (remove-project! p)))

(test "indexing leaves out what .gitignore files ignore, and walks a directory it reaches again through a link once"
  (let* ([p (make-project "index-ignored"
              (list (cons ".cz" "(root)\n")
                    (cons ".git/HEAD" "ref: refs/heads/main\n")
                    (cons ".gitignore" "# built\n/build/\n*.tmp.sls\n!keep.tmp.sls\n")
                    (cons "build/out.sls" "(library (build out) (export) (import (chezscheme)))\n")
                    (cons "lib/build/kept.sls" "(library (lib build kept) (export) (import (chezscheme)))\n")
                    (cons "lib/scratch.tmp.sls" "(library (lib scratch) (export) (import (chezscheme)))\n")
                    (cons "lib/keep.tmp.sls" "(library (lib keep) (export) (import (chezscheme)))\n")
                    (cons "lib/own.sls" "(library (lib own) (export) (import (chezscheme)))\n")
                    (cons "tools/.gitignore" "generated[0-9].sls\n")
                    (cons "tools/generated1.sls" "(library (tools generated1) (export) (import (chezscheme)))\n")
                    (cons "tools/tool.sls" "(library (tools tool) (export) (import (chezscheme)))\n")))]
         [c (start-server)])
    (system (format "ln -s ~a ~a" (project-root p) (project-file p "lib/loop")))
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (check-equal? '("kept.sls" "keep.tmp.sls" "own.sls" "tool.sls")
      (names (field (index-state c (project-file p "lib/own.sls")) 'files)))
    (stop-server! c)
    (remove-project! p)))

(test "an empty .gitignore holds no rules"
  (let* ([p (make-project "index-empty-gitignore"
              (list (cons ".cz" "(root)\n") (cons ".git/HEAD" "ref: refs/heads/main\n") (cons ".gitignore" "")
                    (cons "lib/own.sls" "(library (lib own) (export) (import (chezscheme)))\n")))]
         [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (check-equal? '("own.sls") (names (field (index-state c (project-file p "lib/own.sls")) 'files)))
    (stop-server! c)
    (remove-project! p)))

(test "the index follows a link that stays inside the project, as the layout does"
  (let* ([p (make-project "index-links"
              (list (cons ".cz" "(root)\n")
                    (cons ".vendored/lib/v.sls" "(library (lib v) (export) (import (chezscheme)))\n")
                    (cons "main.sps" "(import (chezscheme) (lib v))\n")))]
         [c (start-server)])
    (system (format "ln -s '~a' '~a'" (project-file p ".vendored/lib") (project-file p "lib")))
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (check-equal? '("v.sls" "main.sps") (names (field (index-state c (project-file p "lib/v.sls")) 'files)))
    (check-equal? '("main.sps") (names (field (index-state c (project-file p "lib/v.sls")) 'importers)))
    (stop-server! c)
    (remove-project! p)))

(test "a file a client reports or saves is indexed only when it belongs to the project, and leaves when a .gitignore drops it"
  (let* ([p (make-project "index-reported"
              (list (cons ".cz" "(root)\n") (cons ".git/HEAD" "ref: refs/heads/main\n") (cons ".gitignore" "/build/\n")
                    (cons "lib/own.sls" "(library (lib own) (export) (import (chezscheme)))\n")
                    (cons "checkout/.git/HEAD" "ref: refs/heads/main\n")))]
         [c (start-server)])
    (initialize! c '((workspace (didChangeWatchedFiles (dynamicRegistration . #t)))) (list (path->uri (project-root p))))
    (respond-to! c (field (server-request-named c "client/registerCapability") 'id) 'null)
    (sync c)
    (write-project-file! p "build/out.sls" "(library (build out) (export) (import (chezscheme)))\n")
    (write-project-file! p "checkout/other.sls" "(library (other) (export) (import (chezscheme)))\n")
    (write-project-file! p "lib/new.sls" "(library (lib new) (export) (import (chezscheme)))\n")
    (notify c "workspace/didChangeWatchedFiles"
      (list (cons 'changes (list->vector
                             (map (lambda (name) (list (cons 'uri (path->uri (project-file p name))) (cons 'type 1)))
                                  '("build/out.sls" "checkout/other.sls" "lib/new.sls"))))))
    (sync c)
    (check-equal? '("new.sls" "own.sls") (names (field (index-state c (project-file p "lib/own.sls")) 'files)))
    (write-project-file! p ".gitignore" "/build/\nnew.sls\n")
    (notify c "workspace/didChangeWatchedFiles"
      (list (cons 'changes (vector (list (cons 'uri (path->uri (project-file p "lib/new.sls"))) (cons 'type 2))))))
    (sync c)
    (check-equal? '("own.sls") (names (field (index-state c (project-file p "lib/own.sls")) 'files)))
    (stop-server! c)
    (remove-project! p)))

(test "a poll drops from the index the files a .gitignore comes to ignore"
  (let* ([p (make-project "index-poll-gitignore"
              (list (cons ".cz" "(root)\n") (cons ".git/HEAD" "ref: refs/heads/main\n")
                    (cons "lib/own.sls" "(library (lib own) (export) (import (chezscheme)))\n")
                    (cons "lib/later.sls" "(library (lib later) (export) (import (chezscheme)))\n")))]
         [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (check-equal? '("later.sls" "own.sls") (names (field (index-state c (project-file p "lib/own.sls")) 'files)))
    (write-project-file! p ".gitignore" "later.sls\n")
    (check (wait-until 20
             (lambda ()
               (sync c)
               (equal? '("own.sls") (names (field (index-state c (project-file p "lib/own.sls")) 'files))))))
    (stop-server! c)
    (remove-project! p)))

(test "for a client that watches files, a poll drops from the index the files a .gitignore comes to ignore"
  (let* ([p (make-project "index-watch-gitignore"
              (list (cons ".cz" "(root)\n") (cons ".git/HEAD" "ref: refs/heads/main\n")
                    (cons "lib/own.sls" "(library (lib own) (export) (import (chezscheme)))\n")
                    (cons "lib/later.sls" "(library (lib later) (export) (import (chezscheme)))\n")))]
         [c (start-server)])
    (initialize! c '((workspace (didChangeWatchedFiles (dynamicRegistration . #t)))) (list (path->uri (project-root p))))
    (respond-to! c (field (server-request-named c "client/registerCapability") 'id) 'null)
    (sync c)
    (write-project-file! p ".gitignore" "later.sls\n")
    (check (wait-until 20
             (lambda ()
               (sync c)
               (equal? '("own.sls") (names (field (index-state c (project-file p "lib/own.sls")) 'files))))))
    (stop-server! c)
    (remove-project! p)))

;; A server that spends time in the number of files already queued for
;; each file it queues is deaf to every message for minutes before it
;; indexes a workspace of tens of thousands of files.
(test "a server that has just listed a workspace of 50000 files still answers at once, and exits when asked"
  (let* ([p (make-project "index-large" (list (cons ".cz" "(root)\n")))] [c (start-server)])
    (do ([d 0 (+ d 1)]) ((= d 500))
      (let ([dir (project-file p (format "d~a" d))])
        (mkdir dir)
        (do ([i 0 (+ i 1)]) ((= i 100))
          (call-with-output-file (format "~a/f~a.sls" dir i)
            (lambda (out) (format out "(library (d~a f~a) (export) (import (chezscheme)))\n" d i))))))
    (initialize! c '((window (workDoneProgress . #t))) (list (path->uri (project-root p))))
    (let ([r (await-message c (lambda (m) (and (pair? m) (equal? (field m 'method) "window/workDoneProgress/create") (field m 'id)))
               60)])
      (respond-to! c (field r 'id) 'null))
    (check (assq 'result (request c "shutdown" 'null)))
    (notify c "exit" 'null)
    (check-equal? 0 (exit-status-code (await-exit c 5)))
    (check (find (lambda (m)
                   (and (pair? m) (equal? (field m 'method) "$/progress") (equal? (field m 'params 'value 'kind) "begin")
                        (let ([message (field m 'params 'value 'message)] [total " of 50000 files"])
                          (and (string? message) (>= (string-length message) (string-length total))
                               (string=? total (substring message (- (string-length message) (string-length total))
                                                          (string-length message)))))))
                 (client-received c)))
    (stop-server! c)
    (remove-project! p)))

(define (worker-children pid)
  (define (read-proc file)
    (guard (c [#t ""]) (let ([s (call-with-input-file file get-string-all)]) (if (eof-object? s) "" s))))
  (define (contains? s part)
    (let loop ([i 0])
      (and (<= (+ i (string-length part)) (string-length s))
           (or (string=? (substring s i (+ i (string-length part))) part) (loop (+ i 1))))))
  (define (parent-of child)
    (let* ([stat (read-proc (format "/proc/~a/stat" child))]
           [close (let loop ([i (- (string-length stat) 1)]) (cond [(< i 0) #f] [(char=? (string-ref stat i) #\)) i] [else (loop (- i 1))]))])
      (and close
           (let ([fields (let loop ([i (+ close 2)] [start (+ close 2)] [acc '()])
                           (cond
                             [(>= i (string-length stat)) (reverse (cons (substring stat start i) acc))]
                             [(char=? (string-ref stat i) #\space) (loop (+ i 1) (+ i 1) (cons (substring stat start i) acc))]
                             [else (loop (+ i 1) start acc)]))])
             (and (>= (length fields) 2) (string->number (cadr fields)))))))
  (filter (lambda (child) (and (eqv? (parent-of child) pid)
                               (contains? (read-proc (format "/proc/~a/cmdline" child)) "czlsp-worker.so")))
          (filter values (map string->number (directory-list "/proc")))))

(test "many projects open while indexing never hold more workers than the budget's slots"
  (let* ([config "(root)\n(worker (memory-limit 1024) (memory-budget 512))\n"]
         [projects (map (lambda (i)
                          (make-project (format "index-budget-~a" i)
                            (cons (cons ".cz" config) (cdr layered-project))))
                        (iota 4))]
         [c (start-server)]
         [most 0])
    (initialize! c '() (map (lambda (p) (path->uri (project-root p))) projects))
    (for-each (lambda (p)
                (let ([uri (path->uri (project-file p "main.sps"))])
                  (open-document! c uri 1 (read-file (project-file p "main.sps")))))
      projects)
    (let ([done (box #f)])
      (let ([sampler (fork-thread
                       (lambda ()
                         (let loop ()
                           (unless (unbox done)
                             (set! most (max most (length (worker-children (client-pid c)))))
                             (sleep (make-time 'time-duration 5000000 0))
                             (loop)))))])
        (sync c)
        (set-box! done #t)
        (sleep (make-time 'time-duration 20000000 0))))
    (check (> most 0))
    (check (<= most 2))
    (check-equal? #t (field (index-state c (project-file (car projects) "lib/a.sls")) 'complete))
    (stop-server! c)
    (for-each remove-project! projects)))

(define (logging-libraries log)
  (map (lambda (name+imports)
         (let ([name (car name+imports)])
           (cons (format "lib/~a.sls" name)
                 (format "(library (lib ~a) (export ~a) (import (chezscheme)~{ (lib ~a)~})
  (define-syntax logged
    (lambda (x)
      (call-with-output-file ~s (lambda (out) (write (list (get-process-id) '~a) out)) 'append)
      #'1))
  (define ~a (logged)))\n" name name (cdr name+imports) log name name))))
       '((a b) (b c e) (c d) (d) (e d) (f a))))

(define (log-entries log)
  (call-with-input-file log
    (lambda (in)
      (let loop ([acc '()])
        (let ([x (read in)])
          (cond [(eof-object? x) (reverse acc)] [(member x acc) (loop acc)] [else (loop (cons x acc))]))))))

(test "the index takes a library after those it imports, so that one worker reads each once"
  (let* ([log (format "/tmp/cz-index-order-log-~a" (process-id))]
         [p (make-project "index-order" (cons (cons ".cz" "(root)\n") (logging-libraries log)))] [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (check-equal? #t (field (index-state c (project-file p "lib/a.sls")) 'complete))
    (check-equal? '(d c e b a f) (map cadr (log-entries log)))
    (check-equal? 1 (length (let loop ([l (map car (log-entries log))]) (if (null? l) '() (cons (car l) (loop (remv (car l) l)))))))
    (stop-server! c)
    (delete-file log)
    (remove-project! p)))

(test "an import cycle, an unresolved import and a file that does not read leave no file out of the index"
  (let* ([p (make-project "index-cycle"
              (list (cons ".cz" "(root)\n")
                    (cons "lib/a.sls" "(library (lib a) (export a) (import (chezscheme) (lib b)) (define a 1))\n")
                    (cons "lib/b.sls" "(library (lib b) (export b) (import (chezscheme) (lib a)) (define b 1))\n")
                    (cons "lib/c.sls" "(library (lib c) (export c) (import (chezscheme) (no such) (lib a)) (define c 1))\n")
                    (cons "lib/d.sls" "(library (lib d) (export d) (import (chezscheme) (lib c)) (define d 1)\n")
                    (cons "lib/e.sls" "(library (lib e) (export e) (import (chezscheme)) (define e 1))\n")
                    (cons "main.sps" "(import (chezscheme) (lib e))\n(display e)\n")))]
         [c (start-server)])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (let ([state (index-state c (project-file p "lib/e.sls"))])
      (check-equal? #t (field state 'complete))
      (check-equal? '("a.sls" "b.sls" "c.sls" "d.sls" "e.sls" "main.sps") (names (field state 'files)))
      (check-equal? '("main.sps") (names (field state 'importers))))
    (stop-server! c)
    (remove-project! p)))

;; Every library takes a twentieth of a second to expand and imports the
;; one before it, so the index is under way for several seconds.
(define (slow-chain name)
  (make-project name
    (cons* (cons ".cz" "(root)\n")
           (cons "main.sps" "(import (chezscheme) (lib m1))\n(display (f1 (car 1 2)))\n")
           (map (lambda (i)
                  (cons (format "lib/m~a.sls" i)
                        (format "(library (lib m~a) (export f~a) (import (chezscheme)~a)
  (define-syntax slowly (lambda (x) (sleep (make-time 'time-duration 50000000 0)) #'1))
  (define (f~a x) (slowly)))\n" i i (if (= i 0) "" (format " (lib m~a)" (- i 1))) i)))
                (iota 60)))))

(define (sync-slowly c)
  (let ([id (send-request c "czlsp/sync" '())])
    (await-message c (lambda (m) (and (pair? m) (equal? (field m 'id) id) (assq 'result m))) 120)))

(define (symbols-named c name)
  (map (lambda (s) (field s 'name)) (vector->list (response-result (request c "workspace/symbol" (list (cons 'query name)))))))

(test "a document opened and a file edited while the index runs are answered before it ends, and read as they then are"
  (let* ([p (slow-chain "index-ahead")] [c (start-server)] [uri (path->uri (project-file p "main.sps"))])
    (initialize! c '() (list (path->uri (project-root p))))
    (check (wait-until 20 (lambda () (positive? (vector-length (field (index-state c #f) 'files))))))
    (open-document! c uri 1 (read-file (project-file p "main.sps")))
    (await-message c
      (lambda (m) (and (equal? (field m 'params 'uri) uri) (positive? (vector-length (field m 'params 'diagnostics))))))
    (check-equal? #f (field (index-state c #f) 'complete))
    (write-project-file! p "lib/m0.sls" "(library (lib m0) (export f0 fresh-early) (import (chezscheme)) (define (f0 x) x) (define fresh-early 1))\n")
    (write-project-file! p "lib/m59.sls" "(library (lib m59) (export fresh-late) (import (chezscheme)) (define fresh-late 1))\n")
    (check-equal? #f (field (index-state c #f) 'complete))
    (check (wait-until 60
             (lambda ()
               (sync-slowly c)
               (and (equal? '("fresh-early") (symbols-named c "fresh-early"))
                    (equal? '("fresh-late") (symbols-named c "fresh-late"))
                    (null? (symbols-named c "f59"))))))
    (check-equal? #t (field (index-state c #f) 'complete))
    (check-equal? 61 (vector-length (field (index-state c #f) 'files)))
    (stop-server! c)
    (remove-project! p)))

(define (start-watching-server p)
  (let ([c (start-server)])
    (initialize! c '((workspace (didChangeWatchedFiles (dynamicRegistration . #t)))) (list (path->uri (project-root p))))
    (respond-to! c (field (server-request-named c "client/registerCapability") 'id) 'null)
    (sync c)
    c))

(define (change-watched-file! c p name text)
  (write-project-file! p name text)
  (notify c "workspace/didChangeWatchedFiles"
    (list (cons 'changes (vector (list (cons 'uri (path->uri (project-file p name))) (cons 'type 2)))))))

;; A change can be noticed twice, by the client's report and by the check
;; for changes that the report starts.
(test "a watched include, or a file of an import cycle, that changes has the files that read it analysed again, and no more after them"
  (let* ([p (make-project "index-watched-cycle"
              (list (cons ".cz" "(root)\n")
                    (cons "m.sls" "(library (m) (export x) (import (chezscheme)) (include \"i.ss\"))\n")
                    (cons "i.ss" "(define x 1)\n")
                    (cons "u.sls" "(library (u) (export f) (import (chezscheme) (m)) (define (f) x))\n")
                    (cons "a.sls" "(library (a) (export a) (import (chezscheme) (b)) (define a 1))\n")
                    (cons "b.sls" "(library (b) (export b) (import (chezscheme) (a)) (define b 1))\n")))]
         [c (start-watching-server p)] [m (path->uri (project-file p "m.sls"))])
    (open-document! c m 1 (read-file (project-file p "m.sls")))
    (sync c)
    (let ([before (analyses-sent c)])
      (change-watched-file! c p "i.ss" "(define x 12)\n")
      (sync c)
      (let ([after (analyses-sent c)])
        ;; m as a document, and m and u for the index.
        (check (<= 3 (- after before) 6))
        (check-equal? after (analyses-after-polls c 3))
        (change-watched-file! c p "b.sls" "(library (b) (export b) (import (chezscheme) (a)) (define b 12))\n")
        (sync c)
        (let ([last (analyses-sent c)])
          (check (<= 2 (- last after) 4))
          (check-equal? last (analyses-after-polls c 3)))))
    (stop-server! c)
    (remove-project! p)))

(test "a file two others included is not found changed at every poll once one of them no longer includes it"
  (let* ([p (make-project "index-include-dropped"
              (list (cons ".cz" "(root)\n")
                    (cons "a.sls" "(library (a) (export x) (import (chezscheme)) (include \"i.ss\"))\n")
                    (cons "b.sls" "(library (b) (export x) (import (chezscheme)) (include \"i.ss\"))\n")
                    (cons "i.ss" "(define x 1)\n")))]
         [c (start-server)] [a (path->uri (project-file p "a.sls"))])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync c)
    (open-document! c a 1 (read-file (project-file p "a.sls")))
    (sync c)
    (write-project-file! p "b.sls" "(library (b) (export x) (import (chezscheme)) (define x 1))\n")
    (let ([after (analyses-after-polls c 2)])
      (check-equal? after (analyses-after-polls c 3))
      (write-project-file! p "i.ss" "(define x 12)\n")
      ;; a as a document and for the index.
      (check-equal? 2 (- (analyses-after-polls c 3) after)))
    (stop-server! c)
    (remove-project! p)))

(test "files waiting to be indexed are not found changed again at every poll"
  (let* ([slow "(define-syntax slowly (lambda (x) (sleep (make-time 'time-duration 50000000 0)) #'1))"]
         [p (make-project "index-pending-polls"
              (cons* (cons ".cz" "(root)\n")
                     (cons "lib/base.sls" "(library (lib base) (export x) (import (chezscheme)) (define x 1))\n")
                     (cons "main.sps" "(import (chezscheme) (lib base))\n(display x)\n")
                     (map (lambda (i)
                            (cons (format "lib/m~a.sls" i)
                                  (format "(library (lib m~a) (export f) (import (chezscheme) (lib base)) ~a (define (f) (list x (slowly))))\n" i slow)))
                          (iota 40))))]
         [c (start-server)] [uri (path->uri (project-file p "main.sps"))])
    (initialize! c '() (list (path->uri (project-root p))))
    (sync-slowly c)
    (open-document! c uri 1 (read-file (project-file p "main.sps")))
    (sync-slowly c)
    (let ([before (analyses-sent c)])
      (write-project-file! p "lib/base.sls" "(library (lib base) (export x) (import (chezscheme)) (define x 12))\n")
      (check (wait-until 20 (lambda () (> (analyses-sent c) (+ before 2)))))
      (let loop ([polls 0])
        (when (and (< polls 200) (not (eq? #t (field (index-state c #f) 'complete))))
          (notify c "workspace/didChangeWatchedFiles"
            (list (cons 'changes (vector (list (cons 'uri "file:///nonexistent/polled.ss") (cons 'type 2))))))
          (sleep (make-time 'time-duration 50000000 0))
          (loop (+ polls 1))))
      (sync-slowly c)
      ;; Each of the 42 files for the index, and main as a document.
      (check-equal? 43 (- (analyses-sent c) before))
      (check-equal? 43 (- (analyses-after-polls c 2) before)))
    (stop-server! c)
    (remove-project! p)))

(test "a library changed again while its importers wait to be indexed reaches an open importer"
  (let* ([p (slow-chain "index-pending-change")] [c (start-server)] [uri (path->uri (project-file p "main.sps"))]
         [library (lambda (exports) (format "(library (lib m1) (export ~a) (import (chezscheme) (lib m0)) (define (f1 x) x) (define (g) 1))\n" exports))]
         [codes (lambda ()
                  (map (lambda (d) (field d 'code)) (vector->list (field (car (last-pair (publications c uri))) 'diagnostics))))])
    (initialize! c '() (list (path->uri (project-root p))))
    (open-document! c uri 1 "(import (chezscheme) (lib m1))\n(display (f1 1))\n")
    (sync-slowly c)
    (check-equal? '() (codes))
    (for-each (lambda (i) (write-project-file! p (format "lib/m~a.sls" i)
                            (string-append (read-file (project-file p (format "lib/m~a.sls" i))) "\n")))
      (map (lambda (i) (+ i 2)) (iota 58)))
    (write-project-file! p "lib/m1.sls" (library "f1 g"))
    (check (wait-until 20 (lambda () (not (eq? #t (field (index-state c #f) 'complete))))))
    (write-project-file! p "lib/m1.sls" (library "g"))
    (check (wait-until 60 (lambda () (sync-slowly c) (equal? '("unbound-identifier") (codes)))))
    (stop-server! c)
    (remove-project! p)))

(define (indexing-project name)
  (make-project name
    (cons (cons ".cz" "(root)\n")
          (map (lambda (i) (cons (format "lib/m~a.sls" i)
                                 (format "(library (lib m~a) (export f~a) (import (chezscheme)) (define (f~a x) (list x ~a)))\n" i i i i)))
               (iota 400)))))

(define (await-indexing c)
  (await-message c (lambda (m) (and (pair? m) (equal? (field m 'method) "$/progress")
                                    (equal? (field m 'params 'value 'kind) "report")))
    30)
  (worker-children (client-pid c)))

(define (all-ended? pids)
  (wait-until 5 (lambda () (for-all (lambda (pid) (not (file-exists? (format "/proc/~a" pid)))) pids))))

(test "a server asked to shut down and exit while it indexes exits at once, leaving no worker"
  (let* ([p (indexing-project "index-exit")] [c (start-server)])
    (initialize! c '((window (workDoneProgress . #t))) (list (path->uri (project-root p))))
    (respond-to! c (field (server-request-named c "window/workDoneProgress/create") 'id) 'null)
    (let ([workers (await-indexing c)])
      (check (pair? workers))
      (check (assq 'result (request c "shutdown" 'null)))
      (notify c "exit" 'null)
      (check-equal? 0 (exit-status-code (await-exit c 5)))
      (check (all-ended? workers)))
    (stop-server! c)
    (remove-project! p)))

(test "a server whose input ends while it indexes exits at once, leaving no worker"
  (let* ([p (indexing-project "index-eof")] [c (start-server)])
    (initialize! c '((window (workDoneProgress . #t))) (list (path->uri (project-root p))))
    (respond-to! c (field (server-request-named c "window/workDoneProgress/create") 'id) 'null)
    (let ([workers (await-indexing c)])
      (check (pair? workers))
      (close-client-input! c)
      (check-equal? 1 (exit-status-code (await-exit c 5)))
      (check (all-ended? workers)))
    (stop-server! c)
    (remove-project! p)))

(test-exit)
