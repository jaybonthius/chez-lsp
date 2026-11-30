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
