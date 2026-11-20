(import (chezscheme) (check) (hazards) (lsp-client) (analysis path))

(define (read-file path) (call-with-input-file path get-string-all))

(define layered-project
  (list (cons ".chez-tools" "(root)\n")
        (cons "lib/a.sls" "(library (lib a) (export x) (import (chezscheme)) (define x 1))\n")
        (cons "lib/b.sls" "(library (lib b) (export x y) (import (chezscheme) (lib a)) (define y 2))\n")
        (cons "lib/c.sls" "(library (lib c) (export z) (import (chezscheme) (lib b)) (define z (+ x y)))\n")
        (cons "lib/d.sls" "(library (lib d) (export w) (import (chezscheme)) (define w 4))\n")
        (cons "main.sps" "(import (chezscheme) (lib c))\n(display z)\n")))

(define (index-state c library)
  (response-result (request c "chez-tools/test/index" (list (cons 'library library)))))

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

(define (symbol-names c query)
  (map (lambda (s) (field s 'name)) (vector->list (response-result (request c "workspace/symbol" (list (cons 'query query)))))))

(test "a file that did not read is indexed again once it is changed on disk, without any event from the client"
  (let* ([p (make-project "index-unread"
              (list (cons ".chez-tools" "(root)\n")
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
        (check (exists (lambda (w) (equal? (field w 'globPattern) "**/.chez-tools")) (vector->list watchers))))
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
                               (contains? (read-proc (format "/proc/~a/cmdline" child)) "chez-lsp-worker.so")))
          (filter values (map string->number (directory-list "/proc")))))

(test "many projects open while indexing never hold more workers than the budget's slots"
  (let* ([config "(root)\n(worker (memory-limit 1024) (memory-budget 512))\n"]
         [projects (map (lambda (i)
                          (make-project (format "index-budget-~a" i)
                            (cons (cons ".chez-tools" config) (cdr layered-project))))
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

(test-exit)
