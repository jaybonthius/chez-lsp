(import (chezscheme) (check) (hazards) (lsp-client) (analysis path))

(define (read-file path) (call-with-input-file path get-string-all))

(define (last-publication c uri)
  (let ([ps (publications c uri)]) (and (pair? ps) (car (last-pair ps)))))

(define (codes publication)
  (if publication
      (map (lambda (d) (field d 'code)) (vector->list (field publication 'diagnostics)))
      '()))

(define (messages publication)
  (if publication
      (map (lambda (d) (field d 'message)) (vector->list (field publication 'diagnostics)))
      '()))

(define (contains? needle haystack)
  (and (string? haystack)
       (let ([n (string-length needle)])
         (let loop ([i 0])
           (and (fx<= (fx+ i n) (string-length haystack))
                (or (string=? needle (substring haystack i (fx+ i n))) (loop (fx+ i 1))))))))

(define-syntax with-server
  (syntax-rules ()
    [(_ (c) body ...)
     (let ([c (start-server)])
       (dynamic-wind (lambda () (initialize! c)) (lambda () body ...) (lambda () (stop-server! c))))]))

(define (open! c p name)
  (let ([uri (path->uri (project-file p name))])
    (open-document! c uri 1 (read-file (project-file p name)))
    uri))

;; File times are coarse, and an edit within the tick of the last one is
;; not seen as newer by the modification time alone; the inode and change
;; time still differ, which is what the stamp compares.
(define (rewrite! p name text) (write-project-file! p name text))

(define two-libraries
  (list (cons ".cz" "(root)\n")
        (cons "lib/dep.sls" "(library (lib dep) (export d) (import (chezscheme)) (define (d x) x))\n")
        (cons "main.sls" "(library (main) (export g) (import (chezscheme) (lib dep)) (define (g) (d 1)))\n")))

(test "a dependency edited on disk changes its importer's diagnostics within one analysis"
  (let ([p (make-project "dependency-edit" two-libraries)])
    (with-server (c)
      (let ([main (open! c p "main.sls")])
        (sync c)
        (check-equal? '() (codes (last-publication c main)))
        (rewrite! p "lib/dep.sls" "(library (lib dep) (export e) (import (chezscheme)) (define (e x) x))\n")
        (change-document! c main 2 (full-change (string-append (read-file (project-file p "main.sls")) " ")))
        (sync c)
        (check-equal? '("unbound-identifier") (codes (last-publication c main)))))
    (remove-project! p)))

(test "a library closed with unsaved edits does not leak into its importer"
  (let ([p (make-project "closed-unsaved" two-libraries)])
    (with-server (c)
      (let ([dep (open! c p "lib/dep.sls")])
        (sync c)
        (change-document! c dep 2 (full-change "(library (lib dep) (export e) (import (chezscheme)) (define (e x) x))\n"))
        (sync c)
        (close-document! c dep)
        (let ([main (open! c p "main.sls")])
          (sync c)
          (check-equal? '() (codes (last-publication c main))))))
    (remove-project! p)))

(test "an include's diagnostics are its includer's contribution, also while it is open, and go when the includer closes"
  (let ([p (make-project "include"
             (list (cons ".cz" "(root)\n")
                   (cons "inc.ss" "(define (h) (car 1 2))\n")
                   (cons "prog.sps" "(import (chezscheme))\n(include \"inc.ss\")\n(h)\n")))])
    (with-server (c)
      (let* ([inc (path->uri (project-file p "inc.ss"))]
             [prog (open! c p "prog.sps")])
        (sync c)
        (check-equal? '("argument-count") (codes (last-publication c inc)))
        (check-equal? #f (field (last-publication c inc) 'version))
        (check-equal? '() (codes (last-publication c prog)))
        (open! c p "inc.ss")
        (sync c)
        (check-equal? '("argument-count") (codes (last-publication c inc)))
        (check-equal? 1 (field (last-publication c inc) 'version))
        (close-document! c prog)
        (sync c)
        (check-equal? '() (codes (last-publication c inc)))
        (close-document! c inc)
        (sync c)
        (check-equal? '() (codes (last-publication c inc)))))
    (remove-project! p)))

(test "an include written relative to the project root keeps the worker warm and is reported under its full path"
  (let ([p (make-project "relative-include"
             (list (cons ".cz" "(root)\n")
                   (cons "src/a/b.sls" "(library (a b) (export f) (import (chezscheme)) (include \"./src/a/inc.ss\"))\n")
                   (cons "src/a/inc.ss" "(define (f) (car 1 2))\n")))])
    (with-server (c)
      (let ([b (open! c p "src/a/b.sls")] [inc (path->uri (project-file p "src/a/inc.ss"))])
        (sync c)
        (check-equal? '("argument-count") (codes (last-publication c inc)))
        (let ([before (worker-pids-in (project-root p))])
          (check-equal? 1 (length before))
          (change-document! c b 2 (full-change (string-append (read-file (project-file p "src/a/b.sls")) " ")))
          (sync c)
          (check-equal? before (worker-pids-in (project-root p)))
          (check-equal? '("argument-count") (codes (last-publication c inc))))))
    (remove-project! p)))

(test "a library Akku installs as a link to the project's file keeps the worker warm"
  (let ([p (make-project "akku-link"
             (list (cons ".cz" "(root)\n")
                   (cons "src/a/b.sls" "(library (a b) (export f) (import (chezscheme)) (define (f) (car 1 2)))\n")))])
    (system (format "mkdir -p '~a' && ln -s ../../../src/a/b.sls '~a'" (project-file p ".akku/lib/a") (project-file p ".akku/lib/a/b.sls")))
    (with-server (c)
      (let ([b (open! c p "src/a/b.sls")])
        (sync c)
        (let ([before (worker-pids-in (project-root p))])
          (check-equal? 1 (length before))
          (change-document! c b 2 (full-change (string-append (read-file (project-file p "src/a/b.sls")) " ")))
          (sync c)
          (check-equal? before (worker-pids-in (project-root p)))
          (check-equal? '("argument-count") (codes (last-publication c b))))))
    (remove-project! p)))

(test "a file that reads as changed on every analysis settles after two, with the reason"
  (let ([p (make-project "always-changed"
             (list (cons ".cz" "(root)\n")
                   (cons "a.sls" "(library (a) (export) (import (chezscheme))\n  (define-syntax m\n    (lambda (x)\n      (get-datum/annotations (open-string-input-port \"(x)\")\n        (make-source-file-descriptor \"/nonexistent/fake.ss\" (open-bytevector-input-port (string->utf8 \"(x)\")))\n        0)\n      #'1))\n  (define v (m)))\n")))])
    (with-server (c)
      (let ([a (open! c p "a.sls")])
        (sync c)
        (check (exists (lambda (m) (contains? "a file changed while it was being analysed" m)) (messages (last-publication c a))))
        (check (wait-until 3 (lambda () (null? (worker-pids-in (project-root p))))))))
    (remove-project! p)))

(test "a library created in an earlier library directory shadows the one a warm worker loaded"
  (let ([p (make-project "shadowing"
             (list (cons ".cz" "(root) (library-directories \"first\" \"second\")\n")
                   (cons "second/s.sls" "(library (s) (export d) (import (chezscheme)) (define (d x) x))\n")
                   (cons "main.sls" "(library (main) (export g) (import (chezscheme) (s)) (define (g) (d 1)))\n")))])
    (with-server (c)
      (let ([main (open! c p "main.sls")])
        (sync c)
        (check-equal? '() (codes (last-publication c main)))
        (write-project-file! p "first/s.sls" "(library (s) (export e) (import (chezscheme)) (define (e x) x))\n")
        (change-document! c main 2 (full-change (string-append (read-file (project-file p "main.sls")) " ")))
        (sync c)
        (check-equal? '("unbound-identifier") (codes (last-publication c main)))))
    (remove-project! p)))

;; The library is found in the second of two library directories, and
;; worker-pids tell whether an edit was answered by the warm worker.
(define (check-shadowing name appear! warm?)
  (let ([p (make-project name
             (list (cons ".cz" "(root) (library-directories \"first\" \"second\")\n")
                   (cons "first/other.sls" "(library (other) (export) (import (chezscheme)))\n")
                   (cons "second/a/s.sls" "(library (a s) (export d) (import (chezscheme)) (define (d x) x))\n")
                   (cons "main.sps" "(import (chezscheme) (a s))\n(display (d 1))\n")))])
    (with-server (c)
      (let ([main (open! c p "main.sps")] [text (read-file (project-file p "main.sps"))])
        (sync c)
        (check-equal? (list name '()) (list name (codes (last-publication c main))))
        (let ([before (worker-pids-in (project-root p))])
          (appear! p)
          (change-document! c main 2 (full-change (string-append text " ")))
          (sync c)
          (check-equal? (list name (if warm? '() '("unbound-identifier"))) (list name (codes (last-publication c main))))
          (check-equal? (list name warm?)
            (list name (and (pair? before) (equal? before (worker-pids-in (project-root p)))))))))
    (remove-project! p)))

(define shadowing-text "(library (a s) (export e) (import (chezscheme)) (define (e x) x))\n")

(test "a warm worker is replaced when a file appears where it would shadow a library it loaded, and only then"
  (check-shadowing "shadowing-directory"
    (lambda (p) (write-project-file! p "first/a/s.sls" shadowing-text)) #f)
  (check-shadowing "shadowing-other-extension"
    (lambda (p) (write-project-file! p "second/a/s.chezscheme.sls" shadowing-text)) #f)
  (check-shadowing "shadowing-link"
    (lambda (p)
      (write-project-file! p "elsewhere/s.sls" shadowing-text)
      (system (format "ln -s '~a' '~a'" (project-file p "elsewhere") (project-file p "first/a")))) #f)
  (check-shadowing "shadowing-saved-by-rename"
    (lambda (p)
      (write-project-file! p "second/a/unrelated.sls" "(library (a unrelated) (export) (import (chezscheme)))\n")
      (write-project-file! p "first/.other.tmp" "(library (other) (export) (import (chezscheme)) (define x 1))\n")
      (system (format "mv '~a' '~a'" (project-file p "first/.other.tmp") (project-file p "first/other.sls")))) #t)
  (check-shadowing "shadowing-dangling-link"
    (lambda (p) (system (format "mkdir '~a' && ln -s nowhere '~a'" (project-file p "first/a") (project-file p "first/a/s.sls")))) #t))

(test "an error an edited file kept goes once the library it imports is fixed, without another edit"
  (let* ([library "(library (lib m) (export d1~a) (import (chezscheme)) (define d1 1) (define d2 2))\n"]
         [text "(library (user) (export f) (import (chezscheme) (lib m)) (define (f) d2))\n"]
         [p (make-project "kept-error" (list (cons ".cz" "(root)\n") (cons "lib/m.sls" (format library "")) (cons "user.sls" text)))])
    (with-server (c)
      (let ([user (open! c p "user.sls")] [m (open! c p "lib/m.sls")])
        (sync c)
        (change-document! c user 2 (full-change (string-append text "\n")))
        (sync c)
        (check-equal? '("unbound-identifier") (codes (last-publication c user)))
        (change-document! c m 2 (full-change (format library " d2")))
        (sync c)
        (check-equal? '() (codes (last-publication c user)))))
    (remove-project! p)))

(test "an error in what a macro of a library read before the edit makes is the importer's, not the library's"
  (let* ([text "(library (user) (export f) (import (chezscheme) (lib m)) (define (f) (good)))\n"]
         [p (make-project "macro-error"
              (list (cons ".cz" "(root)\n")
                    (cons "lib/m.sls"
                          "(library (lib m) (export good bad) (import (chezscheme))\n  (define-syntax good (syntax-rules () [(_) 1]))\n  (define-syntax bad (syntax-rules () [(_) (if)])))\n")
                    (cons "user.sls" text)))])
    (with-server (c)
      (let ([user (open! c p "user.sls")])
        (sync c)
        (check-equal? '() (codes (last-publication c user)))
        (change-document! c user 2
          (full-change "(library (user) (export f) (import (chezscheme) (lib m)) (define (f) (bad)))\n"))
        (sync c)
        (check-equal? '("syntax-error") (codes (last-publication c user)))
        (check-equal? '() (publications c (path->uri (project-file p "lib/m.sls"))))))
    (remove-project! p)))

(test "an importer recovers once a library whose macro hung is fixed on disk, without being edited"
  (let ([p (make-project "recovery"
             (list (cons ".cz" "(root) (worker (timeout 1))\n")
                   (cons "lib/hang.sls" "(library (lib hang) (export h) (import (chezscheme)) (define-syntax m (lambda (x) (let loop () (loop)))) (define (h) (m)))\n")
                   (cons "main.sls" "(library (main) (export g) (import (chezscheme) (lib hang)) (define (g) (h) (car 1 2)))\n")))])
    (with-server (c)
      (let ([main (open! c p "main.sls")])
        (sync c)
        (check (exists (lambda (m) (contains? "analysis did not finish within 1 s" m)) (messages (last-publication c main))))
        (rewrite! p "lib/hang.sls" "(library (lib hang) (export h) (import (chezscheme)) (define (h) 1))\n")
        (check (wait-until 10 (lambda () (sync c) (equal? '("argument-count") (codes (last-publication c main))))))))
    (remove-project! p)))

(test "a crash that its retry does not repeat is never published"
  (let ([p (make-project "crash-once"
             (list (cons ".cz" "(root)\n")
                   (cons "a.sls" "(library (a) (export f v) (import (chezscheme))\n  (define-syntax m\n    (lambda (x)\n      (if (file-exists? \"crashed\")\n          #'1\n          (begin\n            (call-with-output-file \"crashed\" (lambda (p) (void)))\n            (load-shared-object \"libc.so.6\")\n            ((foreign-procedure \"kill\" (int int) int) ((foreign-procedure \"getpid\" () int)) 9)))))\n  (define v (m))\n  (define (f) (car 1 2)))\n")))])
    (with-server (c)
      (let ([a (open! c p "a.sls")])
        (sync c)
        (check (file-exists? (project-file p "crashed")))
        (check-equal? '("argument-count") (codes (last-publication c a)))
        (check-equal? '() (filter (lambda (m) (contains? "could not check" m)) (apply append (map messages (publications c a)))))))
    (remove-project! p)))

(test "a scan for changes that stops at its limit says so in the log"
  (let ([p (make-project "scan-limit"
             (list (cons ".cz" "(root) (worker (timeout 1))\n")
                   (cons "hang.sls" "(library (hang) (export) (import (chezscheme)) (define-syntax m (lambda (x) (let loop () (loop)))) (define v (m)))\n")))])
    (system (format "mkdir -p '~a/many' && cd '~a/many' && seq 1 20001 | sed 's/$/.ss/' | xargs touch" (project-root p) (project-root p)))
    (with-server (c)
      (open! c p "hang.sls")
      (check (wait-until 20 (lambda () (contains? "stopped after 20000 files" (client-stderr c))))))
    (remove-project! p)))

(test "closing a document during a long expansion or a dependency's load kills its worker, and the next analysis is as in a fresh worker"
  (let ([p (make-project "stopping"
             (list (cons ".cz" "(root)\n")
                   (cons "slow.sls" "(library (slow) (export) (import (chezscheme)) (define-syntax m (lambda (x) (display \"expanding slow\\n\") (sleep (make-time 'time-duration 0 30)) #'1)) (define v (m)))\n")
                   (cons "lib/slowdep.sls" "(library (lib slowdep) (export s) (import (chezscheme)) (define-syntax m (lambda (x) (display \"expanding slowdep\\n\") (sleep (make-time 'time-duration 0 30)) #'1)) (define (s) (m)))\n")
                   (cons "importer.sls" "(library (importer) (export) (import (chezscheme) (lib slowdep)))\n")
                   (cons "ok.sls" "(library (ok) (export f) (import (chezscheme)) (define (f) (car 1 2)))\n")))])
    (with-server (c)
      (for-each
        (lambda (name marker)
          (let ([uri (open! c p name)])
            (check (wait-until 5 (lambda () (contains? (string-append "output: " marker) (client-stderr c)))))
            (let ([before (worker-pids-in (project-root p))])
              (check (pair? before))
              (close-document! c uri)
              (check (wait-until 2 (lambda () (not (exists (lambda (pid) (memv pid (worker-pids-in (project-root p)))) before))))))))
        '("slow.sls" "importer.sls")
        '("expanding slow" "expanding slowdep"))
      (let ([ok (open! c p "ok.sls")])
        (sync c)
        (check-equal? '("argument-count") (codes (last-publication c ok)))))
    (remove-project! p)))

(test "a malformed configuration file gets a diagnostic of its own until it is fixed"
  (let ([p (make-project "configuration-error"
             (list (cons ".cz" "(root) (library-directories \"lib\") (no-such-entry)\n")
                   (cons "a.sls" "(library (a) (export f) (import (chezscheme)) (define (f) (car 1 2)))\n")))])
    (with-server (c)
      (let ([config (path->uri (project-file p ".cz"))] [a (open! c p "a.sls")])
        (sync c)
        (check-equal? '("configuration-error") (codes (last-publication c config)))
        (check-equal? '("unknown entry no-such-entry") (messages (last-publication c config)))
        (check-equal? '("argument-count") (codes (last-publication c a)))
        (rewrite! p ".cz" "(root)\n")
        (change-document! c a 2 (full-change (string-append (read-file (project-file p "a.sls")) " ")))
        (sync c)
        (check-equal? '() (codes (last-publication c config)))))
    (remove-project! p)))

(test "workers that keep dying are not started again for a while, and the client is told"
  (let ([p (make-project "crash-loop"
             (list (cons ".cz" "(root) (preload \"preload.ss\")\n")
                   (cons "preload.ss" "(exit 3)\n")
                   (cons "a.sls" "(library (a) (export) (import (chezscheme)))\n")
                   (cons "b.sls" "(library (b) (export) (import (chezscheme)))\n")))])
    (with-server (c)
      (open! c p "a.sls")
      (open! c p "b.sls")
      (let ([m (await-message c (lambda (m) (equal? (field m 'method) "window/showMessage")) 20)])
        (check (contains? "failed 3 times within 60 s" (field m 'params 'message)))
        (check (contains? "preload" (field m 'params 'message)))))
    (remove-project! p)))

(define (occurrences needle haystack)
  (let ([n (string-length needle)])
    (let loop ([i 0] [count 0])
      (cond
        [(fx> (fx+ i n) (string-length haystack)) count]
        [(string=? needle (substring haystack i (fx+ i n))) (loop (fx+ i n) (fx+ count 1))]
        [else (loop (fx+ i 1) count)]))))

(test "a second project's crash loop does not end the first project's pause"
  (let ([projects (map (lambda (name)
                         (make-project (string-append "crash-loop-" name)
                           (list (cons ".cz" (format "(root) (preload \"~a.ss\")\n" name))
                                 (cons (string-append name ".ss") "(exit 3)\n")
                                 (cons "a.sls" "(library (a) (export) (import (chezscheme)))\n")
                                 (cons "b.sls" "(library (b) (export) (import (chezscheme)))\n"))))
                       '("first" "second"))])
    (with-server (c)
      (let ([first-a (path->uri (project-file (car projects) "a.sls"))])
        (for-each
          (lambda (p)
            (open! c p "a.sls")
            (open! c p "b.sls")
            (await-message c (lambda (m) (and (equal? (field m 'method) "window/showMessage")
                                              (contains? (project-root p) (field m 'params 'message))))
              20))
          projects)
        (let ([before (occurrences "first.ss called exit" (client-stderr c))])
          (change-document! c first-a 2 (full-change "(library (a) (export) (import (chezscheme))) "))
          (await-quiet c 1)
          (check-equal? before (occurrences "first.ss called exit" (client-stderr c))))))
    (for-each remove-project! projects)))

(define clashing-libraries
  (list (cons "src/a.sls" "(library (a) (export x) (import (chezscheme)) (define x 1))\n")
        (cons "test/a.sls" "(library (a) (export x) (import (chezscheme)) (define x 2))\n")
        (cons "src/main.sls" "(library (main) (export y)\n  (import (chezscheme) (a))\n  (define y x))\n")))

(define (log-messages c)
  (map (lambda (m) (field m 'params 'message))
       (filter (lambda (m) (equal? (field m 'method) "window/logMessage")) (client-received c))))

(test "the layout in force is shown to the client once, and again when it changes"
  (let ([p (make-project "layout-shown" (cons (cons ".cz" "(root)\n") clashing-libraries))])
    (with-server (c)
      (let ([main (open! c p "src/main.sls")])
        (sync c)
        (let ([shown (log-messages c)])
          (check-equal? 1 (length shown))
          (check (contains? (format "czlsp: project ~a (found by its .cz file)" (project-root p)) (car shown)))
          (check (contains? "ambiguous (a)" (car shown))))
        (open! c p "test/a.sls")
        (sync c)
        (check-equal? 1 (length (log-messages c)))
        (write-project-file! p "lib/b.sls" "(library (b) (export) (import (chezscheme)))\n")
        (change-document! c main 2 (full-change (string-append (read-file (project-file p "src/main.sls")) " ")))
        (sync c)
        (let ([shown (log-messages c)])
          (check-equal? 2 (length shown))
          (check (contains? (project-file p "lib") (cadr shown))))))
    (remove-project! p)))

(test "when the layout changes, the project's other open documents are analysed again"
  (let ([p (make-project "layout-reanalysed"
             (append (list (cons ".cz" "(root)\n")
                           (cons "src/other.sls" "(library (other) (export z)\n  (import (chezscheme) (a))\n  (define z x))\n"))
                     clashing-libraries))])
    (with-server (c)
      (let* ([main (open! c p "src/main.sls")] [other (open! c p "src/other.sls")])
        (sync c)
        (check-equal? '("ambiguous-library") (codes (last-publication c other)))
        (write-project-file! p ".cz" "(root) (library-directories \"src\" \"test\")\n")
        (change-document! c main 2 (full-change (string-append (read-file (project-file p "src/main.sls")) " ")))
        (sync c)
        (check-equal? '() (codes (last-publication c main)))
        (check-equal? '() (codes (last-publication c other)))))
    (remove-project! p)))

(test "a library created on disk reaches its open importer without an edit"
  (let ([p (make-project "created-on-disk"
             (list (cons ".cz" "(root)\n")
                   (cons "src/main.sls" "(library (main) (export x) (import (chezscheme) (b)) (define x bv))\n")))])
    (with-server (c)
      (let ([main (open! c p "src/main.sls")])
        (sync c)
        (check-equal? '("expansion-error") (codes (last-publication c main)))
        (write-project-file! p "lib/b.sls" "(library (b) (export bv) (import (chezscheme)) (define bv 1))\n")
        (check (wait-until 10 (lambda () (sync c) (equal? '() (codes (last-publication c main))))))))
    (remove-project! p)))

(test "a configuration changed on disk reaches the open documents of its project without an edit"
  (let ([p (make-project "configured-on-disk" (cons (cons ".cz" "(root)\n") clashing-libraries))])
    (with-server (c)
      (let ([main (open! c p "src/main.sls")])
        (sync c)
        (check-equal? '("ambiguous-library") (codes (last-publication c main)))
        (write-project-file! p ".cz" "(root) (library-directories \"src\")\n")
        (check (wait-until 10 (lambda () (sync c) (equal? '() (codes (last-publication c main))))))))
    (remove-project! p)))

(test "a project with a directory that cannot be read is configured and analysed, with a note in the layout"
  (let ([p (make-project "unreadable-directory"
             (list (cons ".cz" "(root)\n")
                   (cons "a.sls" "(library (a) (export f) (import (chezscheme)) (define (f) (car 1 2)))\n")
                   (cons "locked/b.sls" "(library (b) (export) (import (chezscheme)))\n")))])
    (chmod (project-file p "locked") 0)
    (with-server (c)
      (let ([a (open! c p "a.sls")])
        (sync c)
        (check-equal? '("argument-count") (codes (last-publication c a)))
        (check (exists (lambda (m) (contains? (format "~a could not be read (permission denied)" (project-file p "locked")) m))
                       (log-messages c)))))
    (chmod (project-file p "locked") #o755)
    (remove-project! p)))

(test "a project whose directory becomes unreadable does not stop the poll of another project"
  (let ([locked (make-project "poll-locked"
                  (list (cons ".cz" "(root)\n")
                        (cons "a.sls" "(library (a) (export) (import (chezscheme)))\n")
                        (cons "locked/b.sls" "(library (b) (export) (import (chezscheme)))\n")))]
        [p (make-project "poll-other"
             (list (cons ".cz" "(root)\n")
                   (cons "src/main.sls" "(library (main) (export x) (import (chezscheme) (b)) (define x bv))\n")))])
    (with-server (c)
      (open! c locked "a.sls")
      (let ([main (open! c p "src/main.sls")])
        (sync c)
        (check-equal? '("expansion-error") (codes (last-publication c main)))
        (chmod (project-file locked "locked") 0)
        (write-project-file! p "lib/b.sls" "(library (b) (export bv) (import (chezscheme)) (define bv 1))\n")
        (check (wait-until 10 (lambda () (sync c) (equal? '() (codes (last-publication c main))))))
        (check (not (contains? "checking the projects for changes failed" (client-stderr c))))))
    (chmod (project-file locked "locked") #o755)
    (remove-project! locked)
    (remove-project! p)))

(test "a layout whose notes alone change is shown again, and its documents are not analysed again"
  (let* ([p (make-project "notes-changed" (list (cons ".cz" "(root)\n") (cons "analyses" "")))]
         [counter (project-file p "analyses")])
    (write-project-file! p "a.sls"
      (format "(library (a) (export) (import (chezscheme))\n  (define-syntax m (lambda (x) (let ([p (open-output-file ~s 'append)]) (display \"x\" p) (close-port p)) #'1))\n  (define v (m)))\n"
        counter))
    (with-server (c)
      (open! c p "a.sls")
      (sync c)
      (check-equal? 1 (string-length (read-file counter)))
      (mkdir (project-file p "locked"))
      (chmod (project-file p "locked") 0)
      (check (wait-until 10 (lambda () (sync c) (exists (lambda (m) (contains? "locked could not be read" m)) (log-messages c)))))
      (sync c)
      (check-equal? 1 (string-length (read-file counter))))
    (chmod (project-file p "locked") #o755)
    (remove-project! p)))

;; Every analysis starts a worker, whose new entry in /proc changes the
;; project the document belongs to.
(test "a document in /proc is analysed once, also while the poll finds its project changed"
  (let* ([p (make-project "proc-document" (list (cons "analyses" "")))] [counter (project-file p "analyses")]
         [analyses (lambda () (if (file-exists? counter) (string-length (read-file counter)) 0))])
    (with-server (c)
      (let ([uri "file:///proc/self/../x.ss"])
        (open-document! c uri 1
          (format "(define-syntax m (lambda (x) (let ([p (open-output-file ~s 'append)]) (display \"x\" p) (close-port p)) #'1))\n(m)\n(car 1 2)\n"
            counter))
        (sync c)
        (check-equal? '("argument-count") (codes (last-publication c uri)))
        (check-equal? 1 (analyses))
        (sleep (make-time 'time-duration 0 5))
        (sync c)
        (check-equal? 1 (analyses))))
    (remove-project! p)))

(test "a project whose last document is closed is no longer polled"
  (let ([closed (make-project "poll-closed" (list (cons ".cz" "(root)\n") (cons "src/a.sls" "(library (a) (export) (import (chezscheme)))\n")))]
        [p (make-project "poll-open" (list (cons ".cz" "(root)\n") (cons "b.sls" "(library (b) (export) (import (chezscheme)))\n")))])
    (with-server (c)
      (open! c p "b.sls")
      (let ([a (open! c closed "src/a.sls")])
        (sync c)
        (close-document! c a)
        (sync c)
        (let ([shown (length (log-messages c))])
          (write-project-file! closed "lib/c.sls" "(library (c) (export) (import (chezscheme)))\n")
          (sleep (make-time 'time-duration 0 5))
          (sync c)
          (check-equal? shown (length (log-messages c))))))
    (remove-project! closed)
    (remove-project! p)))

(define code-action-capabilities
  '((textDocument (publishDiagnostics (relatedInformation . #t))
                  (codeAction (codeActionLiteralSupport (codeActionKind (valueSet . #("quickfix"))))))
    (workspace (workspaceEdit (documentChanges . #t) (resourceOperations . #("create"))))))

(define (code-actions c uri d)
  (vector->list
    (response-result
      (request c "textDocument/codeAction"
        (list (cons 'textDocument (list (cons 'uri uri)))
              (cons 'range (field d 'range))
              (cons 'context (list (cons 'diagnostics (vector d)))))))))

(test "an ambiguous import carries each file as related information, and its code actions write the layout"
  (let ([p (make-project "ambiguous-actions" clashing-libraries)])
    (mkdir (project-file p ".git"))
    (let ([c (start-server)] [config-uri (path->uri (project-file p ".cz"))])
      (dynamic-wind
        (lambda () (initialize! c code-action-capabilities))
        (lambda ()
          (let ([main (open! c p "src/main.sls")])
            (sync c)
            (let ([d (find (lambda (d) (equal? (field d 'code) "ambiguous-library"))
                           (vector->list (field (last-publication c main) 'diagnostics)))])
              (check-equal? '((start (line . 1) (character . 23)) (end (line . 1) (character . 26))) (field d 'range))
              (check-equal?
                (list (list (path->uri (project-file p "src/a.sls")) '((start (line . 0) (character . 9)) (end (line . 0) (character . 12))))
                      (list (path->uri (project-file p "test/a.sls")) '((start (line . 0) (character . 9)) (end (line . 0) (character . 12)))))
                (map (lambda (r) (list (field r 'location 'uri) (field r 'location 'range)))
                     (vector->list (field d 'relatedInformation))))
              (let ([actions (code-actions c main d)])
                (check-equal? '("Use src for (a): write library-directories to .cz"
                                "Use test for (a): write library-directories to .cz"
                                "Exclude src from library inference"
                                "Exclude test from library inference")
                  (map (lambda (a) (field a 'title)) actions))
                (check-equal? (vector d) (field (car actions) 'diagnostics))
                (check-equal?
                  `#(((kind . "create") (uri . ,config-uri) (options (ignoreIfExists . #t)))
                     ((textDocument (uri . ,config-uri) (version . null))
                      (edits . #(((range (start (line . 0) (character . 0)) (end (line . 0) (character . 0)))
                                  (newText . "(library-directories \"test\" \"src\")\n"))))))
                  (field (cadr actions) 'edit 'documentChanges)))
              (write-project-file! p ".cz" "(exclude \"build/**\")\n")
              (open-document! c config-uri 3 "(exclude \"build/**\")\n")
              (check-equal?
                `#(((textDocument (uri . ,config-uri) (version . 3))
                    (edits . #(((range (start (line . 0) (character . 19)) (end (line . 0) (character . 19)))
                                (newText . " \"test/**\""))))))
                (field (cadddr (code-actions c main d)) 'edit 'documentChanges)))))
        (lambda () (stop-server! c))))
    (remove-project! p)))

(test "an error in an imported library is shown at the import, with its place in the library as related information"
  (let ([p (make-project "dependency-related"
             (list (cons ".cz" "(root)\n")
                   (cons "lib/dep.sls" "(library (lib dep) (export d) (import (chezscheme))\n  (define (d) (undefined-thing)))\n")
                   (cons "main.sls" "(library (main) (export g) (import (chezscheme) (lib dep)) (define (g) (d)))\n")))])
    (let ([c (start-server)])
      (dynamic-wind
        (lambda () (initialize! c code-action-capabilities))
        (lambda ()
          (let ([main (open! c p "main.sls")])
            (sync c)
            (let ([d (vector-ref (field (last-publication c main) 'diagnostics) 0)])
              (check (contains? "error in imported library (lib dep)" (field d 'message)))
              (check-equal?
                `#(((location (uri . ,(path->uri (project-file p "lib/dep.sls")))
                              (range (start (line . 1) (character . 15)) (end (line . 1) (character . 30))))
                    (message . "attempt to reference unbound identifier undefined-thing")))
                (field d 'relatedInformation)))))
        (lambda () (stop-server! c))))
    (remove-project! p)))

(test-exit)
