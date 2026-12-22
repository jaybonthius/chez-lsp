(import (chezscheme) (check) (hazards) (lsp-client) (analysis path))

(define (read-file path) (call-with-input-file path get-string-all))

(define (codes publication)
  (map (lambda (d) (field d 'code)) (vector->list (field publication 'diagnostics))))

(define (latest-codes c uri)
  (let ([ps (publications c uri)]) (if (null? ps) '() (codes (car (last-pair ps))))))

(define overlay-project
  (list (cons ".cz" "(root)\n")
        (cons "lib/a.sls" "(library (lib a) (export f) (import (chezscheme)) (include \"part.ss\") (define (f) x))\n")
        (cons "lib/part.ss" "(define x 1)\n")
        (cons "part.ss" "(define unrelated 2)\n")
        (cons "main.sps" "(import (chezscheme) (lib a))\n(display (f))\n")))

(test "an importer of an open library with unsaved edits gets the edited text's diagnostics, and the file's again once it is closed unsaved"
  (let* ([p (make-project "overlay-importer" overlay-project)] [c (start-server)])
    (initialize! c)
    (let ([main (path->uri (project-file p "main.sps"))] [lib (path->uri (project-file p "lib/a.sls"))])
      (open-document! c main 1 (read-file (project-file p "main.sps")))
      (sync c)
      (check-equal? '() (latest-codes c main))
      (open-document! c lib 1 (read-file (project-file p "lib/a.sls")))
      (change-document! c lib 2
        (full-change "(library (lib a) (export g) (import (chezscheme)) (include \"part.ss\") (define (g) x))\n"))
      (sync c)
      (check (member "unbound-identifier" (latest-codes c main)))
      (close-document! c lib)
      (sync c)
      (check-equal? '() (latest-codes c main)))
    (stop-server! c)
    (remove-project! p)))

(test "an overlaid library's relative include is the file beside the library, not one beside its importer"
  (let* ([p (make-project "overlay-include" overlay-project)] [c (start-server)])
    (initialize! c)
    (let ([main (path->uri (project-file p "main.sps"))] [lib (path->uri (project-file p "lib/a.sls"))])
      (open-document! c lib 1
        "(library (lib a) (export f h) (import (chezscheme)) (include \"part.ss\") (define (f) x) (define (h) x))\n")
      (open-document! c main 1 "(import (chezscheme) (lib a))\n(display (h))\n")
      (sync c)
      (check-equal? '() (latest-codes c main))
      (check-equal? '() (latest-codes c lib)))
    (stop-server! c)
    (remove-project! p)))

(test "an edit of an unsaved document that an analysed file does not depend on leaves that file's worker to it"
  (let* ([p (make-project "overlay-unrelated"
              (list (cons ".cz" "(root)\n")
                    (cons "a.sps" "(import (chezscheme))\n(display 1)\n")
                    (cons "b.sps" "(import (chezscheme))\n(display 2)\n")))]
         [c (start-server)])
    (initialize! c)
    (let ([a (path->uri (project-file p "a.sps"))] [b (path->uri (project-file p "b.sps"))])
      (open-document! c a 1 (read-file (project-file p "a.sps")))
      (open-document! c b 1 (read-file (project-file p "b.sps")))
      (change-document! c a 2 (full-change "(import (chezscheme))\n(display 10)\n"))
      (change-document! c b 2 (full-change "(import (chezscheme))\n(display 20)\n"))
      (sync c)
      (change-document! c b 3 (full-change "(import (chezscheme))\n(display 30)\n"))
      (sync c)
      (let ([before (worker-pids-in (project-root p))])
        (change-document! c a 3 (full-change "(import (chezscheme))\n(display 40)\n"))
        (sync c)
        (check-equal? '() (filter (lambda (pid) (not (memv pid before))) (worker-pids-in (project-root p))))))
    (stop-server! c)
    (remove-project! p)))

(test "an unsaved library a script imports past its first form is analysed from its open text"
  (let* ([p (make-project "overlay-script-import"
              (list (cons ".cz" "(root)\n")
                    (cons "lib/b.sls" "(library (lib b) (export k) (import (chezscheme)) (define k 1))\n")
                    (cons "script.ss" "(display 1)\n")))]
         [c (start-server)])
    (initialize! c)
    (let ([script (path->uri (project-file p "script.ss"))] [lib (path->uri (project-file p "lib/b.sls"))])
      (open-document! c lib 1 (read-file (project-file p "lib/b.sls")))
      (change-document! c lib 2 (full-change "(library (lib b) (export k2) (import (chezscheme)) (define k2 1))\n"))
      (open-document! c script 1 (read-file (project-file p "script.ss")))
      (sync c)
      (change-document! c script 2 (full-change "(display 1)\n(import (only (lib b) k2))\n(display k2)\n"))
      (sync c)
      (check-equal? '() (latest-codes c script)))
    (stop-server! c)
    (remove-project! p)))

;; Chez reads an include from disk, so no analysis ever has the unsaved text.
(test "an unsaved file that an imported library includes has its importer analysed once for each change"
  (let* ([p (make-project "overlay-imported-include"
              (list (cons ".cz" "(root)\n")
                    (cons "m.sls" "(library (m) (export x) (import (chezscheme)) (include \"part.ss\"))\n")
                    (cons "part.ss" "(define x 1)\n")
                    (cons "u.sls" "(library (u) (export f) (import (chezscheme) (m)) (define (f) x))\n")))]
         [c (start-server)])
    (initialize! c)
    (let ([u (path->uri (project-file p "u.sls"))] [part (path->uri (project-file p "part.ss"))])
      (open-document! c u 1 (read-file (project-file p "u.sls")))
      (open-document! c part 1 (read-file (project-file p "part.ss")))
      (sync c)
      (let ([before (analyses-sent c)])
        (change-document! c part 2 (full-change "(define x 12)\n"))
        (sync c)
        (change-document! c part 3 (full-change "(define x 123)\n"))
        (sync c)
        (let ([after (analyses-sent c)])
          (check-equal? 4 (- after before))
          (check-equal? after (analyses-after-polls c 3)))
        (change-document! c u 2 (full-change "(library (u) (export f) (import (chezscheme) (m)) (define (f) (list x)))\n"))
        (sync c)
        (check-equal? 5 (- (analyses-sent c) before))))
    (stop-server! c)
    (remove-project! p)))

(test-exit)
