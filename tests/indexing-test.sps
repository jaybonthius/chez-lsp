(import (chezscheme) (check) (hazards) (lsp index) (lsp indexing) (analysis config) (analysis project) (analysis posix))

;; git's global ignore file is found under these, so no user's own file
;; reaches the layouts these tests compute.
(putenv "HOME" (format "/tmp/cz-indexing-home-~a" (process-id)))
(putenv "XDG_CONFIG_HOME" (format "/tmp/cz-indexing-home-~a/.config" (process-id)))

(define (tiny-library name) (format "(library ~a (export) (import (chezscheme)))\n" name))

(define (project-layout p)
  (compute-project-layout (find-project-config (project-file p "x.ss") (project-root p)) #f))

(test "a task returns only the layouts it computed, each with the one it replaced"
  (let* ([p (make-project "indexing-computed"
              (list (cons ".cz" "(root)\n") (cons "lib/a.sls" (tiny-library "(lib a)"))
                    (cons "lib/b.sls" (tiny-library "(lib b)"))))]
         [root (project-root p)] [layout (project-layout p)] [view (index-view (make-index))])
    (let ([changes (index-paths (list root) (list root) view (make-layout-cache (list layout) no-other-directories)
                     (list (project-file p "lib/a.sls") (project-file p "lib/b.sls")))])
      (check-equal? 2 (length (index-changes-changed changes)))
      (check-equal? '() (index-changes-layouts changes)))
    (write-project-file! p "lib/c.sls" (tiny-library "(lib c)"))
    (let ([computed (index-changes-layouts
                      (index-paths (list root) (list root) view (make-layout-cache (list layout) no-other-directories)
                        (list (project-file p "lib/a.sls") (project-file p "lib/c.sls"))))])
      (check-equal? 1 (length computed))
      (check (eq? layout (cdr (car computed))))
      (check-equal? 3 (length (project-layout-library-files (car (car computed))))))
    (remove-project! p)))

(test "changed files are indexed after those they import"
  (let* ([p (make-project "indexing-changed-order"
              (list (cons ".cz" "(root)\n")
                    (cons "lib/a.sls" "(library (lib a) (export) (import (chezscheme) (lib b)))\n")
                    (cons "lib/b.sls" (tiny-library "(lib b)"))))]
         [root (project-root p)] [paths (list (project-file p "lib/a.sls") (project-file p "lib/b.sls"))])
    (check-equal? (reverse paths)
      (map indexed-file-path
        (index-changes-changed
          (index-paths (list root) (list root) (index-view (make-index)) (make-layout-cache (list (project-layout p)) no-other-directories) paths))))
    (remove-project! p)))

(test "a task checks a layout against its files once, however many of its paths it is given"
  (let* ([p (make-project "indexing-checked-once"
              (list (cons ".cz" "(root)\n") (cons "lib/a.sls" (tiny-library "(lib a)"))))]
         [root (project-root p)] [layout (project-layout p)] [cache (make-layout-cache (list layout) no-other-directories)])
    (check (eq? layout (cached-layout cache (project-layout-config layout))))
    (write-project-file! p "lib/b.sls" (tiny-library "(lib b)"))
    (check (eq? layout (cached-layout cache (project-layout-config layout))))
    (check-equal? '() (layout-cache-computed cache))
    (check (not (eq? layout (cached-layout (make-layout-cache (list layout) no-other-directories) (project-layout-config layout)))))
    (remove-project! p)))

(test "a reported include whose file exists stays in the index, whatever its extension or project"
  (let* ([p (make-project "indexing-include"
              (list (cons ".cz" "(root)\n") (cons "main.sps" "(import (chezscheme))\n(include \"part.inc\")\n")
                    (cons "part.inc" "(define x 1)\n")))]
         [root (project-root p)] [ix (make-index)] [part (project-file p "part.inc")])
    (index-update! ix (failed-summary part "" 'include '() '() '() '()))
    (let ([changes (index-paths (list root) (list root) (index-view ix) (make-layout-cache (list (project-layout p)) no-other-directories)
                     (list part))])
      (check-equal? '() (index-changes-deleted changes)))
    (delete-file part)
    (let ([changes (index-paths (list root) (list root) (index-view ix) (make-layout-cache (list (project-layout p)) no-other-directories)
                     (list part))])
      (check-equal? (list part) (index-changes-deleted changes)))
    (remove-project! p)))

(test-exit)
