(import (chezscheme) (check) (hazards) (lsp absent-paths) (analysis posix))

(define (absent-in p . names)
  (let ([a (make-absent-paths)])
    (absent-paths-add! a (map (lambda (name) (project-file p name)) names))
    a))

(define (shell p fmt . names) (system (apply format fmt (map (lambda (name) (project-file p name)) names))))

(test "a set counts each path once and starts with none"
  (let ([a (make-absent-paths)])
    (check-equal? 0 (absent-paths-count a))
    (check-equal? #f (absent-paths-appeared? a))
    (absent-paths-add! a '("/nowhere/a.sls" "/nowhere/b.sls" "/nowhere/a.sls"))
    (absent-paths-add! a '("/nowhere/b.sls" "/nowhere/c/a.sls"))
    (check-equal? 3 (absent-paths-count a))
    (check-equal? #f (absent-paths-appeared? a))
    (check-raises assertion-violation? (absent-paths-add! a '(a)))
    (check-raises assertion-violation? (absent-paths-appeared? '()))))

(test "a path has appeared exactly when something is there, and never because its directory changed"
  (let* ([p (make-project "absent-paths" (list (cons "d/present.sls" "") (cons "file" "")))]
         [a (absent-in p "d/a.sls" "d/a.ss" "gone/deep/a.sls" "file/a.sls")])
    (check-equal? #f (absent-paths-appeared? a))
    (write-project-file! p "d/b.sls" "")
    (shell p "mv '~a' '~a'" "d/b.sls" "d/present.sls")
    (check-equal? #f (absent-paths-appeared? a))
    (shell p "ln -s nowhere '~a'" "d/a.ss")
    (check-equal? #f (absent-paths-appeared? a))
    (write-project-file! p "d/nowhere" "")
    (check-equal? #t (absent-paths-appeared? a))
    (delete-file (project-file p "d/nowhere"))
    (check-equal? #f (absent-paths-appeared? a))
    (write-project-file! p "gone/a.sls" "")
    (check-equal? #f (absent-paths-appeared? a))
    (write-project-file! p "gone/deep/a.sls" "")
    (check-equal? #t (absent-paths-appeared? a))
    (shell p "rm -r '~a'" "gone")
    (check-equal? #f (absent-paths-appeared? a))
    (write-project-file! p "target/deep/a.sls" "")
    (shell p "ln -s '~a' '~a'" "target" "gone")
    (check-equal? #t (absent-paths-appeared? a))
    (remove-project! p)))

(test "a file that appears in a directory that can be searched and not listed is seen"
  (let* ([p (make-project "absent-paths-unlistable" (list (cons "d/present.sls" "")))] [a (absent-in p "d/a.sls")])
    (chmod (project-file p "d") #o300)
    (check-equal? #f (absent-paths-appeared? a))
    (write-project-file! p "d/a.sls" "")
    (check-equal? #t (absent-paths-appeared? a))
    (chmod (project-file p "d") #o700)
    (remove-project! p)))

(test-exit)
