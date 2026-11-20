(import (chezscheme) (check) (hazards) (programs) (lsp json))

(define linter (string-append (current-directory) "/build/bin/chez-lint.so"))

(define (field json . keys)
  (fold-left (lambda (x key) (and (pair? x) (cond [(assq key x) => cdr] [else #f]))) json keys))

(define (contains? needle haystack)
  (and (string? haystack)
       (let ([n (string-length needle)])
         (let loop ([i 0])
           (and (fx<= (fx+ i n) (string-length haystack))
                (or (string=? needle (substring haystack i (fx+ i n))) (loop (fx+ i 1))))))))

(define (lint-json root)
  (let ([r (run-program linter (list "--jobs" "1" "--format" "json" root) root 120)])
    (values r (guard (c [#t #f]) (json-read-bytevector (program-output r))))))

(define (file-entry report root name)
  (find (lambda (f) (equal? (field f 'path) (string-append root "/" name)))
        (vector->list (field report 'files))))

(define (messages entry)
  (map (lambda (d) (field d 'message)) (vector->list (field entry 'findings))))

(define (preload-hazard? h) (assoc "preload.ss" (hazard-files h)))

(for-each
  (lambda (h)
    (test (string-append "the linter survives the hazard " (hazard-name h))
      (let* ([p (make-project (string-append "lint-" (hazard-name h)) (hazard-project-entries h))]
             [root (project-root p)])
        (let-values ([(r report) (lint-json root)])
          (check report)
          (when report
            (let ([a (file-entry report root "a.sls")] [ok (file-entry report root "zz-ok.sls")])
              (cond
                [(preload-hazard? h)
                 (check-equal? "blocked" (field a 'status))
                 (check (contains? (hazard-expected h) (field a 'reason)))
                 (check (contains? "preload.ss called" (field a 'reason)))
                 (check (< (program-seconds r) 5))]
                [(hazard-expected h)
                 (check-equal? "blocked" (field a 'status))
                 (check (contains? (hazard-expected h) (field a 'reason)))
                 (check-equal? "ok" (field ok 'status))
                 (check (member ok-library-message (messages ok)))]
                [else
                 (check-equal? (list (hazard-name h) "ok") (list (hazard-name h) (field a 'status)))
                 (check-equal? "ok" (field ok 'status))
                 (check (member ok-library-message (messages ok)))])
              (when (hazard-follow-up h)
                (let ([b (file-entry report root "b.sls")])
                  (check (or (contains? (hazard-follow-up h) (field b 'reason))
                             (exists (lambda (m) (contains? (hazard-follow-up h) m)) (messages b))))))
              (when (equal? (hazard-name h) "timer-handler")
                (check-equal? "ok" (field (file-entry report root "b.sls") 'status))))))
        (check (wait-until 1 (lambda () (null? (worker-pids-in root)))))
        (remove-project! p))))
  hazards)

(test "no helper a macro started outlives its worker"
  (check (wait-until 1 (lambda () (null? (processes-matching "sleep 60[7]"))))))

(test-exit)
