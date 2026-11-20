(import (chezscheme) (check) (hazards) (lsp analysis) (analysis document) (analysis config) (analysis project) (analysis text)
        (analysis diagnostic))

(define project (make-project "analysis" (list (cons ".chez-tools" "(root)\n"))))
(define config (default-project-config (project-root project)))
(define layout (compute-project-layout config #f))
(define path (project-file project "includer.sls"))

(define (result-for text conditions files includes)
  (let* ([t (make-text text)] [c (read-document config path t)] [kind (file-kind-of config path c '())]
         [request (make-analysis-request path t c kind (file-kind-guessed? config path c '()) layout)])
    (analysis-from-result
      (list (cons 'type "result") (cons 'id 1) (cons 'status "complete") (cons 'failure 'null)
            (cons 'conditions (list->vector conditions))
            (cons 'files (list->vector (cons (vector path (text-hash t) 'null 'null) files)))
            (cons 'includes (list->vector includes))
            (cons 'absent (vector)) (cons 'recycle #f) (cons 'heapBytes 0))
      request #f)))

(define (summary a p)
  (map (lambda (d) (list (diagnostic-rule d) (diagnostic-start d) (diagnostic-message d)))
       (analysis-diagnostics-for a p)))

(test "a finding in an include that cannot be read again is reported on its includer"
  (let ([a (result-for "(library (a) (export f) (import (chezscheme)) (include \"inc.ss\"))\n"
             (list (list (cons 'rule "argument-count") (cons 'message "possible incorrect argument count in call (car 1 2)")
                         (cons 'span (vector 1 12 21)) (cons 'form 0) (cons 'dependency 'null)
                         (cons 'location "/nonexistent/inc.ss:1:13") (cons 'libraries (vector))))
             (list (vector "/nonexistent/inc.ss" "0" 'null 'null))
             (list 1))])
    (check-equal?
      '((argument-count 1 "warning in included file /nonexistent/inc.ss: possible incorrect argument count in call (car 1 2) (at /nonexistent/inc.ss:1:13)"))
      (summary a path))))

(remove-project! project)

(test "an analysis records whether its file's kind was guessed"
  (let ([analysed (lambda (guessed?)
                    (let* ([t (make-text "(import (chezscheme))\n")] [c (read-document config path t)])
                      (analysis-from-result
                        (list (cons 'type "result") (cons 'id 1) (cons 'status "complete") (cons 'failure 'null)
                              (cons 'conditions (vector)) (cons 'files (vector (vector path (text-hash t) 'null 'null)))
                              (cons 'includes (vector)) (cons 'absent (vector)) (cons 'recycle #f) (cons 'heapBytes 0))
                        (make-analysis-request path t c 'script guessed? layout) #f)))])
    (check-equal? #t (analysis-kind-guessed? (analysed #t)))
    (check-equal? #f (analysis-kind-guessed? (analysed #f)))
    (check-equal? #f (analysis-kind-guessed? (failed-analysis path (make-text "") "no worker")))))

(test-exit)
