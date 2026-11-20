(import (chezscheme) (check) (hazards) (lsp-client) (lsp json) (analysis path))

(define (contains? needle haystack)
  (and (string? haystack)
       (let ([n (string-length needle)])
         (let loop ([i 0])
           (and (fx<= (fx+ i n) (string-length haystack))
                (or (string=? needle (substring haystack i (fx+ i n))) (loop (fx+ i 1))))))))

(define (read-file path) (call-with-input-file path get-string-all))

(define (last-publication c uri)
  (let ([ps (publications c uri)]) (and (pair? ps) (car (last-pair ps)))))

(define (messages publication)
  (if publication
      (map (lambda (d) (field d 'message)) (vector->list (field publication 'diagnostics)))
      '()))

(define (open-and-settle! c p name)
  (let ([uri (path->uri (project-file p name))])
    (open-document! c uri 1 (read-file (project-file p name)))
    (sync c)
    (last-publication c uri)))

(define (failure-of publication)
  (find (lambda (m) (contains? "Chez could not check this file" m)) (messages publication)))

(define (log-lines c)
  (let ([s (client-stderr c)])
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(fx= i (string-length s)) (reverse acc)]
        [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
        [else (loop (fx+ i 1) start acc)]))))

(define (words s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (if (fx> i start) (cons (substring s start i) acc) acc))]
      [(char=? (string-ref s i) #\space) (loop (fx+ i 1) (fx+ i 1) (if (fx> i start) (cons (substring s start i) acc) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (whole-thread-line? l)
  (let ([w (member "output:" (words l))])
    (and w
         (let ([rest (cdr w)])
           (and (fx= (length rest) 4)
                (string=? (car rest) "thread") (string->number (cadr rest))
                (string=? (caddr rest) "line") (string->number (cadddr rest)))))))

(define (preload-hazard? h) (assoc "preload.ss" (hazard-files h)))

(define c (start-server))
(initialize! c)

(define projects '())

(for-each
  (lambda (h)
    (test (string-append "the server survives the hazard " (hazard-name h))
      (let* ([p (let ([p (make-project (string-append "lsp-" (hazard-name h)) (hazard-project-entries h))])
                  (set! projects (cons p projects))
                  p)]
             [start (current-time 'time-monotonic)]
             [a (open-and-settle! c p "a.sls")])
        (cond
          [(hazard-expected h)
           (check (contains? (hazard-expected h) (failure-of a)))
           (when (preload-hazard? h) (check (contains? "preload.ss called" (failure-of a))))]
          [else (check-equal? (list (hazard-name h) #f) (list (hazard-name h) (failure-of a)))])
        (when (preload-hazard? h) (check (< (seconds-since start) 5)))
        (when (hazard-follow-up h)
          (let ([b (open-and-settle! c p "b.sls")])
            (check (or (contains? (hazard-follow-up h) (failure-of b))
                       (exists (lambda (m) (contains? (hazard-follow-up h) m)) (messages b))))))
        (when (equal? (hazard-name h) "timer-handler")
          (check-equal? #f (failure-of (open-and-settle! c p "b.sls"))))
        ;; After a preload's failures the project's workers are paused for
        ;; a minute, as a crash loop must be.
        (unless (preload-hazard? h)
          (check (member ok-library-message (messages (open-and-settle! c p "zz-ok.sls")))))
        (check (wait-until 3 (lambda () (<= (length (worker-pids-in (project-root p))) 3)))))))
  hazards)

(test "output printed during an analysis reaches the log whole, partial lines included"
  (let ([lines (log-lines c)])
    (check (exists (lambda (l) (contains? "output: printed line 0" l)) lines))
    (check (exists (lambda (l) (contains? "output: no newline at the end" l)) lines))
    (let ([threads (filter (lambda (l) (contains? "output: thread " l)) lines)]
          [analysis (filter (lambda (l) (contains? "output: analysis line " l)) lines)])
      (check (pair? threads))
      (check (pair? analysis))
      (check-equal? '() (filter (lambda (l) (not (whole-thread-line? l))) threads)))))

(test "a process a macro starts writes to the worker's standard error, a socket"
  (check (exists (lambda (l) (contains? "2 -> socket:" l)) (log-lines c))))

(test "a worker flooding its standard error cannot flood the log"
  (check (< (string-length (client-stderr c)) (* 4 1024 1024)))
  (check (exists (lambda (l) (contains? "further standard error output of this analysis is discarded" l)) (log-lines c))))

(test "standard output carries only frames throughout"
  (check (not (find (lambda (m) (vector? m)) (client-received c)))))

(stop-server! c)

(test "no worker or helper outlives the server"
  (check (wait-until 2 (lambda () (for-all (lambda (p) (null? (worker-pids-in (project-root p)))) projects))))
  (check (wait-until 1 (lambda () (null? (processes-matching "sleep 60[7]"))))))

(for-each remove-project! projects)

(test-exit)
