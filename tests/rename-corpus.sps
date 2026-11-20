(import (chezscheme) (lsp-client) (hazards) (analysis path) (only (analysis posix) process-id))

;; CHEZ_TOOLS_RENAME_CORPORA is colon-separated NAME=DIR entries, NAME being
;; the first part of the paths in tests/data/rename-sweep.ss and DIR the
;; directory they are relative to. Each corpus is copied, so that the
;; configuration the expectations give it, such as the files it excludes,
;; is written beside it and not into it.
(define corpora
  (let ([v (getenv "CHEZ_TOOLS_RENAME_CORPORA")])
    (if (not v)
        '()
        (let loop ([parts (let split ([s v])
                            (let ([i (let f ([i 0]) (cond [(= i (string-length s)) #f] [(char=? (string-ref s i) #\:) i] [else (f (+ i 1))]))])
                              (if i (cons (substring s 0 i) (split (substring s (+ i 1) (string-length s)))) (list s))))])
          (if (null? parts)
              '()
              (let* ([p (car parts)] [i (let f ([i 0]) (cond [(= i (string-length p)) #f] [(char=? (string-ref p i) #\=) i] [else (f (+ i 1))]))])
                (if i
                    (cons (cons (substring p 0 i) (substring p (+ i 1) (string-length p))) (loop (cdr parts)))
                    (loop (cdr parts)))))))))

(define data (call-with-input-file "tests/data/rename-sweep.ss"
               (lambda (in) (let loop ([acc '()]) (let ([x (read in)]) (if (eof-object? x) (reverse acc) (loop (cons x acc))))))))

(define cases (filter (lambda (x) (memq (car x) '(local export))) data))

(define (configuration name)
  (let ([entry (find (lambda (x) (and (eq? (car x) 'configuration) (string=? (cadr x) name))) data)])
    (if entry (caddr entry) "")))

;; A refusal by verification, as opposed to one by a check of the plan,
;; which the recorded verdicts do not judge.
(define verification-messages
  '("renaming would change the expanded program" "renaming would cause:" "renaming cannot be verified"
    "renaming could not be verified"))

(define (prefix? p s) (and (<= (string-length p) (string-length s)) (string=? p (substring s 0 (string-length p)))))

(define (read-file path) (call-with-input-file path get-string-all))

(define (token-delimiter? c) (or (char-whitespace? c) (memv c '(#\( #\) #\[ #\] #\' #\` #\, #\@ #\"))))

(define (token-at? text i name)
  (let ([n (string-length name)])
    (and (<= (+ i n) (string-length text))
         (string=? (substring text i (+ i n)) name)
         (or (= i 0) (token-delimiter? (string-ref text (- i 1))))
         (or (= (+ i n) (string-length text)) (token-delimiter? (string-ref text (+ i n)))))))

(define (line-start text line)
  (let loop ([i 0] [l 1])
    (cond
      [(= l line) i]
      [(= i (string-length text)) #f]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ l 1))]
      [else (loop (+ i 1) l)])))

(define (skip-space text i) (if (and (< i (string-length text)) (char-whitespace? (string-ref text i))) (skip-space text (+ i 1)) i))

(define (literal-at? text i s)
  (and (<= (+ i (string-length s)) (string-length text)) (string=? (substring text i (+ i (string-length s))) s)))

;; The binder the sweep picked on a line: the first name of a let, let*,
;; letrec or letrec* binding list, or the first formal of a lambda.
(define (local-binder text line name)
  (let ([start (line-start text line)])
    (and start
         (let ([end (let f ([i start]) (if (or (= i (string-length text)) (char=? (string-ref text i) #\newline)) i (f (+ i 1))))])
           (let loop ([i start])
             (and (< i end)
                  (or (and (char=? (string-ref text i) #\()
                           (let ([head (find (lambda (h) (literal-at? text (+ i 1) h)) '("letrec*" "letrec" "let*" "let" "lambda"))])
                             (and head
                                  (let* ([j (skip-space text (+ i 1 (string-length head)))])
                                    (and (< j (string-length text)) (char=? (string-ref text j) #\()
                                         (let ([k (if (string=? head "lambda")
                                                      (+ j 1)
                                                      (let ([k (skip-space text (+ j 1))])
                                                        (and (< k (string-length text)) (memv (string-ref text k) '(#\( #\[)) (+ k 1))))])
                                           (and k (token-at? text k name) k)))))))
                      (loop (+ i 1)))))))))

;; The name of a definition form, (define NAME …), (define (NAME …) …) or
;; another form whose head starts with define.
(define (definition text name)
  (let loop ([i 0])
    (and (< i (string-length text))
         (or (and (literal-at? text i "(define")
                  (let* ([j (let f ([j (+ i 7)]) (if (and (< j (string-length text)) (not (char-whitespace? (string-ref text j)))) (f (+ j 1)) j))]
                         [j (skip-space text j)]
                         [j (if (and (< j (string-length text)) (char=? (string-ref text j) #\()) (+ j 1) j)])
                    (and (token-at? text j name) j)))
             (loop (+ i 1))))))

(define (position-of text offset)
  (let loop ([i 0] [line 0] [column 0])
    (if (= i offset)
        (list (cons 'line line) (cons 'character column))
        (if (char=? (string-ref text i) #\newline) (loop (+ i 1) (+ line 1) 0) (loop (+ i 1) line (+ column 1))))))

(define (slow-request c method params)
  (let ([id (send-request c method params)])
    (await-message c (lambda (m) (and (pair? m) (equal? (field m 'id) id) (or (assq 'result m) (assq 'error m)))) 600)))

(define failures 0)
(define counts (make-hashtable equal-hash equal?))

(define (run-corpus name original)
  (let* ([mine (filter (lambda (x) (string=? (cadr x) name)) cases)]
         [root (format "/tmp/chez-tools-rename-corpus-~a-~a" name (process-id))]
         [opened (make-hashtable string-hash string=?)])
    (system (format "rm -rf '~a' && cp -r '~a' '~a'" root original root))
    (call-with-output-file (string-append root "/.chez-tools")
      (lambda (out) (put-string out (string-append "(root)\n" (configuration name) "\n")))
      'replace)
    (let ([c (start-server)])
      (dynamic-wind
        void
        (lambda ()
          (initialize! c '() (list (path->uri root)))
          (for-each
            (lambda (x)
              (let* ([kind (car x)] [file (string-append root "/" (caddr x))] [text (read-file file)] [uri (path->uri file)]
                     [old (if (eq? kind 'local) (list-ref x 4) (list-ref x 3))]
                     [new (if (eq? kind 'local) (list-ref x 5) (list-ref x 4))]
                     [expected (car (last-pair x))]
                     [at (if (eq? kind 'local) (local-binder text (list-ref x 3) old) (definition text old))])
                (unless (hashtable-contains? opened uri)
                  (hashtable-set! opened uri #t)
                  (open-document! c uri 1 text))
                (slow-request c "chez-tools/sync" '())
                (if (not at)
                    (begin
                      (set! failures (+ failures 1))
                      (printf "~s: the binding is not in the corpus's text\n" x))
                    (let* ([r (slow-request c "textDocument/rename"
                                (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position-of text at))
                                      (cons 'newName new)))]
                           [message (field r 'error 'message)]
                           [verdict (cond
                                      [(not (field r 'error)) 'accepted]
                                      [(and (string? message) (exists (lambda (p) (prefix? p message)) verification-messages)) 'refused]
                                      [else 'refused-by-plan])])
                      (hashtable-update! counts (list name kind expected verdict) (lambda (n) (+ n 1)) 0)
                      (unless (or (eq? verdict expected) (and (eq? verdict 'refused-by-plan) (eq? expected 'refused)))
                        (unless (eq? verdict 'refused-by-plan) (set! failures (+ failures 1)))
                        (printf "~s: ~a~a\n" x verdict (if message (format ": ~a" message) "")))))))
            mine))
        (lambda () (stop-server! c) (system (format "rm -rf '~a'" root)))))))

(if (null? corpora)
    (printf "rename corpus: skipped, CHEZ_TOOLS_RENAME_CORPORA is not set\n")
    (for-each
      (lambda (entry)
        (run-corpus (car entry) (cdr entry))
        (for-each
          (lambda (kind)
            (let ([n (lambda (expected verdict) (hashtable-ref counts (list (car entry) kind expected verdict) 0))])
              (printf "rename corpus ~a, ~a renames: ~a accepted and ~a refused as recorded; ~a false refusals by verification, ~a refusals now accepted; ~a recorded as accepted refused by a check of the plan\n"
                (car entry) kind (n 'accepted 'accepted) (+ (n 'refused 'refused) (n 'refused 'refused-by-plan))
                (n 'accepted 'refused) (n 'refused 'accepted) (n 'accepted 'refused-by-plan))))
          '(local export)))
      corpora))

(exit (if (= failures 0) 0 1))
