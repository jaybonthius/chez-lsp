(import (chezscheme) (check) (hazards) (lsp-client) (analysis path) (analysis posix))

(define (read-file path) (call-with-input-file path get-string-all))

(define (fresh-directory name)
  (let ([dir (format "/tmp/chez-tools-~a-~a" name (process-id))])
    (system (format "rm -rf '~a'" dir))
    (mkdir dir #o700)
    dir))

(define bin (string-append (current-directory) "/build/bin"))
(define source (string-append (current-directory) "/lib/ChezScheme"))

;; A copy of the programs beside expander sources of the test's own, so a
;; test can give the server an expander that fails in a chosen way.
(define (programs-with-expander name doctor!)
  (let* ([dir (fresh-directory name)] [src (string-append dir "/expander-src")])
    (for-each (lambda (p) (system (format "cp '~a/~a' '~a/'" bin p dir)))
      '("chez-lsp.so" "chez-lsp-worker.so" "chez-lsp-build-expander.so"))
    (system (format "mkdir -p '~a/s' && cp '~a'/s/*.ss '~a'/s/*.def '~a/s/' && cp -r '~a/nanopass' '~a/'"
              src source source src source src))
    (doctor! (string-append src "/s/syntax.ss"))
    dir))

(define (append-to-file! path text)
  (call-with-port (open-file-output-port path (file-options no-fail no-truncate) (buffer-mode block) (native-transcoder))
    (lambda (out) (set-port-position! out (port-length out)) (put-string out text))))

(define navigation-project
  (list (cons ".chez-tools" "(root)\n")
        (cons "lib/shapes.sls"
              "(library (lib shapes) (export area) (import (chezscheme))\n  (define (area x) (* x x)))\n")
        (cons "main.sps"
              "(import (chezscheme) (lib shapes))\n(define-syntax twice (syntax-rules () [(_ e) (begin e e)]))\n(twice (display (area 3)))\n(let-syntax ([when (syntax-rules () [(_ e) e])]) (when 1))\n(define (sq y) (* y y))\n")))

(define (position text needle k)
  (let ([at (let loop ([i 0]) (if (string=? (substring text i (+ i (string-length needle))) needle) i (loop (+ i 1))))])
    (let loop ([i 0] [line 0] [column 0])
      (if (= i (+ at k))
          (list (cons 'line line) (cons 'character column))
          (if (char=? (string-ref text i) #\newline) (loop (+ i 1) (+ line 1) 0) (loop (+ i 1) line (+ column 1)))))))

(define (ask c uri text method needle k)
  (request c method (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text needle k)))))

(define (contains? needle haystack)
  (and (string? haystack)
       (let ([n (string-length needle)])
         (let loop ([i 0])
           (and (<= (+ i n) (string-length haystack))
                (or (string=? needle (substring haystack i (+ i n))) (loop (+ i 1))))))))

(define (shown-messages c)
  (map (lambda (m) (field m 'params 'message))
       (filter (lambda (m) (equal? (field m 'method) "window/showMessage")) (client-received c))))

(define (session programs cache name check-session)
  (let ([p (make-project (string-append "project-" name) navigation-project)] [saved (getenv "XDG_CACHE_HOME")])
    (putenv "XDG_CACHE_HOME" cache)
    (let ([c (start-server '("--test") (string-append programs "/chez-lsp.so"))])
      (putenv "XDG_CACHE_HOME" saved)
      (dynamic-wind
        (lambda () (initialize! c))
        (lambda ()
          (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
            (open-document! c uri 1 text)
            (sync c)
            (check-session c uri text)))
        (lambda ()
          (stop-server! c)
          (let ([err (client-stderr c)])
            (when (contains? "internal error" err) (display err)))
          (remove-project! p))))))

(define (entries cache)
  (let ([dir (string-append cache "/chez-tools/expander")])
    (if (file-directory? dir) (list-sort string<? (directory-list dir)) '())))

(define (suffixed? suffix name)
  (and (>= (string-length name) (string-length suffix))
       (string=? suffix (substring name (- (string-length name) (string-length suffix)) (string-length name)))))

(define (has-failed-entry? names) (exists (lambda (n) (contains? ".failed-" n)) names))
(define (has-marker? names) (exists (lambda (n) (suffixed? ".does-not-work" n)) names))

(define (rename-at c uri text needle k new-name)
  (request c "textDocument/rename"
    (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (position text needle k)) (cons 'newName new-name))))

;; A variable is renamed and verified in any session; a macro's uses are
;; known only to the patched expander.
(define (stock-session-checks c uri text)
  (check (vector? (field (response-result (rename-at c uri text "y y)" 0 "z")) 'changes (string->symbol uri))))
  (let ([r (rename-at c uri text "twice (display" 2 "thrice")])
    (check-equal? -32803 (response-error-code r))
    (check (contains? "macro navigation is unavailable" (field r 'error 'message))))
  (let ([r (ask c uri text "textDocument/definition" "twice (display" 2)])
    (check-equal? -32803 (response-error-code r))
    (check (contains? "macro navigation is unavailable" (field r 'error 'message))))
  (check (vector? (response-result (ask c uri text "textDocument/definition" "area 3" 1))))
  (check-equal? -32803 (response-error-code (ask c uri text "textDocument/references" "twice (display" 2)))
  (check (vector? (response-result (ask c uri text "textDocument/references" "area 3" 1))))
  (check-equal? 'null (response-result (ask c uri text "textDocument/documentHighlight" "twice (display" 2)))
  (check (contains? "https://scheme.com/tspl4/" (field (response-result (ask c uri text "textDocument/hover" "display (area" 2))
                                                   'contents 'value)))
  (check-equal? 'null (response-result (ask c uri text "textDocument/hover" "when 1)" 1)))
  (check (exists (lambda (m) (contains? "macro navigation is unavailable" m)) (shown-messages c))))

(test "a damaged entry gives a stock session that navigates variables and refuses macros, and is set aside"
  (let* ([programs (programs-with-expander "fallback-damaged" (lambda (syntax) (void)))]
         [cache (fresh-directory "fallback-damaged-cache")])
    (session programs cache "fallback-built" (lambda (c uri text) (check (vector? (response-result (ask c uri text "textDocument/definition" "twice (display" 2))))))
    (let* ([names (entries cache)] [entry (string-append cache "/chez-tools/expander/" (car names) "/syntax-observer.so")])
      (check-equal? 1 (length names))
      (let ([bv (call-with-port (open-file-input-port entry) get-bytevector-all)])
        (bytevector-u8-set! bv 1000 (fxlogxor (bytevector-u8-ref bv 1000) 1))
        (call-with-port (open-file-output-port entry (file-options no-fail)) (lambda (out) (put-bytevector out bv)))))
    (session programs cache "fallback-damaged" stock-session-checks)
    (let ([names (entries cache)])
      (check (has-failed-entry? names))
      (check (not (has-marker? names))))
    (session programs cache "fallback-rebuilt" (lambda (c uri text) (check (vector? (response-result (ask c uri text "textDocument/definition" "twice (display" 2))))))
    (check (not (has-failed-entry? (entries cache))))
    (system (format "rm -rf '~a' '~a'" programs cache))))

(test "an expander that ends its worker while it loads is set aside, and a second failure of a fresh build is remembered"
  (let* ([programs (programs-with-expander "fallback-exit" (lambda (syntax) (append-to-file! syntax "\n(#%exit 3)\n")))]
         [cache (fresh-directory "fallback-exit-cache")])
    (session programs cache "fallback-exit-1" stock-session-checks)
    (check (has-failed-entry? (entries cache)))
    (check (not (has-marker? (entries cache))))
    (session programs cache "fallback-exit-2" stock-session-checks)
    (check (has-marker? (entries cache)))
    (let ([marker (find (lambda (n) (suffixed? ".does-not-work" n)) (entries cache))])
      (when marker
        (let ([datum (call-with-input-file (string-append cache "/chez-tools/expander/" marker) read)])
          (check (assq 'reason datum))
          (check (assq 'date datum))))
      (session programs cache "fallback-exit-3"
        (lambda (c uri text)
          (stock-session-checks c uri text)
          (check (exists (lambda (m) (and (contains? "does not work with this Chez" m) (contains? "delete" m)))
                         (shown-messages c))))))
    (system (format "rm -rf '~a' '~a'" programs cache))))

(test "an expander that loops while it loads is killed at the expander timeout and set aside, never remembered"
  (let* ([programs (programs-with-expander "fallback-loop" (lambda (syntax) (append-to-file! syntax "\n(let loop () (loop))\n")))]
         [cache (fresh-directory "fallback-loop-cache")])
    (session programs cache "fallback-loop-1" stock-session-checks)
    (session programs cache "fallback-loop-2" stock-session-checks)
    (check (has-failed-entry? (entries cache)))
    (check (not (has-marker? (entries cache))))
    (check (wait-until 2 (lambda () (null? (processes-matching (string-append programs "/chez-lsp-worker[.]so"))))))
    (system (format "rm -rf '~a' '~a'" programs cache))))

(test "a worker whose expansion adapter fails its self-test keeps diagnostics and refuses semantic requests"
  (let ([p (make-project "adapter-doctored" navigation-project)])
    (putenv "CHEZ_TOOLS_TEST_DOCTORED_SHAPES" "1")
    (let ([c (start-server)])
      (putenv "CHEZ_TOOLS_TEST_DOCTORED_SHAPES" "")
      (initialize! c)
      (let* ([uri (path->uri (project-file p "main.sps"))]
             [text (string-append (read-file (project-file p "main.sps")) "(car 1 2)\n")])
        (open-document! c uri 1 text)
        (sync c)
        (check (exists (lambda (pub) (positive? (vector-length (field pub 'diagnostics)))) (publications c uri)))
        (let ([r (ask c uri text "textDocument/definition" "area 3" 1)])
          (check-equal? -32803 (response-error-code r))
          (check (contains? "semantic features are unavailable" (field r 'error 'message)))
          (check (contains? "renamed-x" (field r 'error 'message)))))
      (stop-server! c))
    (remove-project! p)))

(define (faulting-project name once?)
  (let ([p (make-project name (list (cons ".chez-tools" "(root)\n")))])
    (call-with-output-file (project-file p "main.sps")
      (lambda (out)
        (fprintf out "(import (chezscheme))\n")
        (if once?
            (fprintf out "(define-syntax fault (lambda (x) (unless (file-exists? ~s) (call-with-output-file ~s (lambda (out) (void))) ((foreign-procedure \"_exit\" (int) void) 255)) #'(void)))\n"
              (project-file p "marker") (project-file p "marker"))
            (fprintf out "(define-syntax fault (lambda (x) ((foreign-procedure \"_exit\" (int) void) 255)))\n"))
        (fprintf out "(define-syntax twice (syntax-rules () [(_ e) (begin e e)]))\n(fault)\n(twice (display 1))\n")))
    p))

(define (faulting-session name once? check-session)
  (let ([p (faulting-project name once?)] [c (start-server)])
    (initialize! c)
    (let* ([uri (path->uri (project-file p "main.sps"))] [text (read-file (project-file p "main.sps"))])
      (open-document! c uri 1 text)
      (sync c)
      (check-session c uri text))
    (stop-server! c)
    (remove-project! p)))

(test "a patched worker's fault that a stock worker does not repeat makes the session's workers stock"
  (faulting-session "fault-once" #t
    (lambda (c uri text)
      (check (exists (lambda (m) (contains? "a worker with the patched expander failed where one without it did not" m))
                     (shown-messages c)))
      (let ([r (ask c uri text "textDocument/definition" "twice (display" 2)])
        (check-equal? -32803 (response-error-code r))
        (check (contains? "macro navigation is unavailable" (field r 'error 'message)))))))

(test "a patched worker's fault that a stock worker repeats is the project's, and both deaths count"
  (faulting-session "fault-always" #f
    (lambda (c uri text)
      (check (exists (lambda (m) (contains? "failed 3 times" m)) (shown-messages c)))
      (check (not (exists (lambda (m) (contains? "macro navigation is unavailable" m)) (shown-messages c))))
      (check (exists (lambda (pub)
                       (exists (lambda (d) (contains? "the worker exited with status 255" (field d 'message)))
                               (vector->list (field pub 'diagnostics))))
                     (publications c uri))))))

(test-exit)
