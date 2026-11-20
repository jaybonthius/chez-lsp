(import (chezscheme) (check) (hazards) (programs) (lsp worker) (analysis config) (analysis threads)
        (analysis posix) (analysis project) (analysis text) (lsp analysis) (analysis document) (lsp expander))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

(define bin (string-append (current-directory) "/build/bin"))
(define worker-program (string-append bin "/chez-lsp-worker.so"))
(define builder-program (string-append bin "/chez-lsp-build-expander.so"))
(define source (string-append (current-directory) "/lib/ChezScheme"))

(define (fresh-directory name)
  (let ([dir (format "/tmp/chez-tools-~a-~a" name (process-id))])
    (system (format "rm -rf '~a'" dir))
    (mkdir dir #o700)
    dir))

(define (build! src cache)
  (let ([run (run-program builder-program (list src cache) (current-directory) 120)])
    (values (program-status run) (utf8->string (program-output run)) (utf8->string (program-error-output run))
            (program-seconds run))))

(define (trim s) (if (and (fx> (string-length s) 0) (char=? (string-ref s (fx- (string-length s) 1)) #\newline))
                     (substring s 0 (fx- (string-length s) 1))
                     s))

(define cache (string-append (fresh-directory "expander-cache") "/expander"))

(define key
  (let-values ([(status out err seconds) (build! source cache)])
    (check-equal? 0 (exit-status-code status))
    (printf "building the patched expander: ~,2f s\n" seconds)
    (trim out)))

(define entry (string-append cache "/" key))

(test "the builder writes both objects and a manifest naming them, readable only by their owner"
  (for-each
    (lambda (name)
      (let ([st (file-status (string-append entry "/" name))])
        (check (and st (eq? (file-status-type st) 'regular) (fx= (fxlogand (file-status-mode st) #o077) 0)))))
    '("syntax-observer.so" "env.so" "manifest"))
  (let ([manifest (call-with-input-file (string-append entry "/manifest") read)])
    (check-equal? (list 'key key) (assq 'key manifest))
    (check (exists (lambda (x) (and (pair? x) (eq? (car x) 'file) (equal? (cadr x) "syntax-observer.so"))) manifest))))

(test "the builder reads only the sixteen files of s/, tunix.def and nanopass"
  (let ([copy (fresh-directory "expander-source")])
    (mkdir (string-append copy "/s"))
    (for-each
      (lambda (name) (system (format "cp '~a/s/~a' '~a/s/'" source name copy)))
      '("a6.def" "base-lang.ss" "cmacros.ss" "debug.ss" "default.def" "env.ss" "expand-lang.ss" "layout.ss"
        "primdata.ss" "primref.ss" "primvars.ss" "priminfo.ss" "setup.ss" "syntax.ss" "target-fixnum.ss"
        "types.ss" "tunix.def"))
    (system (format "mkdir -p '~a/nanopass' && cp -r '~a/nanopass/nanopass.ss' '~a/nanopass/nanopass' '~a/nanopass/'"
              copy source source copy))
    (let ([other (string-append (fresh-directory "expander-cache-copy") "/expander")])
      (let-values ([(status out err seconds) (build! copy other)])
        (check-equal? 0 (exit-status-code status))
        (check-equal? key (trim out)))
      (system (format "rm -rf '~a'" (path-parent other))))
    (system (format "rm -rf '~a/s/syntax.ss'" copy))
    (let-values ([(status out err seconds) (build! copy (string-append copy "/cache"))])
      (check-equal? 1 (exit-status-code status))
      (check (string? err)))
    (system (format "rm -rf '~a'" copy))))

(test "two builders of one key at once leave one valid entry"
  (let ([other (string-append (fresh-directory "expander-race") "/expander")] [results (make-mailbox)])
    (do ([i 0 (+ i 1)]) ((= i 2))
      (fork-thread (lambda () (let-values ([(status out err seconds) (build! source other)]) (mailbox-post! results (cons status out))))))
    (let ([a (mailbox-take! results)] [b (mailbox-take! results)])
      (check-equal? '(0 0) (list (exit-status-code (car a)) (exit-status-code (car b))))
      (check-equal? (cdr a) (cdr b)))
    (check-equal? (list key) (directory-list other))
    (system (format "rm -rf '~a'" (path-parent other)))))

(define (copy-entry! to)
  (system (format "rm -rf '~a' && cp -rp '~a' '~a'" to entry to)))

(define (read-bytes path) (call-with-port (open-file-input-port path) get-bytevector-all))
(define (write-bytes! path bv) (call-with-port (open-file-output-port path (file-options no-fail)) (lambda (out) (put-bytevector out bv))))

(define project (make-project "expander-worker" (list (cons ".chez-tools" "(root)\n"))))

(define (first-message dir . arguments)
  (let* ([events (make-mailbox)]
         [config (find-project-config (project-file project "x") (project-root project))]
         [w (start-worker worker-program config (compute-project-layout config #f) dir events (lambda (line) (void))
              arguments)])
    (let loop ()
      (let ([e (mailbox-take! events (deadline-after 20))])
        (cond
          [(mailbox-timeout? e) (worker-kill! w) 'timeout]
          [(memq (worker-event-kind e) '(expander exited))
           (let ([payload (worker-event-payload e)])
             (worker-handle-event! e)
             (worker-kill! w)
             (let wait ()
               (unless (eq? (worker-state w) 'dead)
                 (let ([e (mailbox-take! events (deadline-after 20))])
                   (unless (mailbox-timeout? e)
                     (worker-handle-event! e)
                     (wait)))))
             (if (eq? (worker-event-kind e) 'exited) 'exited (cdr (assq 'expander payload))))]
          [else (loop)])))))

(define (failure-of message) (and (pair? message) (cdr (assq 'failed message))))

(define manifest-problems
  '("the manifest is missing or damaged" "the manifest is for another key" "the manifest is for another recipe"
    "the objects were built for another Chez"))

(define (rejected-before-load? message)
  (let ([f (failure-of message)])
    (and (string? f)
         (or (member f manifest-problems)
             (let ([n (string-length f)])
               (exists (lambda (suffix)
                         (and (fx>= n (string-length suffix))
                              (string=? suffix (substring f (fx- n (string-length suffix)) n))))
                       '("has the wrong hash" "has the wrong length" "cannot be read" "does not exist")))))))

(test "a worker swaps in an intact entry and reports the patched expander"
  (check-equal? "patched" (first-message entry))
  (check-equal? "stock" (first-message #f)))

;; Every damaged or mismatched entry must be refused before anything is
;; loaded from it: a damaged object can load silently or end the process.
(test "damaged and mismatched entries are rejected before they are loaded"
  (let* ([dir (string-append cache "/" key)]
         [object "syntax-observer.so"]
         [good (read-bytes (string-append dir "/" object))]
         [n (bytevector-length good)]
         [damaged (let ([c (string-append (fresh-directory "expander-damaged") "/expander")])
                    (mkdir c #o700)
                    (string-append c "/" key))]
         [rejected 0] [cases 0])
    (define (try! make!)
      (copy-entry! damaged)
      (make! damaged)
      (set! cases (+ cases 1))
      (let ([m (first-message damaged)])
        (if (rejected-before-load? m)
            (set! rejected (+ rejected 1))
            (printf "not rejected before load: ~s\n" m))))
    (for-each
      (lambda (length)
        (try! (lambda (d)
                (let ([bv (make-bytevector length)])
                  (bytevector-copy! good 0 bv 0 length)
                  (write-bytes! (string-append d "/" object) bv)))))
      (list 0 100 1000 10000 100000 300000 (- n 349)))
    (random-seed 7)
    (do ([i 0 (+ i 1)]) ((= i 40))
      (let ([flips (+ 1 (random 3))])
        (try! (lambda (d)
                (let ([bv (bytevector-copy good)])
                  (do ([k 0 (+ k 1)]) ((= k flips))
                    (let ([at (+ 64 (random (- n 64)))])
                      (bytevector-u8-set! bv at (fxlogxor (bytevector-u8-ref bv at) (fxsll 1 (random 8))))))
                  (write-bytes! (string-append d "/" object) bv))))))
    (try! (lambda (d) (delete-file (string-append d "/manifest"))))
    (try! (lambda (d)
            (let ([m (call-with-input-file (string-append d "/manifest") read)])
              (call-with-output-file (string-append d "/manifest")
                (lambda (out) (write (map (lambda (x) (if (eq? (car x) 'key) (list 'key "0000000000000000") x)) m) out))
                'truncate))))
    (try! (lambda (d)
            (let ([m (call-with-input-file (string-append d "/manifest") read)])
              (call-with-output-file (string-append d "/manifest")
                (lambda (out) (write (map (lambda (x) (if (eq? (car x) 'recipe) (list 'recipe 0) x)) m) out))
                'truncate))))
    (try! (lambda (d) (write-bytes! (string-append d "/" object) (read-bytes (string-append d "/env.so")))))
    (check-equal? 51 cases)
    (check-equal? cases rejected)
    (system (format "rm -rf '~a'" (path-parent (path-parent damaged))))))

(test "an entry another user could change is refused"
  (let* ([other (let ([c (string-append (fresh-directory "expander-loose") "/expander")]) (mkdir c #o700) c)]
         [dir (string-append other "/" key)])
    (define (refused-as-writable?)
      (let ([f (failure-of (first-message dir))])
        (and (string? f) (string=? "writable by other users" (substring f (fx- (string-length f) 23) (string-length f))))))
    (copy-entry! dir)
    (chmod (string-append dir "/syntax-observer.so") #o664)
    (check (refused-as-writable?))
    (chmod (string-append dir "/syntax-observer.so") #o600)
    (chmod dir #o770)
    (check (refused-as-writable?))
    (chmod dir #o700)
    (check-equal? "patched" (first-message dir))
    (system (format "rm -rf '~a'" (path-parent other)))))

(test "an entry owned by another user is refused"
  (let ([other (+ (effective-user-id) 1)])
    (check-equal? #f (expander-path-problem cache entry (effective-user-id)))
    (check-equal? (format "~a is owned by another user" cache) (expander-path-problem cache entry other))))

(test "an expander captured before the swap fails the self-test"
  (let ([f (failure-of (first-message entry "--test-stale-expand"))])
    (check (and (string? f) (string=? f "no define binding was reported")))))

(test "an entry below a group-writable directory is refused, and one reached through a link of the user's own is used"
  (let* ([outer (fresh-directory "expander-shared")]
         [shared (string-append outer "/shared")])
    (mkdir shared #o775)
    (chmod shared #o775)
    (system (format "cp -rp '~a' '~a/'" cache shared))
    (check (string? (failure-of (first-message (string-append shared "/expander/" key)))))
    (system (format "ln -s '~a' '~a/link'" (path-parent cache) outer))
    (check-equal? "patched" (first-message (string-append outer "/link/expander/" key)))
    (system (format "rm -rf '~a'" outer))))

(define (next-outcome w events give-up)
  (let loop ()
    (when (time<? give-up (current-time 'time-monotonic)) (errorf 'next-outcome "worker ~a is still ~a" (worker-id w) (worker-state w)))
    (let ([e (mailbox-take! events (or (worker-deadline w) (deadline-after 1)))])
      (or (if (mailbox-timeout? e) (worker-handle-deadline! w) (worker-handle-event! e))
          (loop)))))

;; The end of a dead worker's channel can still fail its analysis, so the
;; outcomes are gathered until both its exit and that end are handled.
(define (outcomes-until-dead w events)
  (let ([give-up (deadline-after 60)])
    (let loop ([acc '()] [closed? #f])
      (if (and closed? (eq? (worker-state w) 'dead))
          (reverse acc)
          (begin
            (when (time<? give-up (current-time 'time-monotonic))
              (errorf 'outcomes-until-dead "worker ~a is still ~a" (worker-id w) (worker-state w)))
            (let* ([e (mailbox-take! events (or (worker-deadline w) (deadline-after 1)))]
                   [o (if (mailbox-timeout? e) (worker-handle-deadline! w) (worker-handle-event! e))])
              (loop (if o (cons (list (worker-outcome-kind o) (worker-outcome-crash? o)) acc) acc)
                    (or closed? (and (worker-event? e) (eq? (worker-event-kind e) (event-kind closed)))))))))))

(define (ready-worker dir)
  (let* ([events (make-mailbox)]
         [config (find-project-config (project-file project "x") (project-root project))]
         [w (start-worker worker-program config (compute-project-layout config #f) dir events (lambda (line) (void)))]
         [o (next-outcome w events (deadline-after 60))])
    (check-equal? 'ready (and (worker-outcome? o) (worker-outcome-kind o)))
    (values w events config)))

(define (analyse! w config name text timeout)
  (let* ([path (project-file project name)] [t (make-text text)])
    (call-with-output-file path (lambda (out) (put-string out text)) 'truncate)
    (let* ([c (read-document config path t)]
           [request (make-analysis-request path t c (file-kind-of config path c '()) (file-kind-guessed? config path c '())
                      (worker-layout w))])
      (worker-analyze! w (analysis-request-payload request) 0 timeout))))

(define faulting-program
  "(import (chezscheme))\n(define-syntax fault (lambda (x) ((foreign-procedure \"_exit\" (int) void) 255)))\n(fault)\n")

(define looping-program
  "(import (chezscheme))\n(define-syntax spin (lambda (x) (let loop () (loop))))\n(spin)\n")

(test "a refused entry gives its worker's owner one expander failure, which is no crash, and its death none"
  (let ([damaged (let ([c (string-append (fresh-directory "expander-refused") "/expander")])
                   (mkdir c #o700)
                   (string-append c "/" key))])
    (copy-entry! damaged)
    (delete-file (string-append damaged "/manifest"))
    (let* ([events (make-mailbox)]
           [config (find-project-config (project-file project "x") (project-root project))]
           [w (start-worker worker-program config (compute-project-layout config #f) damaged events (lambda (line) (void)))])
      (check-equal? '((expander-failed #f)) (outcomes-until-dead w events))
      (check-equal? 'failed (worker-expander-outcome w)))
    (system (format "rm -rf '~a'" (path-parent (path-parent damaged))))))

(test "a fault during an analysis is a patched fault in a patched worker and a failure in a stock one"
  (for-each
    (lambda (dir expected)
      (let-values ([(w events config) (ready-worker dir)])
        (analyse! w config "fault.sps" faulting-program #f)
        (check-equal? (list dir expected) (list dir (outcomes-until-dead w events)))))
    (list entry #f)
    '(((patched-fault #t)) ((failed #t)))))

(test "a patched worker its owner kills gives no outcome, and one that times out gives a failure"
  (let-values ([(w events config) (ready-worker entry)])
    (analyse! w config "loop.sps" looping-program #f)
    (worker-kill! w)
    (check-equal? '() (outcomes-until-dead w events)))
  (let-values ([(w events config) (ready-worker entry)])
    (analyse! w config "loop.sps" looping-program 1)
    (let ([o (next-outcome w events (deadline-after 30))])
      (check-equal? '(failed #t "analysis did not finish within 1 s")
        (list (worker-outcome-kind o) (worker-outcome-crash? o) (worker-outcome-reason o))))
    (check-equal? '() (outcomes-until-dead w events))))

;; Each preload sets the key a session's gensyms take their unique names
;; from, as two processes get keys of different lengths at random; the
;; pretty printer's line breaks must not follow them.
(test "the equivalence check's output does not depend on the gensyms' unique names"
  (let ([fixtures (string-append (current-directory) "/tests/fixtures/equivalence")])
    (define (output preload)
      (let ([run (run-program (string-append (current-directory) "/build/obj/tests/expander-equivalence.so")
                   (list "stock" "-" "" (string-append fixtures "/" preload) (string-append fixtures "/layout.ss"))
                   fixtures 60)])
        (check-equal? 0 (exit-status-code (program-status run)))
        (utf8->string (program-output run))))
    (let ([short (output "short-key.ss")])
      (check (fx> (string-length short) 0))
      (check-equal? short (output "long-key.ss")))))

(remove-project! project)
(system (format "rm -rf '~a'" (path-parent cache)))

(test-exit)
