(import (chezscheme) (programs) (analysis posix) (analysis path) (lsp worker) (analysis config)
        (analysis threads) (analysis text) (lsp analysis) (analysis document) (analysis project) (analysis reader))

(thread-port-maker (lambda (name) (make-line-output-port name (lambda (line) (void)))))

;; CHEZ_TOOLS_EXPANDER_CORPORA, or else CHEZ_TOOLS_LINT_CORPORA, or else
;; CHEZ_TOOLS_CORPORA, is a colon-separated list of entries
;; DIR[=LIB,...][|GLOB,...][+PRELOAD]: LIB, relative to DIR, are the
;; library directories; the GLOBs choose the files, every source file by
;; default; PRELOAD, relative to DIR, is loaded before them, as a corpus's
;; own build loads its prelude. A corpus whose directory holds mats/mat.ss
;; is Chez's source tree, whose mat files also run.
(define (split s c)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
      [else (loop (fx+ i 1) start parts)])))

(define-record-type corpus (nongenerative) (sealed #t) (fields dir libraries globs preload))

(define corpora
  (let ([value (or (getenv "CHEZ_TOOLS_EXPANDER_CORPORA") (getenv "CHEZ_TOOLS_LINT_CORPORA") (getenv "CHEZ_TOOLS_CORPORA"))])
    (if value
        (map (lambda (entry)
               (let* ([preload (split entry #\+)]
                      [selection (split (car preload) #\|)]
                      [parts (split (car selection) #\=)])
                 (make-corpus (car parts)
                   (if (pair? (cdr parts)) (split (cadr parts) #\,) #f)
                   (if (pair? (cdr selection)) (split (cadr selection) #\,) #f)
                   (and (pair? (cdr preload)) (string-append (car parts) "/" (cadr preload))))))
             (filter (lambda (e) (not (string=? e ""))) (split value #\:)))
        '())))

(define root (current-directory))
(define bin (string-append root "/build/bin"))
(define tests (string-append root "/build/obj/tests"))
(define failures 0)

(define (fail! fmt . args)
  (set! failures (+ failures 1))
  (apply printf (string-append "FAIL: " fmt "\n") args))

(define entry
  (let* ([cache (string-append (getenv "XDG_CACHE_HOME") "/chez-tools/expander")]
         [run (run-program (string-append bin "/chez-lsp-build-expander.so")
                (list (string-append root "/lib/ChezScheme") cache) root 120)]
         [key (utf8->string (program-output run))])
    (string-append cache "/" (substring key 0 (fx- (string-length key) 1)))))

;; Mat files are Scheme too, expanded with mat.ss loaded first.
(define extensions '("sls" "sps" "ss" "scm" "ms"))

(define (source-files dir)
  (let walk ([dir dir])
    (apply append
      (map (lambda (name)
             (let ([p (string-append dir "/" name)])
               (cond
                 [(char=? (string-ref name 0) #\.) '()]
                 [(file-symbolic-link? p) '()]
                 [(file-directory? p) (walk p)]
                 [(member (path-extension p) extensions) (list p)]
                 [else '()])))
           (list-sort string<? (directory-list dir))))))

(define (corpus-files c)
  (let ([globs (and (corpus-globs c) (map (lambda (g) (compile-glob g (corpus-dir c))) (corpus-globs c)))])
    (filter (lambda (f) (or (not globs) (exists (lambda (g) (glob-match? g f)) globs)))
            (source-files (corpus-dir c)))))

(define (library-directories-of c)
  (if (corpus-libraries c)
      (map (lambda (l) (string-append (corpus-dir c) "/" l)) (corpus-libraries c))
      (list (corpus-dir c))))

(define (count-lines prefix s)
  (let loop ([i 0] [n 0])
    (cond
      [(fx>= i (string-length s)) n]
      [(and (or (fx= i 0) (char=? (string-ref s (fx- i 1)) #\newline))
            (fx<= (fx+ i (string-length prefix)) (string-length s))
            (string=? prefix (substring s i (fx+ i (string-length prefix)))))
       (loop (fx+ i 1) (fx+ n 1))]
      [else (loop (fx+ i 1) n)])))

(define (replace-all s old new)
  (let ([out (open-output-string)] [n (string-length old)])
    (let loop ([i 0])
      (cond
        [(fx> (fx+ i n) (string-length s)) (put-string out (substring s i (string-length s))) (get-output-string out)]
        [(string=? old (substring s i (fx+ i n))) (put-string out new) (loop (fx+ i n))]
        [else (write-char (string-ref s i) out) (loop (fx+ i 1))]))))

(define (copied c copy)
  (make-corpus copy (corpus-libraries c) (corpus-globs c)
    (and (corpus-preload c)
         (string-append copy (substring (corpus-preload c) (string-length (corpus-dir c)) (string-length (corpus-preload c)))))))

;; Each run has a fresh copy, because expanding a corpus can write files
;; that a later run would read; the copies share one path, because macros
;; put source paths into the output.
(define (equivalence-run mode i c)
  (let* ([c (copied c (copy-corpus! i c))] [files (corpus-files c)])
    (let ([r (run-program (string-append tests "/expander-equivalence.so")
               (append (list mode entry (apply string-append (map (lambda (d) (string-append d ":")) (library-directories-of c)))
                             (or (corpus-preload c) "-"))
                       files)
               (corpus-dir c) 3600)])
      (unless (eqv? 0 (exit-status-code (program-status r)))
        (fail! "the ~a run on ~a ended with ~s: ~a" mode (corpus-dir c) (program-status r) (utf8->string (program-error-output r))))
      (values (utf8->string (program-output r)) (utf8->string (program-error-output r)) (length files)))))

;; The expander's output, errors and warnings with the patched expander,
;; without an observer and with the recorder as one, must equal the
;; installed Chez's byte for byte.
(define (check-equivalence! i c)
  (let-values ([(stock stock-notes count) (equivalence-run "stock" i c)]
               [(patched patched-notes patched-count) (equivalence-run "patched" i c)]
               [(recorded recorded-notes recorded-count) (equivalence-run "recorded" i c)])
    (printf "  equivalence: ~a files, ~a errors, ~a warnings, ~a bytes of output; ~a"
      count (count-lines "ERROR" stock) (count-lines "WARNING" stock) (string-length stock) recorded-notes)
    (unless (string=? stock patched) (fail! "the patched expander's output differs from stock on ~a" (corpus-dir c)))
    (unless (string=? stock recorded) (fail! "the recorded expander's output differs from stock on ~a" (corpus-dir c)))))

(define (next-outcome w events)
  (let loop ()
    (let ([e (mailbox-take! events (or (worker-deadline w) (deadline-after 600)))])
      (or (if (mailbox-timeout? e) (worker-handle-deadline! w) (worker-handle-event! e))
          (loop)))))

(define (stop-worker! w events)
  (worker-kill! w)
  (let loop ()
    (unless (eq? (worker-state w) 'dead)
      (let ([e (mailbox-take! events (deadline-after 600))])
        (unless (mailbox-timeout? e)
          (worker-handle-event! e)
          (loop))))))

(define (copy-corpus! i c)
  (let ([copy (format "~a/build/corpus/expander-~a" root i)] [dir (corpus-dir c)])
    (system (format "rm -rf '~a' && mkdir -p '~a'" copy copy))
    (for-each
      (lambda (file)
        (let ([target (string-append copy (substring file (string-length dir) (string-length file)))])
          (system (format "mkdir -p '~a' && cp '~a' '~a'" (path-parent target) file target))))
      (source-files dir))
    (call-with-output-file (string-append copy "/.chez-tools")
      (lambda (out)
        (fprintf out "(root)\n")
        (when (corpus-libraries c) (fprintf out "(library-directories~{ ~s~})\n" (corpus-libraries c)))
        (when (corpus-preload c)
          (fprintf out "(preload ~s)\n" (substring (corpus-preload c) (fx+ (string-length dir) 1) (string-length (corpus-preload c))))))
      'truncate)
    copy))

;; Every global reference of every analysis resolves to a definition, every
;; record type the walk meets is one it knows, and every definition the
;; expander reported in a unit that compiled is paired with its form.
(define (check-labels! c)
  (let* ([copy (corpus-dir c)]
         [files (corpus-files c)]
         [config (find-project-config (string-append copy "/x") copy)]
         [layout (compute-project-layout config #f)]
         [unresolved 0] [unknown 0] [unpaired 0] [analysed 0] [facts 0])
    (let loop ([files files] [w #f] [events #f] [runs 0])
      (cond
        [(null? files) (when w (stop-worker! w events))]
        [(or (not w) (fx>= runs 50))
         (when w (stop-worker! w events))
         (let* ([events (make-mailbox)] [w (start-worker (string-append bin "/chez-lsp-worker.so") config layout entry events (lambda (line) (void)))])
           (let ([o (next-outcome w events)])
             (unless (eq? (worker-outcome-kind o) (outcome-kind ready))
               (fail! "a worker did not start: ~a" (worker-outcome-reason o))))
           (loop files w events 0))]
        [else
         (let* ([path (car files)]
                [t (make-text (decode-source-bytes (call-with-port (open-file-input-port path) get-bytevector-all)))]
                [cst (read-document config path t)]
                [kind (file-kind-of config path cst '())]
                [request (make-analysis-request path t cst kind (file-kind-guessed? config path cst '()) layout)])
           (if (not request)
               (loop (cdr files) w events runs)
               (begin
                 (worker-analyze! w (analysis-request-payload request) 0)
                 (let ([o (next-outcome w events)])
                   (if (eq? (worker-outcome-kind o) (outcome-kind finished))
                       (let ([result (worker-outcome-result o)] [count (lambda (key r) (let ([v (assq key r)]) (if (and v (fixnum? (cdr v))) (cdr v) 0)))])
                         (set! analysed (+ analysed 1))
                         (unless (eq? (cdr (assq 'facts result)) 'null) (set! facts (+ facts 1)))
                         (for-each
                           (lambda (key report)
                             (let ([n (count key result)])
                               (when (fx> n 0) (fail! "~a: ~a ~a" path n report))))
                           '(unresolvedLabels unknownRecords unpairedDefinitions)
                           '("unresolved labels" "unknown records" "unpaired definitions"))
                         (set! unresolved (+ unresolved (count 'unresolvedLabels result)))
                         (set! unknown (+ unknown (count 'unknownRecords result)))
                         (set! unpaired (+ unpaired (count 'unpairedDefinitions result)))
                         ;; A result that makes the server recycle its
                         ;; worker stops this one too.
                         (if (eq? (worker-state w) 'ready)
                             (loop (cdr files) w events (fx+ runs 1))
                             (begin (stop-worker! w events) (loop (cdr files) #f #f 0))))
                       (begin
                         (if (eq? (worker-outcome-kind o) (outcome-kind retry))
                             (printf "  labels: ~a changed while it was analysed\n" path)
                             (fail! "~a: the analysis ended with ~a: ~a" path (worker-outcome-kind o) (worker-outcome-reason o)))
                         (stop-worker! w events)
                         (loop (cdr files) #f #f 0)))))))]))
    (printf "  labels: ~a analyses, ~a with facts; ~a unresolved labels, ~a unknown records, ~a unpaired definitions\n"
      analysed facts unresolved unknown unpaired)))

(define mat-files
  '("3" "4" "5_1" "5_2" "5_3" "5_4" "5_5" "5_6" "5_7" "5_8" "6" "7" "8" "record" "misc" "hash" "enum"
    "exceptions" "format" "cp0" "cptypes" "bytevector" "fx" "fl"))

(define (normalised-gensyms s)
  (let ([out (open-output-string)] [names (make-hashtable string-hash string=?)] [n (string-length s)])
    (let loop ([i 0])
      (cond
        [(fx>= i n) (get-output-string out)]
        [(and (char=? (string-ref s i) #\#) (fx< (fx+ i 1) n) (char=? (string-ref s (fx+ i 1)) #\{))
         (let* ([close (let find ([j i]) (if (or (fx= j n) (char=? (string-ref s j) #\})) j (find (fx+ j 1))))]
                [inside (substring s (fx+ i 2) (fxmin close n))]
                [space (let find ([j (fx- (string-length inside) 1)])
                         (cond [(fx< j 0) #f] [(char=? (string-ref inside j) #\space) j] [else (find (fx- j 1))]))])
           (if space
               (let ([unique (substring inside (fx+ space 1) (string-length inside))])
                 (unless (hashtable-contains? names unique) (hashtable-set! names unique (format "g~a" (hashtable-size names))))
                 (put-string out (format "#{~a ~a}" (substring inside 0 space) (hashtable-ref names unique #f)))
                 (loop (fx+ close 1)))
               (begin (put-string out "#{") (loop (fx+ i 2)))))]
        [else (write-char (string-ref s i) out) (loop (fx+ i 1))]))))

;; Each mat file runs in a copy of mats/ of its own, stock and observed,
;; and their outputs must be equal once the copies' names and gensyms are
;; made alike.
(define (check-mats! c)
  (let ([mats (string-append (corpus-dir c) "/mats")] [work (string-append root "/build/mats")])
    (system (format "rm -rf '~a' && mkdir -p '~a'" work work))
    (let ([equal 0] [lines 0])
      (for-each
        (lambda (mat)
          (let ([outputs
                 (map (lambda (mode)
                        (let ([copy (format "~a/~a-~a" work mode mat)])
                          (system (format "cp -r '~a' '~a' && mkdir -p '~a/out'" mats copy copy))
                          (run-program (string-append tests "/expander-mats.so") (list mode entry (self-executable-path) mat) copy 3600)
                          (let ([mo (format "~a/out/~a.mo" copy mat)])
                            (if (file-exists? mo)
                                (normalised-gensyms (replace-all (call-with-input-file mo get-string-all) copy "MATS"))
                                ""))))
                      '("stock" "observed"))])
            (cond
              [(string=? (car outputs) "") (fail! "mat ~a gave no output" mat)]
              [(string=? (car outputs) (cadr outputs))
               (set! equal (+ equal 1))
               (set! lines (+ lines (count-lines "" (car outputs))))]
              [else (fail! "mat ~a's output differs with the patched expander" mat)])))
        mat-files)
      (printf "  mats: ~a of ~a equal, ~a lines\n" equal (length mat-files) lines))
    (system (format "rm -rf '~a'" work))))

(when (null? corpora)
  (printf "expander corpus: skipped, no corpus is set\n"))

(let loop ([cs corpora] [i 0])
  (unless (null? cs)
    (let ([c (car cs)])
      ;; The corpora are working directories, so each is copied first.
      (printf "corpus ~a\n" (corpus-dir c))
      (check-equivalence! i c)
      (check-labels! (copied c (copy-corpus! i c)))
      (when (file-exists? (string-append (corpus-dir c) "/mats/mat.ss")) (check-mats! c))
      (loop (cdr cs) (+ i 1)))))

(printf "expander corpus: ~a failures\n" failures)
(exit (if (= failures 0) 0 1))
