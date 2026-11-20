(import (chezscheme) (programs) (lsp-client) (lsp json) (analysis path) (analysis posix)
        (analysis config) (lsp analysis) (analysis text) (analysis project))

;; CHEZ_TOOLS_LINT_CORPORA is a colon-separated list of entries
;; DIR[=LIB,...][|GLOB,...]: each corpus is copied below build/corpus with
;; a configuration that makes the copy a project of its own and names its
;; library directories when LIB, relative to DIR, is given; otherwise the
;; layout is inferred, as for a project with no configuration. The GLOBs, relative to DIR, choose the files checked;
;; every source file by default. Where the layout is inferred, an import of
;; a library the corpus defines where Chez can find it by name must resolve;
;; other libraries may be dependencies the corpus does not hold.
(define (split s c)
  (let loop ([i 0] [start 0] [parts '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
      [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
      [else (loop (fx+ i 1) start parts)])))

(define corpora
  (let ([value (getenv "CHEZ_TOOLS_LINT_CORPORA")])
    (if value
        (map (lambda (entry)
               (let* ([selection (split entry #\|)]
                      [parts (split (car selection) #\=)])
                 (list (car parts)
                       (if (pair? (cdr parts)) (split (cadr parts) #\,) #f)
                       (if (pair? (cdr selection)) (split (cadr selection) #\,) #f))))
             (filter (lambda (e) (not (string=? e ""))) (split value #\:)))
        '())))

(define linter (string-append (current-directory) "/build/bin/chez-lint.so"))
(define extensions '("sls" "sps" "ss" "scm"))
(define failures 0)

(define (fail! fmt . args)
  (set! failures (+ failures 1))
  (apply printf (string-append "FAIL: " fmt "\n") args))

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

(define (copy-corpus! i entry)
  (let* ([dir (car entry)]
         [copy (format "~a/build/corpus/~a" (current-directory) i)]
         [libs (cadr entry)])
    (system (format "rm -rf '~a' && mkdir -p '~a'" copy copy))
    (for-each
      (lambda (file)
        (let ([target (string-append copy (substring file (string-length dir) (string-length file)))])
          (system (format "mkdir -p '~a' && cp '~a' '~a'" (path-parent target) file target))))
      (source-files dir))
    (call-with-output-file (string-append copy "/.chez-tools")
      (lambda (out)
        (fprintf out "(root)\n")
        (when libs (fprintf out "(library-directories~{ ~s~})\n" libs)))
      'truncate)
    copy))

(define (lint-output files directory . arguments)
  (let ([r (run-program linter (append arguments files) directory 7200)])
    (utf8->string (program-output r))))

(define (field* x . keys)
  (fold-left (lambda (x key) (and (pair? x) (cond [(assq key x) => cdr] [else #f]))) x keys))

(define (findings-of report)
  (map (lambda (f)
         (cons (field* f 'path)
               (map (lambda (d)
                      (list (field* d 'rule) (field* d 'severity) (field* d 'message)
                            (field* d 'start 'line) (field* d 'start 'column) (field* d 'end 'line) (field* d 'end 'column)))
                    (vector->list (field* f 'findings)))))
       (vector->list (field* report 'files))))

(define (severity-name n) (case n [(1) "error"] [(2) "warning"] [(3) "information"] [else "hint"]))

;; Positions are code points, as in the linter's report, because the
;; client offers utf-32. The workspace is the copy, so the server indexes
;; it; each file's own analysis gives the references a brute-force scan
;; finds, which the server's answer from the index must equal. A file
;; analysed only as part of the file that includes it has its uses from
;; that file's analysis, as the index has them, and no bindings of its own.
(define (server-findings copy files)
  (let ([c (start-server)] [uses (make-hashtable string-hash string=?)] [definitions '()])
    (dynamic-wind
      void
      (lambda ()
        (initialize! c (list (cons 'general (list (cons 'positionEncodings (vector "utf-32"))))) (list (path->uri copy)))
        (let ([findings
               (map (lambda (file)
                      (let ([uri (path->uri file)])
                        (open-document! c uri 1 (call-with-input-file file get-string-all))
                        (long-sync c)
                        (let ([p (car (last-pair (publications c uri)))]
                              [facts (response-result (request c "chez-tools/test/facts" (list (cons 'textDocument (list (cons 'uri uri))))))])
                          (when (pair? facts)
                            (vector-for-each
                              (lambda (r)
                                (hashtable-update! uses (vector-ref r 3)
                                  (lambda (l) (cons (list (vector-ref r 0) (vector-ref r 1) (vector-ref r 2)) l)) '()))
                              (field facts 'references))
                            (vector-for-each
                              (lambda (d) (set! definitions (cons (list (vector-ref d 2) file (vector-ref d 0)) definitions)))
                              (field facts 'definitions)))
                          (close-document! c uri)
                          (cons file
                                (map (lambda (d)
                                       (list (field d 'code) (severity-name (field d 'severity)) (field d 'message)
                                             (+ 1 (field d 'range 'start 'line)) (+ 1 (field d 'range 'start 'character))
                                             (+ 1 (field d 'range 'end 'line)) (+ 1 (field d 'range 'end 'character))))
                                     (vector->list (field p 'diagnostics)))))))
                    files)])
          (check-references! c files uses definitions)
          findings))
      (lambda () (stop-server! c)))))

;; Indexing a corpus takes longer than a test client waits by default.
(define (long-sync c)
  (let ([id (send-request c "chez-tools/sync" '())])
    (await-message c (lambda (m) (and (pair? m) (equal? (field m 'id) id) (assq 'result m))) 3600)))

(define (offset->position text offset)
  (let loop ([i 0] [line 0] [column 0])
    (if (= i offset)
        (list (cons 'line line) (cons 'character column))
        (if (char=? (string-ref text i) #\newline) (loop (+ i 1) (+ line 1) 0) (loop (+ i 1) line (+ column 1))))))

(define (position->offset text p)
  (let loop ([i 0] [line 0])
    (if (= line (field p 'line)) (+ i (field p 'character)) (loop (+ i 1) (if (char=? (string-ref text i) #\newline) (+ line 1) line)))))

;; Every definition, local and macro binding is checked. Only the defining
;; file is open, so every other file's uses come from the index. A binder's
;; token can also be a reference to another binding, so the uses expected
;; there are those of every binding a fact there names.
(define (check-references! c files uses definitions)
  (let ([at (make-hashtable equal-hash equal?)] [count 0])
    (define (add! k id) (hashtable-update! at k (lambda (ids) (if (member id ids) ids (cons id ids))) '()))
    (for-each (lambda (d) (add! (cdr d) (car d))) definitions)
    (vector-for-each
      (lambda (id)
        (for-each (lambda (u) (let ([k (list (car u) (cadr u))]) (when (hashtable-contains? at k) (add! k id))))
          (hashtable-ref uses id '())))
      (hashtable-keys uses))
    (for-each
      (lambda (file)
        (let ([here (filter (lambda (k) (string=? (car k) file)) (vector->list (hashtable-keys at)))])
          (unless (null? here)
            (let ([uri (path->uri file)] [text (call-with-input-file file get-string-all)])
              (open-document! c uri 1 text)
              (long-sync c)
              (for-each
                (lambda (k)
                  (set! count (+ count 1))
                  (let ([r (response-result (request c "textDocument/references"
                                              (list (cons 'textDocument (list (cons 'uri uri))) (cons 'position (offset->position text (cadr k)))
                                                    (cons 'context (list (cons 'includeDeclaration #f))))))]
                        [expected (distinct (sorted (apply append (map (lambda (id) (hashtable-ref uses id '())) (hashtable-ref at k '())))))])
                    (let ([answered (sorted (filter (lambda (l) (member (car l) files))
                                              (map (lambda (l)
                                                     (let* ([path (uri->path (field l 'uri))] [t (call-with-input-file path get-string-all)])
                                                       (list path (position->offset t (field l 'range 'start)) (position->offset t (field l 'range 'end)))))
                                                   (if (vector? r) (vector->list r) '()))))])
                      (unless (equal? answered expected)
                        (fail! "the references of ~a at ~a:~a differ from a scan of every file's analysis:\n  answered ~s\n  scanned  ~s"
                          (hashtable-ref at k '()) file (cadr k) answered expected)))))
                (list-sort (lambda (a b) (< (cadr a) (cadr b))) here))
              (close-document! c uri)))))
      files)
    (printf "  references checked for ~a binders\n" count)))

(define (contains? needle haystack)
  (let ([n (string-length needle)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) (string-length haystack))
           (or (string=? needle (substring haystack i (fx+ i n))) (loop (fx+ i 1)))))))

(define (positions-after needle haystack)
  (let ([n (string-length needle)])
    (let loop ([i 0] [acc '()])
      (cond
        [(fx> (fx+ i n) (string-length haystack)) (reverse acc)]
        [(string=? needle (substring haystack i (fx+ i n))) (loop (fx+ i 1) (cons (fx+ i n) acc))]
        [else (loop (fx+ i 1) acc)]))))

(define (missing-library message)
  (let ([ends (positions-after ") not found" message)])
    (and (pair? ends)
         (let* ([end (fx- (car ends) 11)]
                [start (let ([starts (filter (lambda (i) (fx<= i end)) (positions-after "library (" message))])
                         (and (pair? starts) (car (last-pair starts))))])
           (and start (split (substring message start end) #\space))))))

(define (unresolved-imports findings copy)
  (let ([defined (map library-file-name
                   (filter library-file-root
                     (project-layout-library-files
                       (compute-project-layout (find-project-config (string-append copy "/x") copy) #f))))])
    (filter
      (lambda (f)
        (exists (lambda (d)
                  (and (equal? (car d) "expansion-error")
                       (let ([name (missing-library (caddr d))]) (and name (member name defined)))))
                (cdr f)))
      findings)))

;; The findings of the rules that read the expansion, which the corpus
;; gate inspects: each corpus's findings are stored once they were judged,
;; so that the judgement can be checked, and a change in them fails until
;; they are judged again.
(define lint-rules
  '("unused-local" "unused-definition" "set-but-unread" "unused-import" "unused-macro" "error-format-directive"
    "literal-mutation" "eq-on-literal" "duplicate-case-datum" "top-level-redefinition"))

(define (lint-finding? d)
  (or (member (car d) lint-rules)
      (and (equal? (car d) "argument-count") (>= (string-length (caddr d)) 32)
           (string=? (substring (caddr d) 0 32) "incorrect argument count in call"))))

(define findings-file "tests/data/lint-corpus-findings.ss")

(define (corpus-key copy files)
  (text-hash (make-text (format "~{~a~^\n~}"
                          (map (lambda (f)
                                 (format "~a ~a" (substring f (string-length copy) (string-length f))
                                   (text-hash (make-text (call-with-input-file f get-string-all)))))
                               files)))))

(define (check-lint-findings! files copy findings)
  (let* ([lint (sorted
                 (apply append
                   (map (lambda (f)
                          (map (lambda (d) (list (substring (car f) (+ (string-length copy) 1) (string-length (car f)))
                                                 (list-ref d 3) (list-ref d 4) (car d) (caddr d)))
                               (filter lint-finding? (cdr f))))
                        findings)))]
         [key (corpus-key copy files)]
         [stored (if (file-exists? findings-file) (call-with-input-file findings-file read) '())]
         [known (assoc key stored)])
    (printf "  lint findings ~a\n" (length lint))
    (cond
      [(getenv "CHEZ_TOOLS_RECORD_LINT_FINDINGS")
       (call-with-output-file findings-file
         (lambda (out) (pretty-print (cons (cons key lint) (filter (lambda (e) (not (equal? (car e) key))) stored)) out))
         'truncate)]
      [(and known (equal? (cdr known) lint)) (void)]
      [else
       (let ([before (if known (cdr known) '())])
         (for-each (lambda (x) (printf "  new  ~s\n" x)) (filter (lambda (x) (not (member x before))) lint))
         (for-each (lambda (x) (printf "  gone ~s\n" x)) (filter (lambda (x) (not (member x lint))) before)))
       (fail! "the lint findings changed; judge them, then record them with CHEZ_TOOLS_RECORD_LINT_FINDINGS=1")])))

;; A token can be both a reference and an assignment target, and is
;; shown once.
(define (distinct sorted-list)
  (let loop ([l sorted-list] [acc '()])
    (cond
      [(null? l) (reverse acc)]
      [(and (pair? acc) (equal? (car l) (car acc))) (loop (cdr l) acc)]
      [else (loop (cdr l) (cons (car l) acc))])))

(define (sorted findings)
  (list-sort (lambda (a b) (string<? (format "~s" a) (format "~s" b))) findings))

(when (null? corpora)
  (printf "analysis corpus: skipped, CHEZ_TOOLS_LINT_CORPORA is not set\n"))

(let loop ([corpora corpora] [i 0])
  (unless (null? corpora)
    (let* ([entry (car corpora)] [copy (copy-corpus! i entry)]
           [files (let ([globs (and (caddr entry) (map (lambda (g) (compile-glob g copy)) (caddr entry)))])
                    (filter (lambda (f) (or (not globs) (exists (lambda (g) (glob-match? g f)) globs)))
                            (source-files copy)))])
      (printf "corpus ~a (~a files)\n" (car entry) (length files))
      (let* ([warm (lint-output files (current-directory) "--format" "json" "--jobs" "1")]
             [elsewhere (lint-output files "/" "--format" "json" "--jobs" "1")]
             [report (json-read-bytevector (string->utf8 warm))]
             [findings (findings-of report)])
        (unless (string=? warm elsewhere) (fail! "chez-lint started from two directories differs on ~a" (car entry)))
        (let ([by-severity (lambda (s) (apply append (map (lambda (f) (filter (lambda (d) (equal? (cadr d) s)) (cdr f))) findings)))])
          (printf "  errors ~a, warnings ~a, notes ~a, blocked ~a\n"
            (length (by-severity "error")) (length (by-severity "warning")) (length (by-severity "information"))
            (length (filter (lambda (f) (equal? (field* f 'status) "blocked")) (vector->list (field* report 'files)))))
          (for-each
            (lambda (f)
              (for-each (lambda (d) (when (and (equal? (cadr d) "warning") (not (lint-finding? d))) (fail! "warning in ~a: ~s" (car f) d)))
                (cdr f)))
            findings)
          (check-lint-findings! files copy findings)
          (unless (cadr entry)
            (for-each
              (lambda (f) (fail! "an import in ~a does not resolve: ~s" (car f) (cdr f)))
              (unresolved-imports findings copy))))
        (call-with-output-file (string-append copy "/.chez-tools")
          (lambda (out) (put-string out "(worker (analyses 1))\n"))
          'append)
        (let ([fresh (lint-output files (current-directory) "--format" "json" "--jobs" "1")])
          (unless (string=? warm fresh)
            (fail! "a warm worker's findings differ from fresh workers' on ~a" (car entry))
            (for-each
              (lambda (w f) (unless (equal? w f) (printf "  warm  ~s\n  fresh ~s\n" w f)))
              findings (findings-of (json-read-bytevector (string->utf8 fresh))))))
        (for-each
          (lambda (server)
            (let ([linted (cond [(assoc (car server) findings) => cdr] [else #f])])
              (unless (equal? (sorted linted) (sorted (cdr server)))
                (fail! "the server's settled diagnostics differ from chez-lint's for ~a:\n  server ~s\n  linter ~s"
                  (car server) (cdr server) linted))))
          (server-findings copy files)))
      (loop (cdr corpora) (+ i 1)))))

(printf "analysis corpus: ~a failures\n" failures)
(exit (if (= failures 0) 0 1))
