;; Raised whenever the compile parameters, the file list or the making of
;; machine.def change, so an entry built another way is never reused.
(define expander-recipe 1)

(define expander-object-files '("syntax-observer.so" "env.so"))

(define expander-scheme-files
  '("a6.def" "base-lang.ss" "cmacros.ss" "debug.ss" "default.def" "env.ss" "expand-lang.ss"
    "layout.ss" "primdata.ss" "primref.ss" "primvars.ss" "priminfo.ss" "setup.ss" "syntax.ss"
    "target-fixnum.ss" "types.ss" "tunix.def"))

;; Another machine type needs its architecture's .def file in the list
;; above, so only these are built.
(define (expander-architecture)
  (case (machine-type)
    [(ta6le) "a6"]
    [else #f]))

(define (join-path . parts)
  (fold-left (lambda (a b) (if (string=? a "") b (string-append a "/" b))) "" parts))

(define (sorted-directory-list dir)
  (list-sort string<? (directory-list dir)))

(define (nanopass-source-files src)
  (let ([root (join-path src "nanopass")])
    (cons (join-path root "nanopass.ss")
          (let walk ([dir (join-path root "nanopass")])
            (apply append
              (map (lambda (name)
                     (let ([p (join-path dir name)])
                       (if (file-directory? p) (walk p) (list p))))
                   (sorted-directory-list dir)))))))

(define (expander-source-files src)
  (append (map (lambda (name) (join-path src "s" name)) expander-scheme-files)
          (nanopass-source-files src)))

(define (missing-expander-sources src)
  (filter (lambda (p) (not (file-exists? p)))
    (append (map (lambda (name) (join-path src "s" name)) expander-scheme-files)
            (list (join-path src "nanopass" "nanopass.ss")))))

(define (read-file-bytes path)
  (let ([bv (call-with-port (open-file-input-port path) get-bytevector-all)])
    (if (eof-object? bv) (make-bytevector 0) bv)))

(define (expand-heap-directory dir executable-directory)
  (let ([out (open-output-string)] [n (string-length dir)])
    (let loop ([i 0])
      (cond
        [(fx= i n) (get-output-string out)]
        [(and (char=? (string-ref dir i) #\%) (fx< (fx+ i 1) n))
         (let ([c (string-ref dir (fx+ i 1))])
           (case c
             [(#\v) (put-string out (scheme-version-string))]
             [(#\m) (put-string out (symbol->string (machine-type)))]
             [(#\x) (put-string out executable-directory)]
             [else (write-char c out)])
           (loop (fx+ i 2)))]
        [else (write-char (string-ref dir i) out) (loop (fx+ i 1))]))))

(define (scheme-version-string)
  (call-with-values scheme-version-number (lambda (a b c) (format "~a.~a.~a" a b c))))

;; Chez's search for its boot files: SCHEMEHEAPDIRS, whose escaped colons do
;; not separate, then the default directories when it ends in a colon or is
;; unset.
(define (heap-directories executable)
  (let* ([x (path-parent executable)]
         [defaults (list "%x" "%x/../lib/csv%v/%m" "/usr/lib/csv%v/%m" "/usr/local/lib/csv%v/%m")]
         [configured (getenv "SCHEMEHEAPDIRS")]
         [dirs (if (and configured (not (string=? configured "")))
                   (let loop ([i 0] [start 0] [acc '()])
                     (cond
                       [(fx= i (string-length configured))
                        (let ([acc (if (fx= start i) acc (cons (substring configured start i) acc))])
                          (if (and (fx> i 0) (char=? (string-ref configured (fx- i 1)) #\:)
                                   (not (and (fx> i 1) (char=? (string-ref configured (fx- i 2)) #\%))))
                              (append (reverse acc) defaults)
                              (reverse acc)))]
                       [(char=? (string-ref configured i) #\%) (loop (fx+ i 2) start acc)]
                       [(char=? (string-ref configured i) #\:)
                        (loop (fx+ i 1) (fx+ i 1) (cons (substring configured start i) acc))]
                       [else (loop (fx+ i 1) start acc)]))
                   defaults)])
    (map (lambda (d) (expand-heap-directory d x)) dirs)))

(define (boot-file-paths executable)
  (let ([dirs (heap-directories executable)])
    (filter values
      (map (lambda (name)
             (let ([dir (find (lambda (d) (file-exists? (join-path d name))) dirs)])
               (and dir (join-path dir name))))
           '("petite.boot" "scheme.boot")))))

;; A Chez that still says 10.4.1 but was rebuilt or patched by a
;; distribution has another executable or other boot files, so it never
;; reuses an entry built for this one.
(define (expander-key src executable)
  (let ([out (open-output-string)])
    (write (list (scheme-version-string) (machine-type) (threaded?) expander-recipe) out)
    (for-each
      (lambda (p) (write (list p (bytevector-hash (read-file-bytes p))) out))
      (cons executable (boot-file-paths executable)))
    (for-each
      (lambda (p)
        (write (list (path-relative-to-source src p) (bytevector-hash (read-file-bytes p))) out))
      (expander-source-files src))
    (bytevector-hash (string->utf8 (get-output-string out)))))

(define (path-relative-to-source src p)
  (substring p (fx+ (string-length src) 1) (string-length p)))

(define (expander-cache-directory)
  (let ([xdg (getenv "XDG_CACHE_HOME")] [home (getenv "HOME")])
    (cond
      [(and xdg (fx> (string-length xdg) 0) (path-absolute? xdg)) (join-path xdg "chez-tools" "expander")]
      [(and home (fx> (string-length home) 0)) (join-path home ".cache" "chez-tools" "expander")]
      [else #f])))

(define (ensure-directory! dir)
  (unless (file-directory? dir)
    (let ([parent (path-parent dir)])
      (unless (or (string=? parent "") (string=? parent dir)) (ensure-directory! parent)))
    (guard (c [(and (i/o-error? c) (file-directory? dir)) (void)])
      (mkdir dir #o700))))

(define (writable-by-others? mode) (not (fx= (fxlogand mode #o022) 0)))

;; Whatever loads an object runs it, so no other user may be able to change
;; the object or make its path name another file: the entry and every
;; directory above it must be safe from other users, as OpenSSH's
;; StrictModes demands. A root-owned sticky directory such as /tmp is safe,
;; because other users cannot rename what this user owns in it.
(define (expander-path-problem expander-dir entry uid)
  (define (own-directory-problem p)
    (let ([st (file-status p)])
      (cond
        [(not st) (format "~a does not exist" p)]
        [(not (eq? (file-status-type st) 'directory)) (format "~a is not a directory" p)]
        [(not (eqv? (file-status-owner st) uid)) (format "~a is owned by another user" p)]
        [(writable-by-others? (file-status-mode st)) (format "~a is writable by other users" p)]
        [else #f])))
  (define (own-file-problem p)
    (let ([st (file-status p)])
      (cond
        [(not st) (format "~a does not exist" p)]
        [(not (eq? (file-status-type st) 'regular)) (format "~a is not a regular file" p)]
        [(not (eqv? (file-status-owner st) uid)) (format "~a is owned by another user" p)]
        [(writable-by-others? (file-status-mode st)) (format "~a is writable by other users" p)]
        [else #f])))
  (define (ancestor-problem p)
    (let ([st (file-status p)])
      (cond
        [(not st) (format "~a does not exist" p)]
        [(not (or (eqv? (file-status-owner st) 0) (eqv? (file-status-owner st) uid)))
         (format "~a is owned by another user" p)]
        [(and (writable-by-others? (file-status-mode st))
              (not (and (eqv? (file-status-owner st) 0) (not (fx= (fxlogand (file-status-mode st) #o1000) 0)))))
         (format "~a is writable by other users" p)]
        [else #f])))
  (define (ancestors p)
    (let loop ([p p] [acc '()])
      (if (or (string=? p "/") (string=? p ""))
          (cons "/" acc)
          (loop (let ([parent (path-parent p)]) (if (string=? parent "") "/" parent)) (cons p acc)))))
  (or (own-directory-problem expander-dir)
      (let ([real (real-path expander-dir)])
        (if real
            (exists ancestor-problem (ancestors real))
            (format "~a cannot be resolved" expander-dir)))
      (and entry
           (or (own-directory-problem entry)
               (exists (lambda (name) (own-file-problem (join-path entry name)))
                 (cons "manifest" expander-object-files))))))

(define (expander-chez-description)
  (list (scheme-version-string) (symbol->string (machine-type)) (threaded?)))

(define (write-expander-manifest! entry key)
  (let ([manifest (join-path entry "manifest")])
    (for-each (lambda (name) (chmod (join-path entry name) #o600) (sync-path! (join-path entry name)))
      expander-object-files)
    (call-with-output-file manifest
      (lambda (out)
        (write
          (append
            (list (list 'key key) (list 'recipe expander-recipe) (cons 'chez (expander-chez-description)))
            (map (lambda (name)
                   (let ([bv (read-file-bytes (join-path entry name))])
                     (list 'file name (bytevector-length bv) (bytevector-hash bv))))
                 expander-object-files))
          out)
        (newline out)))
    (chmod manifest #o600)
    (sync-path! manifest)
    (sync-path! entry)))

;; The hash finds accidental damage, such as an object truncated by a crash;
;; the path check is what keeps other users' changes out.
(define (expander-manifest-problem entry key)
  (let ([manifest (guard (c [#t #f])
                    (call-with-input-file (join-path entry "manifest") get-datum))])
    (define (entry-of tag)
      (and (list? manifest) (find (lambda (x) (and (pair? x) (eq? (car x) tag))) manifest)))
    (cond
      [(not (list? manifest)) "the manifest is missing or damaged"]
      [(not (equal? (entry-of 'key) (list 'key key))) "the manifest is for another key"]
      [(not (equal? (entry-of 'recipe) (list 'recipe expander-recipe))) "the manifest is for another recipe"]
      [(not (equal? (entry-of 'chez) (cons 'chez (expander-chez-description))))
       "the objects were built for another Chez"]
      [else
       (exists
         (lambda (name)
           (let ([listed (find (lambda (x) (and (pair? x) (eq? (car x) 'file) (pair? (cdr x)) (equal? (cadr x) name)))
                               manifest)]
                 [bv (guard (c [(i/o-error? c) #f]) (read-file-bytes (join-path entry name)))])
             (cond
               [(not (and listed (fx= (length listed) 4))) (format "the manifest does not list ~a" name)]
               [(not bv) (format "~a cannot be read" name)]
               [(not (eqv? (bytevector-length bv) (caddr listed))) (format "~a has the wrong length" name)]
               [(not (equal? (bytevector-hash bv) (cadddr listed))) (format "~a has the wrong hash" name)]
               [else #f])))
         expander-object-files)])))

