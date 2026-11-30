(library (lsp gitignore)
  (export read-ignore-rules ignored?)
  (import (chezscheme))

  (define-record-type ignore-rule
    (nongenerative) (sealed #t)
    (fields base components negated? directory-only?))

  (define (split s c)
    (let loop ([i 0] [start 0] [parts '()])
      (cond
        [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
        [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
        [else (loop (fx+ i 1) start parts)])))

  (define (trim-right line)
    (let loop ([end (string-length line)])
      (cond
        [(and (fx> end 0) (char=? (string-ref line (fx- end 1)) #\space)
              (not (and (fx> end 1) (char=? (string-ref line (fx- end 2)) #\\))))
         (loop (fx- end 1))]
        [(and (fx> end 0) (char=? (string-ref line (fx- end 1)) #\return)) (loop (fx- end 1))]
        [else (substring line 0 end)])))

  ;; A pattern with a slash before its end is relative to its file's
  ;; directory; one without matches a name at any depth below it.
  (define (line->rule base line)
    (let* ([line (trim-right line)]
           [negated? (and (fx> (string-length line) 0) (char=? (string-ref line 0) #\!))]
           [line (if negated? (substring line 1 (string-length line)) line)]
           [line (if (and (fx> (string-length line) 0) (char=? (string-ref line 0) #\\)
                          (fx> (string-length line) 1) (memv (string-ref line 1) '(#\# #\!)))
                     (substring line 1 (string-length line))
                     line)]
           [n (string-length line)]
           [directory-only? (and (fx> n 0) (char=? (string-ref line (fx- n 1)) #\/))]
           [line (if directory-only? (substring line 0 (fx- n 1)) line)]
           [parts (filter (lambda (p) (not (string=? p ""))) (split line #\/))])
      (and (pair? parts)
           (make-ignore-rule base
             (if (exists (lambda (i) (char=? (string-ref line i) #\/)) (iota (string-length line)))
                 parts
                 (cons "**" parts))
             negated? directory-only?))))

  (define (read-ignore-rules dir)
    (let ([file (string-append dir "/.gitignore")])
      (if (and (file-regular? file) (not (file-directory? file)))
          (filter values
            (map (lambda (line)
                   (and (not (string=? line "")) (not (char=? (string-ref line 0) #\#))
                        (line->rule dir line)))
                 (split (guard (c [(i/o-error? c) ""]) (call-with-input-file file get-string-all)) #\newline)))
          '())))

  (define (class-match pattern i c)
    (let* ([n (string-length pattern)]
           [negated? (and (fx< i n) (memv (string-ref pattern i) '(#\! #\^)))]
           [start (if negated? (fx+ i 1) i)])
      (let loop ([j start] [found? #f])
        (cond
          [(fx>= j n) (values #f #f)]
          [(and (char=? (string-ref pattern j) #\]) (fx> j start))
           (values (if negated? (not found?) found?) (fx+ j 1))]
          [(and (fx< (fx+ j 2) n) (char=? (string-ref pattern (fx+ j 1)) #\-) (not (char=? (string-ref pattern (fx+ j 2)) #\])))
           (loop (fx+ j 3) (or found? (char<=? (string-ref pattern j) c (string-ref pattern (fx+ j 2)))))]
          [else (loop (fx+ j 1) (or found? (char=? (string-ref pattern j) c)))]))))

  (define (name-match? pattern name)
    (let ([n (string-length pattern)] [m (string-length name)])
      (let loop ([i 0] [j 0])
        (cond
          [(fx= i n) (fx= j m)]
          [(char=? (string-ref pattern i) #\*)
           (let try ([k j]) (or (loop (fx+ i 1) k) (and (fx< k m) (try (fx+ k 1)))))]
          [(fx= j m) #f]
          [(char=? (string-ref pattern i) #\?) (loop (fx+ i 1) (fx+ j 1))]
          [(char=? (string-ref pattern i) #\[)
           (let-values ([(ok? next) (class-match pattern (fx+ i 1) (string-ref name j))])
             (if next
                 (and ok? (loop next (fx+ j 1)))
                 (and (char=? (string-ref name j) #\[) (loop (fx+ i 1) (fx+ j 1)))))]
          [(and (char=? (string-ref pattern i) #\\) (fx< (fx+ i 1) n))
           (and (char=? (string-ref pattern (fx+ i 1)) (string-ref name j)) (loop (fx+ i 2) (fx+ j 1)))]
          [else (and (char=? (string-ref pattern i) (string-ref name j)) (loop (fx+ i 1) (fx+ j 1)))]))))

  (define (components-match? patterns names)
    (cond
      [(null? patterns) (null? names)]
      [(string=? (car patterns) "**")
       (or (components-match? (cdr patterns) names)
           (and (pair? names) (components-match? patterns (cdr names))))]
      [(null? names) #f]
      [else (and (name-match? (car patterns) (car names)) (components-match? (cdr patterns) (cdr names)))]))

  (define (relative-components path base)
    (let ([n (string-length base)])
      (and (fx> (string-length path) n) (string=? (substring path 0 n) base)
           (char=? (string-ref path n) #\/)
           (filter (lambda (p) (not (string=? p ""))) (split (substring path (fx+ n 1) (string-length path)) #\/)))))

  ;; The last rule that matches decides, as in git.
  (define (ignored? rules path directory?)
    (let loop ([rules rules] [ignored #f])
      (if (null? rules)
          ignored
          (let* ([r (car rules)]
                 [names (and (or directory? (not (ignore-rule-directory-only? r)))
                             (relative-components path (ignore-rule-base r)))])
            (loop (cdr rules)
              (if (and names (components-match? (ignore-rule-components r) names))
                  (not (ignore-rule-negated? r))
                  ignored)))))))
