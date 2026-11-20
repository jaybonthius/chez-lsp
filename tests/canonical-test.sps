(import (chezscheme) (check) (lsp canonical))

(define (special tag . fields)
  (apply string-append (string #\x1) tag
    (append (map (lambda (f) (string-append (string #\x1F) f)) fields) (list (string #\x2)))))

;; A worker never ends a chunk inside a special token.
(define (chunks text size)
  (let loop ([i 0] [acc '()])
    (if (>= i (string-length text))
        (reverse acc)
        (let* ([end (min (string-length text) (+ i size))]
               [open (let f ([j i] [open #f])
                       (cond
                         [(= j end) open]
                         [(char=? (string-ref text j) #\x1) (f (+ j 1) j)]
                         [(char=? (string-ref text j) #\x2) (f (+ j 1) #f)]
                         [else (f (+ j 1) open)]))]
               [end (if open
                        (let f ([j end]) (if (char=? (string-ref text j) #\x2) (+ j 1) (f (+ j 1))))
                        end)])
          (loop end (cons (substring text i end) acc))))))

;; Alternating, as two workers' chunks arrive.
(define (compare before after old new edits size-before size-after)
  (let ([cmp (make-canonical-comparison old new edits)])
    (let loop ([bs (chunks before size-before)] [as (chunks after size-after)])
      (unless (or (canonical-comparison-outcome cmp) (and (null? bs) (null? as)))
        (unless (null? bs) (canonical-comparison-add! cmp 'before (car bs)))
        (unless (null? as) (canonical-comparison-add! cmp 'after (car as)))
        (canonical-comparison-advance! cmp)
        (loop (if (null? bs) bs (cdr bs)) (if (null? as) as (cdr as)))))
    (canonical-comparison-end! cmp 'before)
    (canonical-comparison-end! cmp 'after)
    (canonical-comparison-advance! cmp)
    (canonical-comparison-outcome cmp)))

(define (equal-texts? before after . options)
  (let ([old (if (pair? options) (car options) "x")] [new (if (pair? options) (cadr options) "y")]
        [edits (if (pair? options) (caddr options) '())])
    (for-all
      (lambda (sizes) (eq? 'equal (compare before after old new edits (car sizes) (cdr sizes))))
      '((1 . 1) (3 . 7) (1000 . 1000) (5 . 1)))))

(test "equal texts compare equal whatever their chunks, and a different character is a difference"
  (check (equal-texts? "(tree (lex 0) (k 1))" "(tree (lex 0) (k 1))"))
  (check (canonical-difference? (compare "(tree (k 1))" "(tree (k 2))" "x" "y" '() 4 4)))
  (check (canonical-difference? (compare "(tree (k 1))" "(tree (k 1)) (tree)" "x" "y" '() 4 4))))

(test "a binding's name may be the old name before and the new name after, and no other change"
  (check (equal-texts? (string-append "(lname " (special "name" "x") ")") (string-append "(lname " (special "name" "y") ")")))
  (check (equal-texts? (special "name" "z") (special "name" "z")))
  (check (canonical-difference? (compare (special "name" "x") (special "name" "z") "x" "y" '() 100 100)))
  (check (canonical-difference? (compare (special "name" "y") (special "name" "x") "x" "y" '() 100 100))))

(test "a script's variables and a library's definitions are matched one to one by name"
  (check (equal-texts? (string-append (special "gvar" "x") (special "gvar" "z") (special "gvar" "x"))
                       (string-append (special "gvar" "y") (special "gvar" "z") (special "gvar" "y"))))
  (check (canonical-difference? (compare (string-append (special "gvar" "x") (special "gvar" "y"))
                                         (string-append (special "gvar" "y") (special "gvar" "y")) "x" "y" '() 100 100)))
  (check (equal-texts? (special "dep" "(lib a)" "0" "x") (special "dep" "(lib a)" "0" "y")))
  (check (canonical-difference? (compare (special "dep" "(lib a)" "0" "x") (special "dep" "(lib a)" "1" "y") "x" "y" '() 100 100)))
  (check (canonical-difference? (compare (string-append (special "dep" "(lib a)" "0" "x") (special "dep" "(lib a)" "0" "w"))
                                         (string-append (special "dep" "(lib a)" "0" "y") (special "dep" "(lib a)" "0" "y"))
                                         "x" "y" '() 100 100)))
  (check (equal-texts? (special "export" "(lib a)" "x" "z") (special "export" "(lib a)" "y" "z"))))

(test "positions are skipped and the last one after the edit is kept; source positions in data are mapped through the edits"
  (let ([outcome (compare (string-append (special "@" "/p.ss" "3") "(k 1)" (special "@" "/p.ss" "9") "(k 2)")
                          (string-append (special "@" "/p.ss" "3") "(k 1)" (special "@" "/p.ss" "12") "(k 3)")
                          "x" "y" '() 100 100)])
    (check (canonical-difference? outcome))
    (check-equal? '("/p.ss" . 12) (canonical-difference-position outcome)))
  (check (equal-texts? (string-append (special "@" "/p.ss" "3") "(k 1)") (string-append "(k 1)" (special "@" "/p.ss" "4"))))
  (let ([edits '(("/p.ss" (10 1 3)))])
    (check (equal-texts? (special "src" "/p.ss" "4" "20") (special "src" "/p.ss" "4" "22") "x" "yyy" edits))
    (check (equal-texts? (special "loc" "/p.ss" "11") (special "loc" "/p.ss" "13") "x" "yyy" edits))
    (check (canonical-difference? (compare (special "src" "/p.ss" "4" "20") (special "src" "/p.ss" "4" "20") "x" "yyy" edits 100 100)))))

(test "a refusal is a difference that names what could not be compared, even on both sides"
  (let ([outcome (compare (special "refuse" "port") (special "refuse" "port") "x" "y" '() 100 100)])
    (check (canonical-difference? outcome))
    (check-equal? "port" (canonical-difference-refusal outcome))))

(test "fields are escaped and unescaped"
  (check (equal-texts? (special "name" "a\\x1;b") (special "name" "a\\x1;b")))
  (check (equal-texts? (special "name" "a\\x5c;x1;") (special "name" "c") "a\\x1;" "c" '())))

;; The comparison keeps a chunk only until both sides have passed it, so a
;; side that runs ahead waits with at most the chunks it was allowed to
;; send.
(test "a chunk is consumed as soon as the other side has matched it"
  (let ([cmp (make-canonical-comparison "x" "y" '())])
    (canonical-comparison-add! cmp 'before "abc")
    (canonical-comparison-add! cmp 'before "def")
    (let-values ([(b a) (canonical-comparison-advance! cmp)])
      (check-equal? '(0 0) (list b a))
      (check-equal? 2 (canonical-comparison-pending cmp 'before)))
    (canonical-comparison-add! cmp 'after "abcd")
    (let-values ([(b a) (canonical-comparison-advance! cmp)])
      (check-equal? '(1 1) (list b a))
      (check-equal? 1 (canonical-comparison-pending cmp 'before)))
    (canonical-comparison-add! cmp 'after "ef")
    (canonical-comparison-end! cmp 'before)
    (canonical-comparison-end! cmp 'after)
    (canonical-comparison-advance! cmp)
    (check-equal? 'equal (canonical-comparison-outcome cmp))))

;; The after side runs on past a difference, for the error the rename would
;; cause; each of its chunks must be let through once, or the worker's
;; window grows past its bound.
(test "after a difference each chunk of the after side is consumed once"
  (let ([cmp (make-canonical-comparison "x" "y" '())] [after 0])
    (define (advance!)
      (let-values ([(b a) (canonical-comparison-advance! cmp)])
        (set! after (+ after a))))
    (canonical-comparison-add! cmp 'before "abc")
    (canonical-comparison-add! cmp 'after "abd")
    (canonical-comparison-add! cmp 'after "ef")
    (advance!)
    (check (canonical-difference? (canonical-comparison-outcome cmp)))
    (check-equal? 2 after)
    (advance!)
    (check-equal? 2 after)
    (canonical-comparison-add! cmp 'after "gh")
    (advance!)
    (canonical-comparison-end! cmp 'after)
    (advance!)
    (check-equal? 3 after)
    (check-equal? 0 (canonical-comparison-pending cmp 'after))))

(test-exit)
