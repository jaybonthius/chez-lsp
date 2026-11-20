(import (chezscheme) (check) (lsp json))

(random-seed 20261106)

(define data-directory "tests/data/json")

(define (case-files prefix)
  (sort string<?
    (filter (lambda (f) (and (fx>= (string-length f) 2) (string=? (substring f 0 2) prefix)))
            (directory-list data-directory))))

(define (case-bytes f)
  (let ([bv (call-with-port (open-file-input-port (string-append data-directory "/" f))
              get-bytevector-all)])
    (if (eof-object? bv) #vu8() bv)))

(define (parse bv) (json-read-bytevector bv))

(define (parses? bv)
  (guard (c [(json-error? c) #f]) (parse bv) #t))

;; Implementation-defined cases: what this reader does with each, recorded so
;; a change is noticed. Numbers out of flonum range become infinities or zero,
;; integers of any size are exact, and a lone surrogate escape reads as
;; U+FFFD; ill-formed UTF-8 and other ill-formed text are refused.
(define accepted-implementation-cases
  '("i_number_double_huge_neg_exp.json" "i_number_huge_exp.json"
    "i_number_neg_int_huge_exp.json" "i_number_pos_double_huge_exp.json"
    "i_number_real_neg_overflow.json" "i_number_real_pos_overflow.json"
    "i_number_real_underflow.json" "i_number_too_big_neg_int.json"
    "i_number_too_big_pos_int.json" "i_number_very_big_negative_int.json"
    "i_object_key_lone_2nd_surrogate.json"
    "i_string_1st_surrogate_but_2nd_missing.json" "i_string_1st_valid_surrogate_2nd_invalid.json"
    "i_string_incomplete_surrogate_and_escape_valid.json" "i_string_incomplete_surrogate_pair.json"
    "i_string_incomplete_surrogates_escape_valid.json" "i_string_invalid_lonely_surrogate.json"
    "i_string_invalid_surrogate.json" "i_string_inverted_surrogates_U+1D11E.json"
    "i_string_lone_second_surrogate.json"
    "i_structure_500_nested_arrays.json"))

(test "the test suite's accepted cases parse"
  (check (fx> (length (case-files "y_")) 90))
  (for-each
    (lambda (f) (unless (parses? (case-bytes f)) (check-equal? 'parses f)))
    (case-files "y_")))

(test "the test suite's rejected cases raise a JSON error"
  (check (fx> (length (case-files "n_")) 180))
  (for-each
    (lambda (f)
      (guard (c [(json-error? c) (check (fixnum? (json-error-offset c)))]
                [#t (check-equal? 'json-error (list f (condition-message c)))])
        (parse (case-bytes f))
        (check-equal? 'raises f)))
    (case-files "n_")))

(test "implementation-defined cases have their recorded outcome"
  (for-each
    (lambda (f)
      (check-equal? (list f (and (member f accepted-implementation-cases) #t))
                    (list f (parses? (case-bytes f)))))
    (case-files "i_")))

(test "writing then reading the accepted cases gives the same value"
  (for-each
    (lambda (f)
      (let ([x (parse (case-bytes f))])
        (check-equal? (list f x) (list f (json-read-bytevector (json->bytevector x))))))
    (case-files "y_")))

(define (read-string s) (json-read-bytevector (string->utf8 s)))
(define (write-string x) (utf8->string (json->bytevector x)))

(test "values map as in SRFI 180"
  (check-equal? 'null (read-string "null"))
  (check-equal? '#(#t #f) (read-string " [true , false] "))
  (check-equal? '((b . 1) (a . #()) (b . ())) (read-string "{\"b\":1,\"a\":[],\"b\":{}}"))
  (check-equal? 12345678901234567890123 (read-string "12345678901234567890123"))
  (check-equal? 100.0 (read-string "1e2"))
  (check-equal? -0.0 (read-string "-0.0"))
  (check-equal? 0 (read-string "-0"))
  (check-equal? "a\x1D11E;\n\x0;é" (read-string "\"a\\ud834\\udd1e\\n\\u0000\xE9;\""))
  (check-equal? "\x20AC;" (read-string "\"\x20AC;\"")))

(test "a lone surrogate escape reads as U+FFFD and a pair as one character"
  (check-equal? "\xFFFD;\n" (read-string "\"\\uD800\\n\""))
  (check-equal? "\xFFFD;" (read-string "\"\\udfaa\""))
  (check-equal? "\xFFFD;\xFFFD;" (read-string "\"\\uDd1e\\uD834\""))
  (check-equal? "\xFFFD;\x1234;" (read-string "\"\\uD888\\u1234\""))
  (check-equal? "\xFFFD;\x1D11E;" (read-string "\"\\uD800\\uD834\\uDD1E\""))
  (check-equal? (list (cons (string->symbol "\xFFFD;") 0)) (read-string "{\"\\uDFAA\":0}"))
  (check-raises json-error? (read-string "\"\\uD800\\u12\""))
  (check-raises json-error? (read-string "\"\\uD800"))
  (check-raises json-error? (json-read-bytevector #vu8(34 #xED #xA0 #x80 34))))

(test "a string read from a lone surrogate escape is told from one that held U+FFFD"
  (check (json-lone-surrogate? (read-string "\"a\\uD800\"")))
  (check (json-lone-surrogate? (cdr (assq 'k (read-string "{\"k\":\"\\uDC00\"}")))))
  (check (not (json-lone-surrogate? (read-string "\"a\\uFFFD\""))))
  (check (not (json-lone-surrogate? (read-string "\"\\uD834\\uDD1E\""))))
  (check (not (json-lone-surrogate? (vector-ref (read-string "[\"\\uD800\",\"b\"]") 1)))))

(test "writing escapes what JSON requires and refuses what it cannot hold"
  (check-equal? "[\"a\\\"\\\\\\n\\u0001\x3BB;\",null,true,1.5,-3]"
                (write-string (vector "a\"\\\n\x1;\x3BB;" 'null #t 1.5 -3)))
  (check-equal? "{\"k\":{},\"k\":[]}" (write-string '((k . ()) (k . #()))))
  (check-raises assertion-violation? (json->bytevector +inf.0))
  (check-raises assertion-violation? (json->bytevector +nan.0))
  (check-raises assertion-violation? (json->bytevector 1/2))
  (check-raises assertion-violation? (json->bytevector 'other))
  (check-raises assertion-violation? (json->bytevector '(1 2)))
  (check-raises assertion-violation? (json-write 1 (open-bytevector-output-port))))

(test "json-value? holds for exactly what json-write writes"
  (for-each
    (lambda (x)
      (check-equal? (list x (guard (c [(assertion-violation? c) #f]) (json->bytevector x) #t))
                    (list x (json-value? x))))
    (list 'null #t #f "s" 0 (expt 10 30) -1.5 '() '#() '((a . 1) (b . #(null "x")))
          +inf.0 +nan.0 1/2 'other '(1 2) (vector 1 1/2) '((a . #(+inf.0))) '((a . 1) 5))))

(define (elapsed-ms thunk)
  (let ([start (current-time 'time-monotonic)])
    (thunk)
    (let ([d (time-difference (current-time 'time-monotonic) start)])
      (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1e6)))))

(test "limits raise a JSON error"
  (parameterize ([json-max-depth 3])
    (check-equal? '#(#(#(1))) (read-string "[[[1]]]"))
    (check-raises json-error? (read-string "[[[[1]]]]"))
    (check-raises json-error? (read-string "[[{\"a\":[]}]]")))
  (parameterize ([json-max-string-length 3])
    (check-equal? "abc" (read-string "\"abc\""))
    (check-raises json-error? (read-string "\"abcd\"")))
  (let ([digits (make-bytevector 400000 (char->integer #\7))])
    (check (< (elapsed-ms (lambda () (check-raises json-error? (json-read-bytevector digits)))) 50)))
  (parameterize ([json-max-number-length 5])
    (check-equal? 12345 (read-string "12345"))
    (check-raises json-error? (read-string "-12345")))
  (check-raises json-error? (json-read-bytevector (make-bytevector 100000 (char->integer #\[))))
  (check-raises assertion-violation? (json-max-depth 0)))

(define (mutate bv)
  (let ([bv (bytevector-copy bv)] [n (bytevector-length bv)])
    (if (fx= n 0)
        (make-bytevector 1 (random 256))
        (do ([k (fx+ 1 (random 3)) (fx- k 1)]) ((fx= k 0) bv)
          (bytevector-u8-set! bv (random n)
            (case (random 3)
              [(0) (random 256)]
              [(1) (char->integer (string-ref "[]{}\",:\\0-eE.tfnu" (random 17)))]
              [else (fxlogxor (bytevector-u8-ref bv (random n)) (fxsll 1 (random 8)))]))))))

(test "mutated cases raise nothing but a JSON error"
  (let ([seeds (list->vector (map case-bytes (case-files "y_")))])
    (do ([i 0 (fx+ i 1)]) ((fx= i 100000))
      (let ([bv (mutate (vector-ref seeds (random (vector-length seeds))))])
        (guard (c [(json-error? c) #t]
                  [#t (check-equal? 'json-error (list bv (condition-message c)))])
          (json-read-bytevector bv))))))

(test-exit)
