(define (positive-fixnum-filter who)
  (lambda (n)
    (unless (and (fixnum? n) (fx> n 0))
      (assertion-violationf who "~s is not a positive fixnum" n))
    n))

(define json-max-depth
  (make-thread-parameter 512 (positive-fixnum-filter 'json-max-depth)))

(define json-max-string-length
  (make-thread-parameter (* 64 1024 1024) (positive-fixnum-filter 'json-max-string-length)))

;; string->number takes time quadratic in the number of digits, so a long
;; number is refused before it is converted.
(define json-max-number-length
  (make-thread-parameter 4096 (positive-fixnum-filter 'json-max-number-length)))

(define-condition-type &json-error &error make-json-error json-error?
  (offset json-error-offset))

(define (json-error who offset fmt . args)
  (raise (condition (make-json-error offset) (make-who-condition who)
           (make-message-condition (apply format fmt args)))))

;; A U+FFFD that stands for a lone surrogate is one the client did not
;; send, so a reader of a string can ask whether it holds one.
(define lone-surrogate-strings (make-weak-eq-hashtable))
(define lone-surrogate-mutex (make-mutex))

(define (json-lone-surrogate? s)
  (with-mutex lone-surrogate-mutex (hashtable-contains? lone-surrogate-strings s)))

(define (json-read-bytevector bv)
  (unless (bytevector? bv)
    (assertion-violationf 'json-read-bytevector "~s is not a bytevector" bv))
  (let ([n (bytevector-length bv)]
        [max-depth (json-max-depth)]
        [max-string (json-max-string-length)]
        [max-number (json-max-number-length)]
        [replaced? #f])
    (define (fail i fmt . args) (apply json-error 'json-read-bytevector i fmt args))
    (define (byte i) (bytevector-u8-ref bv i))
    (define (skip-whitespace i)
      (if (and (fx< i n) (let ([b (byte i)]) (or (fx= b #x20) (fx= b #x0A) (fx= b #x0D) (fx= b #x09))))
          (skip-whitespace (fx+ i 1))
          i))
    (define (expect-literal i word value)
      (let ([k (bytevector-length word)])
        (let loop ([j 0])
          (cond
            [(fx= j k) (values value (fx+ i k))]
            [(and (fx< (fx+ i j) n) (fx= (byte (fx+ i j)) (bytevector-u8-ref word j))) (loop (fx+ j 1))]
            [else (fail i "invalid literal")]))))
    (define (value-at i depth)
      (when (fx= i n) (fail i "unexpected end of input"))
      (let ([b (byte i)])
        (cond
          [(fx= b #x7B) (object-at (fx+ i 1) (fx+ depth 1))]
          [(fx= b #x5B) (array-at (fx+ i 1) (fx+ depth 1))]
          [(fx= b #x22) (string-at (fx+ i 1))]
          [(fx= b #x74) (expect-literal i #vu8(116 114 117 101) #t)]
          [(fx= b #x66) (expect-literal i #vu8(102 97 108 115 101) #f)]
          [(fx= b #x6E) (expect-literal i #vu8(110 117 108 108) 'null)]
          [(or (fx= b #x2D) (fx<= #x30 b #x39)) (number-at i)]
          [else (fail i "unexpected byte ~s" b)])))
    (define (check-depth i depth)
      (when (fx> depth max-depth) (fail i "nesting deeper than ~s" max-depth)))
    (define (array-at i depth)
      (check-depth i depth)
      (let ([i (skip-whitespace i)])
        (if (and (fx< i n) (fx= (byte i) #x5D))
            (values (vector) (fx+ i 1))
            (let loop ([i i] [items '()])
              (let-values ([(x i) (value-at (skip-whitespace i) depth)])
                (let ([i (skip-whitespace i)])
                  (cond
                    [(fx= i n) (fail i "unterminated array")]
                    [(fx= (byte i) #x2C) (loop (fx+ i 1) (cons x items))]
                    [(fx= (byte i) #x5D) (values (list->vector (reverse (cons x items))) (fx+ i 1))]
                    [else (fail i "expected , or ] in an array")])))))))
    (define (object-at i depth)
      (check-depth i depth)
      (let ([i (skip-whitespace i)])
        (if (and (fx< i n) (fx= (byte i) #x7D))
            (values '() (fx+ i 1))
            (let loop ([i i] [members '()])
              (unless (and (fx< i n) (fx= (byte i) #x22)) (fail i "expected a string key"))
              (let*-values ([(key i) (string-at (fx+ i 1))]
                            [(i) (skip-whitespace i)])
                (unless (and (fx< i n) (fx= (byte i) #x3A)) (fail i "expected : after a key"))
                (let-values ([(x i) (value-at (skip-whitespace (fx+ i 1)) depth)])
                  (let ([i (skip-whitespace i)]
                        [members (cons (cons (string->symbol key) x) members)])
                    (cond
                      [(fx= i n) (fail i "unterminated object")]
                      [(fx= (byte i) #x2C) (loop (skip-whitespace (fx+ i 1)) members)]
                      [(fx= (byte i) #x7D) (values (reverse members) (fx+ i 1))]
                      [else (fail i "expected , or } in an object")]))))))))
    (define (hex-digit i)
      (unless (fx< i n) (fail i "unterminated escape"))
      (let ([b (byte i)])
        (cond
          [(fx<= #x30 b #x39) (fx- b #x30)]
          [(fx<= #x41 b #x46) (fx- b #x37)]
          [(fx<= #x61 b #x66) (fx- b #x57)]
          [else (fail i "invalid hexadecimal digit in a \\u escape")])))
    (define (hex4 i)
      (fxior (fxsll (hex-digit i) 12) (fxsll (hex-digit (fx+ i 1)) 8)
             (fxsll (hex-digit (fx+ i 2)) 4) (hex-digit (fx+ i 3))))
    (define (continuation i)
      (unless (and (fx< i n) (fx= (fxand (byte i) #xC0) #x80))
        (fail i "invalid UTF-8"))
      (fxand (byte i) #x3F))
    (define (char-at i)
      (let ([b (byte i)])
        (cond
          [(fx= b #x5C) (escape-at (fx+ i 1))]
          [(fx< b #x20) (fail i "unescaped control character in a string")]
          [(fx< b #x80) (values b (fx+ i 1))]
          [(fx< b #xC2) (fail i "invalid UTF-8")]
          [(fx< b #xE0) (values (fxior (fxsll (fxand b #x1F) 6) (continuation (fx+ i 1))) (fx+ i 2))]
          [(fx< b #xF0)
           (let ([c (fxior (fxsll (fxand b #x0F) 12) (fxsll (continuation (fx+ i 1)) 6)
                           (continuation (fx+ i 2)))])
             (when (or (fx< c #x800) (fx<= #xD800 c #xDFFF)) (fail i "invalid UTF-8"))
             (values c (fx+ i 3)))]
          [(fx< b #xF5)
           (let ([c (fxior (fxsll (fxand b #x07) 18) (fxsll (continuation (fx+ i 1)) 12)
                           (fxsll (continuation (fx+ i 2)) 6) (continuation (fx+ i 3)))])
             (unless (fx<= #x10000 c #x10FFFF) (fail i "invalid UTF-8"))
             (values c (fx+ i 4)))]
          [else (fail i "invalid UTF-8")])))
    ;; No Scheme character can hold a lone surrogate, and refusing one would
    ;; lose the whole message, such as a didOpen whose text has one. U+FFFD
    ;; is one UTF-16 code unit like the surrogate, so positions after it stay
    ;; exact.
    (define (escape-at i)
      (unless (fx< i n) (fail i "unterminated escape"))
      (case (byte i)
        [(#x22) (values #x22 (fx+ i 1))]
        [(#x5C) (values #x5C (fx+ i 1))]
        [(#x2F) (values #x2F (fx+ i 1))]
        [(#x62) (values #x08 (fx+ i 1))]
        [(#x66) (values #x0C (fx+ i 1))]
        [(#x6E) (values #x0A (fx+ i 1))]
        [(#x72) (values #x0D (fx+ i 1))]
        [(#x74) (values #x09 (fx+ i 1))]
        [(#x75)
         (let ([c (hex4 (fx+ i 1))])
           (cond
             [(fx<= #xD800 c #xDBFF)
              (let ([low (and (fx< (fx+ i 6) n) (fx= (byte (fx+ i 5)) #x5C) (fx= (byte (fx+ i 6)) #x75)
                              (hex4 (fx+ i 7)))])
                (if (and low (fx<= #xDC00 low #xDFFF))
                    (values (fx+ #x10000 (fxsll (fx- c #xD800) 10) (fx- low #xDC00)) (fx+ i 11))
                    (begin (set! replaced? #t) (values #xFFFD (fx+ i 5)))))]
             [(fx<= #xDC00 c #xDFFF) (set! replaced? #t) (values #xFFFD (fx+ i 5))]
             [else (values c (fx+ i 5))]))]
        [else (fail i "invalid escape")]))
    ;; Two passes: the first validates and counts, so the string is allocated
    ;; once at its final length.
    (define (string-at start)
      (let count ([i start] [length 0])
        (when (fx= i n) (fail start "unterminated string"))
        (when (fx> length max-string) (fail start "string longer than ~s characters" max-string))
        (if (fx= (byte i) #x22)
            (let ([s (make-string length)])
              (set! replaced? #f)
              (let fill ([i start] [k 0])
                (if (fx= k length)
                    (begin
                      (when replaced?
                        (with-mutex lone-surrogate-mutex (hashtable-set! lone-surrogate-strings s #t)))
                      (values s (fx+ i 1)))
                    (let-values ([(c next) (char-at i)])
                      (string-set! s k (integer->char c))
                      (fill next (fx+ k 1))))))
            (let-values ([(c next) (char-at i)])
              (count next (fx+ length 1))))))
    (define (digits-end i)
      (if (and (fx< i n) (fx<= #x30 (byte i) #x39)) (digits-end (fx+ i 1)) i))
    (define (number-at start)
      (let* ([i (if (fx= (byte start) #x2D) (fx+ start 1) start)]
             [int-end (cond
                        [(fx= i n) (fail i "expected a digit")]
                        [(fx= (byte i) #x30) (fx+ i 1)]
                        [(fx<= #x31 (byte i) #x39) (digits-end i)]
                        [else (fail i "expected a digit")])]
             [frac-end (if (and (fx< int-end n) (fx= (byte int-end) #x2E))
                           (let ([e (digits-end (fx+ int-end 1))])
                             (when (fx= e (fx+ int-end 1)) (fail e "expected a digit after ."))
                             e)
                           int-end)]
             [end (if (and (fx< frac-end n) (memv (byte frac-end) '(#x65 #x45)))
                      (let* ([j (fx+ frac-end 1)]
                             [j (if (and (fx< j n) (memv (byte j) '(#x2B #x2D))) (fx+ j 1) j)]
                             [e (digits-end j)])
                        (when (fx= e j) (fail e "expected a digit in an exponent"))
                        e)
                      frac-end)])
        (when (fx> (fx- end start) max-number)
          (fail start "number longer than ~s characters" max-number))
        (let ([s (make-string (fx- end start))])
          (do ([k start (fx+ k 1)]) ((fx= k end))
            (string-set! s (fx- k start) (integer->char (byte k))))
          (values (if (fx= end int-end) (string->number s 10) (inexact (string->number s 10)))
                  end))))
    (let-values ([(x i) (value-at (skip-whitespace 0) 0)])
      (let ([i (skip-whitespace i)])
        (unless (fx= i n) (fail i "unexpected data after the value"))
        x))))

(define (json-object? x)
  (and (list? x) (andmap (lambda (member) (and (pair? member) (symbol? (car member)))) x)))

(define (json-value? x)
  (cond
    [(or (eq? x 'null) (boolean? x) (string? x)) #t]
    [(and (integer? x) (exact? x)) #t]
    [(flonum? x) (flfinite? x)]
    [(vector? x)
     (let ([n (vector-length x)])
       (let loop ([i 0])
         (or (fx= i n) (and (json-value? (vector-ref x i)) (loop (fx+ i 1))))))]
    [(json-object? x) (andmap (lambda (member) (json-value? (cdr member))) x)]
    [else #f]))

(define (write-json-string s port)
  (let ([n (string-length s)])
    (put-char port #\")
    (let loop ([i 0] [run 0])
      (define (flush!) (put-string port s run (fx- i run)))
      (if (fx= i n)
          (flush!)
          (let ([c (string-ref s i)])
            (cond
              [(char=? c #\") (flush!) (put-string port "\\\"") (loop (fx+ i 1) (fx+ i 1))]
              [(char=? c #\\) (flush!) (put-string port "\\\\") (loop (fx+ i 1) (fx+ i 1))]
              [(char<? c #\space)
               (flush!)
               (put-string port
                 (case c
                   [(#\newline) "\\n"]
                   [(#\return) "\\r"]
                   [(#\tab) "\\t"]
                   [else (format "\\u~4,'0x" (char->integer c))]))
               (loop (fx+ i 1) (fx+ i 1))]
              [else (loop (fx+ i 1) run)]))))
    (put-char port #\")))

(define (json-write x port)
  (unless (and (output-port? port) (textual-port? port))
    (assertion-violationf 'json-write "~s is not a textual output port" port))
  (let emit ([x x])
    (cond
      [(eq? x 'null) (put-string port "null")]
      [(eq? x #t) (put-string port "true")]
      [(eq? x #f) (put-string port "false")]
      [(string? x) (write-json-string x port)]
      [(and (integer? x) (exact? x)) (put-string port (number->string x))]
      [(flonum? x)
       (unless (flfinite? x)
         (assertion-violationf 'json-write "~s is not a finite number" x))
       (put-string port (number->string x))]
      [(vector? x)
       (put-char port #\[)
       (let ([n (vector-length x)])
         (do ([i 0 (fx+ i 1)]) ((fx= i n))
           (unless (fx= i 0) (put-char port #\,))
           (emit (vector-ref x i))))
       (put-char port #\])]
      [(json-object? x)
       (put-char port #\{)
       (let loop ([members x] [first? #t])
         (unless (null? members)
           (unless first? (put-char port #\,))
           (write-json-string (symbol->string (caar members)) port)
           (put-char port #\:)
           (emit (cdar members))
           (loop (cdr members) #f)))
       (put-char port #\})]
      [else (assertion-violationf 'json-write "~s has no JSON representation" x)])))

(define (json->bytevector x)
  (string->utf8 (call-with-string-output-port (lambda (port) (json-write x port)))))
