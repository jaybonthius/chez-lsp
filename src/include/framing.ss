(define frame-max-length
  (make-thread-parameter (* 256 1024 1024)
    (lambda (n)
      (unless (and (fixnum? n) (fx> n 0))
        (assertion-violationf 'frame-max-length "~s is not a positive fixnum" n))
      n)))

(define-condition-type &framing-error &error make-framing-error framing-error?)

(define (framing-error fmt . args)
  (raise (condition (make-framing-error) (make-who-condition 'read-frame)
           (make-message-condition (apply format fmt args)))))

;; A peer that sends a header without end must not make the reader buffer
;; without bound.
(define max-header-bytes 8192)

(define (read-header-line port total)
  (let loop ([bytes '()] [total total])
    (let ([b (get-u8 port)])
      (cond
        [(eof-object? b)
         (unless (and (null? bytes) (fx= total 0)) (framing-error "end of input inside a header"))
         (values b total)]
        [(fx>= total max-header-bytes) (framing-error "header longer than ~s bytes" max-header-bytes)]
        [(fx= b 13)
         (unless (eqv? (get-u8 port) 10) (framing-error "a header line does not end with CRLF"))
         (values (list->string (map integer->char (reverse bytes))) (fx+ total 2))]
        [(or (fx= b 9) (fx< 31 b 127)) (loop (cons b bytes) (fx+ total 1))]
        [else (framing-error "header byte ~s is not printable ASCII" b)]))))

(define (parse-content-length value)
  (let ([digits (trim-blanks value)])
    (unless (and (fx< 0 (string-length digits) 12) (for-all char-numeric? (string->list digits)))
      (framing-error "Content-Length ~s is not a byte count" value))
    (string->number digits)))

(define (trim-blanks s)
  (define (blank? c) (or (char=? c #\space) (char=? c #\tab)))
  (let loop ([start 0] [end (string-length s)])
    (cond
      [(and (fx< start end) (blank? (string-ref s start))) (loop (fx+ start 1) end)]
      [(and (fx< start end) (blank? (string-ref s (fx- end 1)))) (loop start (fx- end 1))]
      [else (substring s start end)])))

(define (read-frame port)
  (unless (and (input-port? port) (binary-port? port))
    (assertion-violationf 'read-frame "~s is not a binary input port" port))
  (let loop ([total 0] [length #f])
    (let-values ([(line total) (read-header-line port total)])
      (cond
        [(eof-object? line) line]
        [(string=? line "")
         (unless length (framing-error "no Content-Length header"))
         (when (> length (frame-max-length))
           (framing-error "frame of ~s bytes is longer than ~s" length (frame-max-length)))
         (let ([body (get-bytevector-n port length)])
           (unless (and (bytevector? body) (fx= (bytevector-length body) length))
             (framing-error "end of input inside a frame"))
           body)]
        [else
         (let ([colon (let find ([i 0])
                        (cond
                          [(fx= i (string-length line)) (framing-error "header ~s has no colon" line)]
                          [(char=? (string-ref line i) #\:) i]
                          [else (find (fx+ i 1))]))])
           (if (string-ci=? (substring line 0 colon) "Content-Length")
               (begin
                 (when length (framing-error "more than one Content-Length header"))
                 (loop total (parse-content-length (substring line (fx+ colon 1) (string-length line)))))
               (loop total length)))]))))

(define (write-frame port bv)
  (unless (and (output-port? port) (binary-port? port))
    (assertion-violationf 'write-frame "~s is not a binary output port" port))
  (unless (bytevector? bv) (assertion-violationf 'write-frame "~s is not a bytevector" bv))
  (put-bytevector port (string->utf8 (format "Content-Length: ~d\r\n\r\n" (bytevector-length bv))))
  (put-bytevector port bv)
  (flush-output-port port))
