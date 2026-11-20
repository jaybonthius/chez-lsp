(define-record-type form-span
  (nongenerative) (sealed #t)
  (fields start end r6rs? fold?))

(define (text-source-file-descriptor path text)
  (make-source-file-descriptor path (open-bytevector-input-port (string->utf8 text))))

;; Reading from the form's start with a negative starting position is not
;; possible, so the shift is applied as each source object is made.
(define (read-form text sfd form)
  (let* ([prefix (string-append (if (form-span-r6rs? form) "#!r6rs " "#!chezscheme ")
                                (if (form-span-fold? form) "#!fold-case " "#!no-fold-case "))]
         [shift (fx- (form-span-start form) (string-length prefix))]
         [port (open-string-input-port
                 (string-append prefix (substring text (form-span-start form) (form-span-end form))))])
    (parameterize ([current-make-source-object
                    (let ([make (current-make-source-object)])
                      (lambda (s bfp efp)
                        (if (eq? s sfd)
                            (make s (fx+ bfp shift) (fx+ efp shift))
                            (make s bfp efp))))])
      (let-values ([(x end) (get-datum/annotations port sfd 0)])
        x))))
