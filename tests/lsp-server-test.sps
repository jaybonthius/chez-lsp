(import (chezscheme) (check) (lsp-client) (lsp json) (lsp framing) (analysis threads)
        (analysis posix))

(random-seed 20261107)

(define-syntax with-server
  (syntax-rules ()
    [(_ (c arguments) body ...)
     (let ([c (start-server arguments)])
       (dynamic-wind void (lambda () body ...) (lambda () (stop-server! c))))]
    [(_ (c) body ...) (with-server (c '("--test")) body ...)]))

(define (seconds-since start)
  (let ([d (time-difference (current-time 'time-monotonic) start)])
    (+ (time-second d) (/ (time-nanosecond d) 1e9))))

(define (pause seconds)
  (let ([ns (exact (round (* seconds 1e9)))])
    (sleep (make-time 'time-duration (remainder ns 1000000000) (quotient ns 1000000000)))))

(define (error-code c method params) (response-error-code (request c method params)))

(define uri "file:///tmp/chez-tools-test/a.ss")

(define (document-text c uri)
  (response-result (request c "chez-tools/test/documentText" (list (cons 'textDocument (list (cons 'uri uri)))))))

(define (diagnostic-messages params)
  (map (lambda (d) (field d 'message)) (vector->list (field params 'diagnostics))))

(define (responses-to c id)
  (filter (lambda (m) (and (pair? m) (assq 'id m) (equal? (field m 'id) id)
                           (or (assq 'result m) (assq 'error m))))
          (client-received c)))

(define (string-search needle haystack)
  (let ([n (string-length needle)] [m (string-length haystack)])
    (let loop ([i 0])
      (cond
        [(fx> (fx+ i n) m) #f]
        [(string=? needle (substring haystack i (fx+ i n))) i]
        [else (loop (fx+ i 1))]))))

(test "before initialize, requests fail, notifications are dropped and nothing else is sent"
  (with-server (c)
    (check-equal? -32002 (error-code c "textDocument/hover" '()))
    (open-document! c uri 1 "(a")
    (check-equal? -32002 (error-code c "chez-tools/sync" '()))
    (let ([result (response-result (initialize! c))])
      (check-equal? '((openClose . #t) (change . 2) (save (includeText . #f))) (field result 'capabilities 'textDocumentSync)))
    (check-equal? 'null (document-text c uri))
    (check-equal? '(-32002 -32002)
      (map response-error-code
           (let loop ([ms (client-received c)])
             (if (field (car ms) 'result) '() (cons (car ms) (loop (cdr ms)))))))))

(test "initialize advertises synchronisation, navigation, code actions and formatting, with kinds only to a client that takes literals"
  (with-server (c)
    (check-equal?
      '((capabilities (positionEncoding . "utf-16") (textDocumentSync (openClose . #t) (change . 2) (save (includeText . #f)))
                      (documentSymbolProvider . #t) (definitionProvider . #t) (hoverProvider . #t)
                      (documentHighlightProvider . #t)
                      (completionProvider (triggerCharacters . #()) (resolveProvider . #f))
                      (signatureHelpProvider (triggerCharacters . #(" " "(")) (retriggerCharacters . #()))
                      (referencesProvider (workDoneProgress . #t))
                      (workspaceSymbolProvider (workDoneProgress . #t))
                      (renameProvider (workDoneProgress . #t))
                      (codeActionProvider . #t)
                      (documentFormattingProvider . #t) (documentRangeFormattingProvider . #t)
                      (documentOnTypeFormattingProvider (firstTriggerCharacter . "\n")))
        (serverInfo (name . "chez-lsp")))
      (response-result (initialize! c))))
  (with-server (c)
    (check-equal? '((codeActionKinds . #("quickfix")))
      (field (response-result
               (initialize! c '((textDocument (codeAction (codeActionLiteralSupport (codeActionKind (valueSet . #("quickfix")))))))))
             'capabilities 'codeActionProvider))))

(test "a second initialize is an invalid request"
  (with-server (c)
    (initialize! c)
    (check-equal? -32600 (response-error-code (initialize! c)))))

(test "after shutdown, requests are invalid and exit ends with status 0"
  (with-server (c)
    (initialize! c)
    (check-equal? 'null (response-result (request c "shutdown" 'null)))
    (check-equal? -32600 (error-code c "chez-tools/sync" '()))
    (notify c "exit" 'null)
    (check-equal? 0 (exit-status-code (await-exit c)))))

(test "exit without shutdown ends with status 1"
  (with-server (c)
    (initialize! c)
    (notify c "exit" 'null)
    (check-equal? 1 (exit-status-code (await-exit c))))
  (with-server (c)
    (notify c "exit" 'null)
    (check-equal? 1 (exit-status-code (await-exit c)))))

(test "responses to requests sent just before exit are received"
  (with-server (c)
    (initialize! c)
    (let* ([shutdown (send-request c "shutdown" 'null)]
           [late (send-request c "chez-tools/sync" '())])
      (notify c "exit" 'null)
      (check-equal? 0 (exit-status-code (await-exit c)))
      (check-equal? 'null (response-result (await-response c shutdown)))
      (check-equal? -32600 (response-error-code (await-response c late))))))

(test "end of input ends the server, with 0 only after shutdown"
  (with-server (c)
    (initialize! c)
    (close-client-input! c)
    (check-equal? 1 (exit-status-code (await-exit c))))
  (with-server (c)
    (initialize! c)
    (request c "shutdown" 'null)
    (close-client-input! c)
    (check-equal? 0 (exit-status-code (await-exit c)))))

(test "unknown methods: requests get MethodNotFound, notifications are ignored"
  (with-server (c)
    (initialize! c)
    (check-equal? -32601 (error-code c "textDocument/foldingRange" '()))
    (check-equal? -32601 (error-code c "$/unknown" '()))
    (notify c "$/unknown" '())
    (notify c "workspace/unknown" '())
    (check-equal? 'null (response-result (sync c)))))

(test "test requests exist only in test mode"
  (with-server (c '())
    (initialize! c)
    (check-equal? -32601 (error-code c "chez-tools/sync" '()))))

(test "a client process that is not alive disables the watch"
  (let ([pid (spawn-process "/bin/true" '("true") '() "/")])
    (process-wait-exit pid)
    (process-reap! pid)
    (with-server (c)
      (request c "initialize" (list (cons 'processId pid) (cons 'capabilities '())))
      (pause 3.5)
      (check-equal? 'null (response-result (sync c)))
      (check (string-search "not alive" (client-stderr c))))))

(test "a processId outside the C int range is not watched, and initialize is answered"
  (with-server (c)
    (let ([r (request c "initialize" (list (cons 'processId (expt 2 40)) (cons 'capabilities '())))])
      (check (field r 'result 'capabilities)))
    (check-equal? 'null (response-result (sync c)))
    (check (string-search "is not a process id" (client-stderr c))))
  (with-server (c (list "--test" "--clientProcessId" (number->string (expt 2 40))))
    (check (field (response-result (initialize! c)) 'capabilities))
    (check (string-search "is not a process id" (client-stderr c)))))

(define (frame-bytes body)
  (bytevector-append (string->utf8 (format "Content-Length: ~a\r\n\r\n" (bytevector-length body))) body))

(define (bytevector-append . bvs)
  (let ([out (make-bytevector (apply + (map bytevector-length bvs)))])
    (let loop ([bvs bvs] [at 0])
      (if (null? bvs)
          out
          (begin
            (bytevector-copy! (car bvs) 0 out at (bytevector-length (car bvs)))
            (loop (cdr bvs) (+ at (bytevector-length (car bvs)))))))))

(test "malformed messages get the documented errors and the server goes on"
  (with-server (c)
    (initialize! c)
    (send-bytes! c (frame-bytes (string->utf8 "{\"jsonrpc\": \"2.0\", \"id\": 7,")))
    (check-equal? -32700 (response-error-code (await-response c 'null)))
    (send-json! c '((jsonrpc . "1.0") (id . "x") (method . "shutdown")))
    (check-equal? -32600 (response-error-code (await-response c "x")))
    (send-json! c '((jsonrpc . "2.0") (id . "y")))
    (check-equal? -32600 (response-error-code (await-response c "y")))
    (send-json! c '((jsonrpc . "2.0") (id . "z") (method . "chez-tools/sync") (params . "no")))
    (check-equal? -32600 (response-error-code (await-response c "z")))
    (send-json! c '#(1 2))
    (send-json! c '((jsonrpc . "2.0") (id . 99) (result . 1)))
    (check-equal? -32602 (error-code c "chez-tools/test/run" '((milliseconds . "ten"))))
    (check-equal? 'null (response-result (sync c)))))

(test "a request id still pending cannot be reused"
  (with-server (c)
    (initialize! c)
    (send-json! c '((jsonrpc . "2.0") (id . "same") (method . "chez-tools/test/run") (params (milliseconds . 300))))
    (send-json! c '((jsonrpc . "2.0") (id . "same") (method . "chez-tools/sync") (params)))
    (pause 0.6)
    (sync c)
    (check-equal? '(-32600 null)
      (map (lambda (r) (if (assq 'error r) (response-error-code r) (response-result r)))
           (responses-to c "same")))))

(test "frames split across writes are read whole"
  (with-server (c)
    (initialize! c)
    (let ([bv (frame-bytes (json->bytevector '((jsonrpc . "2.0") (id . "split") (method . "chez-tools/sync") (params))))])
      (do ([i 0 (fx+ i 7)]) ((fx>= i (bytevector-length bv)))
        (let* ([n (fxmin 7 (fx- (bytevector-length bv) i))] [part (make-bytevector n)])
          (bytevector-copy! bv i part 0 n)
          (send-bytes! c part)
          (pause 0.01))))
    (check-equal? 'null (response-result (await-response c "split")))))

(test "a malformed header ends the server with status 1"
  (with-server (c)
    (initialize! c)
    (send-bytes! c (string->utf8 "Content-Length: twelve\r\n\r\n{}"))
    (check-equal? 1 (exit-status-code (await-exit c)))))

(test "standard output carries only frames"
  (with-server (c)
    (initialize! c)
    (check-equal? 'null (response-result (request c "chez-tools/test/writeStandardOutput" '())))
    (check-equal? 'null (response-result (sync c)))
    (check (for-all pair? (client-received c)))
    (check (string-search "stray output through a port" (client-stderr c)))
    (check (string-search "stray output through the C library" (client-stderr c)))))

(define (encoding-of capabilities)
  (with-server (c)
    (field (response-result (initialize! c capabilities)) 'capabilities 'positionEncoding)))

(test "utf-32 when offered, utf-16 otherwise"
  (check-equal? "utf-32" (encoding-of '((general (positionEncodings . #("utf-16" "utf-32"))))))
  (check-equal? "utf-16" (encoding-of '((general (positionEncodings . #("utf-8" "utf-16"))))))
  (check-equal? "utf-16" (encoding-of '()))
  (check-equal? "utf-16" (encoding-of '((general (positionEncodings . 5))))))

(define astral-text "(a \x1F600;)\r\n(c \x1F600; ]\r\n")

(define (first-range params)
  (let ([range (field (vector-ref (field params 'diagnostics) 0) 'range)])
    (list (field range 'start 'line) (field range 'start 'character)
          (field range 'end 'line) (field range 'end 'character))))

(test "positions count UTF-16 code units or code points, on CRLF lines"
  (for-each
    (lambda (offered column)
      (with-server (c)
        (initialize! c (list (cons 'general (list (cons 'positionEncodings offered)))))
        (open-document! c uri 1 astral-text)
        (check-equal? (list 1 0 1 (+ column 1)) (first-range (await-diagnostics c uri 1)))
        (change-document! c uri 2 (range-change 1 column 1 (+ column 1) ")"))
        (check-equal? '#() (field (await-diagnostics c uri 2) 'diagnostics))
        (check-equal? "(a \x1F600;)\r\n(c \x1F600; )\r\n" (field (document-text c uri) 'text))))
    '(#("utf-16") #("utf-32"))
    '(6 5)))

(test "a change inside a surrogate pair puts the document out of sync"
  (with-server (c)
    (initialize! c)
    (open-document! c uri 1 astral-text)
    (await-diagnostics c uri 1)
    (change-document! c uri 2 (range-change 1 4 1 4 "x"))
    (sync c)
    (let ([last (car (reverse (publications c uri)))])
      (check-equal? #f (field last 'version))
      (check-equal? '("the server's copy of this document is out of sync; close and reopen it")
                    (diagnostic-messages last)))))

(test "a lone surrogate escape in an opened text reads as U+FFFD, keeping positions"
  (with-server (c)
    (initialize! c)
    (send-bytes! c
      (frame-bytes
        (string->utf8
          (string-append
            "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":"
            "{\"uri\":\"" uri "\",\"languageId\":\"scheme\",\"version\":1,"
            "\"text\":\"\\uDE00(a \\uD800))\\n\"}}}"))))
    (check-equal? '(0 6 0 7) (first-range (await-diagnostics c uri 1)))
    (check-equal? "\xFFFD;(a \xFFFD;))\n" (field (document-text c uri) 'text))
    (change-document! c uri 2 (range-change 0 6 0 7 ""))
    (check-equal? '#() (field (await-diagnostics c uri 2) 'diagnostics))
    (check-equal? "\xFFFD;(a \xFFFD;)\n" (field (document-text c uri) 'text))))

(define (utf-16-position s offset)
  (let loop ([i 0] [line 0] [column 0])
    (cond
      [(fx= i offset) (values line column)]
      [(char=? (string-ref s i) #\return)
       (if (and (fx< (fx+ i 1) (string-length s)) (char=? (string-ref s (fx+ i 1)) #\newline))
           (if (fx= (fx+ i 1) offset) (values line (+ column 1)) (loop (fx+ i 2) (+ line 1) 0))
           (loop (fx+ i 1) (+ line 1) 0))]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (+ line 1) 0)]
      [else (loop (fx+ i 1) line (+ column (if (fx>= (char->integer (string-ref s i)) #x10000) 2 1)))])))

(define pieces '#("a" "(" ")" " " "\n" "\r\n" "\x3BB;" "\x1F600;" "]" "\"" ";" "#|" "|#"))

(define (random-piece n)
  (apply string-append
    (map (lambda (i) (vector-ref pieces (random (vector-length pieces)))) (iota n))))

;; An edit never starts or ends between the two characters of a CRLF, which
;; a client cannot address.
(define (random-boundary s)
  (let loop ()
    (let ([i (random (fx+ (string-length s) 1))])
      (if (and (fx> i 0) (fx< i (string-length s))
               (char=? (string-ref s (fx- i 1)) #\return) (char=? (string-ref s i) #\newline))
          (loop)
          i))))

(test "incremental changes give the same text as full replacement"
  (with-server (c)
    (initialize! c)
    (let loop ([round 0] [s (random-piece 40)] [version 1])
      (when (fx= round 0) (open-document! c uri version s))
      (if (fx= round 300)
          (begin
            (check-equal? s (field (document-text c uri) 'text))
            (change-document! c uri (+ version 1) (full-change "(full)"))
            (check-equal? "(full)" (field (document-text c uri) 'text)))
          (let* ([a (random-boundary s)] [b (random-boundary s)]
                 [start (fxmin a b)] [end (fxmax a b)] [new (random-piece (random 4))])
            (let-values ([(sl sc) (utf-16-position s start)] [(el ec) (utf-16-position s end)])
              (let ([s (string-append (substring s 0 start) new (substring s end (string-length s)))]
                    [two? (fx= 0 (random 3))])
                (if two?
                    (change-document! c uri (+ version 1) (range-change sl sc el ec new)
                      (range-change 0 0 0 0 "x"))
                    (change-document! c uri (+ version 1) (range-change sl sc el ec new)))
                (loop (fx+ round 1) (if two? (string-append "x" s) s) (+ version 1)))))))))

(test "a version that goes back, or a range past the text, puts the document out of sync"
  (for-each
    (lambda (bad-change)
      (with-server (c)
        (initialize! c)
        (open-document! c uri 5 "(a)\n")
        (await-diagnostics c uri 5)
        (bad-change c)
        (change-document! c uri 9 (full-change "(b"))
        (sync c)
        (check-equal? "(a)\n" (field (document-text c uri) 'text))
        (check-equal? '("the server's copy of this document is out of sync; close and reopen it")
                      (diagnostic-messages (car (reverse (publications c uri)))))
        (close-document! c uri)
        (open-document! c uri 1 "(b")
        (check-equal? 1 (length (diagnostic-messages (await-diagnostics c uri 1))))))
    (list (lambda (c) (change-document! c uri 4 (full-change "(x)")))
          (lambda (c) (change-document! c uri 6 (range-change 0 4 0 4 "x")))
          (lambda (c) (change-document! c uri 6 (range-change 3 0 3 0 "x")))
          (lambda (c) (change-document! c uri 6 '((text . 5)))))))

(test "a change to a document that is not open is ignored"
  (with-server (c)
    (initialize! c)
    (change-document! c uri 2 (full-change "x"))
    (close-document! c uri)
    (check-equal? 'null (response-result (sync c)))
    (check-equal? '() (publications c uri))))

(test "a late result from an earlier open is neither installed nor published"
  (with-server (c)
    (initialize! c)
    (request c "chez-tools/test/hold" '((held . #t)))
    (open-document! c uri 1 "(one")
    (do ([v 2 (+ v 1)]) ((> v 50)) (change-document! c uri v (full-change (format "(v~a" v))))
    (close-document! c uri)
    (open-document! c uri 1 "(fine)")
    (request c "chez-tools/test/hold" '((held . #f)))
    (sync c)
    (let ([published (publications c uri)])
      (check-equal? '(#f 1) (map (lambda (p) (field p 'version)) published))
      (check-equal? '#() (field (car (reverse published)) 'diagnostics)))
    (check-equal? '((version . 1) (text . "(fine)")) (document-text c uri))))

(test "publications carry versions that never go back"
  (with-server (c)
    (initialize! c)
    (open-document! c uri 1 "(a")
    (do ([v 2 (+ v 1)]) ((> v 40))
      (change-document! c uri v (full-change (if (odd? v) "(a" "(a)"))))
    (sync c)
    (let ([versions (map (lambda (p) (field p 'version)) (publications c uri))])
      (check (pair? versions))
      (check (let loop ([vs versions]) (or (null? vs) (null? (cdr vs)) (and (< (car vs) (cadr vs)) (loop (cdr vs))))))
      (check-equal? 40 (car (reverse versions))))
    (check-equal? '#() (field (car (reverse (publications c uri))) 'diagnostics))
    (close-document! c uri)
    (sync c)
    (check-equal? '((uri . "file:///tmp/chez-tools-test/a.ss") (diagnostics . #()))
                  (car (reverse (publications c uri))))))

(test "a reader error is published with Chez's message and span"
  (with-server (c)
    (initialize! c)
    (open-document! c uri 1 "(define x 1))\n")
    (let ([d (vector-ref (field (await-diagnostics c uri 1) 'diagnostics) 0)])
      (check-equal? '(1 "read-error" "chez-lint" "unexpected close parenthesis")
                    (list (field d 'severity) (field d 'code) (field d 'source) (field d 'message)))
      (check-equal? '((start (line . 0) (character . 12)) (end (line . 0) (character . 13))) (field d 'range)))))

;; A client like Eglot drops a publication whose version is not the
;; document's current one, so each settled version must be published even
;; when its set equals the one before.
(test "a fixed error disappears for a client that drops out-of-date publications"
  (with-server (c)
    (initialize! c)
    (open-document! c uri 1 "(a")
    (await-diagnostics c uri 1)
    (change-document! c uri 2 (full-change "(a)"))
    (await-diagnostics c uri 2)
    (change-document! c uri 3 (full-change "(a) "))
    (sync c)
    (let ([shown (fold-left
                   (lambda (shown p) (if (eqv? (field p 'version) 3) (field p 'diagnostics) shown))
                   'none
                   (publications c uri))])
      (check-equal? '#() shown))))

(define (temporary-directory)
  (let ([dir (format "/tmp/chez-tools-server-test-~a" (random 1000000000))])
    (mkdir dir)
    dir))

(test "a file opened through a symbolic link is published under the link's URI"
  (let ([dir (temporary-directory)])
    (mkdir (string-append dir "/real"))
    (call-with-output-file (string-append dir "/real/f.ss") (lambda (p) (display "(a" p)))
    (system (format "ln -s real ~a/link" dir))
    (let ([link-uri (string-append "file://" dir "/link/f.ss")]
          [real-uri (string-append "file://" dir "/real/f.ss")])
      (with-server (c)
        (initialize! c)
        (open-document! c link-uri 1 "(a")
        (check-equal? 1 (length (diagnostic-messages (await-diagnostics c link-uri 1))))
        (open-document! c real-uri 1 "(a")
        (check-equal? 1 (length (diagnostic-messages (await-diagnostics c real-uri 1))))
        (check-equal? '#() (field (car (reverse (publications c link-uri))) 'diagnostics))
        (close-document! c link-uri)
        (sync c)
        (check-equal? '((version . 1) (text . "(a")) (document-text c real-uri))))
    (system (format "rm -r ~a" dir))))

(test "a change sent for a URI superseded by a second URI of its file is ignored"
  (let ([dir (temporary-directory)])
    (mkdir (string-append dir "/real"))
    (call-with-output-file (string-append dir "/real/f.ss") (lambda (p) (display "(a)" p)))
    (system (format "ln -s real ~a/link" dir))
    (let ([link-uri (string-append "file://" dir "/link/f.ss")]
          [real-uri (string-append "file://" dir "/real/f.ss")])
      (with-server (c)
        (initialize! c)
        (open-document! c link-uri 1 "(a)")
        (await-diagnostics c link-uri 1)
        (open-document! c real-uri 1 "(a)")
        (await-diagnostics c real-uri 1)
        (change-document! c link-uri 2 (range-change 0 0 0 0 "(b "))
        (sync c)
        (check-equal? '((version . 1) (text . "(a)")) (document-text c real-uri))
        (check-equal? '(1) (map (lambda (p) (field p 'version)) (publications c real-uri)))))
    (system (format "rm -r ~a" dir))))

;; Each small edit to a large document costs the state thread a copy of the
;; text and the reader only a small frame, so the state thread's mailbox is
;; never empty while the flood lasts.
(test "the client watch fires on time while the client floods notifications"
  (let ([client-pid (spawn-process "/bin/sleep" '("sleep" "60") '() "/")])
    (with-server (c (list "--test" "--clientProcessId" (number->string client-pid)))
      (initialize! c)
      (open-document! c uri 1 (make-string 8000000 #\a))
      (let ([flooding (fork-thread
                        (lambda ()
                          (guard (e [#t #f])
                            (let loop ([v 2])
                              (change-document! c uri v (range-change 0 0 0 0 " "))
                              (loop (+ v 1))))))])
        (pause 0.5)
        (let ([killed (current-time 'time-monotonic)])
          (process-signal! client-pid signal-kill)
          (process-wait-exit client-pid)
          (process-reap! client-pid)
          (check-equal? 1 (exit-status-code (await-exit c 10)))
          (check (< (seconds-since killed) 4.0)))))))

(test "a queued request is cancelled at once and answered once"
  (with-server (c)
    (initialize! c)
    (request c "chez-tools/test/hold" '((held . #t)))
    (let ([id (send-request c "chez-tools/test/run" '((milliseconds . 0)))])
      (notify c "$/cancelRequest" (list (cons 'id id)))
      (check-equal? -32800 (response-error-code (await-response c id)))
      (request c "chez-tools/test/hold" '((held . #f)))
      (sync c)
      (pause 0.1)
      (sync c)
      (check-equal? 1 (length (responses-to c id))))))

(test "a running request stops at its next check"
  (with-server (c)
    (initialize! c)
    (let ([id (send-request c "chez-tools/test/run" '((milliseconds . 5000)))])
      (pause 0.2)
      (let ([start (current-time 'time-monotonic)])
        (notify c "$/cancelRequest" (list (cons 'id id)))
        (check-equal? -32800 (response-error-code (await-response c id)))
        (check (< (seconds-since start) 1.0))))))

(test "a parked request is cancelled at once"
  (with-server (c)
    (initialize! c)
    (request c "chez-tools/test/hold" '((held . #t)))
    (open-document! c uri 1 "(a")
    (let ([id (send-request c "chez-tools/sync" '())])
      (notify c "$/cancelRequest" (list (cons 'id id)))
      (check-equal? -32800 (response-error-code (await-response c id)))
      (request c "chez-tools/test/hold" '((held . #f)))
      (sync c)
      (check-equal? 1 (length (responses-to c id))))))

(test "a request that finished first keeps its result; unknown ids are ignored"
  (with-server (c)
    (initialize! c)
    (let ([id (send-request c "chez-tools/test/run" '((milliseconds . 0)))])
      (check-equal? 'null (response-result (await-response c id)))
      (notify c "$/cancelRequest" (list (cons 'id id)))
      (notify c "$/cancelRequest" '((id . "never sent")))
      (sync c)
      (check-equal? 1 (length (responses-to c id))))))

(test "shutdown cancels parked requests"
  (with-server (c)
    (initialize! c)
    (request c "chez-tools/test/hold" '((held . #t)))
    (open-document! c uri 1 "(a")
    (let ([id (send-request c "chez-tools/sync" '())])
      (check-equal? 'null (response-result (request c "shutdown" 'null)))
      (check-equal? -32800 (response-error-code (await-response c id))))))

(test "a failing handler answers InternalError and the server goes on"
  (with-server (c)
    (initialize! c)
    (check-equal? -32603 (error-code c "chez-tools/test/run" '((milliseconds . 0) (fail . #t))))
    (check-equal? 'null (response-result (request c "chez-tools/test/run" '((milliseconds . 0)))))))

(test "a result with no JSON form answers InternalError and the server goes on"
  (with-server (c)
    (initialize! c)
    (check-equal? -32603 (error-code c "chez-tools/test/run" '((milliseconds . 0) (unencodable . #t))))
    (check-equal? 'null (response-result (request c "chez-tools/test/run" '((milliseconds . 0)))))))

(define (frame! port json) (write-frame port (json->bytevector json)))

;; The client reads neither standard output nor standard error, so both the
;; writer and the log writer block until the process ends.
(test "exit gives up within one wait when the client reads nothing"
  (let-values ([(in-ours in-theirs) (make-socket-pair)]
               [(out-ours out-theirs) (make-socket-pair)]
               [(err-ours err-theirs) (make-socket-pair)])
    (let ([pid (spawn-process (self-executable-path)
                 '("scheme" "-q" "--program" "build/bin/chez-lsp.so" "--test" "--log-level" "debug")
                 (list (cons 0 in-theirs) (cons 1 out-theirs) (cons 2 err-theirs)) (current-directory))]
          [exits (make-mailbox)])
      (for-each close-fd (list in-theirs out-theirs err-theirs))
      (fork-thread (lambda () (mailbox-post! exits (process-wait-exit pid))))
      (let ([in (open-fd-output-port in-ours)])
        (frame! in '((jsonrpc . "2.0") (id . 0) (method . "initialize") (params (capabilities))))
        (do ([i 1 (+ i 1)]) ((> i 20000))
          (frame! in `((jsonrpc . "2.0") (id . ,i) (method . "unknown/method") (params)))
          (frame! in '((jsonrpc . "2.0") (method . "unknown/notification") (params))))
        (frame! in '((jsonrpc . "2.0") (id . "s") (method . "shutdown")))
        (let ([start (current-time 'time-monotonic)])
          (frame! in '((jsonrpc . "2.0") (method . "exit")))
          (let* ([status (mailbox-take! exits (deadline-after 20))] [elapsed (seconds-since start)])
            (when (mailbox-timeout? status)
              (process-group-signal! pid signal-kill)
              (mailbox-take! exits))
            (process-reap! pid)
            (printf "exit with a client that reads nothing: ~,1f s\n" elapsed)
            (check-equal? 0 (and (exit-status? status) (exit-status-code status)))
            (check (< elapsed 3.0))))
        (close-port in))
      (for-each close-fd (list out-ours err-ours)))))

(test "SIGINT to an idle server's process group ends it at once by the signal"
  (with-server (c)
    (initialize! c)
    (sync c)
    (pause 0.2)
    (let ([start (current-time 'time-monotonic)])
      (process-group-signal! (client-pid c) signal-interrupt)
      (let ([status (await-exit c 1)])
        (let ([elapsed (seconds-since start)])
          (printf "SIGINT: the server ended ~,1f ms after the signal\n" (* 1000 elapsed))
          (check-equal? signal-interrupt (exit-status-signal status))
          (check (< elapsed 0.1)))))))

(test-exit)
