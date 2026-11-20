(import (chezscheme) (lsp-client) (lsp json) (analysis posix))

(random-seed 20261108)

(define servers 12)
(define messages-per-server 2000)
(define failures 0)

(define (fail! fmt . args)
  (set! failures (+ failures 1))
  (apply printf fmt args)
  (newline))

(define (pick . choices) (list-ref choices (random (length choices))))

(define (random-element v) (vector-ref v (random (vector-length v))))

(define strange-values
  (vector 'null #t #f 0 -1 1.5 (expt 10 30) (- (expt 10 30)) "" "x" '#() '() '((a . 1)) '#(1 "a")
          (make-string 300 #\z) "\x1F600;" -0.0))

;; None of these names a live process, so no server is ended by its watch.
(define process-ids (vector-append (vector 'null (expt 2 40) (- (expt 2 31)) (expt 2 31)) strange-values))

;; The last names a file that exists, so requests on it while it is not
;; open read it from disk.
(define uris
  (vector "file:///tmp/chez-tools-fuzz/a.ss" "file:///tmp/chez-tools-fuzz/b.sls" "untitled:1"
          "file:///proc/self/../x.ss" "file:///tmp/%zz" "http://example.org/x" "file:///tmp/chez-tools-fuzz/c.sps"
          (string-append "file://" (current-directory) "/tests/fixtures/eglot/navigation/main.sps")))

(define pieces '#("(" ")" "[" "]" "a" " " "\n" "\r\n" "\"" "#|" "|#" "#;" "\x1F600;" "λ" "#\\" "'" "#("))

(define (random-text)
  (apply string-append (map (lambda (i) (random-element pieces)) (iota (random 30)))))

(define (random-position)
  (if (fx= 0 (random 8))
      (list (cons 'line (random-element strange-values)) (cons 'character (random 5)))
      (list (cons 'line (random 6)) (cons 'character (random 12)))))

(define (random-change)
  (case (random 4)
    [(0) (list (cons 'text (random-text)))]
    [(1) (list (cons 'text (random-element strange-values)))]
    [else (list (cons 'range (list (cons 'start (random-position)) (cons 'end (random-position))))
                (cons 'text (random-text)))]))

(define (text-document)
  (if (fx= 0 (random 10))
      (list (cons 'uri (random-element strange-values)))
      (list (cons 'uri (random-element uris)))))

(define (random-version) (if (fx= 0 (random 6)) (random-element strange-values) (random 40)))

(define (notification method params)
  (list (cons 'jsonrpc "2.0") (cons 'method method) (cons 'params params)))

(define (random-notification pending-ids)
  (case (random 9)
    [(0 1) (notification "textDocument/didOpen"
             (list (cons 'textDocument (append (text-document)
                                               (list (cons 'version (random-version)) (cons 'text (random-text))
                                                     (cons 'languageId "scheme"))))))]
    [(2 3 4) (notification "textDocument/didChange"
               (list (cons 'textDocument (append (text-document) (list (cons 'version (random-version)))))
                     (cons 'contentChanges (if (fx= 0 (random 10))
                                               (random-element strange-values)
                                               (list->vector (map (lambda (i) (random-change)) (iota (random 3))))))))]
    [(5) (notification (pick "textDocument/didClose" "textDocument/didSave") (list (cons 'textDocument (text-document))))]
    [(6) (notification "$/cancelRequest"
           (list (cons 'id (if (and (pair? pending-ids) (fx< 0 (random 3)))
                               (random-element (list->vector pending-ids))
                               (random-element strange-values)))))]
    [(7) (notification (pick "initialized" "$/setTrace" "workspace/unknown" "$/progress" "workspace/didChangeWatchedFiles"
                             "window/workDoneProgress/cancel")
           (if (fx= 0 (random 2))
               (random-element strange-values)
               (list (cons 'changes (vector (list (cons 'uri (cdr (assq 'uri (text-document)))) (cons 'type (random 4)))))
                     (cons 'token (random-element strange-values)))))]
    [else (notification (random-element strange-values) '())]))

;; No request here stops the server, so each must be answered exactly once.
(define (random-request-body)
  (define (at-position)
    (case (random 6)
      [(0) (list (cons 'textDocument (text-document)))]
      [(1) (list (cons 'textDocument (text-document)) (cons 'position (random-element strange-values)))]
      [else (list (cons 'textDocument (text-document)) (cons 'position (random-position)))]))
  (case (random 15)
    [(0) (values "chez-tools/test/run"
           (if (fx= 0 (random 5))
               (list (cons 'milliseconds (random-element strange-values)))
               (list (cons 'milliseconds (random 15)) (cons 'fail (fx= 0 (random 4))))))]
    [(1) (values "chez-tools/sync" '())]
    [(2) (values "chez-tools/test/documentText" (list (cons 'textDocument (text-document))))]
    [(3) (values "chez-tools/test/hold" (list (cons 'held (fx= 0 (random 3)))))]
    [(4) (values "initialize" (list (cons 'capabilities (random-element strange-values))))]
    [(5) (values (pick "textDocument/hover" "$/unknown" "workspace/symbol" "textDocument/references" "textDocument/rename") '())]
    [(6) (values "chez-tools/test/run" (random-element strange-values))]
    [(7) (values "textDocument/codeAction"
           (list (cons 'textDocument (text-document))
                 (cons 'range (list (cons 'start (random-position)) (cons 'end (random-position))))
                 (cons 'context (if (fx= 0 (random 3))
                                    (random-element strange-values)
                                    (list (cons 'diagnostics (vector (random-element strange-values))))))))]
    [(8) (values "chez-tools/test/documentText" (random-element strange-values))]
    [(9) (values (pick "textDocument/definition" "textDocument/documentHighlight" "textDocument/completion"
                       "textDocument/hover" "textDocument/signatureHelp" "textDocument/prepareRename")
           (at-position))]
    [(10) (values "textDocument/documentSymbol"
            (if (fx= 0 (random 6)) (random-element strange-values) (list (cons 'textDocument (text-document)))))]
    [(11) (values "textDocument/references"
            (append (at-position)
                    (list (cons 'context (if (fx= 0 (random 4))
                                             (random-element strange-values)
                                             (list (cons 'includeDeclaration (fx= 0 (random 2)))))))
                    (if (fx= 0 (random 3)) (list (cons 'workDoneToken (random-element strange-values))) '())))]
    [(12) (values "textDocument/rename"
            (append (at-position)
                    (list (cons 'newName (if (fx= 0 (random 3)) (random-element strange-values) (pick "renamed" "x" "1x" "a b"))))))]
    [(13) (case (random 3)
            [(0) (values "textDocument/formatting"
                   (list (cons 'textDocument (text-document)) (cons 'options (random-element strange-values))))]
            [(1) (values "textDocument/rangeFormatting"
                   (list (cons 'textDocument (text-document))
                         (cons 'range (if (fx= 0 (random 5))
                                          (random-element strange-values)
                                          (list (cons 'start (random-position)) (cons 'end (random-position)))))))]
            [else (values "textDocument/onTypeFormatting"
                    (append (at-position) (list (cons 'ch (pick "\n" ")" "]")))))])]
    [else (values "workspace/symbol"
            (list (cons 'query (if (fx= 0 (random 4)) (random-element strange-values) (pick "" "x" "define" "f")))))]))

(define (random-id next-id pending-ids)
  (cond
    [(and (pair? pending-ids) (fx= 0 (random 6))) (random-element (list->vector pending-ids))]
    [(fx= 0 (random 8)) (format "s~a" next-id)]
    [(fx= 0 (random 20)) (+ (expt 10 25) next-id)]
    [else next-id]))

(define (junk-body)
  (case (random 5)
    [(0) (let ([bv (make-bytevector (random 40))])
           (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bv)) bv) (bytevector-u8-set! bv i (random 256))))]
    [(1) (json->bytevector (random-element strange-values))]
    [(2) (json->bytevector (list (cons 'jsonrpc (random-element strange-values)) (cons 'method "chez-tools/sync")))]
    [(3) (json->bytevector (list (cons 'jsonrpc "2.0") (cons 'id 'null) (cons 'method "chez-tools/sync")))]
    [else (json->bytevector (list (cons 'jsonrpc "2.0") (cons 'id (random 5)) (cons 'result 1)))]))

(define (frame body)
  (let ([header (string->utf8 (format "Content-Length: ~a\r\n\r\n" (bytevector-length body)))])
    (let ([out (make-bytevector (+ (bytevector-length header) (bytevector-length body)))])
      (bytevector-copy! header 0 out 0 (bytevector-length header))
      (bytevector-copy! body 0 out (bytevector-length header) (bytevector-length body))
      out)))

(define outcomes (make-hashtable equal-hash equal?))

(define asked-for-failure "Exception in chez-tools/test/run: the test asked for a failure")

;; An internal error is a bug unless the request asked for it.
(define (tally-outcomes! c round)
  (for-each
    (lambda (m)
      (when (pair? m)
        (let ([key (cond
                     [(assq 'error m) (field m 'error 'code)]
                     [(assq 'result m) 'result]
                     [else (field m 'method)])])
          (when (and (eqv? key -32603) (not (equal? (field m 'error 'message) asked-for-failure)))
            (fail! "server ~a: internal error: ~a" round (field m 'error 'message)))
          (hashtable-update! outcomes key (lambda (n) (+ n 1)) 0))))
    (client-received c)))

(define (count-responses c id)
  (length (filter (lambda (m) (and (pair? m) (assq 'id m) (equal? (field m 'id) id)
                                   (or (assq 'result m) (assq 'error m))))
                  (client-received c))))

(define (fuzz-one-server round)
  (let ([c (start-server)] [sent (make-hashtable equal-hash equal?)])
    (dynamic-wind
      void
      (lambda ()
        (request c "initialize"
          (list (cons 'processId (random-element process-ids)) (cons 'capabilities '())))
        (notify c "initialized" '())
        (let loop ([k 0] [next-id 1000] [recent '()])
          (when (fx< k messages-per-server)
            (case (random 3)
              [(0)
               (let-values ([(method params) (random-request-body)])
                 (let ([id (random-id next-id recent)])
                   (hashtable-update! sent id (lambda (n) (+ n 1)) 0)
                   (send-json! c (list (cons 'jsonrpc "2.0") (cons 'id id) (cons 'method method) (cons 'params params)))
                   (loop (fx+ k 1) (+ next-id 1) (if (fx< (length recent) 8) (cons id recent) (cons id (list-head recent 7))))))]
              [(1) (send-json! c (random-notification recent)) (loop (fx+ k 1) next-id recent)]
              [else (send-bytes! c (frame (junk-body))) (loop (fx+ k 1) next-id recent)])))
        (request c "chez-tools/test/hold" '((held . #f)))
        (let ([last (send-request c "chez-tools/sync" '())])
          (await-response c last)
          (await-quiet c 1)
          (let-values ([(ids counts) (hashtable-entries sent)])
            (vector-for-each
              (lambda (id count)
                (let ([responses (count-responses c id)])
                  (unless (= responses count)
                    (fail! "server ~a: request id ~s was sent ~a times and answered ~a times" round id count responses))))
              ids counts)))
        (tally-outcomes! c round)
        (when (exists vector? (client-received c))
          (fail! "server ~a: standard output carried something other than a frame" round))
        (send-request c "shutdown" 'null)
        (notify c "exit" 'null)
        (let ([status (await-exit c)])
          (unless (eqv? 0 (exit-status-code status))
            (fail! "server ~a: exit status ~s ~s" round (exit-status-code status) (exit-status-signal status)))))
      (lambda () (stop-server! c)))))

(do ([round 0 (fx+ round 1)]) ((fx= round servers))
  (guard (e [#t (fail! "server ~a: ~a" round (call-with-string-output-port (lambda (p) (display-condition e p))))])
    (fuzz-one-server round)))

(let-values ([(keys counts) (hashtable-entries outcomes)])
  (printf "server fuzzing: messages received by kind: ~s\n"
    (sort (lambda (a b) (> (cdr a) (cdr b))) (map cons (vector->list keys) (vector->list counts)))))
(printf "server fuzzing: ~a servers, ~a messages each, ~a failures\n" servers messages-per-server failures)
(exit (if (= failures 0) 0 1))
