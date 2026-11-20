(library (lsp formatting)
  (export document-format-style document-formatting range-formatting on-type-formatting)
  (import (chezscheme) (chez-fmt) (analysis config) (analysis text) (analysis diagnostic)
          (lsp protocol) (lsp state))

  ;; A request can arrive before the document's configuration has been
  ;; read, and formatting with another project's style would undo it.
  (define (document-format-style doc root)
    (config-format-style
      (or (document-config doc)
          (let ([path (document-path doc)])
            (and path (guard (e [(config-error? e) (default-project-config root e)]) (find-project-config path root))))
          (default-project-config root))))

  (define (edits->json t encoding edits)
    (list->vector
      (map (lambda (e)
             (list (cons 'range (span->json-range t encoding (text-edit-start e) (text-edit-end e)))
                   (cons 'newText (text-edit-replacement e))))
           edits)))

  (define (refused t e)
    (let* ([d (format-refused-diagnostic e)]
           [line (text-offset-line t (fxmin (diagnostic-start d) (text-length t)))])
      (raise (condition (make-request-failed)
               (make-message-condition
                 (if (eq? (diagnostic-rule d) 'internal-error)
                     (diagnostic-message d)
                     (format "cannot format: ~a at line ~a" (diagnostic-message d) (fx+ line 1))))))))

  (define (document-formatting doc style encoding)
    (let ([t (document-text doc)])
      (guard (e [(format-refused? e) (refused t e)])
        (edits->json t encoding (format-text (document-cst doc) style)))))

  ;; A range that ends at the start of a line, as a selection of whole
  ;; lines does, does not take in that line.
  (define (range-formatting doc style encoding range)
    (let ([t (document-text doc)])
      (let-values ([(start end) (json-range->span t encoding range)])
        (let* ([first (text-offset-line t start)]
               [end-line (text-offset-line t end)]
               [last (if (and (fx> end-line first) (fx= end (text-line-start t end-line))) (fx- end-line 1) end-line)])
          (guard (e [(format-refused? e) (refused t e)])
            (edits->json t encoding (format-lines (document-cst doc) style first last)))))))

  ;; A refusal while typing would only be noise, so every failure is an
  ;; answer with no edit.
  (define (on-type-formatting doc style encoding position)
    (let* ([t (document-text doc)]
           [line (text-offset-line t (json->offset t encoding position))])
      (guard (e [#t (vector)])
        (edits->json t encoding (format-line-indentation (document-cst doc) style line))))))
