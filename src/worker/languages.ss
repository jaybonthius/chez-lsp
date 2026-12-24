;; A file in a language is read by the project's own chez-lang, found on
;; its library directories, because a copy linked into this program would
;; be another instance of the libraries its languages are made with. What
;; chez-lang would compile from the file is a form it builds itself and does
;; not hand out, so the same form is built here.

;; One set of names for the worker's life, because the import sets that
;; hold them are cached.
(define wrapper-module (gensym "module"))
(define wrapper-export (gensym "export"))
(define wrapper-body (gensym "body"))

(define (language-problem message . irritants)
  (raise (condition (make-error) (make-message-condition message) (make-irritants-condition irritants)
           (make-format-condition))))

(define (library-available? name)
  (or (member name (library-list))
      (let-values ([(src obj obj-exists?)
                    ((library-search-handler) 'import name (library-directories) (library-extensions))])
        (or src obj-exists?))))

(define (chez-lang-procedures)
  (define (procedure-or name otherwise)
    (guard (c [#t otherwise])
      (eval `(let () (import (only (lang language) ,name)) ,name) (scheme-environment))))
  (unless (library-available? '(lang language))
    (language-problem "this file names a language, which needs chez-lang: no library directory has its library ~s; add chez-lang's source directory to library-directories in .cz"
      '(lang language)))
  (append
    (eval '(let ()
             (import (only (lang language) read-language read-language-forms language-imports language-body-macro
                       language-library-name language-error? language-error-name))
             (list read-language read-language-forms language-imports language-body-macro
               language-library-name language-error? language-error-name))
      (scheme-environment))
    ;; A project's chez-lang may be one whose languages have no scripts.
    (list (procedure-or 'language-script-imports (lambda (language) #f))
          (procedure-or 'language-forms-library-name (lambda (language) #f)))))

(define-record-type language-reading
  (nongenerative) (sealed #t)
  (fields imports body-macro script-imports forms-library-name forms line-source))

;; What reading expands is the language's own code, no part of the file's.
(define (read-language-file text sfd)
  (parameterize ([expansion-unit (cons #f #f)])
    (apply
      (lambda (read-language read-language-forms language-imports language-body-macro
               language-library-name language-error? language-error-name
               language-script-imports language-forms-library-name)
        (define (missing-library c)
          (and (language-error? c)
               (let ([library (language-library-name (language-error-name c))])
                 (and (not (library-available? library)) library))))
        (let* ([port (open-string-input-port text)]
               [language
                (guard (c [(missing-library c)
                           => (lambda (library)
                                (language-problem "no library directory has the language ~a, which is the library ~s; add the directory that holds it to library-directories in .cz"
                                  (language-error-name c) library))])
                  (read-language port sfd))]
               [forms (read-language-forms language port sfd)])
          (make-language-reading (language-imports language) (language-body-macro language)
            (language-script-imports language) (language-forms-library-name language) forms
            ((current-make-source-object) sfd 0 (language-line-end text)))))
      (chez-lang-procedures))))

(define (at-language-line reading form stripped)
  (make-annotation form (language-reading-line-source reading) stripped))

(define (library-around name reading body)
  `(library ,name
     (export)
     (import (rename (only (chezscheme) module export) (module ,wrapper-module) (export ,wrapper-export))
             ,@(language-reading-imports reading))
     (,wrapper-module ,wrapper-body () ,body)
     (,wrapper-export (import ,wrapper-body))))

;; The annotation says which file the library is from, for what the
;; language makes without a place of its own.
(define (language-library-form reading name)
  (let ([forms (language-reading-forms reading)])
    (cond
      [(language-reading-body-macro reading)
       (let ([body (body-form reading name)])
         (at-language-line reading (library-around name reading body) (library-around name reading (annotation-stripped body))))]
      [(and (pair? forms) (null? (cdr forms)) (library-form-library-name (car forms))) (car forms)]
      [else (language-problem "a file in this language must hold one library form and nothing else")])))

(define (wrapper-program-import reading)
  `(import (rename (only (chezscheme) module) (module ,wrapper-module)) ,@(language-reading-imports reading)))

;; Chez takes a list whose first element has no annotation for one that holds
;; none, and would print those of the forms in a message about the whole.
(define (body-form reading name)
  (let ([macro (language-reading-body-macro reading)] [forms (language-reading-forms reading)])
    (at-language-line reading `(,macro ,name ,@forms) `(,macro ,name ,@(map strip forms)))))

(define (wrapped-body reading name)
  `(,wrapper-module ,wrapper-body () ,(body-form reading name)))

(define (language-program-form reading)
  `(top-level-program
     ,@(if (language-reading-body-macro reading)
           (list (wrapper-program-import reading) (wrapped-body reading #f))
           (language-reading-forms reading))))

;; At top level a name nothing binds is a variable that may be defined
;; later, and ends nothing.
(define (language-script-forms reading name)
  (let ([forms (language-reading-forms reading)])
    (cond
      [(language-reading-script-imports reading)
       => (lambda (imports) (cons `(import ,@imports) forms))]
      [(language-reading-body-macro reading) (list (wrapper-program-import reading) (wrapped-body reading name))]
      [(and (pair? forms) (library-form-library-name (car forms)))
       (list-tail (if (annotation? (car forms)) (annotation-expression (car forms)) (car forms)) 3)]
      [else forms])))
