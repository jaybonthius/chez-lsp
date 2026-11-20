#!chezscheme
(import (chezscheme))

;; Runs Chez's mat files in the current directory, a copy of mats/ of their
;; own because mat files share temporary files, as mats/build.zuo runs them;
;; with the patched expander and an observer that touches every event's
;; identifier, or with the installed expander.
(define arguments
  (let ([arguments (command-line-arguments)])
    (unless (and (fx>= (length arguments) 3) (member (car arguments) '("stock" "observed")))
      (errorf 'expander-mats "usage: expander-mats stock|observed ENTRY SCHEME MAT ..."))
    arguments))

(unless (string=? (car arguments) "stock")
  (load (string-append (cadr arguments) "/syntax-observer.so"))
  (load (string-append (cadr arguments) "/env.so")))

(define events 0)

(unless (string=? (car arguments) "stock")
  ((#%$top-level-value '$expand-observer)
   (lambda (kind id label type step phase)
     (set! events (+ events 1))
     (when (identifier? id) (syntax->annotation id) (syntax->datum id)))))

(load "mat.ss")
(set-top-level-value! '*scheme* (caddr arguments))
(set-top-level-value! '*mats-dir* (current-directory))
(for-each (lambda (f) (((top-level-value 'mat-file) "out") f)) (cdddr arguments))
(fprintf (console-error-port) "events ~a\n" events)
