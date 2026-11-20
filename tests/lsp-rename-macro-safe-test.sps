(import (chezscheme) (check) (rename-probes))

;; Renames beside the macros of the probes: those that change nothing a
;; macro decides are answered, and those that change a literal's match, a
;; template's binding or an order a macro reads are refused.
(define-syntax rename-case
  (syntax-rules ()
    [(_ description dir file old new ks expected script? others run)
     (test description (run-rename-case description dir file old new 'ks 'expected script? 'others run))]))

(rename-case "literal-unrelated-name" "" "probe1-literal-capture.sps" "x" "y" (0 1) accepted #f () "probe1-literal-capture.sps")
(rename-case "free-identifier-unrelated-name" "" "probe2-free-id-template.sps" "z" "w" (0 1) accepted #f () "probe2-free-id-template.sps")
;; A template's use of a pattern variable is resolved by no observed
;; expansion, so a token spelled as the renamed definition there might name
;; it, and the rename is refused before it is verified.
(rename-case "safe-pattern-variable" "" "safe.sps" "e" "val" (0 4) refused-unresolved #f () #f)
(rename-case "safe-local-to-macro-name" "" "safe.sps" "e" "twice" (0 4) refused-unresolved #f () #f)
(rename-case "safe-local" "" "safe.sps" "n" "count" (0 1 2 3 4) accepted #f () "safe.sps")
(rename-case "safe-formal" "" "safe.sps" "lst" "items" (0 1) accepted #f () "safe.sps")
(rename-case "safe-local-to-literal" "" "safe.sps" "n" "fast" (0 1 2 3 4) refused #f () #f)
(rename-case "safe-local-to-else" "" "safe.sps" "n" "else" (0 1 2 3 4) refused #f () #f)
(rename-case "binding-kinds-p" "fix" "prog.sps" "p" "pp" (0 1 2 3) accepted #f () #f)
(rename-case "binding-kinds-p-to-a" "fix" "prog.sps" "p" "a" (0 1 2 3) accepted #f () #f)
(rename-case "binding-kinds-p-to-template-local" "fix" "prog.sps" "p" "tmp" (0 1 2 3) accepted #f () #f)
;; A token spelled as the old name that the expander did not resolve, here
;; an argument a macro ignores, might be one a macro reads; the rename is
;; refused before it is verified.
(rename-case "binding-kinds-q" "fix" "prog.sps" "q" "qq" (1 2) refused-unresolved #f () #f)
(rename-case "binding-kinds-q-to-b" "fix" "prog.sps" "q" "b" (1 2) refused-unresolved #f () #f)
(rename-case "binding-kinds-stx" "fix" "prog.sps" "stx" "form" (0 1) accepted #f () #f)
(rename-case "binding-kinds-x" "fix" "prog.sps" "x" "y" (0 1) accepted #f () #f)
;; define-values binds each name twice, through a temporary.
(rename-case "binding-kinds-dv1" "fix" "prog.sps" "dv1" "dv-one" (0 1) refused-defined-twice #f () #f)
(rename-case "binding-kinds-pk" "fix" "prog.sps" "pk" "pkey" (0 1) accepted #f () #f)
(rename-case "swap-alias-to-unrelated" "swap" "swap-alias.sps" "a" "c" (2 3) refused #f () #f)
(rename-case "swap-alias-top" "swap" "swap-alias.sps" "top" "t0" (0 1 2) accepted #f () "swap-alias.sps")
(rename-case "swap-builtin-procedure" "swap" "swap-builtin.sps" "f" "g" (0 1) accepted #f () "swap-builtin.sps")
(rename-case "transformer-local-unrelated" "transformer-local" "lib/m.sls" "tag" "label" (0 1) accepted #f (("main.sps")) "main.sps")
(rename-case "script-form-without-error" "script-scope" "two-forms.ss" "n" "count" (0 1) accepted #f () "two-forms.ss")
;; The error stops its form's expansion before v is bound.
(rename-case "script-form-with-error" "script-scope" "two-forms.ss" "v" "w" (0 1) refused-no-binding #f () #f)
;; The order a macro sorts identifiers by is their names.
(rename-case "names-sorted-by-a-macro" "" "sorted.sps" "a" "z" (0 1) refused #f () #f)

(test-exit)
