(import (chezscheme) (check) (rename-probes))

;; Exports across files, script variables, records and quoted procedures.
(define-syntax rename-case
  (syntax-rules ()
    [(_ description dir file old new ks expected script? others run)
     (test description (run-rename-case description dir file old new 'ks 'expected script? 'others run))]))

;; The exported macro's template names the definition, and a template's
;; identifier is resolved only where the macro is used, so the rename is
;; refused before it is verified.
(rename-case "export-named-by-a-template" "export3" "lib/a.sls" "total" "grand" (0 1 2) refused-unresolved #f () #f)
(rename-case "export-to-a-name-an-importer-defines" "export3" "lib/a.sls" "total" "sum" (0 1 2) refused-unresolved #f () #f)
(rename-case "export-to-a-macro-name" "export3" "lib/a.sls" "total" "twice-total" (0 1 2) refused-unresolved #f () #f)
(rename-case "script-variable" "scripts" "plain.ss" "x" "y" (0 1 2) accepted #f () "plain.ss")
(rename-case "script-variables-merged" "scripts" "merge.ss" "x" "y" (0 1) refused #f () #f)
;; Output at expansion time reaches no program, and is a stated limit.
(rename-case "expansion-time-output" "scripts" "ct-effect.ss" "x" "y" (0 1) accepted #f () #f)
;; A record type's name is in its descriptor, which a program can read.
(rename-case "record-type-name" "records" "point.sps" "point" "pt" (0) refused #f () #f)
(rename-case "record-accessor" "records" "acc.sps" "px" "get-x" (0 1) accepted #f () "acc.sps")
(rename-case "quoted-closure-over-name" "quoted-proc" "name-closure.ss" "x" "y" (0 1) refused #f () #f)
(rename-case "quoted-closure-same" "quoted-proc" "same-closure.ss" "x" "y" (0 1) accepted #f () "same-closure.ss")

(test-exit)
