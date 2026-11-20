(import (chezscheme) (check) (rename-probes))

;; Values a macro quotes into the program, chosen by a binding's name: each
;; is written exactly, so a rename that changes one is refused, or it is
;; refused as a value whose equality cannot be established.
(define-syntax rename-case
  (syntax-rules ()
    [(_ description dir file old new ks expected script? others run)
     (test description (run-rename-case description dir file old new 'ks 'expected script? 'others run))]))

(define V "runtime-values")

(rename-case "run-time-syntax-resolution" V "e1-runtime-stx.sps" "a" "x" (0 1) refused #f () #f)
(rename-case "syntax-helper-library" "runtime-values/e2" "lib/helpers.sls" "id" "else" (0 1) refused #f () #f)
(rename-case "syntax-helper-library-safe" "runtime-values/e2" "lib/helpers.sls" "id" "ident" (0 1) accepted #f (("main.sps")) #f)
(rename-case "hashtable-of-names" V "e3-hashtable.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "hashtable-of-fixnums" V "e3b-hashtable-fixnum.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "hashtable-by-equal" V "e3c-hashtable-equal.ss" "x" "y" (0 1) refused #f () #f)
(rename-case "opaque-record" V "e4-opaque.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "port" V "e5-port.ss" "x" "y" (0 1) refused #f () #f)
(rename-case "gensym-pretty-name" V "e6-gensym.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "printed-gensym" V "e9-printed-gensym.sps" "x" "y" (0 1) refused #f () #f)
;; The program reads the gensym back from the string, and its property list
;; with it.
(rename-case "printed-gensym-property-list" V "gensym-plist.sps" "x" "y" (0 1 2) refused #f () #f)
(rename-case "hashtable-safe" V "s3-hashtable-safe.sps" "x" "y" (0 1) accepted #f () "s3-hashtable-safe.sps")
(rename-case "hashtable-safe-2" V "s3b.sps" "x" "y" (0 1) accepted #f () "s3b.sps")
(rename-case "eval-at-expansion" V "e7a-eval.ss" "x" "y" (0 1) refused #f () #f)
(rename-case "interpret-at-expansion" V "e7b-interpret.ss" "x" "y" (0 1) refused #f () #f)
(rename-case "eval-bypassing-the-capture" V "e7c-bypass.ss" "x" "y" (0 1) refused #f () #f)
(rename-case "own-location-overlay" "runtime-values/loc" "lib/l.sls" "c" "cnd" (0 1) accepted #f (("main.sps")) #f)
;; cp0 folds the position into the library's inlining data.
(rename-case "own-location-folded" "runtime-values/loc" "lib/l.sls" "aa" "aaaa" (0 1) refused #f () #f)
(rename-case "export-beside-prefixed-import" "runtime-values/e10" "lib/a.sls" "x" "y" (0 1) accepted #f (("main.sps" 0)) "main.sps")
(rename-case "record-mutated-by-a-later-form" V "e8-mutrec.ss" "x" "y" (0 1) refused #f () #f)
;; A run-time eval does not see the script's variable, so both run alike,
;; but the quoted identifier's binding changes.
(rename-case "syntax-resolving-to-a-script-variable" V "stx-top.ss" "y" "x" (0) refused #f () #f)
(rename-case "syntax-datum-at-run-time" V "stx-datum.sps" "a" "b" (0 1 2) refused #f () #f)
(rename-case "interpret-bypassing-the-capture" V "e7d-interpret-bypass.ss" "x" "y" (0 1) refused #f () #f)
(rename-case "compile-bypassing-the-capture" V "e7e-compile-bypass.ss" "x" "y" (0 1) refused #f () #f)
(rename-case "compiled-immediate" V "e7f-compile-immediate.ss" "x" "yy" (0 1) refused #f () #f)

(test-exit)
