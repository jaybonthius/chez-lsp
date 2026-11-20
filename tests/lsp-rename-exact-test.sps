(import (chezscheme) (check) (rename-probes))

;; Values written exactly: procedures by their code, sharing, uninterned
;; symbols, flonum bits, hashtable order, environments, property lists,
;; record writers, ftype pointers, a library's data mutated by an importer,
;; location strings, cycles, re-exports and killed labels.
(define-syntax rename-case
  (syntax-rules ()
    [(_ description dir file old new ks expected script? others run)
     (test description (run-rename-case description dir file old new 'ks 'expected script? 'others run))]))

(define V "exact-values")

(rename-case "sourced-procedure-constants" V "v7-sourced-proc.ss" "x" "y" (0 1) refused #f () #f)
(rename-case "sourced-procedure-immediates" V "v7b-sourced-immediate.ss" "x" "y" (0 1) refused #f () #f)
(rename-case "string-sharing" V "v3-string-eq.sps" "x" "y" (1 2) refused #f () #f)
(rename-case "bytevector-sharing" V "v3-bytevector.sps" "x" "y" (1 2) refused #f () #f)
(rename-case "fxvector-sharing" V "v3-fxvector.sps" "x" "y" (1 2) refused #f () #f)
(rename-case "flonum-sharing" V "v3-flonum.sps" "x" "y" (1 2) refused #f () #f)
(rename-case "bignum-sharing" V "v3-bignum.sps" "x" "y" (1 2) refused #f () #f)
(rename-case "sharing-with-a-library" "exact-values/v21" "main.sps" "x" "y" (0 1 2) refused #f () #f)
(rename-case "uninterned-symbol" V "v1-uninterned.sps" "x" "y" (1 2) refused #f () #f)
(rename-case "two-uninterned-symbols" V "v2-two-uninterned.sps" "x" "y" (1 2) refused #f () #f)
(rename-case "nan-payload" V "v4-nan.sps" "x" "y" (1 2) refused #f () #f)
(rename-case "hashtable-order" V "v5-ht-order.ss" "x" "y" (0 1) refused #f () #f)
;; The order of an eq? table of symbols follows addresses, so no rename can
;; be shown to keep it.
(rename-case "address-ordered-hashtable" V "v18-eq-order.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "environment" V "v6-environment.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "property-list" V "v11-putprop.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "record-writer" V "v17-record-writer.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "ftype-pointer" V "v20-ftype.sps" "x" "y" (1 2) refused #f () #f)
(rename-case "library-data-mutated-by-an-importer" "exact-values/v8" "main.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "location-string-out-of-line" V "v12-loc-alias.sps" "x" "y" (1 2) refused #f () #f)
(rename-case "cyclic-syntax" V "v13-cyclic-stx.sps" "x" "y" (0 1) accepted #f () "v13-cyclic-stx.sps")
(rename-case "cycle-through-syntax" V "v19-cycle-through-syntax.sps" "x" "y" (0 1) accepted #f () "v19-cycle-through-syntax.sps")
(rename-case "re-exported-definition" "exact-values/v15" "lib/a.sls" "pz" "a" (0 1) accepted #f
  (("lib/r.sls" 0) ("main.sps" 0)) "main.sps")
(rename-case "export-to-the-library-name" "exact-values/v14" "lib/a.sls" "x" "a" (0 1) accepted #f (("main.sps" 0)) "main.sps")
(rename-case "resolution-through-a-macro" V "v9-resolve-through-macro.sps" "a" "x" (0 1) refused #f () #f)
(rename-case "killed-labels" V "v10-killed-labels.sps" "j" "k" (0) refused #f () #f)
(rename-case "killed-labels-eval" V "v16-killed-eval.sps" "j" "k" (0) accepted #f () "v16-killed-eval.sps")
(rename-case "killed-labels-eval-script" V "v16b-killed-eval.ss" "j" "k" (0) accepted #f () "v16b-killed-eval.ss")

(test-exit)
