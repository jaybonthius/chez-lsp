(import (chezscheme) (check) (rename-probes))

;; Macros that observe a binding by every route: references they build,
;; literals they match, identifiers they compare or look up, compile-time
;; values, and transformer code. A rename that changes what such a macro
;; decides is refused.
(define-syntax rename-case
  (syntax-rules ()
    [(_ description dir file old new ks expected script? others run)
     (test description (run-rename-case description dir file old new 'ks 'expected script? 'others run))]))

(rename-case "macro-built-reference" "macro-built" "p1-get-x.sps" "x" "z" (2) refused #f () #f)
(rename-case "macro-built-capture" "macro-built" "p2-get-y.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "macro-built-script-call" "macro-built" "p6-call-x.ss" "x-proc" "zz" (0) refused #f () #f)
(rename-case "macro-built-assignment" "macro-built" "p21-bump.sps" "x" "z" (2 3) refused #f () #f)
;; An included file is analysed only as part of each file that includes
;; it, so the rename is refused before it is verified.
(rename-case "included-use-of-export" "macro-built/p23" "lib/a.sls" "f" "g" (0 1) refused-included #f () #f)
(rename-case "included-local" "macro-built/p25" "main.sps" "x" "y" (0) refused-included #f () #f)
(rename-case "literal-capture" "" "probe1-literal-capture.sps" "x" "fast" (0 1) refused #f () #f)
(rename-case "literal-capture-script" "" "probe1-literal-capture.sps" "x" "fast" (0 1) refused #t () #f)
(rename-case "free-identifier-on-built" "" "probe2-free-id-template.sps" "z" "x" (0 1) refused #f () #f)
(rename-case "free-identifier-on-built-script" "" "probe2-free-id-template.sps" "z" "x" (0 1) refused #t () #f)
(rename-case "export-used-by-eval-in-script" "include-script/osi" "lib/a.sls" "x" "y" (0 1) refused #f () #f)
(rename-case "name-dispatch" "" "probe5-name-dispatch.sps" "x" "y" (0 1) refused #f () #f)
(rename-case "swap-alias" "swap" "swap-alias.sps" "a" "b" (2 3) refused #f () #f)
(rename-case "swap-alias-script" "swap" "swap-alias.sps" "a" "b" (2 3) refused #t () #f)
(rename-case "swap-builtin" "swap" "swap-builtin.sps" "car" "cdr" (1 2) refused #f () #f)
(rename-case "swap-builtin-script" "swap" "swap-builtin.sps" "car" "cdr" (1 2) refused #t () #f)
(rename-case "swap-kept-dropped" "swap" "swap-kept-dropped.sps" "a" "b" (2 3) refused #f () #f)
(rename-case "transformer-local-literal" "transformer-local" "lib/m.sls" "tag" "fast" (0 1) refused #f () #f)
(rename-case "transformer-local-out-of-phase" "transformer-local" "lib/m.sls" "tag" "cons" (0 1) refused #f () #f)
(rename-case "built-reference-swap" "" "refswap.sps" "car" "cdr" (1) refused #f () #f)
(rename-case "built-reference-swap-alias" "" "refswap-alias.sps" "a" "b" (2) refused #f () #f)
(rename-case "lookup-of-user-token" "" "lookup2.sps" "b" "a" (0 1) refused #f () #f)
(rename-case "lookup-of-built-identifier" "" "lookup.sps" "b" "a" (0 1) refused #f () #f)
(rename-case "compile-time-value" "" "ctv.sps" "inner" "info" (0 1) refused #f () #f)
(rename-case "compile-time-value-script" "" "ctv.sps" "inner" "info" (0 1) refused #t () #f)

(test-exit)
