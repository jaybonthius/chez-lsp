;; The worker defines no library: a library compiled into this program stays
;; registered in the process, and would block or replace an analysed
;; project's library of the same name.
(import (chezscheme))

(include "include/json.ss")
(include "include/framing.ss")
(include "analysis/include/posix.ss")
(include "analysis/include/threads.ss")
(include "analysis/include/text-identity.ss")
(include "analysis/include/language-line.ss")
(include "analysis/include/language-library-name.ss")
(include "include/expander-cache.ss")
(include "worker/bridge.ss")
(include "worker/dependencies.ss")
(include "worker/languages.ss")
(include "worker/recorder.ss")
(include "worker/written-definitions.ss")
(include "worker/expansion.ss")
(include "worker/canonical.ss")
(include "worker/environment.ss")
(include "worker/run.ss")
(include "worker/main.ss")

(run-worker (command-line-arguments))
