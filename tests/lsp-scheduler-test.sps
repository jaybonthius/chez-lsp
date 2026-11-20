(import (chezscheme) (check) (lsp scheduler))

(define (submit! key thunk) (void))
(define (log! line) (void))
(define (show-message! message) (void))
(define (deliver! entry doc analysis) (void))
(define (deliver-repaired! entry doc analysis copy-map) (void))
(define (configured! entry doc config error layout) (void))
(define (dispatched! entry doc) (void))
(define (includers entry) '())
(define (overlays entry) (lambda (doc) '()))
(define (deliver-summaries! path outcome) (void))

(test "the scheduler's callbacks are refused when two that take different arguments are swapped"
  (check (make-scheduler-callbacks submit! log! show-message! deliver! deliver-repaired! configured! dispatched! includers overlays deliver-summaries!))
  (check-raises assertion-violation?
    (make-scheduler-callbacks submit! log! show-message! configured! deliver-repaired! deliver! dispatched! includers overlays deliver-summaries!))
  (check-raises assertion-violation?
    (make-scheduler-callbacks submit! log! show-message! deliver-repaired! deliver! configured! dispatched! includers overlays deliver-summaries!))
  (check-raises assertion-violation?
    (make-scheduler-callbacks log! submit! show-message! deliver! deliver-repaired! configured! dispatched! includers overlays deliver-summaries!))
  (check-raises assertion-violation?
    (make-scheduler-callbacks submit! log! show-message! deliver! deliver-repaired! configured! dispatched! includers
      deliver-summaries! overlays)))

(test-exit)
