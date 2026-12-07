#lang racket
;; Monads for the ~> pipeline library.
;; Assumes the pipeline code lives next to this file as "pipeline.rkt".
(require "pipeline.rkt")
(provide
 ;; Maybe: stop quietly when a value is missing
 (struct-out just) (struct-out nothing) maybe lookup guard from-maybe
 ;; Result: stop with a reason when something fails
 (struct-out ok) (struct-out err) try ensure either
 ;; Many: every stage runs once per alternative
 (struct-out many) each where
 ;; Logged: carry a log alongside the value
 (struct-out logged) note traced
 ;; State: thread a hidden state through the stages
 (struct-out state) state-of with-state run-state)

;; Give a stage a readable name so pipelines print nicely.
(define (named proc fmt . args)
  (procedure-rename proc (string->symbol (apply format fmt args))))

(define (name-of f) (or (object-name f) 'λ))

;; ---------------------------------------------------------------- Maybe
;; (just v) carries on; (nothing) skips every remaining stage.

(define maybe-ops
  (monad-ops (λ (m f) (if (just? m) (f (just-v m)) m))
             (λ (v) (just v))))

(struct just (v) #:transparent #:property prop:monad maybe-ops)
(struct nothing () #:transparent #:property prop:monad maybe-ops)

;; #f becomes (nothing), anything else becomes (just x).
(define (maybe x) (if x (just x) (nothing)))

;; Stage: look a key up in a hash, (nothing) if it is absent.
(define (lookup key)
  (named (λ (h) (if (and (hash? h) (hash-has-key? h key))
                    (just (hash-ref h key))
                    (nothing)))
         "lookup:~a" key))

;; Stage: keep the value only if it satisfies pred.
(define (guard pred)
  (named (λ (v) (if (pred v) v (nothing))) "guard:~a" (name-of pred)))

;; Exit, for use after !! : unwrap, or fall back to default.
(define ((from-maybe default) m)
  (if (just? m) (just-v m) default))

;; ---------------------------------------------------------------- Result
;; (ok v) carries on; (err reason) skips every remaining stage.

(define result-ops
  (monad-ops (λ (m f) (if (ok? m) (f (ok-v m)) m))
             (λ (v) (ok v))))

(struct ok (v) #:transparent #:property prop:monad result-ops)
(struct err (reason) #:transparent #:property prop:monad result-ops)

;; Wrap a function so a raised exception becomes (err message).
(define (try f)
  (named (λ args
           (with-handlers ([exn:fail? (λ (e) (err (exn-message e)))])
             (apply f args)))
         "try:~a" (name-of f)))

;; Stage: fail with reason unless the value satisfies pred.
(define (ensure pred reason)
  (named (λ (v) (if (pred v) v (err reason))) "ensure:~a" (name-of pred)))

;; Exit, for use after !! : handle both outcomes.
(define ((either on-err on-ok) r)
  (match r
    [(ok v) (on-ok v)]
    [(err reason) (on-err reason)]))

;; ---------------------------------------------------------------- Many
;; (many xs): each remaining stage runs once per element, results are
;; concatenated. An empty list ends that branch.

(define many-ops
  (monad-ops (λ (m f) (many (append-map (λ (v) (many-xs (f v))) (many-xs m))))
             (λ (v) (many (list v)))))

(struct many (xs) #:transparent #:property prop:monad many-ops)

;; Stage: f returns a list of alternatives for one input.
(define (each f)
  (named (λ (v) (many (f v))) "each:~a" (name-of f)))

;; Stage: drop the branches that fail pred.
(define (where pred)
  (named (λ (v) (if (pred v) v (many '()))) "where:~a" (name-of pred)))

;; ---------------------------------------------------------------- Logged
;; (logged v log): a value plus a list of log lines, oldest first.

(define logged-ops
  (monad-ops (λ (m f)
               (match-let ([(logged v2 more) (f (logged-v m))])
                 (logged v2 (append (logged-log m) more))))
             (λ (v) (logged v '()))))

(struct logged (v log) #:transparent #:property prop:monad logged-ops)

;; Stage: add a log line about the current value, leave the value alone.
;; fmt gets the value as its one argument, e.g. (note "got ~a").
(define (note fmt)
  (named (λ (v) (logged v (list (format fmt v)))) "note"))

;; Wrap a one-argument function so each call is logged as "name: in -> out".
(define (traced f)
  (named (λ (v)
           (let ([r (f v)])
             (logged r (list (format "~a: ~v -> ~v" (name-of f) v r)))))
         "traced:~a" (name-of f)))

;; ---------------------------------------------------------------- State
;; (state run), where run : s -> (cons value new-s).
;; Nothing happens until you supply a starting state with run-state.

(define state-ops
  (monad-ops (λ (m f)
               (state (λ (s)
                        (match-let ([(cons v s2) ((state-run m) s)])
                          ((state-run (f v)) s2)))))
             (λ (v) (state (λ (s) (cons v s))))))

(struct state (run) #:property prop:monad state-ops)

;; Start a stateful pipeline from a plain value.
(define (state-of v) (state (λ (s) (cons v s))))

;; Stage: f takes the value and the state, returns (values new-value new-state).
(define (with-state f)
  (named (λ (v)
           (state (λ (s) (let-values ([(v2 s2) (f v s)]) (cons v2 s2)))))
         "with-state:~a" (name-of f)))

;; Exit, for use after !! : run from s0, returns (cons value final-state).
(define ((run-state s0) m)
  ((state-run m) s0))
