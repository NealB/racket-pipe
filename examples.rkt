#lang racket
;; Run with: racket examples.rkt
;; Expected results are in the comments beside each expression.
(require "pipeline.rkt" "monads.rkt")

(define (double n) (* n 2))

;; ================================================================
;; Part 1: the pipeline itself
;; ================================================================

;; A pipeline is a function. The first stage receives the arguments,
;; each later stage receives the previous result.
(define inc-then-double (~> add1 double))
(inc-then-double 5)                     ; 12
((~> + double) 1 2)                     ; 6   (first stage gets both args)

;; It remembers its stages and prints them.
inc-then-double                         ; #<~> add1 double>

;; Pipelines splice into other pipelines, so composing is free.
(~> inc-then-double sqr)                ; #<~> add1 double sqr>

;; A non-procedure stage is a constant, so a pipeline can start from data.
;; A trailing ! runs it immediately.
(~> 5 add1 double !)                    ; 12
(~> 5 inc-then-double sqr !)            ; 144

;; !> name   runs it and defines name as the result.
(~> "hello" string-upcase !> shout)
shout                                   ; "HELLO"

;; !! f   runs it and hands the result to f.
(~> '(3 1 2) (λ (xs) (sort xs <)) !! displayln)   ; prints (1 2 3)

;; Any procedure is treated as a stage. To pass a procedure as data,
;; wrap it in val.
(~> (val add1) (λ (f) (f 1)) !)         ; 2

;; A ! in the middle runs everything before it right now and freezes
;; the result as a constant.
(define n 0)
(define (next!) (set! n (add1 n)) n)
(define live   (~> next! double))       ; calls next! on every run
(define frozen (~> next! ! double))     ; called next! once, on this line
(list (live) (live) (frozen) (frozen))  ; '(4 6 2 2)

;; ================================================================
;; Part 2: monads
;; ================================================================
;; When the value flowing through is a monad, each stage receives the
;; value inside it. A stage may return a plain value (it is re-wrapped)
;; or a monad of the same kind (it is used as is).
;; To get the result out, finish with !! and an exit function.

;; ---------------------------------------------------------------- Maybe
(define config (hash 'db (hash 'host "localhost" 'port 5432)))

(~> (just config) (lookup 'db) (lookup 'port) add1 !)     ; (just 5433)
(~> (just config) (lookup 'cache) (lookup 'port) add1 !)  ; (nothing)
(~> (just config) (lookup 'cache) (lookup 'port) !! (from-maybe 6379))  ; 6379

;; Using just as the first stage makes a reusable function.
(define db-port (~> just (lookup 'db) (lookup 'port) (guard positive?)))
(db-port config)                        ; (just 5432)
(db-port (hash))                        ; (nothing)

;; ---------------------------------------------------------------- Result
(define (hundred-over n) (/ 100 n))

(define parse-ratio
  (~> ok
      string->number
      (ensure number? "not a number")
      (try hundred-over)))

(parse-ratio "4")                       ; (ok 25)
(parse-ratio "abc")                     ; (err "not a number")
(parse-ratio "0")                       ; (err "/: division by zero")

(~> "0" parse-ratio
    !! (either (λ (reason) (format "failed: ~a" reason))
               (λ (v) (format "got ~a" v))))   ; "failed: /: division by zero"

;; ---------------------------------------------------------------- Many
(define edges (hash 'a '(b c) 'b '(d) 'c '(d e)))
(define (neighbors node) (hash-ref edges node '()))

;; Everything two hops from a.
(~> (many '(a)) (each neighbors) (each neighbors) !! many-xs)   ; '(d d e)

(~> (many '(1 2 3))
    (each (λ (n) (list n (* n 10))))
    (where odd?)
    sqr
    !! many-xs)                         ; '(1 9)

;; ---------------------------------------------------------------- Logged
(~> (logged 5 '()) (traced add1) (traced sqr) (note "answer is ~a") !)
;; (logged 36 '("add1: 5 -> 6" "sqr: 6 -> 36" "answer is 36"))

;; ---------------------------------------------------------------- State
;; Keep a running total of the values seen so far.
(define tally (with-state (λ (v total) (values v (+ total v)))))

(~> (state-of 5) tally double tally add1 !! (run-state 0))   ; '(11 . 15)
