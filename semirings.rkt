#lang racket

;; Semirings for the ~> pipeline library.
;; Assumes the pipeline code lives next to this file as "pipeline.rkt".
(require "pipeline.rkt")
(provide (struct-out semiring) make-weighted)
 
(struct semiring (plus times zero one))

;; Returns a constructor and accessor for a monad over one semiring.
;; alts is a hash from value to weight.
(define (make-weighted sr)
  (match-define (semiring plus times zero one) sr)
  (struct weighted (alts) #:transparent
    #:property prop:monad
    (monad-ops
     (λ (m f)
       (weighted
        (for*/fold ([acc (hash)])
                   ([(v w) (in-hash (weighted-alts m))]
                    [(v2 w2) (in-hash (weighted-alts (f v)))])
          (hash-update acc v2 (λ (old) (plus old (times w w2))) zero))))
     (λ (v) (weighted (hash v one)))))
  (values weighted weighted-alts))

(module+ main
  (define-values (dist dist-alts) (make-weighted (semiring min + +inf.0 0)))

  (define roads (hash 'a '((b . 1) (c . 4)) 'b '((c . 2) (d . 7)) 'c '((d . 1))))

  (define (drive from)
          (dist (for/hash ([e (hash-ref roads from '())]) (values (car e) (cdr e)))))

  (~> (dist (hash 'a 0))
      drive
      drive
      !! dist-alts))   ; c -> 3, d -> 5
  