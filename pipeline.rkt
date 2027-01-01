#lang racket
(provide ~> ~>fn val prop:monad monad-ops)

;; A monadic value is any struct carrying this property.
(struct monad-ops (bind return))
(define-values (prop:monad monad? monad-ref)
  (make-struct-type-property 'monad))

;; (val x): "x is data, not a stage". Only needed when x is a procedure.
(struct val (v) #:transparent)

(define (stage x)
  (cond [(val? x) (λ _ (val-v x))]
        [(procedure? x) x]
        [else (λ _ x)]))

;; Feed the current value x into stage f.
(define (step x f)
  (if (monad? x)
      (match-let ([(monad-ops bind return) (monad-ref x)])
        (bind x (λ (v) (let ([r (f v)]) (if (monad? r) r (return r))))))
      (f x)))

(define (show x)
  (cond [(pipeline? x) (format "~a" x)]
        [(procedure? x) (format "~a" (or (object-name x) 'λ))]
        [else (format "~v" x)]))

;; A pipeline is a callable struct that remembers its stages and prints them.
(struct pipeline (stages)
  #:property prop:procedure
  (λ (self . args)
    (match (pipeline-stages self)
      ['() (apply values args)]
      [(cons f fs) (for/fold ([x (apply (stage f) args)]) ([g fs])
                     (step x (stage g)))]))
  #:methods gen:custom-write
  [(define (write-proc p port mode)
     (fprintf port "#<~~> ~a>" (string-join (map show (pipeline-stages p)) " ")))])

;; Nested pipelines are spliced in, so composing is just concatenating.
(define (~>fn . xs)
  (pipeline (append-map (λ (x) (if (pipeline? x) (pipeline-stages x) (list x))) xs)))

;; The stages after "#:as name", as one stage that prints as its source text.
(define (scope name body proc)
  (procedure-rename
   proc
   (string->symbol
    (parameterize ([print-reader-abbreviations #t])
      (string-join (map ~s (list* '#:as name body)) " ")))))

(define-syntax ~>
  (syntax-rules (! !> !!)
    [(_ arg !> name)              (define name (~> arg !))]
    [(_ arg !! f)                 (f (~> arg !))]
    [(_ arg !)                    ((~> arg))]
    [(_ arg1 ! arg2 ...)          (~> (val (~> arg1 !)) arg2 ...)]
    ;; "#:as x" names the current value; the rest of the pipeline is its scope.
    [(_ arg #:as x r ... !> name) (~> (~> arg #:as x r ...) !> name)]
    [(_ arg #:as x r ... !! f)    (~> (~> arg #:as x r ...) !! f)]
    [(_ arg #:as x r ... !)       (~> (~> arg #:as x r ...) !)]
    [(_ arg #:as x r ...)         (~>fn arg (scope 'x '(r ...) (λ (x) ((~> r ...) x))))]
    [(_ a1 a2 a3 ...)             (~> (~>fn a1 a2) a3 ...)]
    [(_ arg ...)                  (~>fn arg ...)]))
