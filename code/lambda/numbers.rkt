#lang racket

(require (only-in racket/base [eval base-eval]))
(require "lambda.rkt")

;; church : natural? -> sexp?
(define (church n)
  (define (church/body f x n)
    (if (zero? n)
        x
        `(,f ,(church/body f x (- n 1)))))
  `(λ (f)
     (λ (x)
       ,(church/body 'f 'x n))))

;; unchurch : sexp? -> natural?
(define *ns* (make-base-namespace))
(define (unchurch sexp)
  (base-eval `((,sexp add1) 0) *ns*))

;; ------------------------------------------------------------
;; Built-ins

;; Arithmetic
(define succ
  '(λ (n) (λ (f) (λ (x) (f ((n f) x)))))
  )

(define add
  '(λ (n) (λ (m) (λ (f) (λ (x) ((n f) ((m f) x)))))))

(define mult
  '(λ (n) (λ (m) (λ (f) (n (m f))))))

(define pred
  '(λ (n)
     (λ (f)
       (λ (x)
         (((n (λ (r) (λ (i) (i (r f))))) (λ (f) x)) (λ (x) x))
         )))
  )

(define sub
  `(λ (m) (λ (n) ((n ,pred) m))))

;; Booleans
(define TRUE  '(λ (x) (λ (y) x)))
(define FALSE '(λ (x) (λ (y) y)))
(define ifte  '(λ (x) x))
(define iszero? '(λ (n) (λ (x) (λ (y) ((n (λ (z) y)) x)))))
(define NOT `(λ (b) (((,ifte b) ,FALSE) ,TRUE)))

;; Turing's fixed point combinator
(define Θ
  (let ([A '(λ (x) (λ (y) (y ((x x) y))))])
    `(,A ,A)
    ))

;; Curry's fixed-point combinator
(define Y
  '(λ (f)
     ((λ (x) (f (x x))) (λ (x) (f (x x))))
     ))

(define fact-iter
  `(λ (f)
     (λ (n)
       (((,iszero? n) ,(church 1)) ((,mult n) (f (,pred n))))
       )))

(define fact `(,Θ ,fact-iter))

;; ------------------------------------------------------------
;; Running programs

(define (run1 sexp)
  (unparse (and
            (eval/step (parse sexp))
            sexp)))

(define (run sexp)
  (unparse (eval (parse sexp))))


;; 3

(unchurch
 (run `(,fact ,(church 4))))
