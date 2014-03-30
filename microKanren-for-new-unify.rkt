#lang racket
(require (only-in "simple-unify.rkt" unify empty-state allocate))
(provide == conj disj call/fresh empty-s prt)

;; Jason Hemann and Dan Friedman  
;; microKanren, final implementation from paper

(define empty-s (cons (empty-state 256) 0))

(define prt
  (lambda (s/c)
    (pretty-print s/c)
    (newline)
    (unit s/c)))

(define (== u v)
  (lambda (s/c)
    (let ((s (unify u v (car s/c))))
      (if s (unit `(,s . ,(cdr s/c))) mzero))))

(define (unit s/c) (cons s/c mzero))
(define mzero '())

(define (call/fresh f)
  (lambda (s/c)
    (let ((c (cdr s/c)))
      ((f c) `(,(allocate (car s/c)) . ,(+ c 1))))))

(define (disj g1 g2) (lambda (s/c) (mplus (g1 s/c) (g2 s/c))))
(define (conj g1 g2) (lambda (s/c) (bind (g1 s/c) g2)))

(define (mplus $1 $2)
  (cond
    ((null? $1) $2)
    ((procedure? $1) (lambda () (mplus $2 ($1))))
    (else (cons (car $1) (mplus (cdr $1) $2)))))

(define (bind $ g)
  (cond
    ((null? $) mzero)
    ((procedure? $) (lambda () (bind ($) g)))
    (else (mplus (g (car $)) (bind (cdr $) g)))))

;; ((call/fresh 
;;      (lambda (x) 
;;        (call/fresh 
;;          (lambda (y) 
;;            (conj
;;              (== x y)
;;              (call/fresh 
;;                (lambda (z)
;;                  (conj
;;                    (== z y)
;;                    (== z x)))))))))
;;   empty-s)

;; (define appendo
;;   (lambda (l s out)
;;     (disj
;;      (conj (== '() l) (== s out))
;;      (call/fresh
;;       (lambda (a)
;;         (call/fresh
;;          (lambda (d)
;;            (conj
;;             (== `(,a . ,d) l)
;;             (call/fresh
;;              (lambda (res)
;;                (conj
;;                 (== `(,a . ,res) out)
;;                 (lambda (s/c)
;;                   (lambda ()
;;                     ((appendo d s res) s/c))))))))))))))

;; (define call-appendo
;;   (call/fresh
;;    (lambda (q)
;;      (call/fresh
;;       (lambda (l)
;;         (call/fresh
;;          (lambda (s)
;;            (call/fresh
;;             (lambda (out)
;;               (conj
;;                (appendo l s out)
;;                (== `(,l ,s ,out) q)))))))))))