#lang racket
(require (only-in "simple-unify.rkt" unify empty-state allocate var? s-walk))
(provide == conj disj call/fresh call/empty-s prt reify-1st)

;; Jason Hemann and Dan Friedman  
;; microKanren, final implementation from paper

(define empty-s (cons (empty-state 256) 0))
(define (call/empty-s g) (g empty-s))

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

(define (reify-1st s/c) 
  (let ((v (s-walk* 0 (car s/c)))) ;;; <----------- diiirty dirtiness.
    (r-walk* v (reify-r v '()))))

(define (make-walk* walk)
  (letrec
    ((w*
      (lambda (v s)
        (let ((v (walk v s)))
          (cond
            ((var? v) v)
            ((pair? v) (cons (w* (car v) s)
                             (w* (cdr v) s)))
            (else v))))))
    w*))

(define (r-walk u r)
  (let ((pr (and (var? u) (assq u r))))
    (if pr (r-walk (cdr pr) r) u)))

(define s-walk* (make-walk* s-walk))
(define r-walk* (make-walk* r-walk))

(define (reify-r v s)
  (let ((v (r-walk v s)))
    (cond
      ((var? v)
       (let  ((n (reify-name (length s))))
         (cons `(,v . ,n) s)))
      ((pair? v) (reify-r (cdr v) (reify-r (car v) s)))
      (else s))))

(define (reify-name n)
  (string->symbol
    (string-append "_." (number->string n))))
