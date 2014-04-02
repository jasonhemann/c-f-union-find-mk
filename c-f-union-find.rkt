#lang racket
(require C311/trace)
(require (only-in rnrs/base-6 assert))
(require (only-in "p-array.rkt" get set create extend))
(provide make-initial-u-f union find allocate-new-index)

;; (define-struct u-f (rank parent nvi length))
(define make-u-f (lambda (r p nvi l) `((,p ,nvi . ,l) . ,r)))
(define union-make-u-f (lambda (r p str) (cons (cons p (cdar str)) r)))
(define u-f-rank cdr)
(define u-f-parent caar)
(define u-f-nvi cadar)
(define u-f-length cddar)

(define make-initial-u-f
  (lambda (size)
    (make-u-f (hasheqv)
              (create size (curry +))
              0
              (box size))))

(define find-aux
  (lambda (t i)
    (let ((rep* (get t i)))
      (cond
        ((= rep* i) rep*)
        (else
         (let ((rep* (find-aux t rep*)))
           (set t i rep*)
           rep*))))))

(define find
  (lambda (u-f x)
    (let ((t (u-f-parent u-f)))
      (assert (<= x (u-f-nvi u-f)))
      (let ((rep* (find-aux t x)))
        (set t x rep*)
        rep*))))

(define union
  (lambda (u-f x y)
    (let ((rep-x (find u-f x))
          (rep-y (find u-f y)))
      (cond
        ((= rep-x rep-y) u-f)
        (else 
         (let ((rank (u-f-rank u-f))
               (parent (u-f-parent u-f)))
           (let ((rank-x (hash-ref rank rep-x 0))
                 (rank-y (hash-ref rank rep-y 0)))
             (let ((new-rank (add1 (+ rank-x rank-y))))
               (cond
                 ((< rank-y rank-x)
                  (let ((rank (hash-set rank rep-x new-rank))
                        (parent (set parent rep-y rep-x)))
                    (union-make-u-f rank parent u-f)))
                 (else
                  (let ((rank (hash-set rank rep-y new-rank))
                        (parent (set parent rep-x rep-y)))
                    (union-make-u-f rank parent u-f))))))))))))

(define allocate-new-index
  (lambda (u-f)
    (let ((nvi (u-f-nvi u-f))
          (lengthb (u-f-length u-f)))
      (let ((length (unbox lengthb)))
        (cond
          ((= nvi length)
           (set-box! lengthb (* 2 length))
           (make-u-f (u-f-rank u-f) (extend (u-f-parent u-f)) (add1 nvi) lengthb))
          (else (make-u-f (u-f-rank u-f) (u-f-parent u-f) (add1 nvi) lengthb)))))))
