#lang racket
(require C311/trace)
(require (only-in rnrs/base-6 assert))
(require (only-in "p-array.rkt" get set create extend arr-length))
(provide make-initial-u-f union find allocate-new-index)

(define-struct u-f (rank parent nvi length))
;; (define make-u-f (lambda (r p u l) `(,r ,p ,u . ,l)))
;; (define union-make-u-f (lambda (r p str) (cons r (cons p (cddr str)))))
;; (define u-f-rank car)
;; (define u-f-parent cadr)
;; (define u-f-nvi caddr)
;; (define u-f-length cdddr)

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
                    (make-u-f rank parent (u-f-nvi u-f) (u-f-length u-f))))
                 (else
                  (let ((rank (hash-set rank rep-y new-rank))
                        (parent (set parent rep-x rep-y)))
                    (make-u-f rank parent (u-f-nvi u-f) (u-f-length u-f)))))))))))))

(define allocate-new-index
  (lambda (u-f)
    (let ((rank (u-f-rank u-f))
          (parent (u-f-parent u-f))
          (nvi (u-f-nvi u-f))
          (lengthb (u-f-length u-f)))
      (let ((length (unbox lengthb)))
        (cond
          ((= nvi length)
           (set-box! lengthb (* 2 length))
           (make-u-f rank (extend parent) (add1 nvi) lengthb))
          (else (make-u-f rank parent (add1 nvi) lengthb)))))))
