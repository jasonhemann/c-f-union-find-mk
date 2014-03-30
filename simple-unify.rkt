#lang racket
(require C311/trace)
(require (only-in "c-f-union-find.rkt" make-initial-u-f union find allocate-new-index))
(require data/hamt)
(provide unify empty-state allocate var? s-walk)

(define allocate
  (lambda (state)
    (make-state (allocate-new-index (state-u-f state))
                (state-ht state))))

(define (s-walk v state)
  (cond
    ((not (var? v)) v)
    (else
     (let ((u-f (state-u-f state)))
       (let ((root (find u-f v))
             (ht (state-ht state)))
         (let ((pl (lookup-payload ht root)))
           (cond
             ((dummy-payload? pl) root)
             (else pl))))))))

(define-struct state (u-f ht))

;; (define make-state (lambda (u-f ht) `(State ,u-f ,ht)))
;; (define state? (lambda (ls) (and (pair? ls) (eqv? (car ls) 'State))))
;; (define state-u-f cadr)
;; (define state-ht caddr)

(define empty-state
  (lambda (size)
    (make-state (make-initial-u-f size) (hasheqv))))

(define var? integer?)

(define unify
  (lambda (u^ v^ s)
    (let ((u (s-walk u^ s))
          (v (s-walk v^ s)))
      (cond
        ((eq? u v) s)
        ((var? u) (ext-s u v s))
        ((var? v) (ext-s v u s))
        ((and (pair? u) (pair? v))
         (let ((s (unify (car u) (car v) s)))
           (and s (unify (cdr u) (cdr v) s))))
        (else (and (eqv? u v) s))))))

(define ext-s
  (lambda (x v s)
    (cond
      ((var? v)
       (make-state (union (state-u-f s) x v)
                   (state-ht s)))
      ((occurs? x v s) #f)
      (else
       (make-state (state-u-f s)
                   (hash-set (state-ht s) x v))))))

(define occurs?
  (lambda (x v s)
    (let ((v (s-walk v s)))
      (cond
        ((var? v) (= x v))
        ((pair? v) (or (occurs? x (car v) s)
                       (occurs? x (cdr v) s)))
        (else #f)))))

;; (define unify
;;   (lambda (u v s)
;;     (cond
;;       ((and (var? u) (var? v)) (var-h u v s))
;;       ((var? u) (unify v u s))
;;       ((var? v)
;;        (ext-s/occurs-check/non-var v u s))
;;       ((and (pair? u) (pair? v))
;;        (let ((s (unify (car u) (car v) s)))
;;          (and s (unify (cdr u) (cdr v) s))))
;;       (else (and (eqv? u v) s)))))

;; (define ext-s/occurs-check/non-var
;;   (lambda (x u s)
;;     (let ((u-f (state-u-f s))
;;           (ht (state-ht s)))
;;       (let ((x (find u-f x))
;;             (pl (lookup-payload ht x)))
;;         (cond
;;           ((dummy-payload? pl)
;;            (cond
;;              ((occurs? x u s) #f)
;;              (else (make-state u-f (hash-set ht x u)))))
;;           (else (unify pl u s)))))))

;; (define var-h
;;   (lambda (x y s)
;;     (cond
;;       ((= x y) s)
;;       (else
;;        (let ((u-f (state-u-f s)))
;;          (let ((x^ (find u-f x))
;;                (y^ (find u-f y)))
;;            (cond
;;              ((= x^ y^) s)
;;              (else
;;               (let ((ht (state-ht s)))
;;                 (let ((u (lookup-payload ht x^))
;;                       (v (lookup-payload ht y^)))
;;                   (cond
;;                     ((dummy-payload? u)
;;                      (cond
;;                        ((dummy-payload? v)
;;                         (make-state (union u-f x^ y^) ht))
;;                        (else
;;                         (ext-s/occurs-check x^ y^ v s))))
;;                     ((dummy-payload? v)
;;                      (ext-s/occurs-check y^ x^ u s))
;;                     (else
;;                       (let ((s (unify u v s)))
;;                         (and s
;;                           (make-state (union (state-u-f s) x^ y^)
;;                                       (state-ht s))))))))))))))))

;; (define occurs?
;;   (lambda (x y-t s)
;;     (let ((u-f (state-u-f s))
;;           (ht (state-ht s)))
;;       (letrec
;;         ((o?
;;           (lambda (y-t)
;;             (cond
;;               ((var? y-t)
;;                (cond
;;                  ((= x y-t))
;;                  (else
;;                   (let ((y (find u-f y-t)))
;;                     (cond
;;                       ((= x y))
;;                       (else
;;                        (let ((pl (lookup-payload ht y)))
;;                          (and (not (dummy-payload? pl)) (o? pl)))))))))
;;               ((pair? y-t)
;;                (or (o? (car y-t)) (o? (cdr y-t))))
;;               (else #f)))))
;;         (o? y-t)))))

;; ;; cuuuurrryyy
;; (define ext-s/occurs-check
;;   (lambda (x y y-t s)
;;     (cond
;;       ((occurs? x y-t s) #f)
;;       (else
;;        (let ((u-f (state-u-f s)))
;;          (let ((u-f^ (union u-f x y)))
;;            (let ((x/y (find u-f^ y)))
;;              (cond
;;                ((= x/y y) (make-state u-f^ (state-ht s)))
;;                (else
;;                 (let ((ht^ (hash-remove (hash-set (state-ht s) x/y y-t) y)))
;;                   (make-state u-f^ ht^)))))))))))

(define lookup-payload
  (lambda (ht u^)
    (hash-ref ht u^ 0)))

(define dummy-payload?
  (lambda (p)
    (number? p)))


