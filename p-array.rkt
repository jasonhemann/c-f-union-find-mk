#lang racket
(require (only-in srfi/1 iota))
(require (only-in rnrs/base-6 assert))
(provide get set create extend arr-length)

(define-struct Diff (i/v t))
;; (define Diff-i/v cadr)
;; (define Diff-t caddr)
;; (define make-Diff (lambda (i/v t) `(Diff ,i/v ,t)))
;; (define Diff? (lambda (x) (and (pair? x) (eq? (car x) 'Diff))))

(define-struct extendable-arr (f v))
;; (define extendable-arr-f cadr)
;; (define extendable-arr-v caddr)
;; (define make-extendable-arr (lambda (f v) `(ext-arr ,f ,v)))
;; (define extendable-arr? (lambda (x) (and (pair? x) (eq? (car x) 'ext-arr))))

(define arr-length
  (lambda (t)
    (let ((t^ (unbox t)))
      (cond
        ((Arr? t^)
         (vector-length (extendable-arr-v t^)))
        ((Diff? t^) (arr-length (Diff-t t^)))))))

(define extend
  (lambda (t)
    (let ((t^ (unbox t)))
      (cond
        ((Arr? t^)
         (let ((f (extendable-arr-f t^))
               (v (extendable-arr-v t^)))
           (let ((size (vector-length v)))
             (let ((new-v (vector-append v (build-vector size (f size)))))
               (set-box! t (make-extendable-arr f new-v))
               t))))
        ((Diff? t^)
         (extend (Diff-t t^))
         t)))))

(define Arr?
  (lambda (x) (extendable-arr? x)))

(define create
  (lambda (size f)
    (box (make-extendable-arr f (build-vector size (f 0))))))

(define reroot
  (lambda (t)
    (let ((t^ (unbox t)))
      (cond
        ((Arr? t^) (void))
        ((Diff? t^)
         (let ((i/v (Diff-i/v t^))
               (t0 (Diff-t t^)))
           (reroot t0)
           (let ((t0^ (unbox t0)))
             (cond
               ((Arr? t0^)
                (let ((i (car i/v))
                      (v (cdr i/v)))
                  (let ((t0^-v (extendable-arr-v t0^)))
                    (let ((v^ (vector-ref t0^-v i)))
                      (vector-set! t0^-v i v)
                      (set-box! t t0^)
                      (set-box! t0 (make-Diff `(,i . ,v^) t))))))
               ((Diff? t0^) (assert #f))))))))))

(define get
  (lambda (t i)
    (let ((t^ (unbox t)))
      (cond
        ((Arr? t^) (vector-ref (extendable-arr-v t^) i))
        ((Diff? t^)
         (begin
           (reroot t)
           (let ((t^ (unbox t)))
             (cond
               ((Arr? t^) (vector-ref (extendable-arr-v t^) i))
               ((Diff? t^) (assert #f))))))))))

(define set
  (lambda (t i v)
    (cond
      ((= i v) t)
      (else
       (reroot t)
       (let ((t^ (unbox t)))
         (cond
           ((Arr? t^)
            (let ((t-v (extendable-arr-v t^)))
              (let ((old (vector-ref t-v i)))
                (vector-set! t-v i v)
                (let ((res (box t^)))
                  (set-box! t (make-Diff `(,i . ,old) res))
                  res))))
           ((Diff? t^) (assert #f))))))))
