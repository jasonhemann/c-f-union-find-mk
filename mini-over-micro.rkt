#lang racket
(require (only-in "microKanren-for-new-unify.rkt" == conj disj call/fresh prt empty-s))
;; (require (only-in "c-f-union-find.rkt" find))
(require (only-in "simple-unify.rkt" var? s-walk))
(provide fresh conde run run* == prt empty-s)

;; Things we're planning on doing still:

;; We'd like to get rid of the hashtable and kludge in a payload.
;; We'd like to allow users to have numbers again, so box everything?
;; Re-implement unify with a snazzier algorithm
;; Re-architect the datastructure so that we have (cons {uf struct} used-counter)

;; The right order is to:
;; 1) Get rid of the HT and kludge.

;; For a non-payload root, it just looks like [x]. When it gets a
;; payload, we build a new pair on top of it [x]-->[x|dog]. This is one,
;; single, extra link in a find chain, and the compression will next time
;; point everyone to this.

;; 2) Re-architect the data structure.
;; Right now it's ({State {u/f arr1 arr2 used} ht} c). Bleuch!

;; We should be able to drop the ht, then make the uf structure a cons of
;; {arr1 arr2} and used. This way we can update the used counter without
;; having to reconstruct a state-thing.

(define-syntax Zzz
  (syntax-rules ()
    ((_ g) (lambda (s) (lambda () (g s))))))
;; (define-syntax Zzz
;;   (syntax-rules ()
;;     ((_ g) (lambda (a/c) (lambda () (g a/c))))))

(define-syntax conj+
  (syntax-rules ()
    ((_ g) g)
    ((_ g0 g ...) (conj g0 (conj+ g ...)))))
;; (define-syntax conj+
;;   (syntax-rules ()
;;     ((_ g) (Zzz g))
;;     ((_ g0 g ...) (conj (Zzz g0) (conj+ g ...)))))

(define-syntax disj+
  (syntax-rules ()
    ((_ g) g)
    ((_ g0 g ...) (disj g0 (disj+ g ...)))))
;; (define-syntax disj+
;;   (syntax-rules ()
;;     ((_ g) (Zzz g))
;;     ((_ g0 g ...) (disj (Zzz g0) (disj+ g ...)))))

(define-syntax fresh
  (syntax-rules ()
    ((_ () g0 g ...) (conj+ g0 g ...))
    ((_ (x0 x ...) g0 g ...)
     (call/fresh
      (lambda (x0)
        (fresh (x ...) g0 g ...))))))

(define-syntax conde
  (syntax-rules ()
    ((_ (g0 g ...) (g0* g* ...) ...)
     (Zzz (disj+ (conj+ g0 g ...)
                 (conj+ g0* g* ...) ...)))))
;; (define-syntax conde
;;   (syntax-rules ()
;;     ((_ (g0 g ...) ...) (disj+ (conj+ g0 g ...) ...))))

;;=== added
;; (define (mK-reify q)
;;   (lambda (ls) (map (reify-s/q q) ls)))
(define (take* stream)
  (let ((stream (pull stream)))
    (if (null? stream) '() (cons (car stream) (take* (cdr stream))))))

(define (take n)
  (lambda (stream)
    (cond
      ((zero? n) '())
      (else
       (let ((stream (pull stream)))
         (cond
           ((null? stream) '())
           (else
            (cons (car stream)
             ((take (- n 1)) (cdr stream))))))))))
  
(define-syntax query-h
  (syntax-rules ()
    ((_ takef q g0 g ...)
     (map reify-1st ;;; sadness again
        (takef (call/empty-s (fresh (q) (conj+ g0 g ...))))))))

(define-syntax query*
  (syntax-rules ()
    ((_ q g0 g ...) (query-h take* q g0 g ...))))

(define-syntax query
  (syntax-rules ()
    ((_ n q g0 g ...) (query-h (take n) q g0 g ...))))

(define-syntax run*
  (syntax-rules ()
    ((_ (q) g0 g ...) (query* q g0 g ...))
    ((_ (x ...) g0 g ...)
     (query* q
       (fresh (x ...) g0 g ... (== (list x ...) q))))))

(define-syntax run
  (syntax-rules ()
    ((_ n (q) g0 g ...) (query n q g0 g ...))
    ((_ n (x ...) g0 g ...)
     (query n q
       (fresh (x ...) g0 g ... (== (list x ...) q))))))

(define (call/empty-s g) (g empty-s))

(define (pull stream) (if (procedure? stream) (pull (stream)) stream))

;; (define (reify-s/q q)
;;   (lambda (s)
;;     (let ((s (car s))
;;           (s2 (cdr s)))
;;       (let ((v (walk* q s s2)))
;;         (walk-reify* v (reify-s v '()))))))

(define (walk-reify* v s)
  (let ((v (walk-reify v s)))
    (cond
      ((vector? v) v)
      ((pair? v) (cons (walk-reify* (car v) s) (walk-reify* (cdr v) s)))
      (else v))))

(define (walk-reify u s)
  (let ((pr (and (vector? u) (assq u s))))
    (if pr (walk-reify (cdr pr) s) u)))

(define (reify-s v s)
  (let ((v (walk-reify v s)))
    (cond
      ((vector? v)
       (let ((name (reify-name (length s))))
         (cons `(,v . ,name) s)))
      ((pair? v) (reify-s (cdr v) (reify-s (car v) s)))
      (else s))))
;; end addded 

;; (define-syntax run
;;   (syntax-rules ()
;;     ((_ n (x ...) g0 g ...)
;;      (let ()
;;        (map reify-1st (take n (call/goal (fresh (x ...) g0 g ...))))
;;        ))))

;; (define-syntax run*
;;   (syntax-rules ()
;;     ((_ (x ...) g0 g ...)
;;      (let ()
;;        (map reify-1st (take-all (call/goal (fresh (x ...) g0 g ...))))))))

;; (define (call/goal g) (g empty-s))

;; (define (pull $)
;;   (if (procedure? $) (pull ($)) $))

;; (define (take-all $)
;;   (let (($ (pull $)))
;;     (if (null? $) '() (cons (car $) (take-all (cdr $))))))

;; (define (take n $)
;;   (if (zero? n) '()
;;     (let (($ (pull $)))
;;       (if (null? $) '() (cons (car $) (take (- n 1) (cdr $)))))))

(define (reify-1st s/c)
  (let ((v (s-walk* 0 (car s/c)))) ;;; <----------- diiirty dirtiness.
    (r-walk* v (reify-r v '()))))

(define (make-s-walk* walk)
  (letrec
    ((w*
      (lambda (w s)
        (let ((v (walk w s)))
          (cond
            ((and (var? v) (not (= v w))) (w* v s))
            ((var? v) v)
            ((pair? v) (cons (w* (car v) s)
                             (w* (cdr v) s)))
            (else v))))))
    w*))

(define (make-r-walk* walk)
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

(define s-walk* (make-s-walk* s-walk))
(define r-walk* (make-r-walk* r-walk))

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
    (string-append "_" "." (number->string n))))


;; (define-syntax Zzz
;;   (syntax-rules ()
;;     ((_ g) (lambda (a/c) (lambda () (g a/c))))))

;; (define-syntax conj+
;;   (syntax-rules ()
;;     ((_ g) (Zzz g))
;;     ((_ g0 g ...) (conj (Zzz g0) (conj+ g ...)))))

;; (define-syntax disj+
;;   (syntax-rules ()
;;     ((_ g) (Zzz g))
;;     ((_ g0 g ...) (disj (Zzz g0) (disj+ g ...)))))

;; (define-syntax fresh
;;   (syntax-rules ()
;;     ((_ () g0 g ...) (conj+ g0 g ...))
;;     ((_ (x0 x ...) g0 g ...)
;;      (call/fresh
;;       (lambda (x0)
;;         (fresh (x ...) g0 g ...))))))

;; (define-syntax conde
;;   (syntax-rules ()
;;     ((_ (g0 g ...) ...) (disj+ (conj+ g0 g ...) ...))))

;; (define-syntax run
;;   (syntax-rules ()
;;     ((_ n (x ...) g0 g ...)
;;      (map reify-1st (take n (call/goal (fresh (x ...) g0 g ...)))))))

;; (define-syntax run*
;;   (syntax-rules ()
;;     ((_ (x ...) g0 g ...)
;;      (map reify-1st (take-all (call/goal (fresh (x ...) g0 g ...)))))))

;; (define (call/goal g) (g empty-s))

;; (define (pull $)
;;   (if (procedure? $) (pull ($)) $))

;; (define (take-all $)
;;   (let (($ (pull $)))
;;     (if (null? $) '() (cons (car $) (take-all (cdr $))))))

;; (define (take n $)
;;   (if (zero? n) '()
;;     (let (($ (pull $)))
;;       (if (null? $) '() (cons (car $) (take (- n 1) (cdr $)))))))

;; (define (reify-1st s/c)
;;   (let ((v (s-walk* 0 (car s/c)))) ;;; <----------- diiirty dirtiness.
;;     (r-walk* v (reify-r v '()))))

;; (define (walk* walk)
;;   (letrec
;;     ((w*
;;       (lambda (v s)
;;         (let ((v (walk v s)))
;;           (cond
;;             ((var? v) v)
;;             ((pair? v) (cons (w* (car v) s)
;;                          (w* (cdr v) s)))
;;             (else v))))))
;;     w*))

;; (define (r-walk u r)
;;   (let ((pr (and (var? u) (assq u r))))
;;     (if pr (r-walk (cdr pr) r) u)))

;; (define s-walk* (walk* s-walk))
;; (define r-walk* (walk* r-walk))


;; (define (reify-r v s)
;;   (let ((v (r-walk v s)))
;;     (cond
;;       ((var? v)
;;        (let  ((n (reify-name (length s))))
;;          (cons `(,v . ,n) s)))
;;       ((pair? v) (reify-r (cdr v) (reify-r (car v) s)))
;;       (else s))))

;; (define (reify-name n)
;;   (string->symbol
;;     (string-append "_" "." (number->string n))))

;; (define (fresh/nf n f)
;;   (letrec
;;     ((app-f/v*
;;        (lambda (n v*)
;;          (cond
;;            ((zero? n) (apply f (reverse v*)))
;;            (else (call/fresh
;;                    (lambda (x)
;;                      (app-f/v* (- n 1) (cons x v*)))))))))
;;      (app-f/v* n '())))

;; ;;; Test programs

;; (define-syntax test-check
;;   (syntax-rules ()
;;     ((_ title tested-expression expected-result)
;;      (begin
;;        (printf "Testing ~s\n" title)
;;        (let* ((expected expected-result)
;;               (produced tested-expression))
;;          (or (equal? expected produced)
;;              (errorf 'test-check
;;                "Failed: ~a~%Expected: ~a~%Computed: ~a~%"
;;                'tested-expression expected produced)))))))

;; (define (appendo l s out)
;;   (conde
;;     ((== '() l) (== s out))
;;     ((fresh (a d res)
;;        (== `(,a . ,d) l)
;;        (== `(,a . ,res) out)
;;        (appendo d s res)))))

;; (test-check 'run*
;;   (run* (q) (fresh (x y) (== `(,x ,y) q) (appendo x y '(1 2 3 4 5))))
;;   '((() (1 2 3 4 5))
;;     ((1) (2 3 4 5))
;;     ((1 2) (3 4 5))
;;     ((1 2 3) (4 5))
;;     ((1 2 3 4) (5))
;;     ((1 2 3 4 5) ())))

;; (test-check 'run*2
;;   (run* (q x y) (== `(,x ,y) q) (appendo x y '(1 2 3 4 5)))
;;   '((() (1 2 3 4 5))
;;     ((1) (2 3 4 5))
;;     ((1 2) (3 4 5))
;;     ((1 2 3) (4 5))
;;     ((1 2 3 4) (5))
;;     ((1 2 3 4 5) ())))
  
;; (test-check 'rember*o
;;   (letrec
;;       ((rember*o (lambda (tr o)
;;                    (conde
;;                      ((== '() tr) (== '() o))
;;                      ((fresh (a d)
;;                         (== `(,a . ,d) tr)
;;                         (conde
;;                           ((fresh (aa da)
;;                              (== `(,aa . ,da) a)
;;                              (fresh (a^ d^)
;;                                (rember*o a a^)
;;                                (rember*o d d^)
;;                                (== `(,a^ . ,d^) o))))
;;                           ((== a 8) (rember*o d o))
;;                           ((fresh (d^)
;;                              (rember*o d d^)
;;                              (== `(,a . ,d^) o))))))))))
;;        (run 8 (q) (rember*o q '(1 2 8 3 4 5))))
;;     '((1 2 8 3 4 5)
;;       (1 2 8 3 4 5 8)
;;       (1 2 8 3 4 8 5)
;;       (1 2 8 3 8 4 5)
;;       (1 2 8 8 3 4 5)
;;       (1 2 8 8 3 4 5)
;;       (1 8 2 8 3 4 5)
;;       (8 1 2 8 3 4 5)))

;; (test-check 'rember*o
;;   (letrec
;;       ((rember*o (lambda (tr o)
;;                    (conde
;;                      ((== '() tr) (== '() o))
;;                      ((fresh (a d)
;;                         (== `(,a . ,d) tr)
;;                         (conde
;;                           ((fresh (aa da)
;;                              (== `(,aa . ,da) a)
;;                              (fresh (a^ d^)
;;                                (== `(,a^ . ,d^) o)
;;                                (rember*o d d^)
;;                                (rember*o a a^))))
;;                           ((== a 8) (rember*o d o))
;;                           ((fresh (d^)
;;                              (== `(,a . ,d^) o)
;;                              (rember*o d d^))))))))))
;;        (run 9 (q) (rember*o q '(1 (2 8 3 4) 5))))
;;     '((1 (2 8 3 4) 5)
;;       (1 (2 8 3 4) 5 8)
;;       (1 (2 8 3 4) 5 8 8)
;;       (1 (2 8 3 4) 8 5)
;;       (1 8 (2 8 3 4) 5)
;;       (8 1 (2 8 3 4) 5)
;;       (1 (2 8 3 4) 5 8 8 8)
;;       (1 (2 8 3 4) 5 8 8 8 8)
;;       (1 (2 8 3 4) 5 8 8 8 8 8)))
