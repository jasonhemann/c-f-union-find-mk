#lang racket
(require (only-in "microKanren-for-new-unify.rkt" == conj disj call/fresh prt empty-s))
(require (only-in "simple-unify.rkt" var? s-walk))
(provide fresh conde run run* == prt empty-s)

;; Things we're planning on doing still:

;; call/empty-state and the entirety of reify want to be refactored
;; out of this and into either micorKanren-for-... or
;; simple-unify. Dunno which yet. 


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

(define-syntax conj+
  (syntax-rules ()
    ((_ g) g)
    ((_ g0 g ...) (conj g0 (conj+ g ...)))))

(define-syntax disj+
  (syntax-rules ()
    ((_ g) g)
    ((_ g0 g ...) (disj g0 (disj+ g ...)))))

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
    (string-append "_" "." (number->string n))))
