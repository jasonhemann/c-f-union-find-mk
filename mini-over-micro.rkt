#lang racket
(require (only-in "microKanren-for-new-unify.rkt" == conj disj call/fresh prt call/empty-s reify-1st))
(provide fresh conde run run* == prt)

;; Things we're planning on doing still:

;; 0) Refactor out the location of call/empty-s, reify-1st, and call/fresh.

;; The information about the representation of the state should be
;; contained, and not allowed to "bleed out" like that. How tightly held
;; should it be? call/empty-s, call/fresh, and reify-1st clearly need to
;; be at the same level, because they're each using knowledge of an
;; s/c. They may be at the right spot after all.

;; But it may be that that all wants to be separated out from the mplus
;; and bind bits. That ==, call/fresh, empty-s, and reify-1st want to be
;; wrapped in a module that merely calls simple-unify, and that conj,
;; mplus + helpers want to be in their own separate file with pull, and
;; that those together get required in mini-over-micro.

;; Other stuff. 
;; We'd like to get rid of the hashtable and kludge in a payload.
;; We'd like to allow users to have numbers again, so box everything?
;; Re-implement unify with a snazzier algorithm
;; Re-architect the datastructure so that we have (cons {uf struct} used-counter)

;; The right order for the other stuff is to:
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

(define (pull stream) (if (procedure? stream) (pull (stream)) stream))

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

