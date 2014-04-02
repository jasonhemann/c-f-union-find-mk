#lang racket
(require "micro-numbers.rkt")
(require "mini-over-micro.rkt")
(provide fibo)

;; (define-syntax test-check
;;   (syntax-rules ()
;;     ((_ title tested-expression expected-result)
;;      (begin
;;        (printf "Testing ~s\n" title)
;;        (let* ((expected expected-result)
;;               (produced tested-expression))
;;          (or (equal? expected produced)
;;              (begin
;;                (printf "Failed: ~s~%Expected:~n" 'text-expected)
;;                (pretty-print expected)
;;                (printf "Computed:~n")
;;                (pretty-print produced)
;;                (error 'test-check ""))))))))

(define fibo
  (lambda (n out1 out2)
    (conde
      [(== n (build-num 0))
       (== out1 (build-num 1))
       (== out2 (build-num 1))]
      [(fresh (n-)
         (minuso n (build-num 1) n-)
         (fresh (u)
           (fibo n- u out1)
           (pluso u out1 out2)))])))
(time

;; cpu time: 33588 real time: 35475 gc time: 14952
;;  u-f record -> conss
;; cpu time: 29718 real time: 31435 gc time: 12627  
(test-check "fibo-test"
  (run 15 (q) (fresh (a b c) (== `(,a ,b ,c) q) (fibo a b `(#t #f #t . ,c))))
  '(((#t #t) (#t #t) ())
  ((#t #f #t) (#f #f #f #t) (#t))
  ((#f #t #t) (#t #f #t #t) (#f #t))
  ((#t #t #t #t) (#t #t #f #t #t #f #t #t #t #t) (#t #t #t #f #f #f #t #t))
  ((#t #f #f #f #t)
   (#f #f #f #t #t #f #f #f #f #t #f #t)
   (#f #t #f #t #f #f #f #f #f #t))
  ((#f #t #f #f #t)
   (#t #f #t #f #t #f #t #f #f #f #f #f #t)
   (#t #f #t #t #f #f #t #f #t #t))
  ((#t #t #f #t #t)
   (#t #t #f #f #t #t #t #f #t #f #f #t #t #f #t #t #f #f #t)
   (#f #t #t #f #t #f #f #f #t #t #f #t #t #t #t #t))
  ((#t #f #t #t #t)
   (#f #f #f #t #f #t #f #f #f #t #f #f #t #t #f #t #f #f #t #t)
   (#t #t #f #t #t #f #t #f #t #f #f #f #t #f #f #t #f #t))
  ((#f #t #t #t #t)
   (#t #f #t #t #t #f #t #t #f #t #f #t #f #f #f #t #f #f #t #f #t)
   (#f #f #f #f #f #t #f #t #t #t #t #f #f #t #f #f #f #f #t))
  ((#t #t #t #f #f #t)
   (#t #t #f #t #f #f #t #t #f #t #t #t #t #t #t #f #t #f #f #t #t #f #f #f #f #t #t)
   (#t #f #t #t #f #t #f #t #t #f #f #f #t #f #t #t #t #t #f #t #t #t #f #f #t))
  ((#t #f #f #t #f #t)
   (#f #f #f #t #t #t #f #f #f #f #t #t #f #f #f #f #f #f #f #t #t #t #t #t #t #t #t #t)
   (#f #f #t #f #t #t #f #f #t #t #f #f #t #f #t #t #f #t #f #t #t #t #f #f #t #t))
  ((#f #t #f #t #f #t)
   (#t #f #t #f #f #t #f #t #t #f #f #t #t #f #f #t #f #t #t #f #t #f #t #t #t #f #f #t #t)
   (#t #t #f #t #t #t #f #t #f #f #t #f #t #f #t #t #t #f #f #t #t #t #f #f #t #f #t))
  ((#t #t #f #f #t #t)
   (#t #t #f #f #f #t #t #t #t #f #f #f #f #t #f #t #f #f #t #t #f #f #f #f #f #f #t #t #f #t #f #t #t #t #t)
   (#f #f #t #t #f #f #t #f #t #f #f #f #f #f #t #t #f #f #t #t #t #t #f #f #t #f #t #t #f #f #f #t #t))
  ((#t #f #t #f #t #t)
   (#f #f #f #t #f #f #t #f #f #f #t #t #f #t #f #t #f #t #f #f #t #t #t #t #t #f #t #f #t #f #f #f #f #f #t #f #t)
   (#t #f #t #f #t #f #t #t #f #t #t #f #t #f #f #f #t #t #f #t #t #t #t #t #t #t #t #t #f #f #f #f #f #f #t))
  ((#f #t #t #f #t #t)
   (#t #f #t #t #f #t #f #t #f #t #t #f #t #t #f #t #f #f #f #t #t #f #t #t #t #t #t #t #t #t #t #f #f #f #f #f #f #t)
   (#f #t #t #t #t #f #t #f #f #f #t #t #f #t #t #f #t #f #f #t #t #t #f #t #f #t #f #f #t #f #f #t #f #t #t)))))