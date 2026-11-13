#lang racket/base
;; 算术片段, 无 mixin 版本. 说明见 ../../local/arith.rkt.
(require racket/match "base.rkt"
         (except-in "../../local/arith.rkt" arith-mixin))
(provide arith-fragment (all-from-out "../../local/arith.rkt"))

;; 句法, 值, 动作与处理器都与 ../../local/arith.rkt 共用; 这里只有片段本身.

(define (arith-fragment top prev)
  (define parse     (language-parse top))
  (define interpret (language-interpret top))
  (struct-copy
   language prev
   [keywords (λ () (list* 'add1 'sub1 ((language-keywords prev))))]

   [parse
    (λ (s)
      (match s
        [(? exact-integer? n) (Int n)]
        [`(add1 ,e) (Add1 (parse e))]
        [`(sub1 ,e) (Sub1 (parse e))]
        [_ ((language-parse prev) s)]))]

   [interpret
    (λ (exp)
      (match exp
        [(Int n)  (inVal (Num n))]
        [(Add1 e) (handle (interpret e) (op add1 'add1))]
        [(Sub1 e) (handle (interpret e) (op sub1 'sub1))]
        [_ ((language-interpret prev) exp)]))]))

(define ((op f name) v)
  (match v
    [(Num n) (inVal (Num (f n)))]
    [_ (inExc (format "~a: not a number: ~e" name v))]))
