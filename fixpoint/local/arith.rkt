#lang racket/base
;; 算术片段, 无 mixin 版本. 说明见 ../../local/arith.rkt.
(require racket/match "base.rkt"
         (except-in "../../local/arith.rkt" arith-mixin))
(provide arith-fragment (all-from-out "../../local/arith.rkt"))

;; 值, 动作与处理器与 ../../local/arith.rkt 共用, 抽象语法在 ../../syntax.rkt; 这里只有片段本身.

(define (arith-fragment top prev)
  (define interpret (language-interpret top))
  (struct-copy
   language prev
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
