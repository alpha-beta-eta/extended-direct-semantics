#lang racket/base
;; 抽象的算术 (论文图5 的 δ^): 字面量是具体的数, 运算的结果一律是抽象数 (Num 'N),
;; 它代表所有的数. 于是程序中只会出现有限多个数.
(require racket/class racket/match "../framework.rkt" "base.rkt"
         (only-in "../arith.rkt" Num))
(provide arith-mixin Num N N?)

(define N (Num 'N))
(define (N? v) (equal? v N))

(define arith-mixin
  (mixin (abstract-language<%>) ()
    (super-new)
    (define/override (interpret exp env)
      (match exp
        [(Int n)  (inVal (Num n))]
        [(Add1 e) (handle (interpret e env) (op 'add1))]
        [(Sub1 e) (handle (interpret e env) (op 'sub1))]
        [_ (super interpret exp env)]))))

(define ((op name) v)
  (match v
    [(Num _) (inVal N)]
    [_ (inExc (format "~a: not a number: ~e" name v))]))
