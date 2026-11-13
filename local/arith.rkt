#lang racket/base
;; 算术片段. 抽象语法和值 (Int, Add1, Sub1, Num) 与原实现共用;
;; 与 ../arith.rkt 唯一的区别是解释器不再接收环境 ---
;; 算术本来就用不到环境, 原框架却不得不让它把环境传下去.
(require racket/class racket/match "base.rkt"
         (only-in "../arith.rkt" Int Int? Add1 Add1? Sub1 Sub1? Num Num?))
(provide arith-mixin (all-from-out "../arith.rkt"))

(define arith-mixin
  (mixin (local-language<%>) ()
    (super-new)

    (define/override (keywords) (list* 'add1 'sub1 (super keywords)))

    (define/override (parse s)
      (match s
        [(? exact-integer? n) (Int n)]
        [`(add1 ,e) (Add1 (parse e))]
        [`(sub1 ,e) (Sub1 (parse e))]
        [_ (super parse s)]))

    (define/override (interpret exp)
      (match exp
        [(Int n)  (inVal (Num n))]
        [(Add1 e) (handle (interpret e) (op add1 'add1))]
        [(Sub1 e) (handle (interpret e) (op sub1 'sub1))]
        [_ (super interpret exp)]))))

(define ((op f name) v)
  (match v
    [(Num n) (inVal (Num (f n)))]
    [_ (inExc (format "~a: not a number: ~e" name v))]))
