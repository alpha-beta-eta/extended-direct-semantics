#lang racket/base
;; 抽象的布尔值: (zero? N) 既可能为真也可能为假, 于是发出 Choose.
(require racket/class racket/match "../framework.rkt" "base.rkt"
         (only-in "../bool.rkt" Truth) "arith.rkt")
(provide bool-mixin Truth)

(define bool-mixin
  (mixin (abstract-language<%>) ()
    (super-new)
    (define/override (interpret exp env)
      (match exp
        [(Bool b) (inVal (Truth b))]
        [(If c t e)
         (handle (interpret c env)
                 (match-lambda
                   [(Truth #t) (interpret t env)]
                   [(Truth #f) (interpret e env)]
                   [v (inExc (format "if: not a boolean: ~e" v))]))]
        [(IsZero e)
         (handle (interpret e env)
                 (match-lambda
                   [(? N?) (choose (list (Truth #t) (Truth #f)))]
                   [(Num n) (inVal (Truth (zero? n)))]
                   [v (inExc (format "zero?: not a number: ~e" v))]))]
        [_ (super interpret exp env)]))))
