#lang racket/base
;; 布尔片段. 与 ../bool.rkt 相比只是去掉了环境参数.
(require racket/class racket/match "base.rkt"
         (only-in "../arith.rkt" Num)
         (only-in "../bool.rkt" Bool Bool? If If? IsZero IsZero? Truth Truth?))
(provide bool-mixin (all-from-out "../bool.rkt"))

(define bool-mixin
  (mixin (local-language<%>) ()
    (super-new)

    (define/override (keywords) (list* 'if 'zero? (super keywords)))

    (define/override (parse s)
      (match s
        [(? boolean? b) (Bool b)]
        [`(if ,c ,t ,e) (If (parse c) (parse t) (parse e))]
        [`(zero? ,e) (IsZero (parse e))]
        [_ (super parse s)]))

    (define/override (interpret exp)
      (match exp
        [(Bool b) (inVal (Truth b))]
        [(If c t e)
         (handle (interpret c)
                 (match-lambda
                   [(Truth #t) (interpret t)]
                   [(Truth #f) (interpret e)]
                   [v (inExc (format "if: not a boolean: ~e" v))]))]
        [(IsZero e)
         (handle (interpret e)
                 (match-lambda
                   [(Num n) (inVal (Truth (zero? n)))]
                   [v (inExc (format "zero?: not a number: ~e" v))]))]
        [_ (super interpret exp)]))))
