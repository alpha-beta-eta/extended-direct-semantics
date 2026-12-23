#lang racket/base
;; fail 与 amb. 抽象解释器本来就收集全部结局, 所以对象语言的非确定性与分析引入的
;; 非确定性 (zero? N, 对值集合的 Find) 用的是同一个 Choose.
(require racket/class racket/match "../framework.rkt" "base.rkt")
(provide nondet-mixin)

(define nondet-mixin
  (mixin (abstract-language<%>) ()
    (super-new)
    (define/override (interpret exp env)
      (match exp
        [(Fail) (choose '())]
        [(Amb e1 e2)
         (handle (choose '(#t #f))
                 (λ (left?) (interpret (if left? e1 e2) env)))]
        [_ (super interpret exp env)]))))
