#lang racket/base
;; 抽象的按值调用 λ演算 (论文第3.3章).
;;
;; 与原片段有两点不同, 都是为了让值只有有限多个:
;;
;;   - 闭包是数据 Clo(x, body, ρ), 而不是 Racket 过程 (过程既不能比较, 也不能作缓存的键);
;;   - 绑定分配在存储中 (AAM 的做法): 环境把变量映射到地址, 变量的值由 Find 取得.
;;     地址由 alloc 给出, 默认就是变量名, 所以环境也只有有限多个.
(require racket/class racket/match "../framework.rkt" "base.rkt")
(provide cbv-mixin (struct-out Clo))

(struct Clo (x body env) #:transparent)

(define cbv-mixin
  (mixin (abstract-language<%>) ()
    (super-new)
    (inherit alloc)
    (define/override (interpret exp env)
      (match exp
        [(Var x) (handle (lookup env x) (λ (a) (inAC (Find a))))]
        [(Lam x body) (inVal (Clo x body env))]
        [(App e1 e2)
         (handle* ([f (interpret e1 env)]
                   [v (interpret e2 env)])
           (match f
             [(Clo x body ρ)
              (define a (alloc x))
              (handle (inAC (Ext a v))
                      (λ (_) (interpret body (extend ρ x a))))]
             [_ (inExc (format "app: not a procedure: ~e" f))]))]
        [_ (super interpret exp env)]))))
