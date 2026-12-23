#lang racket/base
;; 抽象的引用单元: 位置由 alloc 按分配点 (ref 表达式本身) 给出, setref! 是并
;; (弱更新), deref 对位置上的每个值各回复一次.
(require racket/class racket/match "../framework.rkt" "base.rkt"
         (only-in "../store.rkt" Loc))
(provide store-mixin Loc)

(define store-mixin
  (mixin (abstract-language<%>) ()
    (super-new)
    (inherit alloc)
    (define/override (interpret exp env)
      (match exp
        [(MkRef e)
         (handle (interpret e env)
                 (λ (v)
                   (define a (alloc exp))
                   (handle (inAC (Ext a v)) (λ (_) (inVal (Loc a))))))]
        [(Deref e)
         (handle (interpret e env)
                 (match-lambda
                   [(Loc a) (inAC (Find a))]
                   [v (inExc (format "deref: not a location: ~e" v))]))]
        [(SetRef e1 e2)
         (handle* ([l (interpret e1 env)]
                   [v (interpret e2 env)])
           (match l
             [(Loc a) (handle (inAC (Ext a v)) (λ (_) (inVal l)))]
             [_ (inExc (format "setref!: not a location: ~e" l))]))]
        [_ (super interpret exp env)]))))
