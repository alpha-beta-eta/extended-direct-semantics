#lang racket/base
;; 非确定性, 局部处理器版本. 动作 Choose/Empty 与值 Solutions 与 ../nondet.rkt 共用.
;;
;;   语法: e ::= fail | (amb e e) | (collect e)
;;
;; fail 与 amb 发出的请求与原实现相同. 不同的是谁来回答: 这里没有管理者,
;; (collect e) 在程序内部安装处理器 handle-nondet, 它把 e 的全部解收集成一个
;; 值 (Solutions (v ...)). 这就是 Kiselyov 文中 NDet 的观察函数 run, 只是它
;; 现在是程序中的一个构造. 不在任何 collect 之内的 amb 无人回答, 是错误
;; (与不在 with-state 之内的 get 一样).
;;
;;   handleND (Done x)        = Done [x]
;;   handleND (Req Choose k)  = handleND (k True) ++ handleND (k False)
;;   handleND (Req Empty _)   = Done []
;;   handleND (Req r k)       = Req r (handleND . k)
;;
;; Choose 的两次回复都在 *同一个* 处境中运行 k: k 包含了 amb 与 collect 之间
;; 所有局部处理器当时的状态. 所以 collect 之内的 with-state 随回溯恢复,
;; collect 之外的则被各个分支依次共用:
;;
;;   (collect (with-state s e))   每个分支有自己的状态    s → [(a, s)]
;;   (with-state s (collect e))   各分支共用一个状态      s → ([a], s)
;;
;; 原实现只有后一种. 这又是处理器的嵌套位置决定了语义.
;; 顶层存储 (store.rkt) 装在资源处理器层, 在一切 collect 之外, 所以它总是
;; 被各分支共用, 与原实现的管理者一致.
(require racket/class racket/match "base.rkt"
         (only-in "../nondet.rkt" Solutions Solutions? Solutions-vs
                  Choose Choose? Empty Empty?))
(provide nondet-mixin handle-nondet (all-from-out "../nondet.rkt"))

;; 结果是 (Val lst), lst 是 Racket 的表, 只在 collect 内部使用.
(define (handle-nondet comp)
  (match comp
    [(Val v) (Val (list v))]
    [(FX k (Choose))
     (handle* ([xs (handle-nondet (k #t))]
               [ys (handle-nondet (k #f))])
       (Val (append xs ys)))]
    [(FX _ (Empty)) (Val '())]
    [(FX k action) (forward handle-nondet k action)]))

(define nondet-mixin
  (mixin (local-language<%>) ()
    (super-new)

    (define/override (interpret exp)
      (match exp
        [(Fail) (inAC (Empty))]
        [(Amb e1 e2)
         (handle (inAC (Choose)) (λ (left?) (interpret (if left? e1 e2))))]
        [(Collect e)
         (handle (handle-nondet (interpret e)) (λ (vs) (inVal (Solutions vs))))]
        [_ (super interpret exp)]))))
