#lang racket/base
;; 非确定性的语言片段. 原文没有这个片段; 这里按原文的方式补上, 用来与
;; Kiselyov《Effects Without Monads: Non-determinism》的 NDet 签名对照.
;;
;;   语法: e ::= fail | (amb e e)
;;   动作: A = Choose ⊕ Empty ⊕ ...
;;   资源: R = Pending × Solutions × ...
;;   答案: 程序的值是全部解的表 (Solutions (v ...)), 按从左到右的顺序.
;;
;; amb 只是发出 Choose 请求, 问管理者 "走哪一边". 它的句柄 k 是其余的计算,
;; 所以管理者可以把 k 运行两次: 先回答 "左", 并把 "以右回答 k" 推入待办栈.
;; 一个分支得到值 (或 fail) 时, 管理者记下它 (或什么也不记), 再从栈中取出
;; 下一个待办的分支. 这就是回溯, 待办栈和已得到的解都是管理者手里的资源.
;;
;; 因为只有一个管理者, 所有资源 (包括存储) 都被各个分支依次共用: 回溯不会撤销
;; 一个分支对存储的修改. 用类型说, 状态是 s → ([a], s) 而不是 s → [(a, s)].
;; 要得到后一种, 状态必须 "在非确定性之内", 而这里状态总在管理者手里, 在一切
;; 计算之外. local/nondet.rkt 中两种都能写出来.
;;
;; 同样因为只有一个管理者, 非确定性只能在顶层被观察: 程序内部没有办法收集
;; 一个子表达式的全部解 (那需要 local/ 的 collect). 解的表也不是程序中的值.
;;
;; 错误终止整个程序, 与原框架一致: 管理者遇到 Exc 即给出答案, 其余分支不再运行.
(require racket/class racket/match "framework.rkt" "base.rkt")
(provide nondet-mixin
         (struct-out Solutions) (struct-out Choose) (struct-out Empty)
         push-pending record-solution strip-nondet)

;; 新的答案形式: 全部解
(struct Solutions (vs) #:transparent)

;; 新的动作. Choose 的回复是 Racket 的 #t (左) 或 #f (右), 只在 amb 内部使用.
(struct Choose () #:transparent)
(struct Empty () #:transparent)

(define nondet-mixin
  (mixin (language<%>) ()
    (super-new)

    ;; M⟦fail⟧ρ      = inAC(Empty)
    ;; M⟦amb e₁ e₂⟧ρ = handler(inAC(Choose))(λb. if b then M⟦e₁⟧ρ else M⟦e₂⟧ρ)
    (define/override (interpret exp env)
      (match exp
        [(Fail) (inAC (Empty))]
        [(Amb e1 e2)
         (handle (inAC (Choose))
                 (λ (left?) (interpret (if left? e1 e2) env)))]
        [_ (super interpret exp env)]))

    ;; admin(inFX(k, Choose), r) = admin(k(#t), push(r, λ. k(#f)))
    ;; admin(inFX(k, Empty), r)  = next(r)
    ;; admin(inV(v), r)          = next(record(r, v))
    ;; next(r) = admin(c(), pop(r))                   若待办栈非空, 栈顶为 c
    ;;         = (Solutions(solutions(r)), r)          否则
    ;;
    ;; 值的子句截住了基础语言的子句: 有了这个片段, 一个值不再是答案, 而是一个解.
    (define/override (admin comp resources)
      (match comp
        [(FX k (Choose))
         (admin (k #t) (push-pending resources (λ () (k #f))))]
        [(FX _ (Empty)) (next resources)]
        [(Val v) (next (record-solution resources v))]
        [_ (strip-nondet (super admin comp resources))]))

    (define/private (next resources)
      (match (hash-ref resources 'pending)
        ['() (strip-nondet
              (answer (Solutions (reverse (hash-ref resources 'solutions))) resources))]
        [(cons c rest) (admin (c) (hash-set resources 'pending rest))]))

    (define/override (initial-resources)
      (hash-set* (super initial-resources) 'pending '() 'solutions '()))))

(define (push-pending resources c)
  (hash-update resources 'pending (λ (cs) (cons c cs))))
(define (record-solution resources v)
  (hash-update resources 'solutions (λ (vs) (cons v vs))))

;; 待办栈与解只是管理者的簿记, 不出现在最终答案的资源中.
;; 这三个函数也供 fixpoint/nondet.rkt 使用.
(define (strip-nondet ans)
  (match ans
    [(answer v r) (answer v (hash-remove (hash-remove r 'pending) 'solutions))]))
