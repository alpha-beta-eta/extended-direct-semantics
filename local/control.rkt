#lang racket/base
;; catch 和 throw. 句法, 值 K 和动作 Con 与 ../control.rkt 共用.
;;
;; 原实现中 catch 把 x 绑定进环境; 这里没有环境, 所以 catch 借用 λ:
;; 先把 (lambda (x) e) 闭合成过程 f (按当前片段的作用域规则), 再把当前延续
;; 作为 (K k) 交给 f (通过 apply-proc, 按当前片段的调用约定). 所以本片段能与
;; dynamic / lexical / cbn 三者中任何一个组合.
;;
;; 与原实现的一处重要区别: 原实现中 Con 的接收者在管理者那里运行, 而管理者
;; 是全局的, 所以 catch 的体在哪里运行都一样. 这里 Con 由顶层的 handle-con
;; 回答, 若 catch 的体在接收者中运行, 它就跑到了 catch 与顶层之间所有局部
;; 处理器 (with-state, 闭包的 handle-var) 的外面, 它的 get/put/变量请求将
;; 无人回答. 因此 Con 只用来 *捕获* 延续: 接收者把 (Captured k) 送回 catch 处,
;; 体在 catch 处运行, 仍处于那些处理器之中. throw 到 k 时送回 (Thrown v),
;; catch 处直接返回 v. 这就是用 "只会捕获的 call/cc" 实现 catch 的标准技巧.
;;
;; 句柄 k 是从 catch 处到顶层的其余计算, 其中包括沿途所有局部处理器当时的
;; 状态. 因此重新进入一个延续时, 这些处理器的状态也回到捕获延续的那一刻 ---
;; 见 tests.rkt 中 "状态随延续回滚" 的例子.
(require racket/class racket/match "base.rkt"
         (only-in "../cbv.rkt" Lam Var)
         (only-in "../control.rkt" Catch Catch? Throw Throw? K K? Con Con?))
(provide control-mixin handle-con (all-from-out "../control.rkt"))

;; 只在 catch 处与它自己的延续之间传递的内部值
(struct Captured (k))
(struct Thrown (v))

;; admin(inFX(k, inCon(f))) = admin(f(k)), 只是现在它是一个普通的处理器.
(define (handle-con comp)
  (match comp
    [(Val _) comp]
    [(FX k (Con receiver)) (handle-con (receiver k))]
    [(FX k action) (forward handle-con k action)]))

(define control-mixin
  (mixin (local-language<%>) ()
    (inherit apply-proc)
    (super-new)

    (define/override (keywords) (list* 'catch 'throw (super keywords)))

    (define/override (parse s)
      (match s
        [`(catch ,(? symbol? x) ,e) (Catch x (parse e))]
        [`(throw ,(? symbol? x) ,e) (Throw x (parse e))]
        [_ (super parse s)]))

    (define/override (interpret exp)
      (match exp
        [(Catch x body)
         (handle* ([f (interpret (Lam x body))]
                   [r (inAC (Con (λ (k) (k (Captured k)))))])
           (match r
             [(Captured k) (apply-proc f (K (λ (v) (k (Thrown v)))))]
             [(Thrown v) (inVal v)]))]
        [(Throw x e)
         (handle* ([v (interpret e)]
                   [kv (interpret (Var x))])
           (match kv
             [(K k) (inAC (Con (λ (_current-k) (k v))))]
             [other (inExc (format "throw: not a continuation: ~e" other))]))]
        [_ (super interpret exp)]))

    (define/override (top-handler comp)
      (super top-handler (handle-con comp)))))
