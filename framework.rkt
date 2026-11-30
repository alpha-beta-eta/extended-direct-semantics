#lang racket/base
;; 语义框架 (论文图3 与附录B 图10/图11).
;;
;;   C = inV(V) ⊕ inFX((V → C)⊥ ⊗ A)      计算: 值, 或效应消息
;;   A = inE(E) ⊕ Σ₂(V, C)                  动作: 依赖于语言
;;   E = {⊥, err}
;;   Env = Var ⇀ V
;;
;; 所有语言片段共享这里的定义; 它们只扩展值, 动作, 资源,
;; 以及解释器和管理者的子句 (见 base.rkt 和各个片段).
(require racket/match)
(provide (struct-out Val) (struct-out FX) (struct-out Exc)
         (struct-out answer)
         inVal inAC inExc
         handle handle*
         empty-env extend lookup)

;; ---------------------------------------------------------------------------
;; 计算 (computations)

;; inV: 一个普通的值.
(struct Val (v) #:transparent)

;; inFX: 一个效应消息 = 句柄 (handle, 即被挂起的其余计算 V → C)
;;       加上发给中央管理者的动作 (action).
(struct FX (k action) #:transparent)

(define inVal Val)

;; inAC: 发出一个动作. 句柄起初就是 inVal, 即 "把管理者的回复当作值".
;; (原代码中叫 inCC.)
(define (inAC action) (FX inVal action))

;; 唯一一个所有语言都有的动作: 错误.
;; 原代码总是用符号 'error; 这里带上一条说明, 方便调试.
(struct Exc (msg) #:transparent)
(define (inExc msg) (inAC (Exc msg)))

;; ---------------------------------------------------------------------------
;; handle (原文的 handler): 把一个计算交给其值的消费者 (consumer: V → C).
;;
;;   handler(inV(v), f)     = f(v)
;;   handler(inFX(k, p), f) = inFX(λv. handler(k(v), f), p)
;;
;; 即: 值在局部被消费; 效应则带着 "扩大了的句柄" 继续向上传播,
;; 直到抵达管理者. (读者若熟悉单子, 这就是 bind.)
(define (handle comp consumer)
  (match comp
    [(Val v)    (consumer v)]
    [(FX k act) (FX (λ (x) (handle (k x) consumer)) act)]))

;; 嵌套 handle 的语法糖, 读起来像 let*:
;;
;;   (handle* ([f c1] [a c2]) body)
;;   ≡ (handle c1 (λ (f) (handle c2 (λ (a) body))))
(define-syntax handle*
  (syntax-rules ()
    [(_ () body ...) (let () body ...)]
    [(_ ([x comp] more ...) body ...)
     (handle comp (λ (x) (handle* (more ...) body ...)))]))

;; ---------------------------------------------------------------------------
;; 程序的最终结果: (V ⊕ E) × R, 即一个值 (或错误) 与最终的资源.
(struct answer (value resources) #:transparent)

;; ---------------------------------------------------------------------------
;; 环境 (论文图11): 用不可变的 hasheq 代替原文中由闭包构成的环境.
(define empty-env (hasheq))

(define (extend env x v)
  (unless (symbol? x) (error 'extend "not a variable: ~e" x))
  (hash-set env x v))

;; lookup 返回一个计算: inV(ρ(x)), 或在 x 未绑定时报错.
;; 原代码在这里抛出异常 (开放程序); 这里与其他运行时错误一样作为 Exc 返回,
;; 消息也与 local/ 版本相同.
(define (lookup env x)
  (if (hash-has-key? env x)
      (inVal (hash-ref env x))
      (inExc (format "unbound variable: ~a" x))))
