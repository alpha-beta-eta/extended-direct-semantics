#lang racket/base
;; 局部处理器版本的框架与基础语言.
;;
;; 这是 Oleg Kiselyov《Having an Effect》(2016/2017) 对 Cartwright-Felleisen
;; 框架的重构, 与上一层目录中的实现相比有两处根本的不同:
;;
;;   1. 没有中央管理者. 请求由 *处理器* (handler) 解释, 处理器是从计算到计算的
;;      普通函数 C → C, 可以出现在程序内部, 也可以嵌套. 一个处理器只回答自己
;;      认识的请求, 其余的原样上交 ("一个人处理不了的东西就被发送给上级").
;;      抵达顶层而仍未被处理的请求就是错误.
;;
;;   2. 解释器没有环境参数: M : Expr → C. 变量是一个效应 (向上下文询问它的值),
;;      λ 也是一个效应 (向上下文索取它要闭合的环境). 环境只存在于处理变量请求的
;;      处理器之中 (见 lambda.rkt).
;;
;; 计算 Val / FX, 顺序组合 handle 与错误 Exc 与原框架完全相同, 直接复用.
;; 一个语言是一个类, 有以下方法:
;;
;;   (parse s-exp)        具体语法 → 抽象语法
;;   (keywords)           保留的关键字
;;   (interpret exp)      解释器 M : Expr → C      (没有环境!)
;;   (top-handler comp)   安装在整个程序外面的处理器, C → C
;;   (resource-handler comp)
;;                        安装在 top-handler *外面* 的处理器, C → C. 它们在
;;                        handle-con 之外, 所以它们的状态不被延续捕获, 相当于
;;                        原框架中管理者手里的全局资源 (见 store.rkt).
;;   (apply-proc f v)     把过程值 f 应用于 *已经算好的* 值 v. 传值片段的应用
;;                        与 control.rkt 的 catch 都用它; 不同的调用约定对它有
;;                        不同的实现 (传名时要先把 v 包成 thunk)
;;   (run s-exp)          程序的意义: 一个值, 或者 (Exc msg)
(require racket/class racket/match
         (only-in "../framework.rkt"
                  Val Val? Val-v FX FX? FX-k FX-action Exc Exc? Exc-msg
                  inVal inAC inExc handle handle*)
         (only-in "../base.rkt" Loop Loop? Err Err?))
(provide (all-from-out "../framework.rkt" "../base.rkt")
         forward final-result not-a-procedure
         local-language<%> base% make-language)

;; 处理器的最后一个子句总是 "不认识的请求原样上交, 但上交之前在句柄的末尾
;; 重新装上自己", 因为回复之后的其余计算可能再次发出这个处理器负责的请求:
;;
;;   h(inFX(k, a)) = inFX(λx. h(k(x)), a)
(define (forward h k action)
  (FX (λ (x) (h (k x))) action))

;; 应用一个不是过程的值时的错误. 供 apply-proc 与传名的应用共用.
(define (not-a-procedure f)
  (inExc (format "app: not a procedure: ~e" f)))

(define local-language<%>
  (interface () parse keywords interpret top-handler resource-handler apply-proc run))

;; 所有处理器都处理过之后剩下的东西: 一个值, 或者一个没有人回答的请求
;; (错误本身就是这样一个请求).
(define (final-result comp)
  (match comp
    [(Val v) v]
    [(FX _ (Exc msg)) (Exc msg)]
    [(FX _ action) (Exc (format "unhandled request: ~e" action))]))

(define base%
  (class* object% (local-language<%>)
    (super-new)

    (define/public (keywords) '(loop err))

    (define/public (parse s)
      (match s
        ['loop (Loop)]
        ['err  (Err)]
        [_ (error 'parse "can't parse ~e" s)]))

    (define/public (interpret exp)
      (match exp
        [(Loop) (printf "looping~n") (let forever () (forever))]
        [(Err)  (inExc "err")]
        [_ (error 'interpret "can't interpret ~e" exp)]))

    ;; 基础语言没有处理器.
    (define/public (top-handler comp) comp)
    (define/public (resource-handler comp) comp)

    (define/public (apply-proc f v) (not-a-procedure f))

    ;; P⟦P⟧ = 资源处理器与顶层处理器作用于 M⟦P⟧ 之后剩下的东西.
    (define/public (run s)
      (final-result (resource-handler (top-handler (interpret (parse s))))))))

;; (make-language m₁ ... mₙ) = (new (m₁ (... (mₙ base%)))), 与 ../base.rkt 相同.
(define (make-language . mixins)
  (new ((apply compose1 mixins) base%)))
