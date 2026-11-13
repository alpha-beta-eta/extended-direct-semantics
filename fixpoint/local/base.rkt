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
;; 计算, forward, final-result 与 not-a-procedure 都与 ../../local/base.rkt 共用.
;; 一个语言是一条记录, 字段都是函数:
;;
;;   (keywords)           保留的关键字
;;   (parse s-exp)        具体语法 → 抽象语法
;;   (interpret exp)      解释器 M : Expr → C      (没有环境!)
;;   (top-handler comp)   安装在整个程序外面的处理器, C → C
;;   (resource-handler comp)
;;                        安装在 top-handler *外面* 的处理器, C → C. 它们在
;;                        handle-con 之外, 所以它们的状态不被延续捕获, 相当于
;;                        原框架中管理者手里的全局资源 (见 store.rkt).
;;   (apply-proc f v)     把过程值 f 应用于 *已经算好的* 值 v. 传值片段的应用
;;                        与 control.rkt 的 catch 都用它; 不同的调用约定对它有
;;                        不同的实现 (传名时要先把 v 包成 thunk)
;;
;; 语言片段与上一层目录中一样, 是函数 (fragment top prev) → 语言, 由
;; make-language 叠在 base 上并取不动点; combine 直接取自 ../base.rkt.
(require racket/match
         (only-in "../base.rkt" combine)
         (except-in "../../local/base.rkt" local-language<%> base% make-language))
(provide (all-from-out "../../local/base.rkt")   ; forward, final-result, Val, FX, ...
         (struct-out language) base
         combine make-language run-program)

(struct language (keywords parse interpret top-handler resource-handler apply-proc))

(define base
  (language
   (λ () '(loop err))

   (λ (s)
     (match s
       ['loop (Loop)]
       ['err  (Err)]
       [_ (error 'parse "can't parse ~e" s)]))

   (λ (exp)
     (match exp
       [(Loop) (printf "looping~n") (let forever () (forever))]
       [(Err)  (inExc "err")]
       [_ (error 'interpret "can't interpret ~e" exp)]))

   ;; 基础语言没有处理器.
   (λ (comp) comp)
   (λ (comp) comp)

   (λ (f v) (not-a-procedure f))))

;; 完整语言 full = (combine f ...)(top, base), 其中 top = full.
;; top 是一个代理, 每个字段都推迟到调用时才去查 full.
(define (make-language . fragments)
  (letrec ([top (language
                 (λ ()    ((language-keywords full)))
                 (λ (s)   ((language-parse full) s))
                 (λ (e)   ((language-interpret full) e))
                 (λ (c)   ((language-top-handler full) c))
                 (λ (c)   ((language-resource-handler full) c))
                 (λ (f v) ((language-apply-proc full) f v)))]
           [full ((apply combine fragments) top base)])
    full))

;; P⟦P⟧ = 资源处理器与顶层处理器作用于 M⟦P⟧ 之后剩下的东西.
(define (run-program lang s)
  (final-result
   ((language-resource-handler lang)
    ((language-top-handler lang)
     ((language-interpret lang) ((language-parse lang) s))))))
