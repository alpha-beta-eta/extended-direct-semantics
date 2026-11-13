#lang racket/base
;; 基础语言 (论文图7): 只有两个程序, Loop (发散) 和 Err (报错).
;;
;; 一个 "语言" 在这里是一条记录 (结构体), 字段都是函数:
;;
;;   (keywords)                  该语言保留的关键字         [本移植新增]
;;   (parse s-exp)               具体语法 → 抽象语法       [本移植新增]
;;   (interpret exp env)         解释器 M : Expr → Env → C
;;   (admin comp resources)      管理者 admin : C × R → (V ⊕ E) × R
;;   (initial-resources)         初始资源 r₀
;;
;; 原文中的 "语言变换器" (language transformer) 是从模块到模块的函数.
;; 这里它是一个普通的函数
;;
;;   (fragment top prev) → 语言
;;
;; prev 是 *之前* 的语言, 对应原文的 InterpPrev / AdminPrev / ResPrev;
;; top 是 *完整* 的语言, 对应原文的 InterpTop / AdminTop. 片段返回 prev 的一个
;; 副本 (struct-copy), 只替换它扩展的那几个字段, 认不出的输入交给 prev.
;;
;; 原文中 InterpTop / AdminTop 是组合完毕之后才定义的全局变量 (先使用后定义).
;; 这里 top 是一个参数, 由 make-language 取不动点得到: 完整语言是
;;
;;   full = f₁(top, f₂(top, ... fₙ(top, base)))   其中 top = full.
;;
;; 这就是 Cook 与 Reddy 对继承的指称解释: 类是 "生成器" 的不动点,
;; 而 mixin 只是从生成器到生成器的函数. 这里把这一层直接写出来.
(require racket/match "../framework.rkt"
         (except-in "../base.rkt" language<%> base%))
(provide (struct-out language) base combine make-language run-program
         (all-from-out "../base.rkt"))

(struct language (keywords parse interpret admin initial-resources))

;; 句法 e ::= loop | err; 结构体 Loop, Err 与 ../base.rkt 共用.

(define base
  (language
   (λ () '(loop err))

   (λ (s)
     (match s
       ['loop (Loop)]
       ['err  (Err)]
       [_ (error 'parse "can't parse ~e" s)]))

   ;; M⟦Ω⟧ρ = ⊥,  M⟦err⟧ρ = inAC(inE(err))
   (λ (exp env)
     (match exp
       [(Loop) (printf "looping~n") (let forever () (forever))]
       [(Err)  (inExc "err")]
       [_ (error 'interpret "can't interpret ~e" exp)]))

   ;; admin(inV(v), r)           = (v, r)
   ;; admin(inFX(k, inE(err)), r) = (err, r)
   ;; 原代码在这里直接抛出 Racket 异常; 这里按图3的规格把错误作为结果返回.
   (λ (comp resources)
     (match comp
       [(Val v)          (answer v resources)]
       [(FX _ (Exc msg)) (answer (Exc msg) resources)]
       [_ (error 'admin "bad effect message: ~e" comp)]))

   ;; 资源是一张 名字 → 资源 的表; 基础语言没有任何资源.
   (λ () (hasheq))))

;; 把几个片段合成一个片段, 它们共享同一个 top:
;;
;;   (combine f₁ ... fₙ)(top, prev) = f₁(top, f₂(top, ... fₙ(top, prev)))
;;
;; 这对应 mixin 的复合 compose1. 它不关心 language 有哪些字段,
;; 所以 local/base.rkt 也用它.
(define ((combine . fragments) top prev)
  (foldr (λ (fragment prev) (fragment top prev)) prev fragments))

;; (make-language f₁ ... fₙ) = (combine f₁ ... fₙ)(top, base), top 为结果本身.
;;
;; top 在结果算出之前就要交给各个片段, 所以它是一个 "代理": 每个字段都是
;; 一个推迟到调用时才去查 full 的函数. 片段只在被调用时才用到 top, 那时
;; full 早已算好. (letrec 保证了这一点: 在 full 定义之前调用 top 会报错.)
(define (make-language . fragments)
  (letrec ([top (language
                 (λ ()    ((language-keywords full)))
                 (λ (s)   ((language-parse full) s))
                 (λ (e ρ) ((language-interpret full) e ρ))
                 (λ (c r) ((language-admin full) c r))
                 (λ ()    ((language-initial-resources full))))]
           [full ((apply combine fragments) top base)])
    full))

;; P⟦P⟧ = admin(M⟦P⟧∅, r₀)
(define (run-program lang s)
  ((language-admin lang)
   ((language-interpret lang) ((language-parse lang) s) empty-env)
   ((language-initial-resources lang))))
