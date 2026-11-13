#lang racket/base
;; 基础语言 (论文图7): 只有两个程序, Loop (发散) 和 Err (报错).
;;
;; 一个 "语言" 在这里是一个 Racket 类, 它有以下方法:
;;
;;   (parse s-exp)               具体语法 → 抽象语法       [本移植新增]
;;   (keywords)                  该语言保留的关键字         [本移植新增]
;;   (interpret exp env)         解释器 M : Expr → Env → C
;;   (admin comp resources)      管理者 admin : C × R → (V ⊕ E) × R
;;   (initial-resources)         初始资源 r₀
;;   (run s-exp)                 程序的意义函数 P
;;
;; 原文中的 "语言变换器" (language transformer) 是从模块到模块的函数,
;; 这里则是从类到类的函数, 即 mixin. 关键之处在于:
;;
;;   - 在片段内部直接调用 (interpret ...) / (admin ...) 是动态分派的,
;;     它调用的是 *完整* 语言的方法, 对应原文的 InterpTop / AdminTop;
;;   - (super interpret ...) / (super admin ...) 调用 *之前* 的语言,
;;     对应原文的 InterpPrev / AdminPrev.
;;
;; 于是原文中那两个在组合完毕之后才定义的全局变量就不再需要了.
(require racket/class racket/match "framework.rkt")
(provide language<%> base% make-language (struct-out Loop) (struct-out Err))

(define language<%>
  (interface () parse keywords interpret admin initial-resources run))

;; Syntax: e ::= loop | err
(struct Loop () #:transparent)
(struct Err () #:transparent)

(define base%
  (class* object% (language<%>)
    (super-new)

    (define/public (keywords) '(loop err))

    (define/public (parse s)
      (match s
        ['loop (Loop)]
        ['err  (Err)]
        [_ (error 'parse "can't parse ~e" s)]))

    ;; M⟦Ω⟧ρ = ⊥,  M⟦err⟧ρ = inAC(inE(err))
    (define/public (interpret exp env)
      (match exp
        [(Loop) (printf "looping~n") (let forever () (forever))]
        [(Err)  (inExc "err")]
        [_ (error 'interpret "can't interpret ~e" exp)]))

    ;; admin(inV(v), r)           = (v, r)
    ;; admin(inFX(k, inE(err)), r) = (err, r)
    ;; 原代码在这里直接抛出 Racket 异常; 这里按图3的规格把错误作为结果返回.
    (define/public (admin comp resources)
      (match comp
        [(Val v)          (answer v resources)]
        [(FX _ (Exc msg)) (answer (Exc msg) resources)]
        [_ (error 'admin "bad effect message: ~e" comp)]))

    ;; 资源是一张 名字 → 资源 的表; 基础语言没有任何资源.
    (define/public (initial-resources) (hasheq))

    ;; P⟦P⟧ = admin(M⟦P⟧∅, r₀)
    (define/public (run s)
      (admin (interpret (parse s) empty-env) (initial-resources)))))

;; (make-language m₁ ... mₙ) = (new (m₁ (... (mₙ base%)))),
;; 即在 base% 上依次叠上各个语言变换器.
(define (make-language . mixins)
  (new ((apply compose1 mixins) base%)))
