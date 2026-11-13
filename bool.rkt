#lang racket/base
;; 布尔值的语言片段. 论文说它 "因篇幅原因被省略了"; 这里按图5补上.
;;
;;   语法: e ::= #t | #f | (if e e e) | (zero? e)
;;   值:   V = inB(T⊥) ⊕ ...
;;
;; zero? 要识别 arith.rkt 中的数, 所以本模块依赖 arith.rkt 的 Num 结构体;
;; 但作为语言变换器, 它并不要求 arith-mixin 出现在组合链中
;; (没有算术时, 任何值都不是数, zero? 总是报错).
(require racket/class racket/match "framework.rkt" "base.rkt"
         (only-in "arith.rkt" Num))
(provide bool-mixin
         (struct-out Bool) (struct-out If) (struct-out IsZero)
         (struct-out Truth))

;; 抽象语法
(struct Bool (b) #:transparent)
(struct If (test then else) #:transparent)
(struct IsZero (e) #:transparent)

;; 新的值: 真值
(struct Truth (b) #:transparent)

(define bool-mixin
  (mixin (language<%>) ()
    (super-new)

    (define/override (keywords) (list* 'if 'zero? (super keywords)))

    (define/override (parse s)
      (match s
        [(? boolean? b) (Bool b)]
        [`(if ,c ,t ,e) (If (parse c) (parse t) (parse e))]
        [`(zero? ,e) (IsZero (parse e))]
        [_ (super parse s)]))

    ;; M⟦if e₁ e₂ e₃⟧ρ = handler(M⟦e₁⟧ρ)(λt. case t of
    ;;                     inB(true) ⇒ M⟦e₂⟧ρ | inB(false) ⇒ M⟦e₃⟧ρ | f ⇒ err)
    (define/override (interpret exp env)
      (match exp
        [(Bool b) (inVal (Truth b))]
        [(If c t e)
         (handle (interpret c env)
                 (match-lambda
                   [(Truth #t) (interpret t env)]
                   [(Truth #f) (interpret e env)]
                   [v (inExc (format "if: not a boolean: ~e" v))]))]
        [(IsZero e)
         (handle (interpret e env)
                 (match-lambda
                   [(Num n) (inVal (Truth (zero? n)))]
                   [v (inExc (format "zero?: not a number: ~e" v))]))]
        [_ (super interpret exp env)]))))
