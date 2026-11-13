#lang racket/base
;; 布尔值的语言片段. 论文说它 "因篇幅原因被省略了"; 这里按图5补上.
;;
;;   语法: e ::= #t | #f | (if e e e) | (zero? e)
;;   值:   V = inB(T⊥) ⊕ ...
;;
;; zero? 要识别 arith.rkt 中的数, 所以本模块依赖 arith.rkt 的 Num 结构体;
;; 但作为语言变换器, 它并不要求 arith-fragment 出现在组合中
;; (没有算术时, 任何值都不是数, zero? 总是报错).
(require racket/match "../framework.rkt" "base.rkt"
         (only-in "../arith.rkt" Num)
         (except-in "../bool.rkt" bool-mixin))
(provide bool-fragment (all-from-out "../bool.rkt"))

;; 抽象语法, 值与动作都与 ../bool.rkt 共用; 这里只有片段本身.

(define (bool-fragment top prev)
  (define parse     (language-parse top))
  (define interpret (language-interpret top))
  (struct-copy
   language prev
   [keywords (λ () (list* 'if 'zero? ((language-keywords prev))))]

   [parse
    (λ (s)
      (match s
        [(? boolean? b) (Bool b)]
        [`(if ,c ,t ,e) (If (parse c) (parse t) (parse e))]
        [`(zero? ,e) (IsZero (parse e))]
        [_ ((language-parse prev) s)]))]

   ;; M⟦if e₁ e₂ e₃⟧ρ = handler(M⟦e₁⟧ρ)(λt. case t of
   ;;                     inB(true) ⇒ M⟦e₂⟧ρ | inB(false) ⇒ M⟦e₃⟧ρ | f ⇒ err)
   [interpret
    (λ (exp env)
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
        [_ ((language-interpret prev) exp env)]))]))
