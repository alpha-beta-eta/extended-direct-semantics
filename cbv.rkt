#lang racket/base
;; 传值 λ 记号的语言片段 (论文图8).
;;
;;   语法: e ::= x | (lambda (x) e) | (e e)
;;   值:   V = inP(V → C) ⊕ ...
(require racket/class racket/match "framework.rkt" "base.rkt")
(provide cbv-mixin (struct-out Proc))

;; 新的值: 过程, 即从值到计算的函数
(struct Proc (f))

(define cbv-mixin
  (mixin (language<%>) ()
    (super-new)

    ;; M⟦x⟧ρ = inV(ρ(x)),  x ∉ dom ρ 时为 err
    ;; M⟦λx.e⟧ρ = inV(inP(λd. M⟦e⟧ρ[x/d]))
    ;; M⟦(e₁ e₂)⟧ρ = handler(M⟦e₁⟧ρ)(λf. handler(M⟦e₂⟧ρ)(λa.
    ;;                 case f of inP(g) ⇒ g(a) | g ⇒ err))
    (define/override (interpret exp env)
      (match exp
        [(Var x) (lookup env x)]
        [(Lam x body)
         (inVal (Proc (λ (v) (interpret body (extend env x v)))))]
        [(App e1 e2)
         (handle* ([f (interpret e1 env)]
                   [a (interpret e2 env)])
           (match f
             [(Proc g) (g a)]
             [_ (inExc (format "app: not a procedure: ~e" f))]))]
        [_ (super interpret exp env)]))))
