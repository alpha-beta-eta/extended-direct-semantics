#lang racket/base
;; 传值 λ 记号的语言片段 (论文图8).
;;
;;   语法: e ::= x | (lambda (x) e) | (e e)
;;   值:   V = inP(V → C) ⊕ ...
(require racket/match "../framework.rkt" "base.rkt"
         (except-in "../cbv.rkt" cbv-mixin))
(provide cbv-fragment (all-from-out "../cbv.rkt"))

;; 值与动作与 ../cbv.rkt 共用, 抽象语法在 ../syntax.rkt; 这里只有片段本身.

(define (cbv-fragment top prev)
  (define interpret (language-interpret top))
  (struct-copy
   language prev
   ;; M⟦x⟧ρ = inV(ρ(x)),  x ∉ dom ρ 时为 err
   ;; M⟦λx.e⟧ρ = inV(inP(λd. M⟦e⟧ρ[x/d]))
   ;; M⟦(e₁ e₂)⟧ρ = handler(M⟦e₁⟧ρ)(λf. handler(M⟦e₂⟧ρ)(λa.
   ;;                 case f of inP(g) ⇒ g(a) | g ⇒ err))
   [interpret
    (λ (exp env)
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
        [_ ((language-interpret prev) exp env)]))]))
