#lang racket/base
;; 传值 λ 记号的语言片段 (论文图8).
;;
;;   语法: e ::= x | (lambda (x) e) | (e e)
;;   值:   V = inP(V → C) ⊕ ...
(require racket/class racket/match "framework.rkt" "base.rkt")
(provide cbv-mixin
         (struct-out Var) (struct-out Lam) (struct-out App)
         (struct-out Proc))

;; 抽象语法
(struct Var (x) #:transparent)
(struct Lam (x body) #:transparent)
(struct App (rator rand) #:transparent)

;; 新的值: 过程, 即从值到计算的函数
(struct Proc (f))

(define cbv-mixin
  (mixin (language<%>) ()
    (super-new)

    (define/override (keywords) (cons 'lambda (super keywords)))

    ;; 变量和应用没有专属的关键字, 所以必须避开 *完整* 语言的全部关键字,
    ;; 否则 (add1 5) 会被误读为应用. 这正是 (keywords) 存在的理由:
    ;; 有了它, mixin 的组合顺序依然无关紧要.
    (define (keyword? s) (and (symbol? s) (memq s (keywords)) #t))

    (define/override (parse s)
      (match s
        [(? symbol? x) #:when (not (keyword? x)) (Var x)]
        [`(lambda (,(? symbol? x)) ,body) (Lam x (parse body))]
        [(list f a) #:when (not (keyword? f)) (App (parse f) (parse a))]
        [_ (super parse s)]))

    ;; M⟦x⟧ρ = inV(ρ(x))
    ;; M⟦λx.e⟧ρ = inV(inP(λd. M⟦e⟧ρ[x/d]))
    ;; M⟦(e₁ e₂)⟧ρ = handler(M⟦e₁⟧ρ)(λf. handler(M⟦e₂⟧ρ)(λa.
    ;;                 case f of inP(g) ⇒ g(a) | g ⇒ err))
    (define/override (interpret exp env)
      (match exp
        [(Var x) (inVal (lookup env x))]
        [(Lam x body)
         (inVal (Proc (λ (v) (interpret body (extend env x v)))))]
        [(App e1 e2)
         (handle* ([f (interpret e1 env)]
                   [a (interpret e2 env)])
           (match f
             [(Proc g) (g a)]
             [_ (inExc (format "app: not a procedure: ~e" f))]))]
        [_ (super interpret exp env)]))))
