#lang racket/base
;; catch 和 throw 的语言片段 (论文图6, 图9).
;;
;;   语法: e ::= (catch x e) | (throw x e)
;;   值:   V = inK(V → C) ⊕ ...
;;   动作: A = inCon((V → C) → C) ⊕ ...
;;
;; 关键观察: 效应消息抵达管理者时, 它的句柄 k 恰好就是 "其余的计算",
;; 也就是当前延续. 所以第一级延续不需要把整个语义改写为延续传递风格.
(require racket/match "../framework.rkt" "base.rkt"
         (except-in "../control.rkt" control-mixin))
(provide control-fragment (all-from-out "../control.rkt"))

;; 抽象语法, 值与动作都与 ../control.rkt 共用; 这里只有片段本身.

(define (control-fragment top prev)
  (define parse     (language-parse top))
  (define interpret (language-interpret top))
  (define admin     (language-admin top))
  (struct-copy
   language prev
   [keywords (λ () (list* 'catch 'throw ((language-keywords prev))))]

   [parse
    (λ (s)
      (match s
        [`(catch ,(? symbol? x) ,e) (Catch x (parse e))]
        [`(throw ,(? symbol? x) ,e) (Throw x (parse e))]
        [_ ((language-parse prev) s)]))]

   ;; M⟦catch x e⟧ρ = inAC(inCon(λk. handler(M⟦e⟧ρ[x/inK(k)])(k)))
   ;; M⟦throw x e⟧ρ = handler(M⟦e⟧ρ)(λv. case ρ(x) of
   ;;                   inK(k) ⇒ inAC(inCon(λk'. k(v))) | k ⇒ err)
   [interpret
    (λ (exp env)
      (match exp
        [(Catch x body)
         (inAC (Con (λ (k) (handle (interpret body (extend env x (K k))) k))))]
        [(Throw x e)
         (handle* ([v (interpret e env)]
                   [kv (lookup env x)])
           (match kv
             [(K k) (inAC (Con (λ (_current-k) (k v))))] ; 丢弃当前延续
             [other (inExc (format "throw: not a continuation: ~e" other))]))]
        [_ ((language-interpret prev) exp env)]))]

   ;; admin(inFX(k, inCon(f)), r) = admin(f(k), r)
   [admin
    (λ (comp resources)
      (match comp
        [(FX k (Con receiver)) (admin (receiver k) resources)]
        [_ ((language-admin prev) comp resources)]))]))
