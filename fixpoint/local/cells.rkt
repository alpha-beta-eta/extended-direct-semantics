#lang racket/base
;; 变量是存储中的单元: (addr x), (set! x e), M⟦x⟧ = M⟦(deref (addr x))⟧.
;; 无 mixin 版本, 说明见 ../../local/cells.rkt. 本片段依赖 store-fragment.
(require racket/match "base.rkt"
         (only-in "lambda.rkt" lambda-syntax Var Var? Lam Lam? App App? Proc Proc?
                  ClosureReq)
         (only-in "store.rkt" Deref SetRef)
         (except-in "../../local/cells.rkt" cell-mixin))
(provide cell-fragment (all-from-out "../../local/cells.rkt"))

;; 句法, 值, 动作与处理器都与 ../../local/cells.rkt 共用; 这里只有片段本身.

(define (cell-semantics top prev)
  (define parse      (language-parse top))
  (define interpret  (language-interpret top))
  (define apply-proc (language-apply-proc top))
  (struct-copy
   language prev
   [keywords (λ () (list* 'addr 'set! ((language-keywords prev))))]

   [parse
    (λ (s)
      (match s
        [`(addr ,(? symbol? x)) (Addr x)]
        [`(set! ,(? symbol? x) ,e) (SetVar x (parse e))]
        [_ ((language-parse prev) s)]))]

   [interpret
    (λ (exp)
      (match exp
        [(Addr x)     (inAC (AddrReq x))]
        [(Var x)      (interpret (Deref (Addr x)))]
        [(SetVar x e) (interpret (SetRef (Addr x) e))]
        [(Lam x body) (inAC (ClosureReq x (λ () (interpret body))))]
        [(App e1 e2)
         (handle* ([f (interpret e1)] [a (interpret e2)])
           (apply-proc f a))]
        [_ ((language-interpret prev) exp)]))]

   [apply-proc
    (λ (f v)
      (match f
        [(Proc g) (g v)]
        [_ ((language-apply-proc prev) f v)]))]

   ;; 顶层没有变量被绑定.
   [top-handler
    (λ (comp) ((language-top-handler prev) (handle-addr (hasheq) comp)))]))

(define cell-fragment (combine cell-semantics lambda-syntax))
