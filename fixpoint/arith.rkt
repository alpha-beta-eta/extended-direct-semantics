#lang racket/base
;; 算术的语言片段 (论文图12).
;;
;;   语法: e ::= n | (add1 e) | (sub1 e)
;;   值:   V = inN(N⊥) ⊕ ...
(require racket/match "../framework.rkt" "base.rkt"
         (except-in "../arith.rkt" arith-mixin))
(provide arith-fragment (all-from-out "../arith.rkt"))

;; 抽象语法, 值与动作都与 ../arith.rkt 共用; 这里只有片段本身.

;; parse, interpret 取自 *完整* 语言 top, 递归调用走它们;
;; 认不出的输入交给 prev.
(define (arith-fragment top prev)
  (define parse     (language-parse top))
  (define interpret (language-interpret top))
  (struct-copy
   language prev
   [keywords (λ () (list* 'add1 'sub1 ((language-keywords prev))))]

   [parse
    (λ (s)
      (match s
        [(? exact-integer? n) (Int n)]
        [`(add1 ,e) (Add1 (parse e))]
        [`(sub1 ,e) (Sub1 (parse e))]
        [_ ((language-parse prev) s)]))]

   ;; M⟦⌜n⌝⟧ρ = inV(inN(n))
   ;; M⟦(add1 e)⟧ρ = handler(M⟦e⟧ρ)(λm. case m of inN(n) ⇒ inV(inN(n+1)) | m ⇒ err)
   [interpret
    (λ (exp env)
      (match exp
        [(Int n)  (inVal (Num n))]
        [(Add1 e) (handle (interpret e env) (op add1 'add1))]
        [(Sub1 e) (handle (interpret e env) (op sub1 'sub1))]
        [_ ((language-interpret prev) exp env)]))]))

;; 把 Racket 的数值函数提升为一个消费者 V → C.
(define ((op f name) v)
  (match v
    [(Num n) (inVal (Num (f n)))]
    [_ (inExc (format "~a: not a number: ~e" name v))]))
