#lang racket/base
;; 算术的语言片段 (论文图12).
;;
;;   语法: e ::= n | (add1 e) | (sub1 e)
;;   值:   V = inN(N⊥) ⊕ ...
(require racket/class racket/match "framework.rkt" "base.rkt")
(provide arith-mixin
         (struct-out Int) (struct-out Add1) (struct-out Sub1)
         (struct-out Num))

;; 抽象语法
(struct Int (n) #:transparent)
(struct Add1 (e) #:transparent)
(struct Sub1 (e) #:transparent)

;; 新的值: 数
(struct Num (n) #:transparent)

(define arith-mixin
  (mixin (language<%>) ()
    (super-new)

    (define/override (keywords) (list* 'add1 'sub1 (super keywords)))

    (define/override (parse s)
      (match s
        [(? exact-integer? n) (Int n)]
        [`(add1 ,e) (Add1 (parse e))]
        [`(sub1 ,e) (Sub1 (parse e))]
        [_ (super parse s)]))

    ;; M⟦⌜n⌝⟧ρ = inV(inN(n))
    ;; M⟦(add1 e)⟧ρ = handler(M⟦e⟧ρ)(λm. case m of inN(n) ⇒ inV(inN(n+1)) | m ⇒ err)
    (define/override (interpret exp env)
      (match exp
        [(Int n)  (inVal (Num n))]
        [(Add1 e) (handle (interpret e env) (op add1 'add1))]
        [(Sub1 e) (handle (interpret e env) (op sub1 'sub1))]
        [_ (super interpret exp env)]))))

;; 把 Racket 的数值函数提升为一个消费者 V → C.
(define ((op f name) v)
  (match v
    [(Num n) (inVal (Num (f n)))]
    [_ (inExc (format "~a: not a number: ~e" name v))]))
