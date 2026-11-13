#lang racket/base
;; 引用单元的语言片段 (论文图4, 图13, 图14).
;;
;;   语法: e ::= (ref e) | (deref e) | (setref! e e)
;;   值:   V = inL(L⊥) ⊕ ...
;;   动作: A = inRef(V) ⊕ inDer(L⊥) ⊕ inSet(L⊥ ⊗ V) ⊕ ...
;;   资源: R = Sto × ...,   Sto = L⊥ ⇀ V
;;
;; 存储是由管理者掌管的全局资源; 程序句法成分只能通过效应消息向它提出请求.
(require racket/class racket/match "framework.rkt" "base.rkt")
(provide store-mixin
         (struct-out MkRef) (struct-out Deref) (struct-out SetRef)
         (struct-out Loc) (struct-out Ref) (struct-out Der) (struct-out Set))

;; 抽象语法
(struct MkRef (e) #:transparent)
(struct Deref (e) #:transparent)
(struct SetRef (loc e) #:transparent)

;; 新的值: 位置
(struct Loc (l) #:transparent)

;; 新的动作: 分配, 解引用, 更新
(struct Ref (v) #:transparent)
(struct Der (l) #:transparent)
(struct Set (l v) #:transparent)

(define store-mixin
  (mixin (language<%>) ()
    (super-new)

    (define/override (keywords) (list* 'ref 'deref 'setref! (super keywords)))

    (define/override (parse s)
      (match s
        [`(ref ,e) (MkRef (parse e))]
        [`(deref ,e) (Deref (parse e))]
        [`(setref! ,l ,e) (SetRef (parse l) (parse e))]
        [_ (super parse s)]))

    (define/override (interpret exp env)
      (match exp
        [(MkRef e)
         (handle (interpret e env) (λ (v) (inAC (Ref v))))]
        [(Deref e)
         (handle (interpret e env)
                 (match-lambda
                   [(Loc l) (inAC (Der l))]
                   [v (inExc (format "deref: not a location: ~e" v))]))]
        [(SetRef e1 e2)
         (handle* ([l (interpret e1 env)]
                   [v (interpret e2 env)])
           (match l
             [(Loc l) (inAC (Set l v))]
             [_ (inExc (format "setref!: not a location: ~e" l))]))]
        [_ (super interpret exp env)]))

    ;; admin(inFX(k, inRef(v)), r)   = admin(k(inL(new r)), extend(r, new r, v))
    ;; admin(inFX(k, inSet(l, v)), r) = admin(k(l), extend(r, l, v))
    ;; admin(inFX(k, inDer(l)), r)   = admin(k(lookup(r, l)), r)
    (define/override (admin comp resources)
      (define store (hash-ref resources 'store))
      (define (with-store s) (hash-set resources 'store s))
      (match comp
        [(FX k (Ref v))
         (define l (hash-count store))   ; 新位置; 位置从不回收
         (admin (k (Loc l)) (with-store (hash-set store l v)))]
        [(FX k (Der l))
         (admin (k (hash-ref store l)) resources)]
        [(FX k (Set l v))
         (admin (k (Loc l)) (with-store (hash-set store l v)))]
        [_ (super admin comp resources)]))

    ;; 资源列表的新分量: 一个空存储 (位置 → 值)
    (define/override (initial-resources)
      (hash-set (super initial-resources) 'store (hasheqv)))))
