#lang racket/base
;; 变量是存储中的单元 (Kiselyov《Higher-order Programming is an Effect》):
;;
;;   "Bound variables are essentially single-assignment reference cells
;;    allocated in first-class storage."
;;
;; 句法与 lambda.rkt 相同, 另加两个构造:
;;
;;   e ::= x | (lambda (x) e) | (e e) | (addr x) | (set! x e)
;;
;; lambda.rkt 的 lexical-mixin 中, 闭包的处理器把变量映射到 *值*, 变量请求
;; 由它直接回答. 这里把这一步拆成两步, 正像编译后的代码那样:
;;
;;   1. 名字解析. (addr x) 发出 (AddrReq x), 由最近的闭包处理器 handle-addr
;;      回答 x 的 *位置*. 环境只是 名字 → 位置, 是一张符号表.
;;   2. 取值. 位置交给 store.rkt 的 Der 请求, 由 handle-store 回答.
;;
;; 于是 M⟦x⟧ = M⟦(deref (addr x))⟧: 变量引用就是 C 的 *&x. 变量与 ref 共用
;; 同一个存储, 同一个 Der 请求, 同一个处理器. 应用一个过程就是在存储中分配
;; 一个单元 (Ref 请求), 再在闭包的符号表中把形参绑定到它.
;;
;; 没有 set! 时, 变量单元只在分配时写入一次, 即单次赋值; 加上 set! 就得到
;; Scheme 的可变变量, 而且不需要任何新的请求: (set! x e) = (setref! (addr x) e).
;; 这正是 R⁵RS 指称语义的结构: 环境 Ide → L, 存储 L → E.
;;
;; 本片段依赖 store-mixin (变量的取值和分配都要它回答).
(require racket/class racket/match "base.rkt"
         (only-in "lambda.rkt" lambda-syntax-mixin
                  Var Var? Lam Lam? App App? Proc Proc?
                  ClosureReq ClosureReq?)
         (only-in "store.rkt" Deref SetRef Loc Loc? Ref))
(provide cell-mixin handle-addr
         (struct-out Addr) (struct-out SetVar) (struct-out AddrReq))

;; 抽象语法
(struct Addr (x) #:transparent)            ; (addr x)
(struct SetVar (x e) #:transparent)        ; (set! x e)

;; 新的动作: x 在哪里?
(struct AddrReq (x) #:transparent)

;; handleAddr env (Req (AddrReq x) k)        = handleAddr env (k (env x))
;; handleAddr env (Req (ClosureReq x body) k) =
;;   handleAddr env (k (Proc (λv. ask (Ref v) >>= λl. handleAddr env[x ↦ l] body)))
;;
;; 与 handle-var/lexical 只差一处: 实参先被放进存储, 符号表记下它的位置.
(define (handle-addr env comp)
  (define (again c) (handle-addr env c))
  (match comp
    [(Val _) comp]
    [(FX k (AddrReq x))
     (if (hash-has-key? env x)
         (again (k (hash-ref env x)))
         (inExc (format "unbound variable: ~a" x)))]
    [(FX k (ClosureReq x body))
     (again
      (k (Proc (λ (v)
                 (handle (inAC (Ref v))
                         (λ (l) (handle-addr (hash-set env x l) (body))))))))]
    [(FX k action) (forward again k action)]))

(define cell-semantics
  (mixin (local-language<%>) ()
    (super-new)

    (define/override (keywords) (list* 'addr 'set! (super keywords)))

    (define/override (parse s)
      (match s
        [`(addr ,(? symbol? x)) (Addr x)]
        [`(set! ,(? symbol? x) ,e) (SetVar x (parse e))]
        [_ (super parse s)]))

    (define/override (interpret exp)
      (match exp
        [(Addr x)     (inAC (AddrReq x))]
        [(Var x)      (interpret (Deref (Addr x)))]
        [(SetVar x e) (interpret (SetRef (Addr x) e))]
        [(Lam x body) (inAC (ClosureReq x (λ () (interpret body))))]
        [(App e1 e2)
         (handle* ([f (interpret e1)] [a (interpret e2)])
           (apply-proc f a))]
        [_ (super interpret exp)]))

    (define/override (apply-proc f v)
      (match f
        [(Proc g) (g v)]
        [_ (super apply-proc f v)]))

    ;; 顶层没有变量被绑定.
    (define/override (top-handler comp)
      (super top-handler (handle-addr (hasheq) comp)))))

(define cell-mixin (compose1 cell-semantics lambda-syntax-mixin))
