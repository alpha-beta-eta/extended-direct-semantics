#lang racket/base
;; λ 演算的三个片段 (《Having an Effect》"第一级函数" 两节与 edlsng.ml).
;; 它们的句法相同, 都是
;;
;;   e ::= x | (lambda (x) e) | (e e)
;;
;; 区别只在于如何 *处理* 变量请求. 解释器没有环境: 变量 x 的意义就是请求
;; (VarReq x), 即 "向上下文询问 x 的值". 环境只存在于回答这一请求的处理器中.
;;
;;   dynamic-mixin   动态作用域: λ 是纯的, 应用时用只含形参的处理器包住函数体;
;;                   函数体中的其他变量请求逃出去, 由 *调用处* 的处理器回答.
;;   lexical-mixin   词法作用域, 传值: λ 是一个效应 (ClosureReq), 由最近的
;;                   handle-var 回答, 它把自己的整个环境交给函数体的处理器.
;;                   闭包回答函数体的所有变量请求, 因而闭包的应用是纯的.
;;   cbn-mixin       词法作用域, 传名: 变量绑定的不是值而是一个闭合的计算;
;;                   应用 (e₁ e₂) 也要向上下文索取环境, 以把 e₂ 闭合成 thunk.
;;
;; 这三个片段互斥 (它们解析同样的句法), 一个语言只选其中一个.
(require racket/class racket/match "base.rkt"
         (only-in "../cbv.rkt" Var Var? Lam Lam? App App? Proc Proc?))
(provide dynamic-mixin lexical-mixin cbn-mixin
         lambda-syntax-mixin            ; 供 cells.rkt 使用
         handle-var/dynamic handle-var/lexical handle-var/cbn
         (all-from-out "../cbv.rkt")
         (struct-out VarReq) (struct-out ClosureReq) (struct-out ThunkReq)
         (struct-out Thunk))

;; 新的动作. ClosureReq 与 ThunkReq 中的 body 是一个 Racket thunk, 因为解释
;; 它要推迟到过程被应用 (或 thunk 被引用) 的时候 (它可能是 loop).
(struct VarReq (x) #:transparent)          ; x 的值是什么?
(struct ClosureReq (x body))                ; 请把 λx.body 闭合成一个过程
(struct ThunkReq (body))                    ; 请把 body 闭合成一个 thunk (仅传名)

;; 新的值 (仅传名): 一个闭合的, 尚未求值的计算
(struct Thunk (force))

;; 共同的部分: 句法. 三种语义 (以及 cells.rkt) 都叠在它上面.
(define lambda-syntax-mixin
  (mixin (local-language<%>) ()
    (super-new)

    (define/override (keywords) (cons 'lambda (super keywords)))

    (define (keyword? s) (and (symbol? s) (memq s (keywords)) #t))

    (define/override (parse s)
      (match s
        [(? symbol? x) #:when (not (keyword? x)) (Var x)]
        ;; 形参不检查是否为关键字: (lambda (add1) e) 可以解析, 但 e 中的 add1
        ;; 仍读作算术, 引用不到形参. catch 绑定的 x 也是如此. 有意不拒绝.
        [`(lambda (,(? symbol? x)) ,body) (Lam x (parse body))]
        [(list f a) #:when (not (keyword? f)) (App (parse f) (parse a))]
        [_ (super parse s)]))))

;; ===========================================================================
;; 动态作用域
;;
;;   lam v body = Done . DCFun $ \x -> handleVarD [(v,x)] body
(define (handle-var/dynamic env comp)
  (define (again c) (handle-var/dynamic env c))
  (match comp
    [(Val _) comp]
    [(FX k (VarReq x)) #:when (hash-has-key? env x)
     (again (k (hash-ref env x)))]
    [(FX k action) (forward again k action)]))

(define dynamic-semantics
  (mixin (local-language<%>) ()
    (super-new)

    (define/override (interpret exp)
      (match exp
        [(Var x) (inAC (VarReq x))]
        [(Lam x body)
         (inVal (Proc (λ (v) (handle-var/dynamic (hasheq x v) (interpret body)))))]
        [(App e1 e2)
         (handle* ([f (interpret e1)] [a (interpret e2)])
           (apply-proc f a))]
        [_ (super interpret exp)]))

    (define/override (apply-proc f v)
      (match f
        [(Proc g) (g v)]
        [_ (super apply-proc f v)]))))

;; ===========================================================================
;; 词法作用域, 传值
;;
;;   handleVar env (Req (ReqVar v) k)         = handleVar env (k (env v))
;;   handleVar env (Req (ReqClosure v body) k) =
;;     handleVar env (k (DCFun (\x -> handleVar ((v,x):env) body)))
(define (handle-var/lexical env comp)
  (define (again c) (handle-var/lexical env c))
  (match comp
    [(Val _) comp]
    [(FX k (VarReq x))
     (if (hash-has-key? env x)
         (again (k (hash-ref env x)))
         (inExc (format "unbound variable: ~a" x)))]
    [(FX k (ClosureReq x body))
     (again (k (Proc (λ (v) (handle-var/lexical (hash-set env x v) (body))))))]
    [(FX k action) (forward again k action)]))

(define lexical-semantics
  (mixin (local-language<%>) ()
    (super-new)

    (define/override (interpret exp)
      (match exp
        [(Var x) (inAC (VarReq x))]
        [(Lam x body) (inAC (ClosureReq x (λ () (interpret body))))]
        [(App e1 e2)
         (handle* ([f (interpret e1)] [a (interpret e2)])
           (apply-proc f a))]
        [_ (super interpret exp)]))

    (define/override (apply-proc f v)
      (match f
        [(Proc g) (g v)]
        [_ (super apply-proc f v)]))

    ;; 顶层没有变量被绑定: handleVar [].
    (define/override (top-handler comp)
      (super top-handler (handle-var/lexical (hasheq) comp)))))

;; ===========================================================================
;; 词法作用域, 传名
;;
;; 环境把变量映射到 Thunk. 回答 x 的请求就是在原地 *运行* 那个 thunk,
;; 再把它的值交给句柄; 每次引用都重新求值 (传名, 不是传需).
(define (handle-var/cbn env comp)
  (define (again c) (handle-var/cbn env c))
  (match comp
    [(Val _) comp]
    [(FX k (VarReq x))
     (if (hash-has-key? env x)
         (again (handle ((Thunk-force (hash-ref env x))) k))
         (inExc (format "unbound variable: ~a" x)))]
    [(FX k (ClosureReq x body))
     (again (k (Proc (λ (t) (handle-var/cbn (hash-set env x t) (body))))))]
    [(FX k (ThunkReq body))
     (again (k (Thunk (λ () (handle-var/cbn env (body))))))]
    [(FX k action) (forward again k action)]))

(define cbn-semantics
  (mixin (local-language<%>) ()
    (super-new)

    ;; 应用不经过 apply-proc: 交给过程的是闭合的实参 t, 不是一个值.
    (define/override (interpret exp)
      (match exp
        [(Var x) (inAC (VarReq x))]
        [(Lam x body) (inAC (ClosureReq x (λ () (interpret body))))]
        [(App e1 e2)
         (handle* ([f (interpret e1)]
                   [t (inAC (ThunkReq (λ () (interpret e2))))])
           (match f
             [(Proc g) (g t)]
             [_ (not-a-procedure f)]))]
        [_ (super interpret exp)]))

    ;; 把一个已经算好的值当作实参: 包成一个立即返回它的 thunk.
    (define/override (apply-proc f v)
      (match f
        [(Proc g) (g (Thunk (λ () (inVal v))))]
        [_ (super apply-proc f v)]))

    (define/override (top-handler comp)
      (super top-handler (handle-var/cbn (hasheq) comp)))))

;; 句法部分由三者共用.
(define dynamic-mixin (compose1 dynamic-semantics lambda-syntax-mixin))
(define lexical-mixin (compose1 lexical-semantics lambda-syntax-mixin))
(define cbn-mixin     (compose1 cbn-semantics lambda-syntax-mixin))
