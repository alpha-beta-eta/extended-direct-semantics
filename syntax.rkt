#lang racket/base
;; 抽象语法, 以及从具体语法 (S-表达式) 到抽象语法的 parse.
;;
;; 原文的解释器直接处理抽象语法, 没有具体语法. parse 只是为了能用 S-表达式写程序;
;; 它不属于任何语言片段, 也不参与语义. 所有实现 (根目录, local/, fixpoint/)
;; 共用这一套抽象语法和这一个 parse, 因此它们的结果可以直接用 equal? 比较.
;;
;; parse 认识全部构造. 一个语言若省略了某个片段, 相应的构造照样能解析,
;; 只是解释时没有片段认领它, 传到基础语言, 报 can't interpret ---
;; 子语言就是 "解释器中没有那些子句" 的语言, 与原文一致.
(require racket/match)
(provide parse
         ;; 基础语言 (base.rkt)
         (struct-out Loop) (struct-out Err)
         ;; 算术 (arith.rkt)
         (struct-out Int) (struct-out Add1) (struct-out Sub1)
         ;; 布尔 (bool.rkt)
         (struct-out Bool) (struct-out If) (struct-out IsZero)
         ;; λ (cbv.rkt, local/lambda.rkt)
         (struct-out Var) (struct-out Lam) (struct-out App)
         ;; 控制 (control.rkt)
         (struct-out Catch) (struct-out Throw)
         ;; 引用单元 (store.rkt); with-store 只在 local/store.rkt 中
         (struct-out MkRef) (struct-out Deref) (struct-out SetRef) (struct-out WithStore)
         ;; 局部状态 (local/state.rkt)
         (struct-out Get) (struct-out Put) (struct-out WithState)
         ;; 变量即单元 (local/cells.rkt)
         (struct-out Addr) (struct-out SetVar)
         ;; 非确定性 (nondet.rkt, local/nondet.rkt); collect 只在 local/nondet.rkt 中
         (struct-out Fail) (struct-out Amb) (struct-out Collect))

;; e ::= loop | err
(struct Loop () #:transparent)
(struct Err () #:transparent)

;; e ::= n | (add1 e) | (sub1 e)
(struct Int (n) #:transparent)
(struct Add1 (e) #:transparent)
(struct Sub1 (e) #:transparent)

;; e ::= #t | #f | (if e e e) | (zero? e)
(struct Bool (b) #:transparent)
(struct If (test then else) #:transparent)
(struct IsZero (e) #:transparent)

;; e ::= x | (lambda (x) e) | (e e)
(struct Var (x) #:transparent)
(struct Lam (x body) #:transparent)
(struct App (rator rand) #:transparent)

;; e ::= (catch x e) | (throw x e)
(struct Catch (x body) #:transparent)
(struct Throw (x e) #:transparent)

;; e ::= (ref e) | (deref e) | (setref! e e) | (with-store e)
(struct MkRef (e) #:transparent)
(struct Deref (e) #:transparent)
(struct SetRef (loc e) #:transparent)
(struct WithStore (body) #:transparent)

;; e ::= (get) | (put e) | (with-state e e)
(struct Get () #:transparent)
(struct Put (e) #:transparent)
(struct WithState (init body) #:transparent)

;; e ::= (addr x) | (set! x e)
(struct Addr (x) #:transparent)
(struct SetVar (x e) #:transparent)

;; e ::= fail | (amb e e) | (collect e)
(struct Fail () #:transparent)
(struct Amb (left right) #:transparent)
(struct Collect (body) #:transparent)

;; 关键字表是固定的. 变量是不是关键字的符号; 绑定处 (lambda, catch) 和
;; 引用变量的构造 (throw, addr, set!) 都只接受变量.
(define keywords
  '(loop err add1 sub1 if zero? lambda catch throw
    ref deref setref! with-store get put with-state addr set!
    fail amb collect))

(define (keyword? s) (and (memq s keywords) #t))
(define (variable? s) (and (symbol? s) (not (keyword? s))))

(define (parse s)
  (match s
    ['loop (Loop)]
    ['err  (Err)]
    [(? exact-integer? n) (Int n)]
    [`(add1 ,e) (Add1 (parse e))]
    [`(sub1 ,e) (Sub1 (parse e))]
    [(? boolean? b) (Bool b)]
    [`(if ,c ,t ,e) (If (parse c) (parse t) (parse e))]
    [`(zero? ,e) (IsZero (parse e))]
    [(? variable? x) (Var x)]
    [`(lambda (,(? variable? x)) ,body) (Lam x (parse body))]
    [`(catch ,(? variable? x) ,e) (Catch x (parse e))]
    [`(throw ,(? variable? x) ,e) (Throw x (parse e))]
    [`(ref ,e) (MkRef (parse e))]
    [`(deref ,e) (Deref (parse e))]
    [`(setref! ,l ,e) (SetRef (parse l) (parse e))]
    [`(with-store ,e) (WithStore (parse e))]
    ['(get) (Get)]
    [`(put ,e) (Put (parse e))]
    [`(with-state ,init ,body) (WithState (parse init) (parse body))]
    [`(addr ,(? variable? x)) (Addr x)]
    [`(set! ,(? variable? x) ,e) (SetVar x (parse e))]
    ['fail (Fail)]
    [`(amb ,e1 ,e2) (Amb (parse e1) (parse e2))]
    [`(collect ,e) (Collect (parse e))]
    ;; 应用没有关键字: 剩下的二元表中, 开头不是关键字的才是应用
    ;; (开头是关键字的, 是写错了的构造, 如 (if 1)).
    [(list (and f (not (? keyword?))) a) (App (parse f) (parse a))]
    [_ (error 'parse "can't parse ~e" s)]))
