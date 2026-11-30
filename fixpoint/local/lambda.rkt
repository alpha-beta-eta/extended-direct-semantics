#lang racket/base
;; λ 演算的三个片段: dynamic, lexical, cbn. 说明见 ../../local/lambda.rkt;
;; 动作 VarReq, ClosureReq, ThunkReq, 值 Thunk 与三个 handle-var/... 处理器都与它共用.
;;
;; 三者句法相同, 所以句法部分 lambda-syntax 是单独的片段, 用 combine 与各自的
;; 语义部分合成一个片段 (mixin 版本中是 compose1 两个 mixin).
(require racket/match "base.rkt"
         (except-in "../../local/lambda.rkt"
                    dynamic-mixin lexical-mixin cbn-mixin lambda-syntax-mixin))
(provide dynamic-fragment lexical-fragment cbn-fragment
         lambda-syntax                  ; 供 cells.rkt 使用
         (all-from-out "../../local/lambda.rkt"))

;; 共同的部分: 句法.
(define (lambda-syntax top prev)
  (define keywords (language-keywords top))
  (define parse    (language-parse top))
  (define (keyword? s) (and (symbol? s) (memq s (keywords)) #t))
  (struct-copy
   language prev
   [keywords (λ () (cons 'lambda ((language-keywords prev))))]
   [parse
    (λ (s)
      (match s
        [(? symbol? x) #:when (not (keyword? x)) (Var x)]
        ;; 形参不检查是否为关键字: (lambda (add1) e) 可以解析, 但 e 中的 add1
        ;; 仍读作算术, 引用不到形参. catch 绑定的 x 也是如此. 有意不拒绝.
        [`(lambda (,(? symbol? x)) ,body) (Lam x (parse body))]
        [(list f a) #:when (not (keyword? f)) (App (parse f) (parse a))]
        [_ ((language-parse prev) s)]))]))

;; 传值的 apply-proc: 过程值就是 Racket 函数.
(define ((apply-proc/value prev) f v)
  (match f
    [(Proc g) (g v)]
    [_ ((language-apply-proc prev) f v)]))

;; 动态作用域: λ 是纯的, 应用时用只含形参的处理器包住函数体.
(define (dynamic-semantics top prev)
  (define interpret  (language-interpret top))
  (define apply-proc (language-apply-proc top))
  (struct-copy
   language prev
   [interpret
    (λ (exp)
      (match exp
        [(Var x) (inAC (VarReq x))]
        [(Lam x body)
         (inVal (Proc (λ (v) (handle-var/dynamic (hasheq x v) (interpret body)))))]
        [(App e1 e2)
         (handle* ([f (interpret e1)] [a (interpret e2)])
           (apply-proc f a))]
        [_ ((language-interpret prev) exp)]))]
   [apply-proc (apply-proc/value prev)]))

;; 词法作用域, 传值: λ 发出 ClosureReq, 由最近的 handle-var/lexical 回答.
(define (lexical-semantics top prev)
  (define interpret  (language-interpret top))
  (define apply-proc (language-apply-proc top))
  (struct-copy
   language prev
   [interpret
    (λ (exp)
      (match exp
        [(Var x) (inAC (VarReq x))]
        [(Lam x body) (inAC (ClosureReq x (λ () (interpret body))))]
        [(App e1 e2)
         (handle* ([f (interpret e1)] [a (interpret e2)])
           (apply-proc f a))]
        [_ ((language-interpret prev) exp)]))]
   [apply-proc (apply-proc/value prev)]
   ;; 顶层没有变量被绑定: handleVar [].
   [top-handler
    (λ (comp) ((language-top-handler prev) (handle-var/lexical (hasheq) comp)))]))

;; 词法作用域, 传名: 应用也发出 ThunkReq, 把实参闭合成 thunk.
;; 应用不经过 apply-proc: 交给过程的是闭合的实参 t, 不是一个值.
(define (cbn-semantics top prev)
  (define interpret (language-interpret top))
  (struct-copy
   language prev
   [interpret
    (λ (exp)
      (match exp
        [(Var x) (inAC (VarReq x))]
        [(Lam x body) (inAC (ClosureReq x (λ () (interpret body))))]
        [(App e1 e2)
         (handle* ([f (interpret e1)]
                   [t (inAC (ThunkReq (λ () (interpret e2))))])
           (match f
             [(Proc g) (g t)]
             [_ (not-a-procedure f)]))]
        [_ ((language-interpret prev) exp)]))]

   ;; 把一个已经算好的值当作实参: 包成一个立即返回它的 thunk.
   [apply-proc
    (λ (f v)
      (match f
        [(Proc g) (g (Thunk (λ () (inVal v))))]
        [_ ((language-apply-proc prev) f v)]))]

   [top-handler
    (λ (comp) ((language-top-handler prev) (handle-var/cbn (hasheq) comp)))]))

(define dynamic-fragment (combine dynamic-semantics lambda-syntax))
(define lexical-fragment (combine lexical-semantics lambda-syntax))
(define cbn-fragment     (combine cbn-semantics lambda-syntax))
