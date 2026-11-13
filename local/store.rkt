#lang racket/base
;; 存储片段: 引用单元, 由处理器回答; 存储可以有多个.
;;
;;   语法: e ::= (ref e) | (deref e) | (setref! e e) | (with-store e)
;;   动作: A = Ref(V) | Der(L) | Set(L, V) | Fresh | ...
;;
;; 句法, 值 Loc 与 Ref/Der/Set 三个动作都与 ../store.rkt 共用, 即原文图4/图13/
;; 图14 中的 inRef / inDer / inSet. 不同的只是谁来回答它们: 原框架中是管理者,
;; 这里是普通的处理器, 它的参数 σ 就是存储.
;;
;; 两种存储处理器:
;;
;;   handle-store    顶层存储, 作为 *资源处理器* 安装 (见 base.rkt), 在 handle-con
;;                   的外面, 因此不在延续之中, 与原框架中管理者手里的存储一致.
;;                   它还掌管全局唯一的位置计数器.
;;   handle-region   (with-store e) 在程序内部安装的存储, 即一个区域 (region).
;;                   它回答 e 中的 Ref (新单元分配在最近的区域里), 以及对 *自己的*
;;                   位置的 Der/Set; 别的位置的请求原样上交, 由拥有它的外层存储回答.
;;
;; 区域在程序内部, 所以它在延续之中: 重新进入一个在区域内捕获的延续, 区域的
;; 内容回滚, 与 with-state 一样. 分配计数器却 *不能* 回滚, 否则回滚之前分配,
;; 又被 throw 带出来的位置, 会与之后分配的位置别名. 所以区域不自己数数, 而是
;; 发出 Fresh 请求, 向顶层存储要一个新位置; 顶层存储在 handle-con 之外, 它的
;; 计数器从不回滚. 被回滚掉的位置于是成为悬空位置, 使用时报错, 而不是别名.
;;
;; 位置逃出它的区域之后同样是悬空的: 区域已经不在了, 请求一路上交到顶层, 没有
;; 人拥有它. cells.rkt 中的变量单元也是这样分配的 --- 分配在 *调用处* 最近的
;; 区域里, 像栈帧一样. 于是返回一个闭包, 而它的自由变量住在已经退出的区域里,
;; 就是 C 中返回局部变量地址的错误, 在这里被检测出来.
(require racket/class racket/match "base.rkt"
         (only-in "../store.rkt"
                  MkRef MkRef? Deref Deref? SetRef SetRef?
                  Loc Loc? Loc-l Ref Ref? Der Der? Set Set?))
(provide store-mixin handle-store handle-region
         current-store-exit call-with-final-store run/store
         (struct-out WithStore) (struct-out Fresh)
         (all-from-out "../store.rkt"))

;; 抽象语法
(struct WithStore (body) #:transparent)

;; 新的动作: 请给我一个从未用过的位置 (由顶层存储回答)
(struct Fresh () #:transparent)

;; 顶层存储. next 是下一个新位置; 位置从不回收, 也从不重用.
;;
;; handleStore σ n (Done v)            = done v σ
;; handleStore σ n (Req (Ref v) k)     = handleStore σ[n ↦ v] (n+1) (k n)
;; handleStore σ n (Req Fresh k)       = handleStore σ (n+1) (k n)
;; handleStore σ n (Req (Der l) k)     = handleStore σ n (k σ(l))        l ∈ dom σ
;; handleStore σ n (Req (Set l v) k)   = handleStore σ[l ↦ v] n (k l)    l ∈ dom σ
;; 其余的 Der/Set: 悬空位置, 报错.  其余的请求原样上交.
;;
;; done 决定存储退出时的计算; 安装时传入 (current-store-exit), 见下.
(define (handle-store σ next comp done)
  (define (again σ next c) (handle-store σ next c done))
  (match comp
    [(Val v) (done v σ)]
    [(FX k (Ref v)) (again (hash-set σ next v) (add1 next) (k (Loc next)))]
    [(FX k (Fresh)) (again σ (add1 next) (k next))]
    [(FX k (Der l)) #:when (hash-has-key? σ l)
     (again σ next (k (hash-ref σ l)))]
    [(FX k (Set l v)) #:when (hash-has-key? σ l)
     (again (hash-set σ l v) next (k (Loc l)))]
    [(FX _ (Der l)) (inExc (format "deref: dangling location: ~e" l))]
    [(FX _ (Set l _)) (inExc (format "setref!: dangling location: ~e" l))]
    [(FX k action) (forward (λ (c) (again σ next c)) k action)]))

;; 程序内部的区域.
;;
;; handleRegion σ (Req (Ref v) k)   = ask Fresh >>= λn. handleRegion σ[n ↦ v] (k n)
;; handleRegion σ (Req (Der l) k)   = handleRegion σ (k σ(l))         l ∈ dom σ
;; handleRegion σ (Req (Set l v) k) = handleRegion σ[l ↦ v] (k l)    l ∈ dom σ
;; 其余的请求 (包括别的存储的位置) 原样上交.
(define (handle-region σ comp)
  (match comp
    [(Val _) comp]
    [(FX k (Ref v))
     (FX (λ (n) (handle-region (hash-set σ n v) (k (Loc n)))) (Fresh))]
    [(FX k (Der l)) #:when (hash-has-key? σ l)
     (handle-region σ (k (hash-ref σ l)))]
    [(FX k (Set l v)) #:when (hash-has-key? σ l)
     (handle-region (hash-set σ l v) (k (Loc l)))]
    [(FX k action) (forward (λ (c) (handle-region σ c)) k action)]))

;; 顶层存储退出时调用的 (done v σ) (见 handle-store). 默认丢弃存储;
;; call-with-final-store 临时换掉它, 以取得最终的存储.
(define current-store-exit (make-parameter (λ (v σ) (Val v))))

;; (call-with-final-store thunk) 在 thunk 运行期间记下顶层存储退出时的内容.
;; 返回 (values 值 存储); 出错时存储为 #f.
(define (call-with-final-store thunk)
  (define σ-final #f)
  (define v
    (parameterize ([current-store-exit (λ (v σ) (set! σ-final σ) (Val v))])
      (thunk)))
  (values v (and (not (Exc? v)) σ-final)))

;; 调试用: 同 run, 但同时返回最终的存储.
(define (run/store s lang)
  (call-with-final-store (λ () (send lang run s))))

(define store-mixin
  (mixin (local-language<%>) ()
    (super-new)

    (define/override (keywords)
      (list* 'ref 'deref 'setref! 'with-store (super keywords)))

    (define/override (parse s)
      (match s
        [`(ref ,e) (MkRef (parse e))]
        [`(deref ,e) (Deref (parse e))]
        [`(setref! ,l ,e) (SetRef (parse l) (parse e))]
        [`(with-store ,e) (WithStore (parse e))]
        [_ (super parse s)]))

    (define/override (interpret exp)
      (match exp
        [(MkRef e) (handle (interpret e) (λ (v) (inAC (Ref v))))]
        [(Deref e)
         (handle (interpret e)
                 (match-lambda
                   [(Loc l) (inAC (Der l))]
                   [v (inExc (format "deref: not a location: ~e" v))]))]
        [(SetRef e1 e2)
         (handle* ([l (interpret e1)]
                   [v (interpret e2)])
           (match l
             [(Loc l) (inAC (Set l v))]
             [_ (inExc (format "setref!: not a location: ~e" l))]))]
        [(WithStore e) (handle-region (hasheqv) (interpret e))]
        [_ (super interpret exp)]))

    (define/override (resource-handler comp)
      (handle-store (hasheqv) 0 (super resource-handler comp)
                    (current-store-exit)))))
