#lang racket/base
;; 效应契约 (effectful contracts), 不用 racket/contract.
;;
;; effect-racket (Cameron Moy) 给 "一个函数可以发出哪些请求" 写契约, 并让契约检查
;; 本身也能发出请求. 那里的实现建立在 Racket 的 prompt 与续延标记之上; 这里的
;; 计算是显式的 Val / FX, 契约就只是从计算到计算的普通函数, 大多是处理器.
;;
;; 这个文件不是语言片段: 它不解释任何句法, 只在元语言中包装过程值 (Proc),
;; 所以不依赖片段的组合机制, fixpoint/ 也不需要另一份.
;;
;;   契约 : (pos neg) ↦ (V → C)
;;
;; 一个契约接受两个当事方 (pos: 值的提供者, neg: 值的使用者), 返回一个投影.
;; 投影的结果是一个 *计算*: 检查本身可以发出请求 (见下面的契约请求通道).
;; 检查失败就是一个没有人回答的 Exc 请求, 消息开头是该受责备的一方.
;;
;; 两种效应契约:
;;
;;   ->e, dependent->e   约束函数发出的请求 (函数的义务) 与上下文的回复
;;                       (上下文的义务). 实现是一个只检查, 从不回答的转发处理器.
;;   with/c, pre/c, ...  契约检查自己发出请求 (CReq), 由 with/c 在函数应用时安装的
;;                       contract handler 回答, 用来表达依赖调用历史或调用栈的性质.
(require racket/match
         "base.rkt"
         (only-in "../cbv.rkt" Proc))
(provide flat/c any/c none/c ->/c and/c attach
         ->e dependent->e
         contract-request contract-handler with/c pre/c post/c
         handle-contract-defaults run/contracts)

;; ===========================================================================
;; 值契约

(define (violation party fmt . args)
  (inExc (format "~a: contract violation: ~a" party (apply format fmt args))))

;; (attach ctc v pos neg): 给 v 加上契约, 结果是一个计算.
(define (attach ctc v pos neg) ((ctc pos neg) v))

(define ((flat/c pred) pos neg)
  (λ (v) (if (pred v)
             (inVal v)
             (violation pos "expected ~a, given ~e" (object-name pred) v))))

(define (any? _) #t)
(define (none? _) #f)
(define any/c (flat/c any?))
(define none/c (flat/c none?))

;; 包装一个过程值. wrap : (V → C) × pos × neg → (V → C)
(define ((proc/c wrap) pos neg)
  (match-lambda
    [(Proc g) (inVal (Proc (wrap g pos neg)))]
    [v (violation pos "expected a procedure, given ~e" v)]))

;; 普通的函数契约: 参数是调用者的义务, 所以当事方对调.
(define (->/c dom rng)
  (proc/c (λ (g pos neg)
            (define arg (dom neg pos))
            (define res (rng pos neg))
            (λ (x) (handle* ([x* (arg x)] [r (g x*)]) (res r))))))

;; 先检查 c1, 再对 c1 的结果检查 c2. 对过程而言 c2 包在 c1 外面:
;; 应用时 c2 的检查先运行.
(define ((and/c c1 c2) pos neg)
  (λ (v) (handle ((c1 pos neg) v) (c2 pos neg))))

;; ===========================================================================
;; 契约请求通道
;;
;; effect-racket 用续延标记区分 "契约检查期间发出的请求" 与程序的请求. 这里换一种
;; 动作就够了: 普通处理器 (handle-state, handle-var/lexical ...) 不认识 CReq,
;; 它们最后的 forward 子句自然把它上交; CReq 的构造器不导出, 程序既不能伪造契约
;; 请求, 也写不出回答它的子句. 这个分离依赖于 "处理器把不认识的请求原样上交"
;; 这一约定; effect-racket 则在运行时检查标记来强制它.

(define ABSENT (string->uninterned-symbol "absent"))
(struct CReq (query default))

;; 发出一个契约请求. #:fail 给出没有任何 contract handler 回答时的默认回复.
(define (contract-request q #:fail [default ABSENT])
  (inAC (CReq q default)))

;; 监视器原样放行的请求: 错误 (在这个框架中错误也是请求; 若检查它, pure 契约会把
;; 函数体里的普通错误当作 "发出了效应"), 以及契约检查自己发出的请求.
(define (passthrough? a)
  (or (Exc? a) (CReq? a)))

;; ===========================================================================
;; ->e: 一个只检查, 从不回答的转发处理器
;;
;;   mon(Val v)    = Val v
;;   mon(FX(k, a)) = FX(λv. mon(k(ret(v))), eff(a))
;;
;; 发出的请求是函数的义务 (pos), 上下文交回的回复是上下文的义务 (neg). 这与
;; 高阶参数的 blame 完全相同: 发出一个效应, 就是调用上下文提供的一个隐式的,
;; 动态绑定的函数 (最近的处理器), 而 ->e eff ret 就是这个隐式参数上的 (-> eff ret).
;; 注意 effect-racket 的 handler 子句在 prompt 之外运行; 这里则不需要 prompt 和
;; 续延拼接, effect-racket 用 wrap 与 cont-append 做出的东西就是上面那一行 FX.

(define (monitor check-eff make-check-ret comp)
  (let mon ([comp comp])
    (match comp
      [(Val _) comp]
      [(FX k (? passthrough? a)) (forward mon k a)]
      [(FX k a)
       (handle (check-eff a)
               (λ (a*)
                 (define check-ret (make-check-ret a*))
                 (FX (λ (v) (mon (handle (check-ret v) k))) a*)))])))

;; 回复的契约依赖于请求 (类比 ->i).
(define (dependent->e eff make-ret)
  (proc/c (λ (g pos neg)
            (define check-eff (eff pos neg))
            (define (make-check-ret a) ((make-ret a) neg pos))
            (λ (x) (monitor check-eff make-check-ret (g x))))))

(define (->e eff ret)
  (dependent->e eff (λ (_) ret)))

;; ===========================================================================
;; contract handler 与 ghost state
;;
;;   step : 状态 × 请求 → (cons 回复 新状态), 或 #f (不认识, 上交)
;;
;; 与 handle-state 同构, 只是 step 拿不到句柄 k: 它只能回复与更新状态, 不能丢弃,
;; 复制或重新进入程序的延续, 所以契约不能改变控制流. 这对应 effect-racket 中
;; contract-handler 的子句只能返回 (values 回复 ... 下一个handler).
;; 状态装在程序内部, 所以和 with-state 一样位于延续之中, 随延续回滚.

(define (contract-handler step s0 comp)
  (let loop ([s s0] [comp comp])
    (match comp
      [(Val _) comp]
      [(FX k (CReq q d))
       (match (step s q)
         [(cons reply s*) (loop s* (k reply))]
         [#f (forward (λ (c) (loop s c)) k (CReq q d))])]
      [(FX k a) (forward (λ (c) (loop s c)) k a)])))

;; 每次应用时, 在函数体外安装 contract handler. 它回答函数体 (的动态范围) 中
;; 发出的契约请求, 例如 "我是否在 sort 之内?".
(define (with/c step s0)
  (proc/c (λ (g pos neg)
            (λ (x) (contract-handler step s0 (g x))))))

;; 前置条件: 调用者的义务. ok? : V → C, 可以发出契约请求.
(define (pre/c ok? msg)
  (proc/c (λ (g pos neg)
            (λ (x) (handle (ok? x)
                           (λ (b) (if b (g x) (violation neg "~a" msg))))))))

;; 后置条件: 函数的义务.
(define (post/c ok? msg)
  (proc/c (λ (g pos neg)
            (λ (x) (handle* ([r (g x)] [b (ok? r)])
                     (if b (inVal r) (violation pos "~a" msg)))))))

;; #:fail 的意义: 抵达顶层仍无人回答的契约请求, 由最外层用默认值回答.
(define (handle-contract-defaults comp)
  (match comp
    [(Val _) comp]
    [(FX k (CReq q d))
     (if (eq? d ABSENT)
         (inExc (format "no contract handler for ~e" q))
         (handle-contract-defaults (k d)))]
    [(FX k a) (forward handle-contract-defaults k a)]))

;; 在元语言中运行一个用了契约的计算: 一个值, 或者 (Exc msg).
(define (run/contracts comp)
  (final-result (handle-contract-defaults comp)))
