#lang racket/base
;; 状态片段 (《Having an Effect》"状态, 无痛地" 一节).
;;
;;   语法: e ::= (get) | (put e) | (with-state e e)
;;   动作: A = Get | Put(V) | ...
;;
;; get 和 put 只是发出请求. 与原框架不同, 状态不是管理者手中的全局资源,
;; 而是处理器 handle-state 的一个参数; (with-state e₀ e) 在程序内部安装这个
;; 处理器, 以 e₀ 的值为初始状态. 不在任何 with-state 之内的 get 无人回答,
;; 因而是错误. with-state 可以嵌套: 内层的 get/put 由最近的 with-state 回答.
(require racket/class racket/match "base.rkt")
(provide state-mixin handle-state
         (struct-out Get) (struct-out Put) (struct-out WithState)
         (struct-out GetReq) (struct-out PutReq))

;; 抽象语法
(struct Get () #:transparent)
(struct Put (e) #:transparent)
(struct WithState (init body) #:transparent)

;; 新的动作
(struct GetReq () #:transparent)
(struct PutReq (v) #:transparent)

;; handleState s (Done x)          = Done x
;; handleState s (Req Get k)       = handleState s (k s)
;; handleState _ (Req (Put s) k)   = handleState s (k s)
;; handleState s (Req r k)         = Req r (handleState s . k)
(define (handle-state s comp)
  (match comp
    [(Val _) comp]
    [(FX k (GetReq))   (handle-state s (k s))]
    [(FX k (PutReq v)) (handle-state v (k v))]
    [(FX k action)     (forward (λ (c) (handle-state s c)) k action)]))

(define state-mixin
  (mixin (local-language<%>) ()
    (super-new)

    (define/override (keywords) (list* 'get 'put 'with-state (super keywords)))

    (define/override (parse s)
      (match s
        ['(get) (Get)]
        [`(put ,e) (Put (parse e))]
        [`(with-state ,init ,body) (WithState (parse init) (parse body))]
        [_ (super parse s)]))

    (define/override (interpret exp)
      (match exp
        [(Get)   (inAC (GetReq))]
        [(Put e) (handle (interpret e) (λ (v) (inAC (PutReq v))))]
        [(WithState init body)
         (handle (interpret init) (λ (s) (handle-state s (interpret body))))]
        [_ (super interpret exp)]))))
