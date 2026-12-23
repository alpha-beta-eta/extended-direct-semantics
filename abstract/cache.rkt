#lang racket/base
;; 余归纳的缓存与不动点 (论文第4章, 图7, 图8).
;;
;; 格局 ς = (list e ρ σ). 输入缓存 cache-in 是上一轮的结果, 起神谕的作用; 输出缓存
;; cache-out 把格局映射到结局的集合. 两者都是被所有分支共用的资源 (论文的 StateT+).
;;
;; cache-mixin 必须是最外层的片段: 片段内部对 (interpret ...) 的递归调用动态分派到
;; 完整语言, 也就先经过这里. 这就是论文中开放递归的 ev 与 (fix (ev-cache ev)).
;; 而存储在管理者手里, 不在解释器的参数里, 所以组成格局时要先发 GetStore 请求.
;;
;; 句柄 k 从不进入格局: 缓存命中时, 缓存的结局交给的是这一次调用自己的 k. 所以调用与
;; 返回精确匹配 (论文第5章的 "下推" 性质); 只不过这里的栈不在 Racket 的栈上, 而在
;; handle 扩大的句柄里.
(require racket/class racket/match racket/set "../framework.rkt" "base.rkt")
(provide cache-mixin
         (struct-out GetCacheIn) (struct-out GetCacheOut) (struct-out UpdateCacheOut))

(struct GetCacheIn () #:transparent)
(struct GetCacheOut () #:transparent)
(struct UpdateCacheOut (f) #:transparent)

(define (replay o)
  (match o
    [(cons outcome σ*)
     (handle (inAC (PutStore σ*))
             (λ (_) (match outcome
                      [(Exc msg) (inExc msg)]
                      [v (inVal v)])))]))

;; 像 handle, 但也截住错误: 值交给 on-val, 错误交给 on-exc, 其余请求照常上交.
(define (observe comp on-val on-exc)
  (match comp
    [(Val v)          (on-val v)]
    [(FX _ (Exc msg)) (on-exc msg)]
    [(FX k act)       (FX (λ (x) (observe (k x) on-val on-exc)) act)]))

(define cache-mixin
  (mixin (abstract-language<%>) ()
    (super-new)

    (define/override (interpret exp env)
      (handle* ([σ (inAC (GetStore))]
                [out (inAC (GetCacheOut))])
        (define ς (list exp env σ))
        (if (hash-has-key? out ς)
            ;; 见过这个格局: 结局要么是神谕给的, 要么是本轮已经改进了的.
            (handle (choose (set->list (hash-ref out ς))) replay)
            (handle* ([in (inAC (GetCacheIn))]
                      [_ (inAC (UpdateCacheOut
                                (λ (out) (hash-set out ς (hash-ref in ς (set))))))])
              (observe (super interpret exp env)
                       (λ (v)   (record ς v (λ () (inVal v))))
                       (λ (msg) (record ς (Exc msg) (λ () (inExc msg)))))))))

    (define/private (record ς outcome continue)
      (handle* ([σ* (inAC (GetStore))]
                [_ (inAC (UpdateCacheOut
                          (λ (out)
                            (hash-update out ς (λ (os) (set-add os (cons outcome σ*))) (set)))))])
        (continue)))

    (define/override (admin comp r)
      (match comp
        [(FX k (GetCacheIn))  (admin (k (hash-ref r 'cache-in)) r)]
        [(FX k (GetCacheOut)) (admin (k (hash-ref r 'cache-out)) r)]
        [(FX k (UpdateCacheOut f))
         (admin (k (void)) (hash-update r 'cache-out f))]
        [_ (super admin comp r)]))

    (define/override (initial-resources)
      (hash-set* (super initial-resources) 'cache-in (hash) 'cache-out (hash)))

    ;; Kleene迭代 (论文的 mlfp): 每一轮从空的输出缓存开始, 以上一轮的输出缓存为神谕,
    ;; 直到输出缓存不再变化. 格局只有有限多个, 而缓存单调增长, 所以终止.
    (define/override (run s)
      (define e (parse s))
      (let loop ([in (hash)])
        (define r (admin (interpret e empty-env)
                         (hash-set (initial-resources) 'cache-in in)))
        (define out (hash-ref r 'cache-out))
        (if (equal? out in)
            (hash-ref r 'outcomes)
            (loop out))))))
