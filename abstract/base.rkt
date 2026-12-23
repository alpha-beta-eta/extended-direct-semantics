#lang racket/base
;; 抽象的基础语言与中央管理者.
;;
;; 这里把 Darais, Labich, Nguyễn, Van Horn《Abstracting Definitional Interpreters》
;; (ICFP 2017) 的做法搬到本框架上. 那篇论文的单子变换器栈, 在这里就是管理者:
;;
;;   论文                              这里
;;   get-store / put-store             动作 GetStore / PutStore
;;   find (对值的集合作非确定性选择)  动作 Find
;;   ext (把存储更新解释为并)          动作 Ext
;;   mplus / NondetT                   动作 Choose: 管理者把句柄 k 对每个选项各运行一次
;;   StateT 在 NondetT 之上             存储是 "分支局部" 的资源: 待办分支保存当时的存储
;;   StateT+ 在 NondetT 之下            其余资源 (结果, 缓存) 被所有分支共用
;;
;; 与原实现的管理者相比, 有两点不同:
;;
;;   - 程序的答案是 *全部* 结局的集合. 一个结局是 (cons v σ) 或 (cons (Exc msg) σ),
;;     σ 是该分支结束时的存储. 错误只结束它所在的分支.
;;   - 存储把地址映射到值的 *集合*, 地址由 alloc 给出, 只有有限多个 (默认按变量名或
;;     分配点, 即0CFA). 于是值, 环境, 存储都只有有限多个, 见 cache.rkt.
(require racket/class racket/match racket/set
         "../framework.rkt" "../syntax.rkt"
         (only-in "../base.rkt" language<%>))
(provide abstract-language<%> abstract-base% make-abstract-language widen-store-mixin
         (struct-out GetStore) (struct-out PutStore)
         (struct-out Find) (struct-out Ext) (struct-out Choose)
         choose outcome-values
         (all-from-out "../syntax.rkt"))

;; alloc : 分配点 → 地址.  branch-local-keys : 每个分支各自保存的资源.
(define abstract-language<%>
  (interface (language<%>) alloc branch-local-keys))

;; ---------------------------------------------------------------------------
;; 动作

(struct GetStore () #:transparent)
(struct PutStore (store) #:transparent)
(struct Find (addr) #:transparent)      ; 回复: 地址处的某一个值
(struct Ext (addr v) #:transparent)     ; 把 v 并入地址处的集合
(struct Choose (options) #:transparent) ; 回复: 某一个选项; 没有选项则分支消失

(define (choose options) (inAC (Choose options)))

;; ---------------------------------------------------------------------------

(define abstract-base%
  (class* object% (abstract-language<%>)
    (super-new)

    ;; Loop 没有结局, 而不是让分析本身发散.
    (define/public (interpret exp env)
      (match exp
        [(Loop) (choose '())]
        [(Err)  (inExc "err")]
        [_ (error 'interpret "can't interpret ~e" exp)]))

    ;; 单变的 (0CFA) 分配: 地址就是分配点本身. 覆盖它就得到别的抽象.
    (define/public (alloc site) site)

    ;; 默认每个分支有自己的存储 (论文第4章的精确版本);
    ;; widen-store-mixin 让所有分支共用一个存储 (论文第6章的存储加宽).
    (define/public (branch-local-keys) '(store))

    ;; pending: 待办分支, 每项是 (cons 重新开始的 thunk 当时的分支局部资源).
    (define/public (initial-resources)
      (hasheq 'store (hash) 'pending '() 'outcomes (set)))

    ;; admin : C × R → R, 返回探索完所有分支之后的资源.
    (define/public (admin comp r)
      (define σ (hash-ref r 'store))
      (match comp
        [(Val v)          (finish v r)]
        [(FX _ (Exc msg)) (finish (Exc msg) r)]
        [(FX k (GetStore)) (admin (k σ) r)]
        [(FX k (PutStore σ*)) (admin (k (void)) (hash-set r 'store σ*))]
        [(FX k (Find a))
         (unless (hash-has-key? σ a) (error 'admin "unallocated address: ~e" a))
         (admin (FX k (Choose (set->list (hash-ref σ a)))) r)]
        [(FX k (Ext a v))
         (admin (k (void))
                (hash-set r 'store (hash-update σ a (λ (vs) (set-add vs v)) (set))))]
        [(FX k (Choose options))
         (match options
           ['() (next r)]
           [(cons x rest)
            (admin (k x)
                   (for/fold ([r r]) ([y (in-list (reverse rest))])
                     (push r (λ () (k y)))))])]
        [(FX _ act) (error 'admin "unknown action: ~e" act)]))

    (define/private (push r thunk)
      (define saved
        (for/hasheq ([key (in-list (branch-local-keys))])
          (values key (hash-ref r key))))
      (hash-update r 'pending (λ (p) (cons (cons thunk saved) p))))

    (define/private (finish outcome r)
      (next (hash-update r 'outcomes
                         (λ (os) (set-add os (cons outcome (hash-ref r 'store)))))))

    (define/private (next r)
      (match (hash-ref r 'pending)
        ['() r]
        [(cons (cons thunk saved) rest)
         (admin (thunk)
                (for/fold ([r (hash-set r 'pending rest)]) ([(key v) (in-hash saved)])
                  (hash-set r key v)))]))

    ;; 程序的全部结局. 没有 cache-mixin 时, 这对会循环的程序不终止.
    (define/public (run s)
      (hash-ref (admin (interpret (parse s) empty-env) (initial-resources)) 'outcomes))))

(define (make-abstract-language . mixins)
  (new ((apply compose1 mixins) abstract-base%)))

(define widen-store-mixin
  (mixin (abstract-language<%>) ()
    (super-new)
    (define/override (branch-local-keys) '())))

;; 只看结局中的值 (或错误), 丢掉存储.
(define (outcome-values outcomes)
  (for/set ([o (in-set outcomes)]) (car o)))
