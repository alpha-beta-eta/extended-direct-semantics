#lang racket/base
;; 抽象的语言. cache-mixin 总在最外层.
(require racket/class
         "../framework.rkt" "base.rkt" "cache.rkt"
         "arith.rkt" "bool.rkt" "cbv.rkt" "store.rkt" "nondet.rkt")
(provide (all-from-out "../framework.rkt" "base.rkt" "cache.rkt"
                       "arith.rkt" "bool.rkt" "cbv.rkt" "store.rkt" "nondet.rkt")
         abstract-pure-scheme abstract-state-scheme abstract-nondet-scheme
         widened-state-scheme uncached-state-scheme
         run run/outcomes)

(define abstract-pure-scheme
  (make-abstract-language cache-mixin cbv-mixin bool-mixin arith-mixin))
(define abstract-state-scheme
  (make-abstract-language cache-mixin store-mixin cbv-mixin bool-mixin arith-mixin))
(define abstract-nondet-scheme
  (make-abstract-language cache-mixin nondet-mixin store-mixin cbv-mixin bool-mixin arith-mixin))
;; 所有分支共用一个存储 (论文第6章).
(define widened-state-scheme
  (make-abstract-language cache-mixin widen-store-mixin
                          nondet-mixin store-mixin cbv-mixin bool-mixin arith-mixin))
;; 没有缓存: 有限的域, 但遇到循环就不终止 (论文第3.3章末尾).
(define uncached-state-scheme
  (make-abstract-language store-mixin cbv-mixin bool-mixin arith-mixin))

;; 全部结局: (cons 值或错误 存储) 的集合.
(define (run/outcomes program [language abstract-nondet-scheme])
  (send language run program))

;; 只看值 (或错误) 的集合.
(define (run program [language abstract-nondet-scheme])
  (outcome-values (run/outcomes program language)))

(module+ main
  (define examples
    '((add1 (add1 0))
      (if (zero? (add1 0)) 1 2)
      ((lambda (x) (x x)) (lambda (x) (x x)))
      ((lambda (f) ((lambda (_) (f 2)) (f 1))) (lambda (x) x))
      ((lambda (r) ((lambda (_) (deref r)) (setref! r 42))) (ref 0))
      (if (zero? (add1 0)) err 5)
      (add1 (amb 1 (amb 2 fail)))))
  (for ([p (in-list examples)])
    (printf "~s\n  ⇒ ~v\n" p (run p))))
