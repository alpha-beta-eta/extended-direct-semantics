#lang racket/base
;; 组合语言片段 (论文第4章末尾).
;;
;; 原文:
;;   (define CoreScheme (storeM (controlM (CBVM (arithmM baseM)))))
;;
;; 这里每个语言片段是一个 mixin, make-language (见 base.rkt) 把它们复合起来
;; 作用于 base% 即得完整语言. 复合的顺序无关紧要; 省略一个片段就得到不含相应
;; 构造的子语言.
(require racket/class
         "framework.rkt" "base.rkt"
         "arith.rkt" "cbv.rkt" "bool.rkt" "control.rkt" "store.rkt"
         "nondet.rkt")
(provide (all-from-out "framework.rkt" "base.rkt"
                       "arith.rkt" "cbv.rkt" "bool.rkt" "control.rkt" "store.rkt"
                       "nondet.rkt")
         pure-scheme state-scheme control-scheme core-scheme
         nondet-scheme nondet-core-scheme
         run)

(define pure-scheme    (make-language cbv-mixin bool-mixin arith-mixin))
(define state-scheme   (make-language store-mixin cbv-mixin bool-mixin arith-mixin))
(define control-scheme (make-language control-mixin cbv-mixin bool-mixin arith-mixin))
(define core-scheme
  (make-language store-mixin control-mixin cbv-mixin bool-mixin arith-mixin))

;; 加上非确定性 (nondet.rkt). 原文没有这个片段.
(define nondet-scheme (make-language nondet-mixin cbv-mixin bool-mixin arith-mixin))
(define nondet-core-scheme
  (make-language nondet-mixin store-mixin control-mixin cbv-mixin bool-mixin arith-mixin))

;; 程序的意义函数: (run s-exp [language]) → answer
(define (run program [language core-scheme])
  (send language run program))

(module+ main
  (define examples
    '((add1 (add1 0))
      ((lambda (x) (add1 x)) 41)
      (add1 #t)
      ((lambda (r) ((lambda (_) (deref r)) (setref! r 42))) (ref 0))
      (add1 (catch k (sub1 (throw k 10))))))
  (for ([p (in-list examples)])
    (printf "~s\n  ⇒ ~v\n" p (run p)))
  ;; 非确定性: 全部解. 回溯不撤销存储的修改, 所以第二个分支读到的是 1.
  (define nondet-examples
    '((add1 (amb 1 (amb 2 fail)))
      ((lambda (r)
         ((lambda (_) (deref r)) (amb (setref! r (add1 (deref r)))
                                      (setref! r (add1 (deref r))))))
       (ref 0))))
  (for ([p (in-list nondet-examples)])
    (printf "~s\n  ⇒ ~v\n" p (run p nondet-core-scheme))))
