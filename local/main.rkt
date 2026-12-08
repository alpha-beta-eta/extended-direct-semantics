#lang racket/base
;; 组合局部处理器版本的语言.
;;
;; 片段仍然是 mixin, 组合顺序依然无关紧要: 顶层处理器 (handle-var/lexical,
;; handle-con) 互相转发对方的请求, 谁包住谁都一样. 但 *程序中* 处理器的
;; 嵌套顺序是有意义的, 例如 with-state 与 catch 的相对位置.
(require racket/class
         "base.rkt" "arith.rkt" "bool.rkt" "state.rkt" "lambda.rkt" "control.rkt"
         "store.rkt" "cells.rkt" "nondet.rkt")
(provide (all-from-out "base.rkt" "arith.rkt" "bool.rkt" "state.rkt"
                       "lambda.rkt" "control.rkt" "store.rkt" "cells.rkt" "nondet.rkt")
         lexical-scheme dynamic-scheme cbn-scheme cell-scheme
         nondet-scheme nondet-cell-scheme
         run)

(define lexical-scheme
  (make-language control-mixin state-mixin lexical-mixin bool-mixin arith-mixin))
(define dynamic-scheme
  (make-language control-mixin state-mixin dynamic-mixin bool-mixin arith-mixin))
(define cbn-scheme
  (make-language control-mixin state-mixin cbn-mixin bool-mixin arith-mixin))
;; 变量与 ref 共用一个存储 (cells.rkt). 对应原实现的 Core Scheme.
(define cell-scheme
  (make-language control-mixin store-mixin cell-mixin bool-mixin arith-mixin))
;; 加上非确定性 (nondet.rkt): 对应原实现的 nondet-scheme / nondet-core-scheme.
(define nondet-scheme
  (make-language nondet-mixin control-mixin state-mixin lexical-mixin bool-mixin arith-mixin))
(define nondet-cell-scheme
  (make-language nondet-mixin control-mixin store-mixin cell-mixin bool-mixin arith-mixin))

;; (run s-exp [language]) → 一个值, 或者 (Exc msg)
(define (run program [language lexical-scheme])
  (send language run program))

(module+ main
  (define examples
    '((add1 (add1 0))
      ;; 动态与词法作用域的经典区别: 词法给出 1, 动态给出 10
      ((lambda (x) ((lambda (f) ((lambda (x) (f 0)) 10)) (lambda (y) x))) 1)
      ;; 传名调用: 实参 err 从未被求值
      ((lambda (x) 1) err)
      ;; 用 λ 排序副作用: 传名时 (put 41) 从未被求值, 于是得到 1
      (with-state 0 ((lambda (_) (add1 (get))) (put 41)))
      (add1 (catch k (sub1 (throw k 10))))))
  (for ([p (in-list examples)])
    (printf "~s\n" p)
    (for ([name '(lexical dynamic cbn)]
          [lang (list lexical-scheme dynamic-scheme cbn-scheme)])
      (printf "  ~a\t⇒ ~v\n" name (run p lang))))
  ;; 变量就是存储中的单元 (cell-scheme). 三个例子:
  ;; 经由变量的地址写入, 变量随之改变 (C 的 int *p = &x; *p = 9; return x;);
  ;; set! 改变的是闭包与外层共享的单元; ref 与变量住在同一个存储里.
  (define cell-examples
    '(((lambda (x) ((lambda (p) ((lambda (_) x) (setref! p 9))) (addr x))) 1)
      ((lambda (x) ((lambda (f) ((lambda (_) (f 0)) (set! x 2))) (lambda (y) x))) 1)
      ((lambda (r) (deref r)) (ref 42))))
  (for ([p (in-list cell-examples)])
    (define-values (v store) (run/store p cell-scheme))
    (printf "~s\n  cell\t⇒ ~v\n  store\t  ~v\n" p v store))
  ;; 非确定性: with-state 装在 collect 之内, 状态随回溯恢复, 两个分支都读到 1;
  ;; 装在 collect 之外, 各分支共用一个状态, 第二个分支读到 2.
  (define bump '((lambda (_) (get)) (amb (put (add1 (get))) (put (add1 (get))))))
  (define nondet-examples
    (list `(collect (with-state 0 ,bump))
          `(with-state 0 (collect ,bump))
          '(add1 (amb 1 2))))
  (for ([p (in-list nondet-examples)])
    (printf "~s\n  nondet\t⇒ ~v\n" p (run p nondet-scheme))))
