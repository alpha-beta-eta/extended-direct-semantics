#lang racket/base
;; 组合语言片段 (论文第4章末尾).
;;
;; 原文:
;;   (define CoreScheme (storeM (controlM (CBVM (arithmM baseM)))))
;;
;; 这里每个语言片段是一个函数 (fragment top prev); make-language (见 base.rkt)
;; 把它们叠在 base 上并取不动点, 即得完整语言.
;; 叠放的顺序无关紧要; 省略一个片段就得到不含相应构造的子语言.
(require "../framework.rkt" "base.rkt"
         "arith.rkt" "cbv.rkt" "bool.rkt" "control.rkt" "store.rkt"
         "nondet.rkt")
(provide (all-from-out "../framework.rkt" "base.rkt"
                       "arith.rkt" "cbv.rkt" "bool.rkt" "control.rkt" "store.rkt"
                       "nondet.rkt")
         pure-scheme state-scheme control-scheme core-scheme
         nondet-scheme nondet-core-scheme
         run)

(define pure-scheme
  (make-language cbv-fragment bool-fragment arith-fragment))
(define state-scheme
  (make-language store-fragment cbv-fragment bool-fragment arith-fragment))
(define control-scheme
  (make-language control-fragment cbv-fragment bool-fragment arith-fragment))
(define core-scheme
  (make-language store-fragment control-fragment
                 cbv-fragment bool-fragment arith-fragment))

;; 加上非确定性 (nondet.rkt). 原文没有这个片段.
(define nondet-scheme
  (make-language nondet-fragment cbv-fragment bool-fragment arith-fragment))
(define nondet-core-scheme
  (make-language nondet-fragment store-fragment control-fragment
                 cbv-fragment bool-fragment arith-fragment))

;; 程序的意义函数: (run s-exp [language]) → answer
(define (run program [language core-scheme])
  (run-program language program))

(module+ main
  (define examples
    '((add1 (add1 0))
      ((lambda (x) (add1 x)) 41)
      (add1 #t)
      ((lambda (r) ((lambda (_) (deref r)) (setref! r 42))) (ref 0))
      (add1 (catch k (sub1 (throw k 10))))))
  (for ([p (in-list examples)])
    (printf "~s\n  ⇒ ~v\n" p (run p))))
