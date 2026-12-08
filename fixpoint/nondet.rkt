#lang racket/base
;; 非确定性的语言片段 (fail, amb), 无 mixin 版本. 说明见 ../nondet.rkt.
(require racket/match "../framework.rkt" "base.rkt"
         (except-in "../nondet.rkt" nondet-mixin))
(provide nondet-fragment (all-from-out "../nondet.rkt"))

;; 值, 动作与簿记函数与 ../nondet.rkt 共用, 抽象语法在 ../syntax.rkt; 这里只有片段本身.

(define (nondet-fragment top prev)
  (define interpret (language-interpret top))
  (define admin     (language-admin top))
  (define (next resources)
    (match (hash-ref resources 'pending)
      ['() (strip-nondet
            (answer (Solutions (reverse (hash-ref resources 'solutions))) resources))]
      [(cons c rest) (admin (c) (hash-set resources 'pending rest))]))
  (struct-copy
   language prev
   [interpret
    (λ (exp env)
      (match exp
        [(Fail) (inAC (Empty))]
        [(Amb e1 e2)
         (handle (inAC (Choose)) (λ (left?) (interpret (if left? e1 e2) env)))]
        [_ ((language-interpret prev) exp env)]))]

   [admin
    (λ (comp resources)
      (match comp
        [(FX k (Choose))
         (admin (k #t) (push-pending resources (λ () (k #f))))]
        [(FX _ (Empty)) (next resources)]
        [(Val v) (next (record-solution resources v))]
        [_ (strip-nondet ((language-admin prev) comp resources))]))]

   [initial-resources
    (λ () (hash-set* ((language-initial-resources prev)) 'pending '() 'solutions '()))]))
