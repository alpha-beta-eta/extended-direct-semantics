#lang racket/base
;; 非确定性 (fail, amb, collect), 无 mixin 版本. 说明见 ../../local/nondet.rkt.
(require racket/match "base.rkt"
         (except-in "../../local/nondet.rkt" nondet-mixin))
(provide nondet-fragment (all-from-out "../../local/nondet.rkt"))

;; 值, 动作与处理器与 ../../local/nondet.rkt 共用, 抽象语法在 ../../syntax.rkt; 这里只有片段本身.

(define (nondet-fragment top prev)
  (define interpret (language-interpret top))
  (struct-copy
   language prev
   [interpret
    (λ (exp)
      (match exp
        [(Fail) (inAC (Empty))]
        [(Amb e1 e2)
         (handle (inAC (Choose)) (λ (left?) (interpret (if left? e1 e2))))]
        [(Collect e)
         (handle (handle-nondet (interpret e)) (λ (vs) (inVal (Solutions vs))))]
        [_ ((language-interpret prev) exp)]))]))
