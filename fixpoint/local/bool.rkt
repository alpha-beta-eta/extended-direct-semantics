#lang racket/base
;; 布尔片段, 无 mixin 版本. 说明见 ../../local/bool.rkt.
(require racket/match "base.rkt"
         (only-in "../../arith.rkt" Num)
         (except-in "../../local/bool.rkt" bool-mixin))
(provide bool-fragment (all-from-out "../../local/bool.rkt"))

;; 句法, 值, 动作与处理器都与 ../../local/bool.rkt 共用; 这里只有片段本身.

(define (bool-fragment top prev)
  (define parse     (language-parse top))
  (define interpret (language-interpret top))
  (struct-copy
   language prev
   [keywords (λ () (list* 'if 'zero? ((language-keywords prev))))]

   [parse
    (λ (s)
      (match s
        [(? boolean? b) (Bool b)]
        [`(if ,c ,t ,e) (If (parse c) (parse t) (parse e))]
        [`(zero? ,e) (IsZero (parse e))]
        [_ ((language-parse prev) s)]))]

   [interpret
    (λ (exp)
      (match exp
        [(Bool b) (inVal (Truth b))]
        [(If c t e)
         (handle (interpret c)
                 (match-lambda
                   [(Truth #t) (interpret t)]
                   [(Truth #f) (interpret e)]
                   [v (inExc (format "if: not a boolean: ~e" v))]))]
        [(IsZero e)
         (handle (interpret e)
                 (match-lambda
                   [(Num n) (inVal (Truth (zero? n)))]
                   [v (inExc (format "zero?: not a number: ~e" v))]))]
        [_ ((language-interpret prev) exp)]))]))
