#lang racket/base
;; catch 和 throw, 无 mixin 版本. 说明 (为何 catch 借用 λ, 为何 Con 只用来
;; 捕获延续) 见 ../../local/control.rkt.
(require racket/match "base.rkt"
         (except-in "../../local/control.rkt" control-mixin))
(provide control-fragment (all-from-out "../../local/control.rkt"))

;; 值, 动作与处理器与 ../../local/control.rkt 共用, 抽象语法在 ../../syntax.rkt; 这里只有片段本身.

;; 只在 catch 处与它自己的延续之间传递的内部值 (同 ../../local/control.rkt,
;; 它们不对外导出, 所以在这里重新定义)
(struct Captured (k))
(struct Thrown (v))

(define (control-fragment top prev)
  (define interpret  (language-interpret top))
  (define apply-proc (language-apply-proc top))
  (struct-copy
   language prev
   [interpret
    (λ (exp)
      (match exp
        [(Catch x body)
         (handle* ([f (interpret (Lam x body))]
                   [r (inAC (Con (λ (k) (k (Captured k)))))])
           (match r
             [(Captured k) (apply-proc f (K (λ (v) (k (Thrown v)))))]
             [(Thrown v) (inVal v)]))]
        [(Throw x e)
         (handle* ([v (interpret e)]
                   [kv (interpret (Var x))])
           (match kv
             [(K k) (inAC (Con (λ (_current-k) (k v))))]
             [other (inExc (format "throw: not a continuation: ~e" other))]))]
        [_ ((language-interpret prev) exp)]))]

   [top-handler (λ (comp) ((language-top-handler prev) (handle-con comp)))]))
