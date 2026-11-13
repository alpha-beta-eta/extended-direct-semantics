#lang racket/base
;; 存储片段 (ref, deref, setref!, with-store), 无 mixin 版本. 说明 (顶层存储与
;; 区域, Fresh 请求) 见 ../../local/store.rkt.
(require racket/match "base.rkt"
         (except-in "../../local/store.rkt" store-mixin run/store))
(provide store-fragment run/store
         (all-from-out "../../local/store.rkt"))

;; 句法, 值, 动作与处理器都与 ../../local/store.rkt 共用; 这里只有片段本身.

(define (store-fragment top prev)
  (define parse     (language-parse top))
  (define interpret (language-interpret top))
  (struct-copy
   language prev
   [keywords (λ () (list* 'ref 'deref 'setref! 'with-store ((language-keywords prev))))]

   [parse
    (λ (s)
      (match s
        [`(ref ,e) (MkRef (parse e))]
        [`(deref ,e) (Deref (parse e))]
        [`(setref! ,l ,e) (SetRef (parse l) (parse e))]
        [`(with-store ,e) (WithStore (parse e))]
        [_ ((language-parse prev) s)]))]

   [interpret
    (λ (exp)
      (match exp
        [(MkRef e) (handle (interpret e) (λ (v) (inAC (Ref v))))]
        [(Deref e)
         (handle (interpret e)
                 (match-lambda
                   [(Loc l) (inAC (Der l))]
                   [v (inExc (format "deref: not a location: ~e" v))]))]
        [(SetRef e1 e2)
         (handle* ([l (interpret e1)]
                   [v (interpret e2)])
           (match l
             [(Loc l) (inAC (Set l v))]
             [_ (inExc (format "setref!: not a location: ~e" l))]))]
        [(WithStore e) (handle-region (hasheqv) (interpret e))]
        [_ ((language-interpret prev) exp)]))]

   [resource-handler
    (λ (comp)
      (handle-store (hasheqv) 0 ((language-resource-handler prev) comp)
                    (current-store-exit)))]))

;; 调试用: 同 run, 但同时返回最终的存储. 与 ../../local/store.rkt 中的
;; run/store 接口相同, 只是用 run-program 代替 send.
(define (run/store s lang)
  (call-with-final-store (λ () (run-program lang s))))
