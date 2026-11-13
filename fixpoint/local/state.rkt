#lang racket/base
;; 状态片段 (get, put, with-state), 无 mixin 版本. 说明见 ../../local/state.rkt.
(require racket/match "base.rkt"
         (except-in "../../local/state.rkt" state-mixin))
(provide state-fragment (all-from-out "../../local/state.rkt"))

;; 句法, 值, 动作与处理器都与 ../../local/state.rkt 共用; 这里只有片段本身.

(define (state-fragment top prev)
  (define parse     (language-parse top))
  (define interpret (language-interpret top))
  (struct-copy
   language prev
   [keywords (λ () (list* 'get 'put 'with-state ((language-keywords prev))))]

   [parse
    (λ (s)
      (match s
        ['(get) (Get)]
        [`(put ,e) (Put (parse e))]
        [`(with-state ,init ,body) (WithState (parse init) (parse body))]
        [_ ((language-parse prev) s)]))]

   [interpret
    (λ (exp)
      (match exp
        [(Get)   (inAC (GetReq))]
        [(Put e) (handle (interpret e) (λ (v) (inAC (PutReq v))))]
        [(WithState init body)
         (handle (interpret init) (λ (s) (handle-state s (interpret body))))]
        [_ ((language-interpret prev) exp)]))]))
