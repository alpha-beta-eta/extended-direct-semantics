#lang racket/base
(require rackunit racket/list "main.rkt")

;; 只看结果的值部分
(define (value-of p [lang core-scheme]) (answer-value (run p lang)))
(define (error? v) (Exc? v))

;; ---------------------------------------------------------------------------
;; 基础与算术
(check-equal? (value-of '(add1 (add1 (sub1 5)))) (Num 6))
(check-pred error? (value-of 'err))
(check-pred error? (value-of '(add1 err)))
(check-pred error? (value-of '(add1 #f)))

;; Pure Scheme
(check-equal? (value-of '((lambda (x) (add1 x)) 41)) (Num 42))
(check-equal? (value-of '(((lambda (x) (lambda (y) x)) 1) 2)) (Num 1))
(check-pred error? (value-of '(5 5)))
(check-equal? (value-of '(if (zero? 0) 1 2)) (Num 1))
(check-equal? (value-of '(if (zero? 3) 1 2)) (Num 2))
(check-pred error? (value-of '(if 0 1 2)))
;; 未绑定变量 (开放程序) 也是 Exc, 而不是 Racket 异常; 存储副作用照样保留
(check-equal? (value-of 'y) (Exc "unbound variable: y"))
(check-equal? (value-of '(throw k 1)) (Exc "unbound variable: k"))
(check-equal? (run '((lambda (r) y) (ref 3)))
              (answer (Exc "unbound variable: y") (hasheq 'store (hasheqv 0 (Num 3)))))
;; 错误会穿过任意多层 handler 传播到管理者
(check-pred error? (value-of '((lambda (x) (add1 (add1 x))) (sub1 #t))))

;; 用 Z 不动点组合子写递归: add(m, n)
(define Z '(lambda (f)
             ((lambda (x) (f (lambda (v) ((x x) v))))
              (lambda (x) (f (lambda (v) ((x x) v)))))))
(define add
  `(,Z (lambda (add)
         (lambda (m)
           (lambda (n)
             (if (zero? m) n (add1 ((add (sub1 m)) n))))))))
(check-equal? (value-of `((,add 20) 22)) (Num 42))
(check-equal? (value-of `((,add 20) 22) pure-scheme) (Num 42))

;; ---------------------------------------------------------------------------
;; State Scheme
(define (seq e1 e2) `((lambda (_) ,e2) ,e1))
(check-equal? (value-of '(deref (ref 7))) (Num 7))
(check-equal? (value-of `((lambda (r) ,(seq '(setref! r (add1 (deref r))) '(deref r)))
                          (ref 41)))
              (Num 42))
(check-equal? (value-of '(ref 0)) (Loc 0))
(check-equal? (value-of '((lambda (a) ((lambda (b) b) (ref 2))) (ref 1))) (Loc 1))
(check-pred error? (value-of '(deref 3)))
;; 最终的存储也是答案的一部分; 错误发生之前的副作用保留在存储中
(let ([ans (run `((lambda (r) ,(seq '(setref! r 9) 'err)) (ref 0)))])
  (check-pred error? (answer-value ans))
  (check-equal? (hash-ref (answer-resources ans) 'store) (hasheqv 0 (Num 9))))

;; ---------------------------------------------------------------------------
;; Control Scheme
(check-equal? (value-of '(add1 (catch k 5))) (Num 6))
(check-equal? (value-of '(add1 (catch k (sub1 (throw k 10))))) (Num 11))
;; throw 丢弃当前延续 (这里的 err 永远不会被求值)
(check-equal? (value-of '(catch k (add1 ((lambda (x) err) (throw k 0))))) (Num 0))
(check-pred error? (value-of '((lambda (x) (throw x 1)) 5)))
;; 延续可以逃出 catch, 再被重新进入 (延续是第一级的):
;;   k 被调用两次; 第二次 throw 回到 catch 处, 把 n 设为 0, 于是返回 100.
(check-equal?
 (value-of '((lambda (r)
               ((lambda (n)
                  (if (zero? n)
                      100
                      ((lambda (k) (throw k 0)) (deref r))))
                (catch k ((lambda (_) 1) (setref! r k)))))
             (ref 0)))
 (Num 100))

;; ---------------------------------------------------------------------------
;; 子语言: 省略一个片段, 解释器中就没有相应的子句.
;; parse 认识全部构造, 没有片段认领的构造传到基础语言, 报 can't interpret.
(check-exn #rx"can't interpret" (λ () (run '(ref 0) pure-scheme)))
(check-exn #rx"can't interpret" (λ () (run '(catch k 1) state-scheme)))
(check-equal? (value-of '(add1 1) (make-language arith-mixin)) (Num 2))
(check-exn #rx"can't interpret" (λ () (run '((lambda (x) x) 1) (make-language arith-mixin))))

;; 具体语法 (syntax.rkt): 关键字不能作变量, 写错的构造不是应用
(check-equal? (parse '((lambda (x) (add1 x)) 41))
              (App (Lam 'x (Add1 (Var 'x))) (Int 41)))
(check-exn #rx"can't parse" (λ () (parse '(lambda (add1) 1))))
(check-exn #rx"can't parse" (λ () (parse '(catch if 1))))
(check-exn #rx"can't parse" (λ () (parse '(if 1))))

;; ---------------------------------------------------------------------------
;; 组合顺序无关紧要: 对全部 5! = 120 种顺序, 结果都相同
(define all-mixins (list arith-mixin cbv-mixin bool-mixin control-mixin store-mixin))
(define programs
  (list '(add1 (add1 0))
        `((,add 3) 4)
        '(add1 (catch k (sub1 (throw k 10))))
        `((lambda (r) ,(seq '(setref! r (add1 (deref r))) '(deref r))) (ref 41))
        '(if 1 2 3)))
(define expected (map value-of programs))
(for ([order (in-permutations all-mixins)])
  (define lang (apply make-language order))
  (check-equal? (map (λ (p) (value-of p lang)) programs) expected))

;; ---------------------------------------------------------------------------
;; 稳定指称 (第3.5节): 核心语言中的表达式在任何扩展中都指称同一个值.
(define pure-programs
  (list '(add1 (sub1 7)) `((,add 5) 6) '(if (zero? 1) #t #f) '(add1 #t)))
(for* ([p (in-list pure-programs)]
       [lang (in-list (list state-scheme control-scheme core-scheme))])
  (check-equal? (value-of p lang) (value-of p pure-scheme)))

;; ---------------------------------------------------------------------------
;; 非确定性 (nondet.rkt): 程序的值是全部解, 按从左到右的顺序
(define (solutions p [lang nondet-core-scheme]) (value-of p lang))
(define (sols . ns) (Solutions (map Num ns)))
(check-equal? (solutions '(amb 1 2)) (sols 1 2))
(check-equal? (solutions 'fail) (sols))
(check-equal? (solutions '(add1 (amb 1 (amb 2 fail)))) (sols 2 3))
(check-equal? (solutions '(amb (amb 1 2) (amb 3 4))) (sols 1 2 3 4))
;; 句柄就是其余的计算, 管理者把它运行两次: 两个 amb 给出 2 × 2 个解
(check-equal? (solutions `((,add (amb 1 2)) (amb 10 20))) (sols 11 21 12 22))
;; upto n: 0..n 中的任意一个数; 用 fail 剪枝
(define upto
  `(,Z (lambda (upto) (lambda (n) (if (zero? n) 0 (amb n (upto (sub1 n))))))))
(check-equal? (solutions `(,upto 3)) (sols 3 2 1 0))
(check-equal? (solutions `((lambda (x) (if (zero? ((,add x) x)) fail x)) (,upto 2)))
              (sols 2 1))
;; 确定性的程序只有一个解
(check-equal? (solutions '((lambda (x) (add1 x)) 41)) (sols 42))
;; 回溯不撤销存储的修改: 第二个分支读到第一个分支写下的 1. 最终存储也是共用的.
(let ([ans (run `((lambda (r)
                    ,(seq '(amb (setref! r (add1 (deref r))) (setref! r (add1 (deref r))))
                          '(deref r)))
                  (ref 0))
                nondet-core-scheme)])
  (check-equal? (answer-value ans) (sols 1 2))
  (check-equal? (answer-resources ans) (hasheq 'store (hasheqv 0 (Num 2)))))
;; 错误终止整个程序, 其余分支不再运行
(check-equal? (solutions '(amb 1 (amb err 3))) (Exc "err"))
;; 与延续: throw 回到 amb 之前捕获的延续, 每个分支各自 throw 一次
(check-equal? (solutions '(add1 (catch k (amb (throw k 10) 20)))) (sols 11 21))
;; 子语言: 没有 nondet-mixin, amb 无人认领
(check-exn #rx"can't interpret" (λ () (run '(amb 1 2) core-scheme)))

;; 组合顺序无关紧要: 加上 nondet-mixin, 6! = 720 种顺序
(define nondet-programs
  (append programs
          (list `((,add (amb 1 2)) (amb 10 20))
                '(add1 (catch k (amb (throw k 10) 20)))
                `((lambda (r) ,(seq '(amb (setref! r 1) (setref! r 2)) '(deref r))) (ref 0))
                '(amb 1 (amb err 3)))))
(define nondet-expected (map (λ (p) (solutions p)) nondet-programs))
(for ([order (in-permutations (cons nondet-mixin all-mixins))])
  (define lang (apply make-language order))
  (check-equal? (map (λ (p) (value-of p lang)) nondet-programs) nondet-expected))

;; 稳定指称, 差一个单位: 确定性程序在加了非确定性的语言中有唯一的解, 就是它原来的值;
;; 错误仍是同一个错误. 答案的形状变了 --- 这是非确定性与其他片段不同的地方.
(define (unit v) (if (Exc? v) v (Solutions (list v))))
(for* ([p (in-list pure-programs)]
       [lang (in-list (list nondet-scheme nondet-core-scheme))])
  (check-equal? (value-of p lang) (unit (value-of p pure-scheme))))
