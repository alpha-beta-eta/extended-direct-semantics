#lang racket/base
(require rackunit racket/list racket/set racket/class racket/match
         "main.rkt"
         (prefix-in c: (only-in "../main.rkt" run state-scheme answer-value Proc)))

(define (vals . xs) (list->set xs))
(define (num n) (Num n))

;; ---------------------------------------------------------------------------
;; 基本值的抽象 (论文第3.2章)
(check-equal? (run '(add1 (add1 0))) (vals N))
(check-equal? (run '(if (zero? 0) 1 2)) (vals (num 1)))
(check-equal? (run '(if (zero? (add1 0)) 1 2)) (vals (num 1) (num 2)))
(check-equal? (run '(add1 #t)) (vals (Exc "add1: not a number: (Truth #t)")))
(check-equal? (run 'y) (vals (Exc "unbound variable: y")))
;; 错误只结束它所在的分支
(check-equal? (run '(if (zero? (add1 0)) err 5)) (vals (Exc "err") (num 5)))

;; 闭包的抽象 (第3.3章): x 被绑定到 1 和 2, 两个值在同一个地址上取并
(check-equal? (run '((lambda (f) ((lambda (_) (f 2)) (f 1))) (lambda (x) x)))
              (vals (num 1) (num 2)))

;; ---------------------------------------------------------------------------
;; 缓存与不动点 (第4章): 会循环的程序也终止
(define omega '((lambda (x) (x x)) (lambda (x) (x x))))
(check-equal? (run omega) (vals))
(check-equal? (run 'loop) (vals))

;; 没有缓存时, 域虽然有限, 分析却不终止
(check-false (sync/timeout 1 (thread (λ () (run omega uncached-state-scheme)))))

(define Z '(lambda (f)
             ((lambda (x) (f (lambda (v) ((x x) v))))
              (lambda (x) (f (lambda (v) ((x x) v)))))))
;; 0CFA 用变量名作地址 (论文的做法, 假定变量名互不相同), 所以这里的变量名
;; 不能与 Z 中的 f, x, v 重复, 否则不同的绑定会落在同一个地址上.
(define (fix-app body arg) `((,Z (lambda (self) (lambda (n) ,body))) ,arg))

(define add
  `(,Z (lambda (add)
         (lambda (m)
           (lambda (n)
             (if (zero? m) n (add1 ((add (sub1 m)) n))))))))
(check-equal? (run `((,add 20) 22)) (vals N))
;; 5 不是 0, 所以最外层的调用只走递归情形, 结果是 N; 实参是 N 时两种情形都可能
(check-equal? (run (fix-app '(if (zero? n) 0 (add1 (self (sub1 n)))) 5)) (vals N))
(check-equal? (run (fix-app '(if (zero? n) 0 (add1 (self (sub1 n)))) '(add1 0)))
              (vals (num 0) N))
;; 论文第4章的第三个例子
(check-equal? (run (fix-app '(if (zero? n) 0 (if (zero? (self (sub1 n))) 2 3)) '(add1 0)))
              (vals (num 0) (num 2) (num 3)))
;; 递归深处的错误也被缓存记下, 不会因为命中缓存而丢失
(check-equal? (run (fix-app '(if (zero? n) err (self (sub1 n))) 3)) (vals (Exc "err")))

;; ---------------------------------------------------------------------------
;; 下推 (第5章): 第一次调用 id 的返回值只流回第一次调用处.
;; 把延续分配到有限存储中的 0CFA 会让第二次调用的返回值 2 也流到 a, 得到 {1, 2}.
(check-equal? (run '((lambda (id)
                       ((lambda (a) ((lambda (b) a) (id 2)))
                        (id 1)))
                     (lambda (x) x)))
              (vals (num 1)))

;; ---------------------------------------------------------------------------
;; 引用单元: setref! 是并 (弱更新)
(check-equal? (run '((lambda (r) ((lambda (_) (deref r)) (setref! r 42))) (ref 0)))
              (vals (num 0) (num 42)))
(check-equal? (run '(deref 5)) (vals (Exc "deref: not a location: (Num 5)")))

;; 非确定性
(check-equal? (run '(amb 1 (amb 2 fail))) (vals (num 1) (num 2)))
(check-equal? (run '(add1 (amb 1 fail))) (vals N))

;; ---------------------------------------------------------------------------
;; 存储加宽 (第6章): 所有分支共用一个存储. 值的集合不变, 但各分支结束时的存储
;; 都是同一个不断增长的存储, 后一个分支看得到前一个分支写入的值.
(define two-writes
  '((lambda (r) ((lambda (_) (deref r)) (amb (setref! r 1) (setref! r 2)))) (ref 0)))
(check-equal? (run two-writes) (vals (num 0) (num 1) (num 2)))
(check-equal? (run two-writes widened-state-scheme) (vals (num 0) (num 1) (num 2)))
(define (stores outcomes) (for/set ([o (in-set outcomes)]) (cdr o)))
(define (r-values σ) (for*/set ([(a vs) (in-hash σ)] #:when (MkRef? a) [v (in-set vs)]) v))
;; 精确版本: 每个分支只看到自己写的值
(check-equal? (for/set ([σ (in-set (stores (run/outcomes two-writes)))]) (r-values σ))
              (set (vals (num 0) (num 1)) (vals (num 0) (num 2))))
;; 加宽版本: 第二个分支的存储里也有第一个分支写的值
(check-true (for/or ([σ (in-set (stores (run/outcomes two-writes widened-state-scheme)))])
              (equal? (r-values σ) (vals (num 0) (num 1) (num 2)))))
(for ([p (list omega `((,add 3) 4) two-writes)])
  (check-true (subset? (run p) (run p widened-state-scheme))))

;; ---------------------------------------------------------------------------
;; 可靠性: 具体解释器 (原实现的 State Scheme) 的结果被抽象结果覆盖.
(define (covers? abstract-vals concrete)
  (for/or ([a (in-set abstract-vals)])
    (match* (a concrete)
      [((Exc _) (Exc _)) #t]
      [((Num 'N) (Num _)) #t]
      [((Clo _ _ _) (c:Proc _)) #t]
      [(_ _) (equal? a concrete)])))
(define deterministic-programs
  (list '(add1 (add1 0))
        '(if (zero? (sub1 1)) 1 2)
        '((lambda (x) (add1 x)) 41)
        '(((lambda (x) (lambda (y) x)) 1) 2)
        '(lambda (x) x)
        '(5 5)
        `((,add 2) 3)
        (fix-app '(if (zero? n) err (self (sub1 n))) 3)
        (fix-app '(if (zero? n) 0 (if (zero? (self (sub1 n))) 2 3)) '(add1 0))
        '((lambda (r) ((lambda (_) (deref r)) (setref! r 42))) (ref 0))
        '((lambda (r) ((lambda (_) (deref r)) (setref! r (add1 (deref r))))) (ref 0))
        '((lambda (id) ((lambda (a) ((lambda (b) a) (id 2))) (id 1))) (lambda (x) x))))
(for ([p (in-list deterministic-programs)])
  (check-true (covers? (run p abstract-state-scheme)
                       (c:answer-value (c:run p c:state-scheme)))
              (format "~s" p)))

;; ---------------------------------------------------------------------------
;; 片段的组合顺序无关紧要 (cache-mixin 在最外层)
(define fragments (list nondet-mixin store-mixin cbv-mixin bool-mixin arith-mixin))
(define order-programs
  (list `((,add 2) 3) two-writes '(if (zero? (add1 0)) err (amb 1 2))))
(define expected (map run order-programs))
(for ([perm (in-permutations fragments)])
  (define lang (apply make-abstract-language cache-mixin perm))
  (check-equal? (map (λ (p) (run p lang)) order-programs) expected))
