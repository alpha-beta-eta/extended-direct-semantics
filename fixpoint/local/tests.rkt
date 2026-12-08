#lang racket/base
(require rackunit racket/list "main.rkt"
         (prefix-in old: (only-in "../../main.rkt" run pure-scheme core-scheme answer-value answer-resources)))

(define (value-of p [lang lexical-scheme]) (run p lang))
(define (error? v) (Exc? v))
(define (seq e1 e2) `((lambda (_) ,e2) ,e1))
(define all-langs (list lexical-scheme dynamic-scheme cbn-scheme))

;; ---------------------------------------------------------------------------
;; 基础, 算术, 布尔: 三种语言中都一样
(for ([lang all-langs])
  (check-equal? (value-of '(add1 (add1 (sub1 5))) lang) (Num 6))
  (check-pred error? (value-of 'err lang))
  (check-pred error? (value-of '(add1 #f) lang))
  (check-equal? (value-of '(if (zero? 0) 1 2) lang) (Num 1))
  (check-equal? (value-of '((lambda (x) (add1 x)) 41) lang) (Num 42))
  (check-pred error? (value-of '(5 5) lang))
  (check-pred error? (value-of 'x lang)))

;; ---------------------------------------------------------------------------
;; 词法 vs 动态作用域
;; 《Having an Effect》中的例子: 动态作用域下 z 的请求逃出了它的处理器.
(define kiselyov '(((lambda (z) (lambda (x) (z x))) (lambda (y) (add1 y))) 1))
(check-equal? (value-of kiselyov lexical-scheme) (Num 2))
(check-equal? (value-of kiselyov cbn-scheme) (Num 2))
(check-pred error? (value-of kiselyov dynamic-scheme))
(check-regexp-match #rx"unhandled request.*VarReq 'z" (Exc-msg (value-of kiselyov dynamic-scheme)))

;; 返回闭包的柯里化函数只在词法作用域下成立
(check-equal? (value-of '(((lambda (x) (lambda (y) x)) 1) 2) lexical-scheme) (Num 1))
(check-equal? (value-of '(((lambda (x) (lambda (y) x)) 1) 2) cbn-scheme) (Num 1))
(check-pred error? (value-of '(((lambda (x) (lambda (y) x)) 1) 2) dynamic-scheme))

(define shadow '((lambda (x) ((lambda (f) ((lambda (x) (f 0)) 10)) (lambda (y) x))) 1))
(check-equal? (value-of shadow lexical-scheme) (Num 1))
(check-equal? (value-of shadow dynamic-scheme) (Num 10))

;; 递归: 传值用 Z, 传名可以直接用 Y
(define Z '(lambda (f)
             ((lambda (x) (f (lambda (v) ((x x) v))))
              (lambda (x) (f (lambda (v) ((x x) v)))))))
(define Y '(lambda (f) ((lambda (x) (f (x x))) (lambda (x) (f (x x))))))
(define (add fix)
  `(,fix (lambda (add)
           (lambda (m)
             (lambda (n)
               (if (zero? m) n (add1 ((add (sub1 m)) n))))))))
(check-equal? (value-of `((,(add Z) 20) 22) lexical-scheme) (Num 42))
(check-equal? (value-of `((,(add Z) 20) 22) cbn-scheme) (Num 42))
(check-equal? (value-of `((,(add Y) 20) 22) cbn-scheme) (Num 42))

;; ---------------------------------------------------------------------------
;; 传名调用: 实参只在被引用时求值, 每次引用都重新求值
(check-equal? (value-of '((lambda (x) 1) err) cbn-scheme) (Num 1))
(check-pred error? (value-of '((lambda (x) 1) err) lexical-scheme))
(check-equal? (value-of '(with-state 0 ((lambda (x) (add1 x)) (put (add1 (get)))))
                        cbn-scheme)
              (Num 2))
(check-equal? (value-of '(with-state 0 ((lambda (x) (if (zero? x) x x)) (put (add1 (get)))))
                        cbn-scheme)
              (Num 2))                  ; 引用了两次, put 执行了两次
(check-equal? (value-of '(with-state 0 ((lambda (x) (if (zero? x) x x)) (put (add1 (get)))))
                        lexical-scheme)
              (Num 1))                  ; 传值: put 只执行一次

;; ---------------------------------------------------------------------------
;; 状态: 局部的, 可嵌套的处理器
(check-equal? (value-of `(with-state 41 ,(seq '(put (add1 (get))) '(get)))) (Num 42))
(check-pred error? (value-of '(get)))          ; 没有人回答 get
(check-regexp-match #rx"unhandled request" (Exc-msg (value-of '(add1 (get)))))
;; 内层的 get 由最近的 with-state 回答; 外层的状态不受影响
(check-equal? (value-of `(with-state 1
                           ,(seq '(with-state 100 (put 200)) '(get))))
              (Num 1))
(check-equal? (value-of '(with-state 1 (with-state 100 (add1 (get))))) (Num 101))
;; 状态与闭包: 闭包的处理器把 get 原样上交
(check-equal? (value-of `(with-state 5 ((lambda (f) (f 0)) (lambda (y) (add1 (get))))))
              (Num 6))
;; 动态作用域下, 状态与变量互不干扰
(check-equal? (value-of `(with-state 5 ((lambda (x) (add1 (get))) 0)) dynamic-scheme)
              (Num 6))

;; ---------------------------------------------------------------------------
;; 延续
(for ([lang all-langs])
  (check-equal? (value-of '(add1 (catch k 5)) lang) (Num 6))
  (check-equal? (value-of '(add1 (catch k (sub1 (throw k 10)))) lang) (Num 11))
  (check-pred error? (value-of '((lambda (x) (throw x 1)) 5) lang)))
(check-equal? (value-of '(catch k (add1 ((lambda (x) err) (throw k 0))))) (Num 0))

;; 状态随延续回滚: k 是在 with-state 之内捕获的, 它包含了 handle-state 当时的
;; 状态 0. throw 之后 put 5 的效果消失了. 这与原实现不同 --- 在那里存储由管理者
;; 掌管, 不在延续之中, 于是 throw 之后仍然读到 5 (见 ../tests.rkt).
(check-equal? (value-of `(with-state 0
                           ((lambda (v) (get))
                            (catch k ,(seq '(put 5) '(throw k 7))))))
              (Num 0))
;; 而在 throw 发出之前读状态, 读到的是当前状态 5
(check-equal? (value-of `(with-state 0
                           (catch k ,(seq '(put 5) '(throw k (get))))))
              (Num 5))

;; ---------------------------------------------------------------------------
;; 组合顺序仍然无关紧要
(define all-fragments (list arith-fragment bool-fragment state-fragment lexical-fragment control-fragment))
(define programs
  (list '(add1 (add1 0))
        `((,(add Z) 3) 4)
        '(add1 (catch k (sub1 (throw k 10))))
        `(with-state 41 ,(seq '(put (add1 (get))) '(get)))
        '(get)
        '(if 1 2 3)))
(define expected (map value-of programs))
(for ([order (in-permutations all-fragments)])
  (define lang (apply make-language order))
  (check-equal? (map (λ (p) (value-of p lang)) programs) expected))

;; ---------------------------------------------------------------------------
;; 稳定指称, 跨越两种框架: 纯函数式程序在原实现的 Pure Scheme 中与在这里的
;; 两种词法作用域的语言中给出同一个值 (值的结构体是共用的). 动态作用域
;; 不在此列: 它改变了 λ 的意义, 是另一个语言而不是 Pure Scheme 的扩展.
(define pure-programs
  (list '(add1 (sub1 7)) `((,(add Z) 5) 6) '(if (zero? 1) #t #f)
        '(((lambda (x) (lambda (y) x)) 1) 2)))
(for* ([p (in-list pure-programs)]
       [lang (in-list (list lexical-scheme cbn-scheme))])
  (check-equal? (value-of p lang) (old:answer-value (old:run p old:pure-scheme))))

;; 子语言
(check-equal? (value-of '(add1 1) (make-language arith-fragment)) (Num 2))
(check-exn #rx"can't interpret" (λ () (run '(get) (make-language arith-fragment lexical-fragment))))

;; ===========================================================================
;; 变量与 ref 共用一个存储 (cells.rkt, store.rkt)
(define (cell p) (value-of p cell-scheme))
(define (store-of p)
  (define-values (v s) (run/store p cell-scheme))
  s)

;; 普通的 λ 演算不受影响
(check-equal? (cell '((lambda (x) (add1 x)) 41)) (Num 42))
(check-equal? (cell kiselyov) (Num 2))
(check-equal? (cell shadow) (Num 1))
(check-equal? (cell '(((lambda (x) (lambda (y) x)) 1) 2)) (Num 1))
(check-equal? (cell `((,(add Z) 20) 22)) (Num 42))
(check-regexp-match #rx"unbound variable: x" (Exc-msg (cell 'x)))
(check-pred error? (cell '(5 5)))

;; M⟦x⟧ = M⟦(deref (addr x))⟧
(check-equal? (cell '((lambda (x) (deref (addr x))) 5)) (Num 5))
(check-pred Loc? (cell '((lambda (x) (addr x)) 5)))
;; 经由变量的地址写入, 变量随之改变: int *p = &x; *p = 9; return x;
(check-equal? (cell '((lambda (x) ((lambda (p) ((lambda (_) x) (setref! p 9))) (addr x))) 1))
              (Num 9))
;; addr 只接受变量名 (它是名字解析, 不是求值)
(check-exn #rx"can't parse" (λ () (cell '(addr (ref 0)))))

;; set! = (setref! (addr x) e). 闭包的符号表记录的是位置, 所以闭包看得见外面的 set!
;; (lexical-scheme 中闭包记录的是值, 没有 set! 可言).
(check-equal? (cell '((lambda (x) ((lambda (f) ((lambda (_) (f 0)) (set! x 2))) (lambda (y) x))) 1))
              (Num 2))
;; 计数器: 两次调用共享同一个单元 n
(check-equal? (cell `((lambda (c) ,(seq '(c 0) '(c 0)))
                      ((lambda (n) (lambda (_) ,(seq '(set! n (add1 n)) 'n))) 0)))
              (Num 2))
;; 每次应用分配一个 *新* 单元: 同一个 λ 的两次调用互不干扰
(check-equal? (cell `((lambda (f) ,(seq '(f 5) '(f 0)))
                      (lambda (x) ,(seq '(set! x (add1 x)) 'x))))
              (Num 1))

;; 变量确实住在存储里: 每次应用分配一个单元, 与 ref 的单元编号连续
(check-equal? (store-of '(add1 1)) (hasheqv))
(check-equal? (store-of '((lambda (x) ((lambda (y) x) 2)) 1)) (hasheqv 0 (Num 1) 1 (Num 2)))
(check-equal? (store-of '((lambda (r) (deref r)) (ref 42))) (hasheqv 0 (Num 42) 1 (Loc 0)))

;; 存储不随延续回滚 (它是资源处理器, 在 handle-con 之外), 与原实现一致;
;; 对比上面 with-state 的 "状态随延续回滚".
(check-equal? (cell `((lambda (r) ((lambda (v) (deref r))
                                   (catch k ,(seq '(setref! r 5) '(throw k 7)))))
                      (ref 0)))
              (Num 5))
;; 变量也在存储里, 所以 set! 过的变量同样不回滚
(check-equal? (cell `((lambda (x) ((lambda (v) x)
                                   (catch k ,(seq '(set! x 5) '(throw k 7)))))
                      0))
              (Num 5))

;; 稳定指称: 原实现 Core Scheme (变量在环境中, 存储在管理者手中) 的程序,
;; 在这里给出同一个值
(define core-programs
  (list '(add1 (add1 0))
        `((,(add Z) 3) 4)
        '(add1 (catch k (sub1 (throw k 10))))
        `((lambda (r) ,(seq '(setref! r (add1 (deref r))) '(deref r))) (ref 41))
        '((lambda (r)
            ((lambda (n)
               (if (zero? n) 100 ((lambda (k) (throw k 0)) (deref r))))
             (catch k ((lambda (_) 1) (setref! r k)))))
          (ref 0))
        `((lambda (r) ((lambda (v) (deref r))
                       (catch k ,(seq '(setref! r 5) '(throw k 7)))))
          (ref 0))
        '(if (zero? 1) #t #f)))
(for ([p (in-list core-programs)])
  (check-equal? (cell p) (old:answer-value (old:run p old:core-scheme))))

;; 组合顺序无关紧要
(define cell-fragments (list arith-fragment bool-fragment store-fragment cell-fragment control-fragment))
(define cell-expected (map cell core-programs))
(for ([order (in-permutations cell-fragments)])
  (define lang (apply make-language order))
  (check-equal? (map (λ (p) (value-of p lang)) core-programs) cell-expected))

;; 只有 ref 没有 λ 的子语言
(check-equal? (value-of '(deref (ref (add1 1))) (make-language store-fragment arith-fragment)) (Num 2))

;; ===========================================================================
;; 多个存储: (with-store e) 在程序内部安装一个区域
(define (dangling? v) (and (Exc? v) (regexp-match? #rx"dangling" (Exc-msg v))))

;; 区域里的 ref 分配在区域里, 不在顶层存储里
(check-equal? (cell '(with-store (deref (ref 5)))) (Num 5))
(let-values ([(v s) (run/store '(with-store (deref (ref 5))) cell-scheme)])
  (check-equal? s (hasheqv)))
;; 外层的位置由外层回答: 区域把它不拥有的 Der/Set 上交
(check-equal? (cell '((lambda (r) (with-store (deref r))) (ref 5))) (Num 5))
(check-equal? (cell `((lambda (r) ,(seq '(with-store (setref! r 6)) '(deref r))) (ref 5)))
              (Num 6))
;; 嵌套区域: 新单元分配在最近的区域里, 每个位置由拥有它的区域回答
(check-equal? (cell '(with-store
                      ((lambda (a)
                         (with-store
                          ((lambda (b) ((lambda (_) (deref a)) (setref! a (add1 (deref b)))))
                           (ref 10))))
                       (ref 0))))
              (Num 11))
;; 位置编号全局唯一 (由顶层的 Fresh 计数器发放), 区域之间不会混淆
(let-values ([(v s) (run/store `((lambda (r) ,(seq '(with-store (ref 0)) '(ref 1))) (ref 2))
                               cell-scheme)])
  ;; 0: (ref 2), 1: 变量 r, 2: 区域里的 (ref 0), 3: 变量 _, 4: (ref 1)
  (check-equal? (hash-keys s #t) '(0 1 3 4)))   ; 2 号在已经退出的区域里

;; 出错时最终存储丢失: 错误请求越过 handle-store 一直上交到顶层, 存储没有正常退出.
;; 原实现的管理者则在错误之前的资源上给出答案.
(let ([p '((lambda (r) (add1 #t)) (ref 3))])
  (let-values ([(v s) (run/store p cell-scheme)])
    (check-pred error? v)
    (check-false s))
  (check-equal? (old:answer-resources (old:run p old:core-scheme))
                (hasheq 'store (hasheqv 0 (Num 3)))))

;; 位置逃出它的区域就悬空了
(check-pred dangling? (cell '(deref (with-store (ref 1)))))
(check-pred dangling? (cell '(setref! (with-store (ref 1)) 2)))
;; 变量单元分配在 *调用处* 的区域里, 像栈帧. 闭包带着住在已退出区域里的
;; 变量逃出来: C 中返回局部变量地址的错误. 没有 with-store 时一切正常.
(check-pred dangling? (cell '((with-store ((lambda (x) (lambda (y) x)) 1)) 2)))
(check-equal? (cell '(((lambda (x) (lambda (y) x)) 1) 2)) (Num 1))
;; 只要变量在区域之外分配, 闭包就可以在区域内创建并逃出来
(check-equal? (cell '((lambda (x) ((with-store (lambda (y) x)) 2)) 1)) (Num 1))

;; 区域在延续之中: 内容随延续回滚 (与 with-state 一样), 顶层存储则不回滚
(check-equal? (cell `(with-store
                      ((lambda (r) ((lambda (v) (deref r))
                                    (catch k ,(seq '(setref! r 5) '(throw k 7)))))
                       (ref 0))))
              (Num 0))
(check-equal? (cell `((lambda (r) ((lambda (v) (deref r))
                                   (catch k ,(seq '(setref! r 5) '(throw k 7)))))
                      (ref 0)))
              (Num 5))
;; 回滚掉的分配: 被 throw 带出来的位置悬空, 而不是与之后分配的位置别名.
;; (若区域自己用 hash-count 数位置, l 与 (ref 2) 都会是 0, 结果是错误的 2.)
(check-pred dangling? (cell '(with-store
                              ((lambda (l) ((lambda (m) (deref l)) (ref 2)))
                               (catch k (throw k (ref 1)))))))

;; 没有 with-store 的程序不受影响 (上面的 core-programs 与排列测试仍然成立);
;; 有 with-store 的程序在不同组合顺序下结果也相同
(define region-programs
  (list '((lambda (r) (with-store (deref r))) (ref 5))
        '(deref (with-store (ref 1)))
        `(with-store ((lambda (r) ((lambda (v) (deref r))
                                   (catch k ,(seq '(setref! r 5) '(throw k 7)))))
                      (ref 0)))))
(define region-expected (map cell region-programs))
(for ([order (in-permutations cell-fragments)])
  (define lang (apply make-language order))
  (check-equal? (map (λ (p) (value-of p lang)) region-programs) region-expected))

;; ===========================================================================
;; 与 mixin 版本 (../../local/main.rkt) 对照: 同一程序在四个语言中结果相同.
(require (prefix-in mixin: (only-in "../../local/main.rkt" run lexical-scheme
                                    dynamic-scheme cbn-scheme cell-scheme)))
(for* ([p (in-list (append programs core-programs region-programs))]
       [langs (in-list (list (cons lexical-scheme mixin:lexical-scheme)
                             (cons dynamic-scheme mixin:dynamic-scheme)
                             (cons cbn-scheme     mixin:cbn-scheme)
                             (cons cell-scheme    mixin:cell-scheme)))])
  (define (safe thunk) (with-handlers ([exn:fail? exn-message]) (thunk)))
  (check-equal? (safe (λ () (run p (car langs))))
                (safe (λ () (mixin:run p (cdr langs))))))

;; ===========================================================================
;; 非确定性 (nondet.rkt): 与 mixin 版本对照
(require (prefix-in mixin: (only-in "../../local/main.rkt" nondet-scheme nondet-cell-scheme run/store)))
(define bump `((lambda (_) (get)) (amb (put (add1 (get))) (put (add1 (get))))))
(define nondet-programs
  (list '(collect (amb 1 (amb 2 fail)))
        `(collect ((,(add Z) (amb 1 2)) (amb 10 20)))
        '(collect (amb (collect (amb 1 2)) 3))
        '(collect (add1 (catch k (amb (throw k 10) 20))))
        `(collect (with-state 0 ,bump))
        `(with-state 0 (collect ,bump))
        '(amb 1 2)))
(check-equal? (value-of (list-ref nondet-programs 4) nondet-scheme)
              (Solutions (list (Num 1) (Num 1))))
(check-equal? (value-of (list-ref nondet-programs 5) nondet-scheme)
              (Solutions (list (Num 1) (Num 2))))
(for ([p (in-list nondet-programs)])
  (check-equal? (run p nondet-scheme) (mixin:run p mixin:nondet-scheme)))
(for ([p (in-list (list '(collect (amb (ref 1) (ref 2)))
                        `(collect ((lambda (r) ,(seq '(amb (setref! r 1) (setref! r 2)) '(deref r)))
                                   (ref 0)))))])
  (define-values (v1 s1) (run/store p nondet-cell-scheme))
  (define-values (v2 s2) (mixin:run/store p mixin:nondet-cell-scheme))
  (check-equal? (list v1 s1) (list v2 s2)))
