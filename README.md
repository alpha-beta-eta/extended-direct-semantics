# 扩展直接语义 (Extended Direct Semantics) 的 Racket 实现

Cartwright & Felleisen,《Extensible Denotational Language Specifications》第4章与附录B中
"组合解释器" 的现代 Racket 移植. 原代码用的是 Rice Scheme 的第一级模块系统
(`module` / `import`) 和 `define-const-structure`, 在现代 Racket 中无法运行.

## 运行

```bash
racket main.rkt
```

```bash
raco test tests.rkt
```

```racket
> (require "main.rkt")
> (run '(add1 (catch k (sub1 (throw k 10)))))
(answer (Num 11) '#hasheq((store . #hasheqv())))
> (run '((lambda (r) ((lambda (_) (deref r)) (setref! r 42))) (ref 0)))
(answer (Num 42) (hasheq 'store (hasheqv 0 (Num 42))))
```

## 文件

| 文件 | 内容 | 原文 |
|---|---|---|
| `framework.rkt` | 计算 `Val`/`FX`, `handle`, 环境 | 图3, 图10, 图11 |
| `syntax.rkt` | 全部抽象语法 (所有实现共用) 与 `parse` | |
| `base.rkt` | 语言接口 `language<%>`, 基础语言 `base%` (`loop`, `err`), `make-language` | 图7 |
| `arith.rkt` | `n`, `(add1 e)`, `(sub1 e)` | 图12 |
| `cbv.rkt` | `x`, `(lambda (x) e)`, `(e e)` | 图8 |
| `bool.rkt` | `#t`, `#f`, `(if e e e)`, `(zero? e)` | 图5 (原文代码省略了这一片段) |
| `control.rkt` | `(catch x e)`, `(throw x e)` | 图6, 图9 |
| `store.rkt` | `(ref e)`, `(deref e)`, `(setref! e e)` | 图4, 图13, 图14 |
| `nondet.rkt` | `fail`, `(amb e e)`; 答案是全部解 | 原文没有, 见下文 "非确定性" |
| `main.rkt` | 组合出 Pure / State / Control / Core Scheme, 以及加上非确定性的 `nondet-scheme` / `nondet-core-scheme` | 第4章末尾 |
| `tests.rkt` | 测试 | |

## 与原代码的对应

**语言变换器 = mixin.** 原文中, 语言是导出 `Interpreter`, `Admin`, `Resources`
的模块, 语言片段是从模块到模块的函数. 这里语言是一个类, 语言片段是从类到类的
函数 (Racket 的 `mixin`):

| 原文 | 这里 |
|---|---|
| `InterpPrev` / `AdminPrev` / `ResPrev` | `(super interpret ...)` / `(super admin ...)` / `(super initial-resources)` |
| `InterpTop` / `AdminTop` (组合完毕后定义的全局变量) | 在类内部直接调用 `(interpret ...)` / `(admin ...)`, 由动态分派得到完整语言的方法 |
| `(storeM (controlM (CBVM (arithmM baseM))))` | `(make-language store-mixin control-mixin cbv-mixin arith-mixin)` |

于是不再需要那两个 "先使用后定义" 的全局变量; 也可以同时存在多个不同的语言.

**其他改动:**

- `define-const-structure` → `struct`; `($ Val v)` 模式 → `(Val v)`.
- 新增 `handle*`: `(handle* ([f c1] [a c2]) body)` 是嵌套 `Handler` 的语法糖, 读起来像 `let*`.
- 环境用不可变 `hasheq`; 存储用不可变 `hasheqv` (位置 → 值); 资源是 名字 → 资源 的
  `hasheq`, 代替原文的带标签列表和 `ExtractStore`.
- 新增具体语法, 但它不属于语言: `syntax.rkt` 中的一个普通函数 `parse` 把 S-表达式
  翻译为抽象语法, 关键字表是固定的. 片段只有 `interpret` / `admin` / `initial-resources`,
  与原文一致. `parse` 认识全部构造 (包括 `local/` 的), 所以省略一个片段后,
  相应的构造照样能解析, 只是没有片段认领它, 解释时传到基础语言, 报 `can't interpret`.
  也可以绕开 `parse`, 直接用结构体构造抽象语法, 例如
  `(send core-scheme interpret (Add1 (Int 1)) empty-env)`.
- 错误: 原代码的 `Admin` 遇到错误时抛出 Racket 异常; 这里按图3的规格返回
  `(answer (Exc msg) resources)`, `msg` 说明出错原因 (原代码总是 `'error`).
  未绑定的变量 (开放程序) 也一样: `lookup` 返回计算 `(Exc "unbound variable: x")`,
  而原代码抛出异常. 消息与 `local/` 版本相同.
- `loop` 只打印一次 `looping` 然后发散 (原代码每次递归都打印).

## 测试中验证的性质

- 组合顺序无关紧要: 对 5 个片段的全部 120 种排列, 一组程序的结果都相同.
- 稳定指称 (第3.5节): Pure Scheme 程序在 State / Control / Core Scheme 中的值与在 Pure Scheme 中相同.
- 省略片段得到子语言.
- 第一级延续可以逃出 `catch` 后被再次进入; 错误之前的存储副作用保留在最终资源中.

## 局部处理器版本 (`local/`)

Oleg Kiselyov 在《Having an Effect》(2016/2017) 中重构了同一个框架, 并在两点上
超越了原文. `local/` 用同样的 mixin 风格把这些想法实现了一遍; 计算 `Val`/`FX`,
`handle`, 以及全部抽象语法和值的结构体都与上面的实现共用, 只有解释方式不同.

```bash
racket local/main.rkt
```

```bash
raco test local/tests.rkt
```

**1. 没有中央管理者.** 请求由处理器 (C → C 的普通函数) 回答. 处理器只回答自己认识的
请求, 其余的原样上交 (`forward`); 处理器可以出现在程序内部, 可以嵌套. 抵达顶层仍未
被回答的请求就是错误. 例如状态不再是管理者手中的资源, 而是 `(with-state e₀ e)` 安装的
`handle-state` 的参数; 不在任何 `with-state` 之内的 `(get)` 是错误.

**2. 解释器没有环境参数.** `(interpret exp)` 而不是 `(interpret exp env)`. 变量 `x`
的意义是请求 `(VarReq x)`; 环境只存在于回答这个请求的处理器中. 三种绑定方式只是三种
处理器:

| 片段 | λ 的意义 | 谁回答函数体中的变量请求 |
|---|---|---|
| `dynamic-mixin` | 纯: 一个过程 | 形参由函数自己的处理器回答, 其余的逃到调用处 |
| `lexical-mixin` | 效应 `ClosureReq`: 向上下文索取环境 | 闭包回答全部变量请求, 因而闭包的应用是纯的 |
| `cbn-mixin` | 同上; 应用也发出 `ThunkReq`, 把实参闭合成 thunk | 同上, 变量的回复是重新运行 thunk |

| 文件 | 内容 |
|---|---|
| `local/base.rkt` | `forward`, 语言接口 `local-language<%>`, `base%`, `make-language` |
| `local/arith.rkt`, `local/bool.rkt` | 与原片段相同, 只是去掉了环境参数 |
| `local/state.rkt` | `(get)`, `(put e)`, `(with-state e e)` 与 `handle-state` |
| `local/lambda.rkt` | `dynamic-mixin`, `lexical-mixin`, `cbn-mixin` |
| `local/control.rkt` | `(catch x e)`, `(throw x e)` 与顶层的 `handle-con` |
| `local/store.rkt` | `(ref e)`, `(deref e)`, `(setref! e e)`, `(with-store e)`; `handle-store` (资源处理器) 与 `handle-region`; `run/store` |
| `local/cells.rkt` | `cell-mixin`: 变量是存储中的单元; `(addr x)`, `(set! x e)` |
| `local/nondet.rkt` | `fail`, `(amb e e)`, `(collect e)` 与 `handle-nondet` |
| `local/main.rkt` | `lexical-scheme`, `dynamic-scheme`, `cbn-scheme`, `cell-scheme`, `nondet-scheme`, `nondet-cell-scheme` |
| `local/contract.rkt` | 效应契约: `->e`, `dependent->e`, `with/c`, `pre/c`, `post/c` (不是语言片段) |

**与原实现的行为差异** (都在 `local/tests.rkt` 中检验):

- 片段的组合顺序仍然无关紧要 (120 种排列), 但程序中处理器的嵌套位置有意义.
- 状态随延续回滚: 延续 `k` 包含了 catch 与顶层之间所有局部处理器当时的状态, 所以
  `(with-state 0 ((lambda (v) (get)) (catch k ((lambda (_) (throw k 7)) (put 5)))))` 得到 0;
  原实现中存储由全局管理者掌管, 不在延续之中, 相应的程序读到 5.
  这正是单子变换器中 "StateT 在 ContT 之下还是之上" 的区别, 局部处理器把它带回来了.
- catch 的体不能在 Con 的接收者中运行 (那里已经在所有局部处理器之外了), 所以
  `control.rkt` 只用 Con 捕获延续, 体回到 catch 处运行.
- 稳定指称跨越两种框架: 纯函数式程序在原实现的 Pure Scheme 与这里的
  `lexical-scheme`, `cbn-scheme` 中给出同一个值. 动态作用域改变了 λ 的意义,
  不是 Pure Scheme 的扩展, 例如 `(((lambda (x) (lambda (y) x)) 1) 2)` 在其中报错.
- 出错时最终存储丢失: 错误也是一个请求, 没有处理器回答它, 它越过 `handle-store` 一直
  上交到顶层, 存储没有正常退出. 所以 `run/store` 在出错时返回的存储是 `#f`. 原实现的
  管理者则在错误之前的资源上给出 `(answer (Exc msg) resources)`, 错误之前的存储副作用
  仍然可见.

### 变量与 ref 共用一个存储 (`local/store.rkt`, `local/cells.rkt`)

Kiselyov《Higher-order Programming is an Effect》: "绑定变量本质上是分配在第一级存储中的
单次赋值引用单元". `cell-mixin` 把这句话做成了实现. `lexical-mixin` 的闭包处理器把变量
映射到值; 这里把变量的意义拆成两个请求, 正像编译后的代码那样:

1. **名字解析**: `(addr x)` 发出 `(AddrReq x)`, 由最近的闭包处理器 `handle-addr` 回答 x 的
   *位置*. 环境只是一张符号表, 名字 → 位置.
2. **取值**: 位置交给 `Der` 请求, 由 `handle-store` 回答. 这正是 `(deref r)` 发出的请求.

于是 `M⟦x⟧ = M⟦(deref (addr x))⟧`, 即 C 的 `*&x`. 应用过程就是发出 `Ref` 请求分配一个单元,
再把形参绑定到它的位置. 没有 `set!` 时每个变量单元只写一次; `(set! x e)` 就是
`(setref! (addr x) e)`, 不需要新的请求. 这就是 R⁵RS 指称语义的结构 (环境 Ide → L, 存储 L → E),
在这里由两个处理器分别承担.

```racket
> (require "local/main.rkt")
> (run/store '((lambda (x) ((lambda (p) ((lambda (_) x) (setref! p 9))) (addr x))) 1)
             cell-scheme)
(Num 9)
(hasheqv 0 (Num 9) 1 (Loc 0) 2 (Loc 0))
```

`handle-store` 装在新的 **资源处理器** 层 (`resource-handler`, 在 `handle-con` 之外), 所以
存储不在延续之中, 与原实现中管理者手里的存储一致. 原框架的 "全局资源" 在这里就是 "装在
控制处理器外面的处理器". 存储必须这样安装: 若它随延续回滚, 分配计数器也会回滚, 而被
`throw` 带出来的位置就会与之后分配的位置别名. `with-state` 仍在延续之中, 两者的差别在
测试里有对照.

测试 (`local/tests.rkt` 的最后一节) 检验: λ 演算的结果不变; 原实现 Core Scheme 的程序
(引用单元, 重新进入的延续) 在 `cell-scheme` 中得到同一个值; 每次应用都分配一个单元, 并且
与 ref 的单元编号连续; 5 个片段的 120 种排列结果相同.

### 多个存储: `(with-store e)`

HOPE 说的是 *第一级* 存储: 存储本身是程序里的东西, 可以有多个. `(with-store e)` 在程序内部
安装一个区域处理器 `handle-region`:

- `e` 中的 `Ref` (包括应用过程时为形参分配的单元) 分配在 **最近的** 区域里.
- 区域只回答对 **自己的** 位置的 `Der`/`Set`, 别的原样上交, 由拥有该位置的外层存储回答.
- 位置逃出它的区域就悬空了: 请求一路上交到顶层, 没有人拥有它, 报错 `dangling location`.

因为变量单元分配在 *调用处* 的区域里, 像栈帧一样, 下面这个程序是 C 中 "返回局部变量的地址"
的错误, 在这里被检测出来:

```racket
> (run '((with-store ((lambda (x) (lambda (y) x)) 1)) 2) cell-scheme)
(Exc "deref: dangling location: 0")
> (run '((lambda (x) ((with-store (lambda (y) x)) 2)) 1) cell-scheme)   ; x 在区域外分配
(Num 1)
```

区域装在程序内部, 所以它 **在延续之中**: 重新进入在区域内捕获的延续, 区域的内容回滚,
和 `with-state` 一样; 顶层存储则不回滚. 同一个程序, 存储装在哪里, 结果就不同 (见测试).
这又是 "StateT 在 ContT 之下还是之上" 的区别.

回滚带来了别名问题: 若区域自己用 `hash-count` 数位置, 回滚后计数器也回去了, 被 `throw`
带出来的旧位置会和新分配的位置重合. 所以区域不自己数数, 而是发出 `Fresh` 请求向顶层存储
要一个新位置. 顶层存储在 `handle-con` 之外, 它的计数器从不回滚. 于是被回滚掉的位置变成
悬空位置 (报错), 不会和别的位置别名. 全局唯一的位置名本身也是一种效应, 由最外层的处理器提供.

### 效应契约 (`local/contract.rkt`)

effect-racket (Cameron Moy) 给 "一个函数可以发出哪些请求" 写契约, 并让契约检查本身也能发出
请求. 它建立在 Racket 的 prompt 与续延标记之上; 有了显式的 `Val` / `FX`, 契约就只是从计算到
计算的普通函数, 不需要 racket/contract. 契约是 `(pos neg) ↦ (V → C)`: 投影的结果是一个计算,
所以检查本身可以发出请求; 检查失败是一个没人回答的 `Exc` 请求, 消息开头是该受责备的一方.
这个文件只在元语言中包装过程值 (`Proc`), 不解释句法, 所以不是片段, `fixpoint/` 也不需要另一份.

**`->e eff ret` 是一个只检查, 从不回答的转发处理器:**

    mon(Val v)    = Val v
    mon(FX(k, a)) = FX(λv. mon(k(ret(v))), eff(a))

请求是函数的义务, 回复是上下文的义务. 这就是高阶参数的 blame: 发出效应就是调用上下文提供的
一个隐式的, 动态绑定的函数 (最近的处理器), `->e eff ret` 是这个隐式参数上的 `(-> eff ret)`.
错误不受检查 (这里错误也是请求, 若检查它, 纯契约会把函数体里的错误当成 "发出了效应").
作用域方式决定了什么算效应: 动态作用域中自由变量的 `VarReq` 逃出函数体, 所以
`(->e none/c any/c)` 拒绝引用动态变量的函数, 而词法作用域中闭包回答了全部变量请求.

**契约自己的请求通道.** effect-racket 用续延标记区分契约检查期间的请求; 这里换一种动作
`CReq` 即可. 普通处理器不认识它, 最后的 `forward` 子句自然把它上交; 构造器不导出, 程序无法
伪造或回答它. contract handler 与 `handle-state` 同构, 只是它的 `step : 状态 × 请求 →
(回复 . 新状态)` 拿不到句柄 `k`, 所以契约不能改变控制流, 状态是只为规约存在的 ghost state.
`with/c` 在每次应用时把它装在函数体外, 于是 "我是否在 sort 之内?" 就是一个契约请求
(测试中的不可重入例子); `#:fail` 的默认回复由最外层的 `handle-contract-defaults` 给出.

## 非确定性 (`nondet.rkt`, `local/nondet.rkt`)

原文没有这个片段. 加上它, 是为了与 Kiselyov《Effects Without Monads: Non-determinism》
(tagless-final 风格的 `NDet` 签名: `fail`, `|||`, 观察函数 `run`) 对照, 看同一个效应在
"中央管理者" 和 "局部处理器" 两种框架里各是什么样子. 两个版本共用语法 `fail` / `(amb e₁ e₂)`,
动作 `Choose` / `Empty` 和答案形式 `(Solutions (v ...))`.

`(amb e₁ e₂)` 发出 `Choose`, 问 "走哪一边". 句柄 k 就是其余的计算, 所以回答者可以把它运行
两次. 这与 `catch` 的观察相同: 不必把语义改写成 CPS 或单子, 多次回复就是非确定性.

**中央管理者** (`nondet.rkt`). 管理者先回答 "左", 把 "以右回答 k" 推入待办栈; 一个分支
得到值 (或 `fail`) 时记下解, 再取下一个待办分支. 待办栈和解都是资源. 值的子句截住了基础
语言的子句: 有了这个片段, 一个值不再是答案, 而是一个解.

```racket
> (run '(add1 (amb 1 (amb 2 fail))) nondet-core-scheme)
(answer (Solutions (list (Num 2) (Num 3))) '#hasheq((store . #hasheqv())))
```

- 只有一个管理者, 所以所有分支依次共用全部资源: 回溯 **不撤销** 存储的修改.
  状态的类型是 `s → ([a], s)`, 不是 `s → [(a, s)]`.
- 非确定性只能在顶层观察, 程序内部收集不了一个子表达式的全部解.
- 错误终止整个程序, 其余分支不再运行.
- 稳定指称差一个单位: 确定性程序在加了 `nondet-mixin` 的语言里得到 `(Solutions (list v))`.
  答案的形状变了, 这是它与原文其他片段都不同的地方.

**局部处理器** (`local/nondet.rkt`). `(collect e)` 在程序内部安装 `handle-nondet`, 即 NDet 的
`run`, 只是它现在是程序中的一个构造, 解的表是程序中的值 (`collect` 可以嵌套). 不在任何
`collect` 之内的 `amb` 无人回答, 是错误. 处理器的位置决定语义:

| 程序 | 结果 | 状态 |
|---|---|---|
| `(collect (with-state 0 e))` | `(1 1)` | 每个分支有自己的状态, `s → [(a, s)]` |
| `(with-state 0 (collect e))` | `(1 2)` | 各分支共用, `s → ([a], s)`, 即原实现唯一能给出的那种 |

其中 `e = ((lambda (_) (get)) (amb (put (add1 (get))) (put (add1 (get)))))`. 顶层存储装在
资源处理器层, 在一切 `collect` 之外, 所以与原实现的管理者一样被各分支共用; 测试中检验了
原实现里 `P` 的全部解 (及最终存储) 就是这里 `(collect P)` 的值.

另外两处在测试中检验的现象:

- 传名调用与非确定性: `((lambda (x) (if (zero? x) x x)) (amb 0 1))` 传值时给出 `(0 1)`,
  传名时给出 `(0 1 0 1)`, 因为每次引用 x 都重新运行实参, 也就重新选择一次
  (call-time choice 与 run-time choice 的区别).
- **与原实现的一个反例**: `(add1 (catch k (amb (throw k 10) 20)))`. 原实现给出 `(11 21)`;
  这里 `(collect ...)` 只给出 `(11)`. catch 的 Con 由顶层的 `handle-con` 回答, 捕获的
  延续一直延伸到顶层, 里面包含 collect 的处理器; throw 丢弃当前延续, 当前延续里有 "然后
  运行右分支" 这一步, 右分支就随之丢失. 原实现的待办栈是管理者的资源, 不在延续之中.
  这和 "状态随延续回滚" 是同一回事: 处理器的状态在延续之中, 管理者的资源不在.
  延续若在 amb 之后捕获, 就只到达本分支, 没有这个问题.

`fixpoint/nondet.rkt` 与 `fixpoint/local/nondet.rkt` 是相应的无 mixin 版本.

## 不用 mixin 的版本 (`fixpoint/`)

上面两个实现 (根目录与 `local/`) 都用 Racket 的类与 mixin 表达语言变换器. `fixpoint/` 用
普通的记录和函数把同样的东西再写一遍, 把 mixin 背后的机制直接摆出来 (Cook 与 Reddy 对继承的
指称解释: 类是 "生成器" 的不动点, mixin 是从生成器到生成器的函数):

| mixin 版本 | `fixpoint/` |
|---|---|
| 语言是一个类 / 对象 | 语言是结构体 `language`, 字段都是函数 |
| `(mixin (language<%>) () ...)` | `(define (arith-fragment top prev) (struct-copy language prev [...]))` |
| `(super interpret e ρ)` | `((language-interpret prev) e ρ)`, 即原文的 InterpPrev |
| 片段内部直接调用 `(interpret e ρ)` (动态分派) | `((language-interpret top) e ρ)`, 即原文的 InterpTop |
| `(new (m₁ (m₂ ... base%)))` | `(make-language f₁ f₂ ...)`: `full = f₁(top, f₂(top, ... base))`, 其中 `top = full` |
| `(compose1 m₁ m₂)` | `(combine f₁ f₂)`: 两个片段共享同一个 `top` |
| `(send lang run p)` | `(run p lang)` / `(run-program lang p)` |

"`top = full`" 这个不动点由 `make-language` 中的 `letrec` 取得: `top` 是一个代理记录, 每个字段
推迟到调用时才去查 `full`. 原文中 InterpTop / AdminTop 是组合完毕之后才赋值的全局变量,
这里则是不动点的参数, 所以也可以同时存在多个语言.

只有组合机制不同: 抽象语法, 值, 动作 (以及 `local/` 的全部处理器) 都直接从 mixin 版本的
模块导入, 不重新定义. 因此两个版本的结果可以直接用 `equal?` 比较, 测试中也做了这种对照.
`run/store` 在两个版本中都是函数 `(run/store p lang)`: 它通过 parameter
`current-store-exit` 取得顶层存储退出时的内容 (见 `local/store.rkt`), 不需要给语言新增方法.

```bash
racket fixpoint/main.rkt
racket fixpoint/local/main.rkt
raco test fixpoint/tests.rkt fixpoint/local/tests.rkt
```

## 抽象解释 (`abstract/`)

Darais, Labich, Nguyễn, Van Horn《Abstracting Definitional Interpreters》(ICFP 2017) 把
AAM 的配方用在单子式的定义性解释器上. `abstract/` 把同样的做法搬到根目录的框架上:
论文的单子变换器栈就是这里的中央管理者, 单子运算就是动作.

```bash
racket abstract/main.rkt
raco test abstract/tests.rkt
```

```racket
> (require "abstract/main.rkt")
> (run '((lambda (x) (x x)) (lambda (x) (x x))))   ; 会循环的程序, 分析照样终止
(set)
> (run '(if (zero? (add1 0)) err 5))
(set (Num 5) (Exc "err"))
```

| 论文 | 这里 |
|---|---|
| 开放递归的 `ev`, `(fix (ev-cache ev))` | 片段内部的 `(interpret ...)` 动态分派到完整语言; `cache-mixin` 在最外层 |
| `get-store` / `find` / `ext` | 动作 `GetStore` / `Find` (对值的集合作选择) / `Ext` (取并) |
| `mplus`, `NondetT` | 动作 `Choose`: 管理者把句柄 k 对每个选项各运行一次 |
| StateT (存储) 在 NondetT 之上 | 存储是分支局部的资源, 待办分支连同当时的存储一起保存 |
| StateT+ (缓存) 在 NondetT 之下 | 缓存和结局被所有分支共用 |
| `δ^@` (图5) | `abstract/arith.rkt`: 运算的结果一律是 `(Num 'N)`; `(zero? N)` 发出 `Choose` |
| `alloc^@`, `store-nd@` (图6) | `alloc` 方法 (默认0CFA: 地址就是变量名或 ref 表达式); 存储把地址映射到值的集合 |
| `ev-cache@`, `fix-cache@` (图7, 图8) | `abstract/cache.rkt`: 格局 `(list e ρ σ)`, 输入/输出缓存是管理者的资源, `run` 做 Kleene 迭代 |
| 第6章的存储加宽 | `widen-store-mixin`: 分支不保存存储, 全部共用一个 |

为了让格局只有有限多个, 片段有三处与原实现不同:

- 闭包是数据 `Clo(x, body, ρ)`, 不是 Racket 过程. 过程既不能比较, 也不能作缓存的键.
- 绑定分配在存储中 (AAM 的做法): 环境把变量映射到地址, 变量的值由 `Find` 取得.
  地址用变量名, 所以 (和论文一样) 假定程序中的变量名互不相同, 否则不同的绑定会合并,
  分析仍然可靠, 但不精确.
- `setref!` 是并 (弱更新), `deref` 对位置上的每个值各回复一次.

程序的答案是全部结局的集合, 一个结局是 `(cons 值或错误 存储)` (`run/outcomes`); `run` 只给出值.
错误只结束它所在的分支, 并被缓存记下 (`cache.rkt` 的 `observe` 是一个截住 `Exc` 的 handle),
所以递归深处的错误不会因为命中缓存而丢失. `Loop` 没有结局.

**下推.** 句柄 k 从不进入格局, 也不进入存储. 缓存命中时, 缓存中的结局交给的是这一次调用
自己的 k, 所以调用与返回精确匹配. 论文中这一性质继承自元语言的调用栈; 这里的栈不在 Racket
的栈上, 而在 `handle` 一层层扩大的句柄里, 但只要不把 k 抽象掉, 结论相同. 测试中的例子:

```racket
((lambda (id) ((lambda (a) ((lambda (b) a) (id 2))) (id 1))) (lambda (x) x))   ; ⇒ {1}
```

把延续分配到有限存储中的0CFA会让第二次调用的返回值也流到 `a`, 得到 `{1, 2}`.

**一个对应.** 原实现的 `nondet.rkt` 让各分支共用资源, 回溯不撤销存储. 在具体语义中这是一个
限制; 在抽象语义中, 只要存储更新是并, 它正好就是论文第6章的存储加宽.

**没有做的.**

- `control.rkt`: `catch` 把句柄 k 作为第一级值绑定到变量上, 于是值域中有了无穷多个不能比较的
  闭包, 格局无法有限化. 要处理它, 只能像 AAM 那样把延续也分配到有限的存储中 (Johnson 与
  Van Horn《Abstracting Abstract Control》), 代价是在第一级延续处失去下推的精度.
- `local/`: 状态在处理器的闭包里, 随延续回滚, `cache-mixin` 拿不到它来组成格局.

测试检验了: 上面这些例子; 没有 `cache-mixin` 时分析不终止; 递归深处的错误被保留; 存储加宽时
后一个分支看得到前一个分支写入的值; 原实现 State Scheme 的具体结果都被抽象结果覆盖 (可靠性);
5 个片段的 120 种排列结果相同.
