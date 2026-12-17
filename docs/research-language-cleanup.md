# curly 语言精简调研报告

> **已实现（2026-12-17）。** 本文是动手之前的研究记录，文中「没有动代码」「新语法没有 parser」指当时。现行语言见 `docs/language.md`，实现时的裁决见 `docs/design.md` §14。

> **后续**：用户已决定放弃翻译局部性，逐项复核见 [research-modern-subset.md](research-modern-subset.md) §6。其中推翻 D19（函数类型改为多参数，用户已采纳）、重做 C6、改做 C7 和 C8；本报告 §1.2 说 E11 可以删除是错的。

日期：2026-12-17。没有动代码。初稿经过一轮对抗式 review（§9）；之后用户拍板了两项、授权其余自行决定，并追加了 import/export 与 `data` 两个方向（§10、§11），两案已采纳为基线。第三轮评估了 deriving 前置（§12）与其余语法面（§13），并以反方立场复审了全部近期决定（§14）；被推翻或修改的结论已改回各节。第四轮由用户对三个分叉拍板，最终决定与补充规则在 §15；**与前文冲突时以 §15 为准**。

**先说明一处前提出入。** 任务描述里写的是 design.md v0.4、M1 未开始；仓库实际是 **v0.5.4，M1–M3 已实现，M4 除 tree-sitter 与 VS Code 打包外已实现**（§8.5）。所以本报告讨论的不是「实现之前改设计」，而是「对一个已经能用的实现做减法」，第 6 节的路线按后者写。

**证据标注。**「实测」指本次在 GHC 9.4.8、9.6.6、9.12.4 上编译运行过手写的 Haskell 目标代码（`-Wall -Werror`），三个版本结果一致；它只证明*发射目标*可行；新的 curly 语法没有 parser，没有被任何程序解析过。标「实测（9.6.6）」的只跑了一个版本。「使用率」见 §2.1。其余是设计判断。

---

## 0. 结论

1. **把 P5「覆盖而非子集」反过来**：curly 是一个封闭的小语言，编译到 Haskell；表达不了的写 `.hs` 模块。`from-hs` 退出产品，「透传」不再是保留某个写法的理由。P1（局部、纯语法的翻译）保留，它与覆盖面无关，是位置精确和实现简单的来源。
2. **固定方言**：源文件里不再有 `LANGUAGE`，curly 决定开哪些扩展。词法因此只有一种模式，这是单项收益最大的简化。
3. **减少重复写法**：多子句 `fn`、函数守卫、multiway if、`\cases`、声明组 `where`、独立签名、section、反引号中缀并入 `fn` + `match` + `let` + lambda。
4. **符号**：`f@T` 改 `f<T>`，`x :: xs` 改 `[x, ...xs]`，`/=` 改 `!=`，pragma 改 `@inline` 一类的属性；`$`、`$!` 禁用。`.` 组合、`&`、as 模式的 `@` 评估后**保留**。
5. **已拍板**：`f()` 与 `let x <- e` 都保留（用户定）；其余 D3–D12 全部按建议执行（§7）。
6. **import/export（已采纳，复审后有修改）**：导出改为写在声明上的 `export`，模块头不再有列表；导入列表改花括号，`import M as N { x }` 一行同时给出限定名与裸名（§10）。
7. **`data`（已采纳，复审后有修改）**：构造器表用花括号 `data Shape { Circle(Double), … }`，`newtype Age(Int)` 是同名简写（§11）。
8. **deriving 前置到头部（用户定）**：`data Color deriving Show, Eq { Red, Green, Blue }`；不写策略一律按 `stock` 发射（§12、§15.1）。
9. **条件里的匹配写 `=`（用户定）**：`| let Just(x) = m -> …`，匹配失败则该守卫失败；`<-` 只表示从动作或列表取值（§15.2）。
10. **其余语法面**：采纳七处小改，包括尾随 lambda、部分标注、块内匹配 `let … else`（§13、§15.4）。函数类型 `(a, b) -> c` 维持 Haskell 的含义（§15.3）。

---

## 1. 方向调整对现有设计的影响

### 1.1 设计原则

| 原则（§1.1） | 处理 | 新表述 |
|---|---|---|
| P1 纯语法映射 | **保留，一处放宽** | 翻译逐构造、局部、不需要类型与名字解析。采用 §10 之后，模块头的导出表要收集全文件带 `export` 的名字：仍是纯语法，但不再局部 |
| P2 不重命名任何名字 | **改写** | 标识符、模块名、构造器名永不改名；运算符只有一个拼写例外：`!=` 发射成 `/=`（§3.1） |
| P3 无 layout、P4 有限前瞻 | 保留 | 裁剪后更容易满足 |
| P5 覆盖而非子集 | **推翻** | 子集而非覆盖。一个特性要证明自己值得进来，而不是证明自己该被砍掉。表达不了的代码放进同一 component 的 `.hs` 模块 |
| P6 类型层尽量保留 Haskell 记号 | **减弱** | `->`、小写类型变量、`~` 保留；约束统一后置成 `where`，`forall` 的绑定表改尖括号 |
| P7 一种写法 | **收紧** | 消除两种签名、两种 record 声明、两种限定导入、两用的 `where`。「绑定只有 `let p <- e`」照旧。仍留下的例外要写明理由（§4 末尾） |
| 新增 P8 | — | **固定方言**：文件的含义不随扩展开关变化。例外只有 `OverloadedStrings` 与 `NoImplicitPrelude`，两者都不影响词法（§5.1） |

### 1.2 逐章影响

| design.md | 影响 |
|---|---|
| §1 定位 | 重写。「curly 是 Haskell 的一套新表层语法，把同一棵语法树换个方式写」改成「curly 是一门编译到 Haskell 的语言」 |
| §2.1 调用 | 保留 `f(a, b)` ≡ `f a b`。占位符 `_` 删除；`f()` ≡ `f` 保留 |
| §2.2 泛型与 `<` | `TIGHT_LT` 规则保留并扩大用途：表达式里也用它做类型应用；左邻集合要加上 `forall`（§3.2） |
| §2.3 `=>`/`->` | 保留。函数、类、实例、构造器的约束后置成 `where`；类型里的 `=>` 剩两处：高阶类型内部、类方法签名 |
| §2.4 花括号 | 保留块、尾随块、record 构造与更新；`where { }`（声明组、GADT、type family）、`if { }`、`fn { }` 删除 |
| §2.5 块 | 保留「块 = do」与 `let x <- e`；`rec`、`mdo`、`M.do`、`let ?x` 删除 |
| §2.6 `.` | 限定名、字段访问、组合运算符三种都保留；`(.x)` 删除 |
| §2.7 where 与声明组 | `where` 声明组删除；相邻 `let`/`fn` 合并成组的规则保留（局部相互递归需要它，与 `from-hs` 无关） |
| §2.8 运算符 | 取负仍用 `LexicalNegation`，`-x ^ 2` 从 lint 升为语法错误；反引号只剩转义，但按内容分「名字」与「运算符」两类；section 删除，E5 的 section 例外随之消失 |
| §3.5 空白分类 | 去掉 `~`、`?`、`#`、`%`、`$$` 五项，见 §5.2 |
| §4 语法 | §4.1 按 §10 重写，§4.7–§4.10 按 §11 重写；§4.2、§4.3、§4.5、§4.11–§4.14 重写；§4.16、§4.17 的 FFI/default、§4.19 的 CPP 与大部分 TH 引用删除 |
| §4.18 扩展 | 重写为固定方言。「自动开启/不自动开启/影响词法」三张清单合并成一张常量表 |
| §4.20 逃生舱 | 只剩 `.hs` 模块；raw 块删除（§2.5） |
| §5 文法 | 重写，规模明显变小；`VIEW` 标记删除，`LAM` 保留 |
| §6.2 不变量 | E1–E4、E8–E10 保留；E5 缩小；E6（raw 分号）、E7（`__argN`）、E11（`cases`）删除；新增见 §5.3 |
| §6.3、§6.5、§6.6 | 位置映射、构建、编辑器**基本不受影响**，这部分投入全部保留。CPP 的 `#line` 分支删除 |
| §6.4 诊断 | 保留三层结构；至少 L8、L13 因写法消失或升级为语法错误而删除 |
| §6.7 `from-hs` | **删除**。`fmt`、`to-hs --pretty` 保留（后者正是「转换到 Haskell」） |
| §7 覆盖表 | 换成「语言包含什么」的清单；不再为每个 Haskell 特性承诺状态 |
| §8.4 语料指标 | round-trip 与「落 raw 比例」两个指标作废，替代方案见 §6 |
| §10 未决 | 第 10、11、12、14 项结案；第 1、9 项按「保留」结案；第 4、7、19 项缩小 |

### 1.3 与 ReasonML/ReScript 的类比用到哪一步为止

Reason 起初与 OCaml 共用同一棵 AST、可以双向转换；ReScript 则成为单独的语言，v11 起不再支持旧 Reason 语法，v12 起不再接受 `.ml`（[v11](https://rescript-lang.org/docs/manual/migrate-to-v11)、[v12 迁移说明](https://rescript-lang.org/docs/manual/migrate-to-v12)）。本次要求的「不求透传、更干净」在 Reason → ReScript 这条线的方向上，但**不应走到 ReScript 那一步**：`.hs` 与 `.curly` 混用、直接使用 Hackage 是 curly 唯一的生态来源，必须保留。

---

## 2. Haskell 特性裁剪清单

### 2.1 判据与数据

一个特性被砍，需要满足下面至少一条；同时必须有惯用替代，或者能自然地放进 `.hs`：

- **R1 官方已废弃或标为遗留**：依据 [GHC 9.14.2 用户指南](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/control.html)。
- **R2 小众**：使用率低，且不在 GHC2024 里。
- **R3 与更干净的写法重复**：违反「一种写法」。
- **R4 破坏别的东西**：让词法分多种模式，或让位置映射出现特例。

使用率取自 GHC2021 提案的统计（[13951 个 Hackage 包，数据约为 2020 年](https://raw.githubusercontent.com/nomeata/ghc-proposals-stats/master/ext-stats/GHC2021/result.rst)，这里引用 proliferation 一栏，即用到该扩展的包的比例）。两点限制：数据旧，晚出现的扩展（LinearTypes、QualifiedDo、DerivingVia）被低估；Hackage 以库为主，应用代码的分布不同。没有扩展名的写法（`$`、section、多子句等）用本机缓存的 32 个包、379 个模块做正则估计，样本小且偏基础库，只看量级。

### 2.2 第一档：已废弃、遗留、官方不鼓励（R1）

| 特性 | 官方状态 | 替代 |
|---|---|---|
| `DatatypeContexts` | Deprecated，「widely considered a misfeature」 | 约束写在函数或构造器上 |
| `OverlappingInstances`、`IncoherentInstances` | Deprecated（7.10 起） | 逐实例的 `@overlapping` 等属性；`INCOHERENT` 不提供 |
| `TypeInType`、`NullaryTypeClasses` | Deprecated | 无需替代 |
| `CUSKs` | 「legacy feature」，计划废弃，官方替代是独立 kind 签名 | GHC2021 本来就不开；见 §2.3 独立 kind 签名 |
| kind `*`（`StarIsType`） | 「legacy syntax … not recommended」，但 GHC2021 仍默认开启 | `Type`；方言显式加 `NoStarIsType`，使类型层的 `n * 2` 成为乘法（实测） |
| n+k 模式 | Haskell 2010 已移除 | 变量加守卫 |
| Safe Haskell（`safe` 导入） | **没有废弃**，社区讨论过存废、未形成提案（[讨论](https://discourse.haskell.org/t/deprecating-safe-haskell-or-heavily-investing-in-it/5489/12)）；按 R2 砍 | 不提供 |

### 2.3 第二档：小众（R2，多数同时 R4）

| 特性 | 使用率 | 替代写法 |
|---|---|---|
| Arrow 记法 | 2% | 组合子，或 `.hs` |
| `StaticPointers`、`TransformListComp`、`MonadComprehensions` | 0% | `.hs`；后两者用普通函数与块 |
| `ParallelListComp` | 1% | `zip`：`[f(a, b) \| (a, b) <- zip(xs, ys)]` |
| `RecursiveDo`（`mdo`、`rec`） | 1% | `mfix`。多个变量时**不能**在 lambda 参数里直接解构元组，那是严格匹配，能编译但运行时抛 `cyclic evaluation in fixIO`（9.6.6 复核）；要写 `mfix(p => { let (a, b) = p; ... })`（实测），并配 lint |
| `QualifiedDo`、`LinearTypes` | 0%（新，被低估） | `.hs` |
| `ApplicativeDo`、`RebindableSyntax`、`OverloadedLists` | 各 1% | 显式 `<$>`/`<*>`；后两者不提供，它们让同一段代码的含义取决于开关 |
| `ImplicitParams` | 1% | 普通参数或 `ReaderT`。`HasCallStack` 不受影响，它只是一个约束名 |
| `OverloadedLabels` | 1% | 依赖它的库（如 generic-lens 的 `#foo`）在 `.hs` 里包一层 |
| `MagicHash`、unboxed tuple/sum | 4%、3%、0% | 性能原语集中在一个 `.hs` 模块，对外给普通函数。它们使 `x#`、`(#` 改变词法 |
| FFI 声明 | 本机样本 8/32 包 | `.hs`/`.hsc`。绑定层通常本来就是单独的模块 |
| `PackageImports`、`SOURCE` 导入 | 2% | 改 cabal 依赖或拆模块；循环依赖用 `.hs` |
| `PartialTypeSignatures`、`TypeFamilyDependencies`、`QuantifiedConstraints` | 1%、1%、0% | 写全类型；后两者 `.hs` |
| `TypeAbstractions`、`RequiredTypeArguments`、`type data`、可见 kind 应用 | 极低或很新 | `.hs` |
| 独立 kind 签名、`data T : K` | 0%，但在 GHC2021 里 | 按 R3 砍：绑定表上写 kind，`data T<f: Type -> Type>`。**真实损失**：kind 上的多态递归写不出，只能 `.hs` |
| data family 的**定义** | 本机样本 1/32 包 | 关联类型加普通 `data`，或 GADT。不完全等价：data family 是单射的，关联类型不是，个别签名会变成歧义类型 |
| `default` 声明、`RULES`、`ANN`、`SCC` | 低 | `.hs`；`SCC` 用 `-fprof-auto` |
| `UnicodeSyntax`、`UndecidableSuperClasses` | 2%、极低 | 不提供 |

`RoleAnnotations` 使用率 1%，但在 GHC2024 里，而且必须与类型声明同模块（委员会的理由是没有正确的 role，newtype deriving 不安全）。所以给一个属性 `@role(nominal)`，不给独立的声明语法。

### 2.4 第三档：常用，但与更干净的写法重复（R3）

这一档是真正的取舍，代价不为零。

| 特性 | 使用率 | 砍的理由 | 替代 |
|---|---|---|---|
| 多子句函数 | 极常见 | 与 `match` 完全重叠；每个子句重复 `fn name(`；它是独立签名必须存在的主因（§10 第 10 项） | 单个 `fn` + `match`；多参数匹配元组：`match (a, b) { (0, _) -> ... }`。惰性、穿透、GADT 类型细化与多子句一致（实测）。例外：高阶多态的参数放进元组会被单态化，要留在元组外 |
| 独立签名 `f : T` | 极常见 | 多子句删除后不再必需 | 内联标注。没有参数但带约束的值写 `fn tick<m>(): m<()> where MonadState<Int, m> = …`，**现有实现已经接受**。类体内的方法声明例外，仍写 `name: Type` |
| 函数守卫、multiway if | `MultiWayIf` 4% | 与 `if` 链、`match` 守卫重复 | `if/else if/else`。**`match` 分支的 `\|` 守卫原样保留**，含一个模式多条守卫与模式守卫 |
| `\cases`（`fn { }`） | 新 | 与 `match` 重叠；`match { (n, m) -> }` 与 `fn { (n, m) -> }` 外形相同、含义不同 | lambda + `match` |
| 声明组 `where { }` | 样本 27/32 包 | `where` 一词两用；绝大多数用途与块内 `let` 重叠 | 块内 `let`。**真实损失**：`match` 分支上多条守卫共享一个中间值、都不中再落到下一分支，这种写法要把计算抄一遍，或提到 `match` 之前。本机语料里独立成行的守卫组有 519 个，其中「多条守卫 + `where`」32 个，没有 `otherwise` 兜底、会用到穿透的只有 1 个（按缩进做的粗略统计） |
| view pattern | 7% | 表达式嵌进模式，需要 `VIEW` 标记 | 先算再匹配，或守卫里 `\| let p = f(x)`（§13.1 C3；现行写法是 `let p <- f(x)`） |
| `RecordWildCards`（`{ .. }`） | **17%** | 引入读者看不见的名字 | 列出字段 pun，或 `cfg.port` |
| 惰性模式 `~p` | 样本 5/32 包 | `let` 的模式本来就惰性 | `let (a, b) = p`（实测） |
| pattern synonym 的**定义** | 3% | 三种方向、`COMPLETE`、独立签名，语法成本高 | 普通函数，或 `.hs`。**使用**别人的照旧，导入保留 `pattern X` |
| 函数依赖 | 9% | 空白分隔的变量表；关联类型是更清楚的表达 | 关联类型。为已有的 fundep 类（如 `MonadState`）写实例仍可以，但需要 `UndecidableInstances`，已列入方言（实测）。把自己的类改成关联类型后，`deriving newtype` 同样依赖它 |
| `DefaultSignatures` | 6% | 只有库作者需要 | `.hs` |
| 顶层开放 type family 的**定义** | 含在 23% 内 | 与关联类型重叠 | 关联类型；闭合 type family 保留。为别人的 family 写 `type instance`、`data instance`、`newtype instance` **保留**，否则接不上 vector、mono-traversable 一类的库 |
| CPP | **23%** | R4：`-pgmF` 下不能用、函数式宏会被误译、文件头要换一套 `#line` | 兼容层集中到一个 `Compat.hs`；或 cabal 的 `if impl(ghc >= …)` 加不同的 `hs-source-dirs` |
| TH 的声明引用 `[d\| \|]`、模式引用、类型化 TH | 18%（TH 整体） | 宏定义受 stage 限制，本来就在另一个模块；`[d\| \|]` 还要求断句规则的特例 | 宏写在 `.hs`。保留 `$(…)`、`'f`、`''T`，以及**作为宏实参的** `[\| \|]` 与 `[t\| \|]`（它们会引用本模块的类型，搬不出去）。放弃的是 singletons 一类 `$(f([d\| … \|]))` 的库 |
| 列表推导 | 样本 11/32 包 | —（**不砍**） | 不变，生成器仍写 `let x <- xs` |

### 2.5 逃生舱

- **唯一的出口是 `.hs` 模块**，零成本、已实现。
- **raw 块删除。** 初稿想留顶层位置给 role 标注、`SPECIALIZE`、pattern synonym 用，但 raw 内容不解析，curly 无从知道要开什么扩展，而前两者用属性就够。为它要保留 design.md §4.20 的六条补分号规则，不值得。
- 代价：必须与类型同模块、又没有 curly 写法的东西（例如要访问未导出构造器的 pattern synonym），得连同类型一起放进 `.hs`。

### 2.6 明确保留的

ADT、record、newtype、GADT、存在量化、RankN、多参数类型类、关联类型、闭合 type family、`DataKinds`、类型层字面量与中缀类型运算符的使用、`deriving`（含 `newtype`、`anyclass`、`via`、独立 deriving）、bang pattern 与严格字段、类型应用、尾随块、列表推导与区间、自定义运算符与 fixity、quasi-quote、TH splice。`GADTs`、`DataKinds` 各 13%、`TypeFamilies` 23%、`RankNTypes` 21%，砍掉它们会让 curly 写不了主流 Haskell 库。

---

## 3. 符号修订与禁用

### 3.1 唯一的运算符改名：`!=`

`!=` 发射成 `/=`。`/=` 在多数主流语言里是「除后赋值」。规则是 token 级替换，不引入新名字，四种位置一致：

| 位置 | curly | 发射 |
|---|---|---|
| 使用、定义 | `a != b`、`fn (!=)(a, b)` | `a /= b`、`(/=) a b` |
| 限定 | `P.!=` | `P./=` |
| 导入导出、fixity | `import M ((!=))`、`infix 4 !=` | `((/=))`、`infix 4 /=` |
| 直接写 `/=` | 报错，提示 `!=` | — |

库里若真有名为 `!=` 的运算符，写转义形式 `` `!=` ``。

### 3.2 修订

| 现在 | 改为 | 理由 |
|---|---|---|
| 类型应用 `read@Int(s)` | `read<Int>(s)`、`f<Int, String>(x)` | §2.2 否决它的理由是「需要无界前瞻」，但同一节后来把 `TIGHT_LT` 定成只看左邻空白的**纯词法**括号，`a<b` 在表达式里现在就是错误（`syntax/angle-in-expression`，已用现有程序确认）。这个位置是空着的，启用它不产生文法歧义，还与类型层统一。代价：漏写空格的 `f(a<b, c>(d))` 从定向报错变成合法的类型应用，需要一条 lint（实参里出现小写类型变量或 `&&`、`\|\|` 时提示） |
| cons `x :: xs`（表达式与模式） | `[x, ...xs]`、`[a, b, ...rest]` | 与 record 更新的 `...` 同形。`:`/`::` 互换是文档自认的「持续干扰源」（§10 第 7 项）；改后 `::` 从语言里消失，L1 的陷阱降级为普通报错。只允许末尾一个 `...`。代价：cons 没有函数形式，`(:) <$> p <*> many(p)` 要写 `liftA2((x, xs) => [x, ...xs], p, many(p))` 或用块 |
| 提升记号 `'Z`、`'::` | `Z`；列表 `'[a, b]`、`'[x, ...xs]` | 9.4 起 `-Wall` 不再对省略 tick 告警；单元素和空列表官方要求 tick，所以列表统一带。同名类型与构造器冲突时只能改名或用 `.hs` |
| `forall a b. T` | `forall<a, b> T` | 去掉「`forall` 之后的点」这条专门词法规则与空白分隔列表。需要把 `forall` 加进 `TIGHT_LT` 的左邻集合，现在关键字不在其中 |
| 约束前缀 `class Show<a> => Pretty<a>`、`instance C => D`、`data = forall a. C => K(a)` | `class Pretty<a> where Show<a>`、`instance D where C`、`K<a>(a) where (C)` | 与内联标注的 `fn` 同一条规则；函数、类、实例、构造器四处统一。类方法的签名是普通类型，约束照写 `=>`：`traverse: forall<f, b> Applicative<f> => (a -> f<b>) -> t<a> -> f<t<b>>` |
| `{-# INLINE f #-}` | `@inline fn f(...)` | `{-` 是 Haskell 的注释括号，curly 的注释是 `/* */`。封闭集合：声明上 `@inline`、`@noinline`、`@inlinable`、`@specialize(T)`、`@deprecated("…")`；实例上 `@overlapping`、`@overlappable`、`@overlaps`；类上 `@minimal(…)`；类型上 `@role(…)`；字段上 `@unpack`。文件头的 `{-# OPTIONS_GHC … #-}` 是唯一留下的 pragma，因为 `-pgmF` 靠 GHC 自己读它 |
| `import qualified M as N` 与 `import M as N` 并存 | 只有 `import M as N`（限定），见 §10 | 去掉 `qualified`；[PureScript](https://raw.githubusercontent.com/purescript/documentation/master/language/Differences-from-Haskell.md) 同样如此 |
| `//^`、`/** */` | 只留 `///` | 三种文档注释并成一种，写在被修饰者之前 |

### 3.3 禁用

「禁用」指报定向错误并给出改写。判据是：curly 有语法**完全**取代它，且它的存在只为少写括号。`` `op` `` 转义仍可写出，以便使用恰好同名的库运算符。

| 符号 | 理由 | 写法 |
|---|---|---|
| `$`、`$!` | 它们的作用是省括号，而 `f(x)` 与尾随块已经解决；禁用后 `$(` 总是 splice | `f(g(x))`、`forM_(xs) { ... }`；`$!` 写 `let !y = …` |
| 反引号中缀 `` a `div` b `` | 反引号身兼中缀与转义，导致转义名在表达式里要写 ``(`match`)(x)`` | `div(a, b)`。反引号从此只表示「原样的 Haskell 名字」，内容是标识符的按标识符断句，内容是符号的按运算符断句 |
| section `(+ 1)`、`(1 +)`、`(, 1)`、`(.name)` | `(- 1)` 与 `(-1)` 含义不同；GHC 的 section 优先级检查带来 E5 的例外 | `x => x + 1`、`p => p.name`。`(+)`、`(,)` 保留 |
| 占位符 `f(_, x)` | 与 typed hole 冲突、改变共享、不能接尾随块 | `a => f(a, x)`。裸 `_` 恢复为 hole；末尾参数仍可直接少给 |
| `-x ^ 2`（`^`、`^^`、`**`） | 与 Haskell 2010 同形不同义，会静默算出别的值；JavaScript 对 `-x ** 2` 也是直接报 [SyntaxError](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Operators/Exponentiation) | `(-x) ^ 2` 或 `-(x ^ 2)` |
| `?x`、`#label`、`x#`、`%1 ->`、`$$`、`@a` 模式 | 随 §2.3 的特性消失 | — |

**原想修订、review 后撤回的三个：**

- **`.` 组合保留**（两侧留空白）。初稿建议改用 `Control.Category` 的 `<<<`，但 `.` 是 `infixr 9` 而 `<<<` 是 `infixr 1`（实测），`s ^. a . b`、`show . f <$> m` 这类最常见的写法换过去就是类型错误。
- **`&` 保留**，不引入 `|>`。`|>` 要靠隐藏导入把名字塞进输出，与 `Data.Sequence`、`lens` 同名，合成名还会出现在 GHC 报错里；而 Haskell 的按位与是 `.&.`，`&` 并无冲突。管道写 `xs & filter(even) & sum`，需导入 `Data.Function`。
- **as 模式 `whole@Just(x)` 保留**。类型应用改成 `<T>` 之后，模式里的 `@` 已经只有一种含义；换成 `p as x` 反而要新增优先级、断行和跨行发射三套规则。

**评估后保留的**：`:` 作类型标注、`=>` lambda、`->` 函数类型与分支、`<-`、`..` 区间、`~` 等式约束、`!` 严格标注、标识符里的 `'`（Elm 禁了，curly 不能，`foldl'` 这类库名要写得出）、`++`、`<>`、`&&`、`||`、`<$>`、`<*>`、`>>=`、`>>` 等库运算符（它们是类方法或普通函数，不是语法的替身）。

**自定义运算符保留。** Elm 0.19 取消了它，理由是 1031 个包里只有 66 个定义过（[说明](https://gist.github.com/evancz/769bba8abb9ddc3bf81d69fa80cc76b1)）；Haskell 生态不具备这个前提。

---

## 4. 其它语法简化

| 现在 | 改为 | 理由 |
|---|---|---|
| `data T = A \| B(X)`、`data T = T { f: X }` | `data T { A, B(X) }`、`data T { f: X }`、`data T(X)` | 见 §11。同名单构造器能用简写时必须用 |
| 多参数匹配 `match ((a, b)) { … }` | `match (a, b) { … }` | 多子句的替代品，去掉双括号。`match (a, b)` 与 `match ((a, b))` 同义，都匹配元组 |
| GADT 的 `data T where { C : A -> T<B> }` | 与普通 ADT 合并：`data Expr<a> { IntE(Int): Expr<Int>, … }` | 构造器像函数那样写结果类型。规则：**要么每个构造器都写结果类型，要么都不写**；写了的不带绑定表，类型变量隐式量化。普通形式的存在量化构造器用 `K<e>(e) where (C)` |
| `type family F<a> : K where { … }` | `type family F<a>: K { F<X> = Y }` | 体直接跟花括号，与 `class` 一致 |
| `deriving stock` | 删除 | `stock` 是默认。`anyclass` 保留：它会推断实例上下文，空实例不会 |
| `fn f(x) { … }` 与 `fn f(x) = { … }` | 后者只许用于 record 更新 | 函数体是块时只有一种写法 |

评估后**不改**：`let x <- e` 与推导式里的 `let`（用户拍板）；`f()` ≡ `f`（用户拍板），零参 `fn` 用于动作和带约束的值（因此 `let` 的标注顶层不许出现 `=>`，报错并提示改用零参 `fn`），design.md §4.2 的分工约定与 L2、L3、L6、L7 四条 lint 随之保留；`if` 仍强制 `else`（`when(c) { }` 已够，再加就是第二种写法）；元组不改 `#(a, b)`；record 构造仍用 `=`；自动分号规则不动，它不是为透传而设的；`match { … }`（无被检值）保留，它省掉一个只用一次的名字，且删掉 `\cases` 后不再有外形混淆；选择器函数 `name(p)` 与 `p.name` 并存，理由见 §5.1；`data`/`newtype`/`type` 不合并，三者语义不同。

---

## 5. 对语法映射规则的影响

### 5.1 固定方言

发射头固定为下面这些（实测三个版本都接受；逐个列出而不用 `GHC2024`，因为后者从 9.10 起才有）：

```text
GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations,
DerivingStrategies, DerivingVia, DeriveAnyClass,   -- 前提：不写策略的 deriving 一律发射 deriving stock（§12.4）
UndecidableInstances, AllowAmbiguousTypes, NoStarIsType,
LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns
```

- **按用到才加**：`TemplateHaskell`、`PatternSynonyms`（导入 `pattern X` 时）、`QuasiQuotes`。它们由源码里看得见的写法触发，curly 的词法不随之变化。
- **`UndecidableInstances`**（14%）：自定义 monad transformer 的 `MonadState` 实例离不开它。**`AllowAmbiguousTypes`**（3%）：`name<Int>` 这种只靠类型应用定型的方法需要它；代价是歧义错误从定义处推迟到使用处。
- **`MonoLocalBinds`** 由 `GADTs`/`TypeFamilies` 带入：引用了外层变量的局部函数不再自动泛化，需要写签名（实测会报类型错误）。GHC2024 作了同样选择。
- **`OverloadedStrings`**（37%）是 curly 自己提供的唯一项目级开关。两头都不能写死：开了之后 `length("abc")` 是歧义错误（实测），不开则大量使用 `Text` 的代码很啰嗦。建议放进 `curly.toml`，由发射器写进每个输出文件。
- **防渗入**：cabal 的 `default-extensions` 仍会作用到生成的文件，文件头写 `GHC2021` 挡不住，写 `NoX` 才挡得住（两者均实测，以 `OverloadedStrings` 为例）。所以发射器要把 `Strict`、`StrictData`、`RebindableSyntax`、`OverloadedLists`、`ApplicativeDo`、`MagicHash` 等会改变含义的扩展显式关掉。`NoImplicitPrelude`（8%）不关，允许项目使用自定义 Prelude。
- **不加 `NoFieldSelectors`**：高阶类型的字段不能用 `.` 访问（实测失败），newtype 解包只能靠选择器函数。

### 5.2 词法与文法的缩减

| | 现在 | 调整后 |
|---|---|---|
| 空白敏感的符号 | `-` `!` `~` `@` `$`/`$$` `.` `?` `#` `%`，加 `<` | `-` `!` `@` `.` `<`，以及只作 splice 的 `$(` |
| 随扩展变化的词法 | 约 11 种扩展 | 无 |
| 预扫描标记 | `LAM`、`VIEW`、`COND` | `LAM`、`COND` |
| curly 自己占用的关键字 | `fn` `match` `mdo` `rec` 等 | `mdo`、`rec` 释放；`qualified` 等上下文关键字减少 |
| 函数定义形式 | 子句 × 三种函数体 × 两种签名 | `fn f<..>(..): T where C` 加 `= e` 或 `{ }` |

词法模式固定也有代价：`[x|` 永远是 quasi-quote 的开头，所以推导式的 `|` 前必须留空白，`[x|let x <- xs]` 要有定向报错。`export`、`opaque`、`hiding` 只在固定位置有意义，是上下文关键字，不占用标识符。`...` 现在只在 `{` 之后切出，要扩展到列表和列表模式里。`@inline` 独占一行时，`inline` 与下一行之间会被插入 `;`，文法要写成 `{attr [';']} decl`。失配尖括号的错误恢复靠「行首的声明关键字」（design.md §3.6），集合里要加上行首的 `@attr` 与 `export`。

### 5.3 发射侧的新要求

- **`[x, ...xs]` → `(x : xs)`**：元素和**尾部**只要不是原子就加括号。尾部漏加会静默改义：`[0, ...xs & map(f)]` 若发射成 `0 : xs & map f`，会被读成 `(0 : xs) & map f`。列为不变量。
- **约束后置**：约束在源码里靠后、在输出里靠前。同行可用 `COLUMN`；跨行复用 §6.2 E1 的例外区段。H17 只验证过函数签名，类、实例头与多行 record 构造器的 `where` **没有测**，是本方案最主要的实现风险。
- **模块头的导出表是合成的**：每个条目来自一处声明，应当用 `LINE`/`COLUMN` 逐条映射回那个名字（reviewer 实测可行），否则重复导出之类的报错和编辑器的「查找引用」都会指到 `module` 上。代价是文件头多出若干物理行。`data` 的花括号则可以逐 token 改写（§11.3）。
- **构造器的类型应用顺序**：`K<e>(u, e)` 的绑定表只列存在量化变量，而使用时 `K<Int>(…)` 的第一个实参对应的是类型头部的变量。这是 GHC 的规则，curly 改不了，要写进文档。

---

## 6. 实现路线

起点是能用的 v0.5.4，所以顺序是「先砍后改」，每一步都保持测试全绿：

1. **冻结**：给当前版本打标签，并用它把 `from-hs` 的真实语料转换一遍存下来（后面删 raw 块和 CPP 会让 `from-hs` 失去兜底，转换率会掉）；重写 design.md §1、§4.18、§7，先让规范站住。
2. **`from-hs` 移出产品**：从文档和发布物里去掉，代码暂留作测试工具。
3. **固定方言与第一、二档裁剪**：只删不改，风险最低，词法器与 parser 的特例大量消失。
4. **第三档裁剪与语法替换**：先接受新写法，再用一次性的 CST 级改写器迁移仓库里的 83 个 `.curly` 文件、文档代码块，以及第 1 步存下的语料；改写器用冻结版本的 parser 读旧语法。能通过的存为固定测试。最后删旧写法。改写器不进产品。
5. **符号表、属性、约束后置、`export` 与 `data` 的新写法**：后两者现在都是语法错误的位置，可以与旧写法并存一段时间；约束后置之前先做一次 spike，测类与实例头的跨行重同步。
6. **删除 `from-hs`**：`Convert`、`Fixity`、`Corpus`、`Doc` 与 `FromHs.hs` 约 3800 行。`Parse`（连同它依赖的 `Cpp`）与 `Compare` 留下，`to-hs --pretty` 的核对用得到。
7. **诊断**：为每个被砍的写法保留一条定向报错；GHC 报错的类型改写同步更新（`/=` 显示成 `!=`）。

**最大的损失是测试语料。** `from-hs` 曾用 399 个真实模块压测 parser 和发射器，验收过程中修出过两个核心 bug（§8.5）。所以它必须等第 4 步把语料固化之后才能删；之后靠固定语料、已有的属性测试和若干用 curly 重写的真实模块维持。

---

## 7. 决策状态

D1、D2 由用户拍板；D3–D12 由用户授权我决定，**已定**；D13、D14 由用户采纳为当前基线。D15、D18 由用户拍板，D16、D17、D19 由用户授权我决定。都还没有实现。第三轮复审的逐项结论在 §14。

| # | 决策 | 状态 | 理由与接受的代价 |
|---|---|---|---|
| D1 | `f()` | **用户定：保留** ≡ `f` | 原建议「禁用」作废。顺带解决 A1/B1：带约束的非函数值用零参 `fn` 写，不必给 `let` 加绑定表，少一条新语法 |
| D2 | `let x <- e` | **用户定：保留 `let`** | 原建议「去掉」作废。P7 的「引入名字必有关键字」继续成立；`BIND` 预扫描标记与「`<-` 右侧留空白」两条新规则不再需要 |
| D3 | 多子句 `fn` 与独立签名 | **已定：砍** | 与 `match` 完全重叠；一个名字只声明一次，`export` 和 `@inline` 才有唯一的落点。D1 保留后，原先「没有写法」的障碍消失。代价：多参数匹配写成 `match (a, b)`，高阶多态参数不能进元组 |
| D4 | 声明组 `where` | **已定：砍，不留 `match` 分支的例外** | 唯一不可替代的用法（多条守卫共享、都不中再穿透）在语料 519 个守卫组里只有 1 个，为它保留一种花括号不值得；`where` 从此只表示约束。代价：失去「主体在前、细节在后」的排版 |
| D5 | section、占位符、反引号中缀 | **已定：砍** | 都只为少写几个字符，各自带来一条特例（§3.3）。`.` 组合与 `&` 保留，point-free 仍写得出。代价：短 lambda 变多 |
| D6 | `RecordWildCards`（17%） | **已定：砍** | 模式里凭空引入读者看不见的名字，收益只是少列几个字段。pun 保留 |
| D7 | CPP（23%） | **已定：砍** | 它使文件头、位置映射、`-pgmF` 都有第二条路径。代价：多版本兼容代码要放 `.hs` |
| D8 | TH 只留 splice、名字引用、`[\| \|]`、`[t\| \|]` | **已定** | 使用宏照旧，定义宏去 `.hs`。代价：用不了要求 `[d\| \|]` 的库 |
| D9 | pragma 改 `@attr` | **已定** | 与 `export` 一样写在声明上，紧邻被修饰者。顺序固定为属性在前：`@inline export fn f(…)`。代价：新 pragma 要等 curly 支持 |
| D10 | raw 块 | **已定：删** | 内容不透明，位置、扩展、断句都要特例；`.hs` 已够用。现在要靠 raw 写的不限定别名导入，由 §10 的写法覆盖大部分 |
| D11 | `from-hs` | **已定：先移出产品，语料固化后删** | 顺序见 §6。代价：之后没有新语料的来源 |
| D12 | `OverloadedStrings` 作为 `curly.toml` 里唯一的项目级开关 | **已定** | 写死成开或关代价都大（§5.1）。是 P8 的例外 |
| D13 | `export` 写在声明上；导入列表用花括号；删 `qualified` | **已采纳，复审后修改** | §10、§14.1 |
| D14 | `data` 的构造器表用花括号；`newtype Age(Int)` 简写 | **已采纳，复审后修改** | §11、§14.1 |
| D15 | deriving 前置到头部 | **用户定：做** | 推翻我在第三轮「不做」的建议。规则见 §15.1 |
| D16 | 不写策略的 `deriving` 总是发射 `deriving stock` | **已定** | §12.4。代价：`newtype` 上派生 `Num`、`Monad` 必须写 `deriving newtype` |
| D17 | 候选 C1、C2、C4、C5、C9；C6 提前；C7 缓做；C8 不做 | **已定** | §13、§15.4 |
| D18 | 守卫与 `if` 的条件里用 `let 模式 = e` 匹配 | **用户定：做** | 即 C3，规则见 §15.2 |
| D19 | 函数类型 `(a, b) -> c` | ~~维持 Haskell 含义~~ **已推翻**，`(a, b) -> c` 改为两个参数 | §15.3；新文档 §3.5 |

---

## 8. 调整后的 curly

```text
module Shapes

import Control.Monad { when }
import Control.Monad.State.Strict { MonadState, modify' }
import Data.Function { (&) }
import Data.List { sortOn }
import Data.Map as Map { Map }

/// 平面图形。
export data Shape deriving Show, Eq {
  Circle(Double),
  Rect { width: Double, height: Double },
}

export fn area(s: Shape): Double = match (s) {
  Circle(r) -> pi * r * r
  Rect { width, height } -> width * height
}

@inline
export fn largest(shapes: [Shape]): Maybe<Shape> =
  match (shapes & sortOn(s => -area(s))) {
    [] -> Nothing
    [s, ..._] -> Just(s)
  }

export fn bucket(env: Map<String, Int>, k: String): String =
  match (Map.lookup(k, env)) {
    Just(v)
      | v > 10 -> "big"
      | v > 5 -> "mid"
    _ -> "other"
  }

export fn tick<m>(): m<()> where MonadState<Int, m> = modify'(n => n + 1)

export fn report(shapes: [Shape]): IO<()> {
  let total = shapes & map(area) & sum
  when(total != 0) {
    putStrLn("total: " ++ show(total))
  }
  let name <- getLine()
  putStrLn("bye, " ++ name)
}
```

类、实例、GADT、存在量化用同一套 `<..>` 加 `where`：

```text
import Data.List { intercalate }

class Pretty<a> where Show<a> {
  pretty: a -> String
  fn pretty(x) = show(x)
}

instance Pretty<[a]> where Pretty<a> {
  fn pretty(xs) = "[" ++ intercalate(", ", map(pretty, xs)) ++ "]"
}

data Expr<a> {
  IntE(Int): Expr<Int>,
  BoolE(Bool): Expr<Bool>,
  If(Expr<Bool>, Expr<a>, Expr<a>): Expr<a>,
}

data Showable { Showable<a>(a) where (Show<a>) }

fn eval<a>(e: Expr<a>): a = match (e) {
  IntE(n) -> n
  BoolE(b) -> b
  If(c, t, f) -> if (eval(c)) eval(t) else eval(f)
}
```

多参数匹配（§9.1 的 `applyOp` 改写，类型与 `throwE` 沿用那里的定义）：

```text
fn applyOp(op: Op, x: Double, y: Double): Eval<Double> = match (op, y) {
  (Div, 0) -> throwE(DivByZero)
  (Div, _) -> pure(x / y)
  (Add, _) -> pure(x + y)
  (Sub, _) -> pure(x - y)
  (Mul, _) -> pure(x * y)
}
```

第一段已按新的 import/export/`data` 写法重新手工译成 Haskell，加上 §5.1 的固定方言头，在三个 GHC 版本上 `-Wall -Werror` 编译并运行，结果符合预期；第二段在改 `data` 写法之前测过，发射形态没有变。第三段没有编译。译文是手写的，不是发射器的输出。

---

## 9. 对抗式 review 记录

初稿完成后派了两个立场对抗的 reviewer：**A** 以资深 Haskell 库作者的立场攻击裁剪清单与方言，**B** 以语言设计与 parser 实现者的立场攻击符号与语法。各提 15 条，只做一轮。复核栏：「已复核」是我自己重跑过；「A/B 实测」是 reviewer 跑过、我没有重跑；「推演」是没有跑程序。

### 9.1 Reviewer A：特性裁剪与方言

| # | 批评 | 裁决 | 理由与落点 | 证据 |
|---|---|---|---|---|
| A1 | 独立签名与 `f()` 同删后，带约束的非函数值和类方法没有写法 | 采纳 | 最严重的遗漏。`let` 与类方法取得绑定表和 `where`，并定为 D1、D3 的前提（§4） | 已复核 |
| A2 | 「fundep 类的实例不受影响」是错的，需要 `UndecidableInstances` | 采纳 | 加入方言，改正措辞（§2.4、§5.1） | 已复核（加入后通过） |
| A3 | 主推 `f<T>` 却没开 `AllowAmbiguousTypes` | 采纳 | 加入方言并写明代价（§5.1） | 已复核（加入后通过） |
| A4 | role 与 pattern synonym 写进 raw 块编译不过 | 采纳 | raw 块删除，role 改属性（§2.5） | A 实测 |
| A5 | `UNPACK`、`MINIMAL`、`SCC` 不是顶层声明，raw 块替代不了 | 采纳 | 前两者改属性，`SCC` 写明不支持 | A 实测 |
| A6 | 「`where` 的独有能力消失」是错的 | 采纳 | 改称真实损失，写进 D4 并给备选；同时恢复一个模式多条守卫。仍建议砍，因为这种用法少，代价是局部的重复。没有采纳新造 `with` 语法 | A 实测 |
| A7 | `DeriveAnyClass` 不等价于空实例 | 采纳 | 保留 `deriving anyclass` | A 实测 |
| A8 | `<<<` 与 `.` 优先级不同 | 采纳 | 保留 `.`（§3.3）。初稿的「实测」只测了孤立的组合，结论下得过宽 | 已复核优先级 |
| A9 | 把 CUSK 当成 CUSK 的替代；独立 kind 签名在 GHC2021 里 | 部分采纳 | 表格改正，多态递归写明是损失。仍然砍：绑定表已覆盖绝大多数用途，再留就是第二种写 kind 的方式 | A 实测 |
| A10 | TH 引用也出现在宏的实参里 | 采纳 | 保留 `[\| \|]`、`[t\| \|]`；`[d\| \|]` 仍砍，列为 D8 | A 实测 |
| A11 | 没说能否为别人的 family 写实例；data family 不等价 | 采纳 | 三种 instance 保留，不等价写进替代栏 | A 实测 |
| A12 | `OverloadedStrings` 放在 cabal 与 P8 矛盾；其它扩展会渗入；没提 `OPTIONS_GHC` | 部分采纳 | 移到 `curly.toml` 并写进输出；其它扩展用 `NoX` 钉死；`OPTIONS_GHC` 保留。不写死成开或关，两头代价都大，承认为 P8 的例外（D12） | 已复核渗入与 `NoX` |
| A13 | raw 与 quasi-quote 该砍没砍 | 部分采纳 | raw 删除。quasi-quote 保留：7% 的使用率，persistent、yesod 一类库以它为主要接口；`[x\|` 陷阱写进 §5.2 | 推演 |
| A14 | 路线顺序不可执行：先删 `from-hs` 就没法迁移语料 | 采纳 | 删除挪到语料固化之后，并在冻结时就先转换语料（§6） | 推演 |
| A15 | `mfix` 元组参数、高阶多态进元组、kind `*` 三处陷阱 | 采纳 | 分别写进 §2.3、§2.4，方言加 `NoStarIsType` | `mfix`、`*` 已复核；元组 A 实测 |

### 9.2 Reviewer B：符号与语法

| # | 批评 | 裁决 | 理由与落点 | 证据 |
|---|---|---|---|---|
| B1 | 同 A1 | 采纳 | 同 A1 | 已复核 |
| B2 | `pat if cond -> e` 不能换行，且一词两用 | 采纳 | `match` 分支保留 `\|` 守卫，只删函数守卫与 multiway if | B 实测 |
| B3 | 关键字不在 `TIGHT_LT` 左邻集合里，`forall<a>` 词法不成立 | 采纳 | 写明要把 `forall` 加进去 | B 实测 |
| B4 | cons 的函数形式与类型层 cons 丢失 | 部分采纳 | 类型层加 `'[x, ...xs]`，`(,)` 明确保留。不给 cons 函数专门写法：为一个函数值留住 `::` 会把要消除的混淆带回来；代价已写明 | 推演 |
| B5 | 同 A8 | 采纳 | 同 A8 | 已复核优先级 |
| B6 | `BIND` 标记必须按段；`\| m <-1` 静默变成模式守卫 | 采纳 | 规则改为按段，并要求 `<-` 右侧留空白 | B 实测 |
| B7 | ADT 与 GADT 混排时 `forall` 发射错误；`K<…>` 声明与使用含义不同 | 采纳 | 禁止混排，带结果类型的构造器不写绑定表；顺序问题写进 §5.3 | B 实测 |
| B8 | 示例缺导入、不符合文法；`match (a, b)` 是没声明的新语法 | 采纳 | 示例重写并手译编译，`match (a, b)` 列入 §4 | 已复核（新示例） |
| B9 | 反引号要分两类；拼写表没定义限定、导入等位置 | 采纳 | §3.1 逐位置写明，§3.3 写明分两类 | B 实测 |
| B10 | `\|>` 的隐藏导入是过度设计 | 采纳 | 撤回 `\|>`，保留 `&`。P2 的例外只剩 `!=` | B 实测 |
| B11 | 空白敏感表漏了 `@`、`$(`、`[x\|`、`...`；属性的断句没写 | 采纳 | §5.2 改成真实清单 | B 实测与推演 |
| B12 | `[x, ...xs]` 尾部漏加括号会静默改义 | 采纳 | 列为发射不变量 | B 实测 |
| B13 | `p as x` 缺优先级与断行规则 | 采纳 | 撤回该修订，保留 `@`：类型应用移走之后它已无歧义 | B 实测与推演 |
| B14 | `f<T>` 让漏空格的 `f(a<b, c>(d))` 静默变义 | 部分采纳 | 代价写明并加 lint。仍推荐 `f<T>`：漏空格本来就不合法，多数情形仍会报错 | 推演 |
| B15 | 「一种写法」没执行到底 | 部分采纳 | `= { 块 }` 禁止；`match { }` 与选择器函数保留并说明理由；P7 措辞收窄。不处理 `$!!`、`<$!>`：它们是库运算符，不在禁用判据内 | 推演 |

**没有被推翻的主线**：固定方言、`f<T>` 复用 `TIGHT_LT`、砍多子句、砍 CPP。两位 reviewer 都没有核实报告引用的外部语言先例；A 抽查了约 20 项使用率，与数据源一致。修订后的版本没有再做第二轮 review。

### 9.3 拍板之后的变化

上面两张表保留 review 当时的裁决。用户保留 `f()` 与 `let x <- e` 之后，有两处落点改变：

- **A1、B1**：问题仍然成立，解法换了。不再给 `let` 加 `<..>` 与 `where`，改用零参 `fn`；类方法的约束照写 `=>`。
- **B6**：`x <- e` 不再引入，按段标记与「`<-` 右侧留空白」两条规则撤回；`| m <-1` 继续是今天的定向错误。

---

## 10. import / export 重构（D13，已采纳）

> 已并入 design.md §4.1，以那里为准。

### 10.1 现状哪里不好用

本机语料（379 个模块、3067 条 import，正则统计，只看量级）：

| 现象 | 数字 |
|---|---|
| 导出表与定义分离：加一个函数要改两处；不看文件头就不知道某个函数是否公开 | 348 个带模块头的文件里 247 个有导出表，另外 101 个没写，即全部导出 |
| 「类型用裸名、函数用限定名」要对同一个模块写两条 import | 339 个带别名的限定导入里 69 个（20%）如此 |
| `import M as N (x)` 在 Haskell 里是不限定导入，curly 只好报错 | 不限定别名导入共 104 条（3%） |
| 限定导入配 `module M` 再导出，静默地什么也不导出 | 现有 lint `export-qualified-module` 就是为它设的；31 个文件用了 `module M` 再导出 |

### 10.2 方案：导入

模块名在前，后面两个独立的可选部分：`as` 给别名，花括号列出要直接使用的名字。

| curly | 含义 | 发射 |
|---|---|---|
| `import Data.List` | 全部裸名可用 | `import Data.List` |
| `import Data.List { nub, sortBy }` | 只有这两个 | `import Data.List (nub, sortBy)` |
| `import Data.Map as Map` | 只能写 `Map.x` | `import qualified Data.Map as Map` |
| `import Data.Map as Map { Map }` | `Map.x`，外加裸名 `Map` | `import qualified Data.Map as Map; import Data.Map (Map)` |
| `import Prelude hiding { lookup }` | 除此之外全部裸名 | `import Prelude hiding (lookup)` |
| `import Orphans {}` | 只要实例 | `import Orphans ()` |

- 列表条目不变：`Maybe(..)`、`Color(Red)`、`(&)`、`type (+++)`、`pattern X`。
- `qualified` 删除。需要全名限定时写 `import Data.Map as Data.Map`（语料里无别名的限定导入只有 24 条）。
- `as` 与 `hiding` 不能同用（语料 6 条）；`safe`、包名、`SOURCE` 按 §2 删除。
- **不支持重命名** `{ lookup as find }`：Haskell 没有对应物，只能合成新绑定，而类型、构造器和类方法做不到。给定向报错，建议用别名。

**为什么用花括号。** 圆括号版 `import Data.Map as Map (Map)` 与一条合法的 Haskell import 逐字相同、含义不同，正是现在要报错的原因；花括号没有这个问题。它也与字段 pun 一致：`Rect { width, height }` 是从值里取名字，`import M { a, b }` 是从模块里取名字。Gleam 的 [`import gleam/io.{println}`](https://tour.gleam.run/basics/unqualified-imports/) 是同一形态。

**为什么不学 JS 的 `import { x } from M`。** 先写模块名，编辑器才能补全花括号里的名字；`as`、全部导入、`hiding` 在 JS 形式里也都要另造写法。

**为什么 `import M` 仍是全部导入。** Gleam 把它定为限定导入，用末段作前缀，读者总能看出名字来源。但 Haskell 的末段常是 `Strict`、`Lazy`、`Types`，做前缀没有意义；库也大量按裸名设计（`when`、`forM_`）；语料里 1359 条（44%）是这种形式。想限制的项目可以开 GHC 的 `-Wmissing-import-lists`。PureScript 的折中是[超过一个全部导入就警告](https://raw.githubusercontent.com/purescript/documentation/master/errors/ImplicitImport.md)，可以日后做成 lint，现在不加。

### 10.3 方案：导出

`export` 写在声明前，没写就是私有；模块头只剩 `module Data.Queue`。

```text
module Data.Queue

export import Data.Foldable { toList }

export opaque data Queue<a> { front: [a], back: [a] }

export let empty: Queue<a> = Queue { front = [], back = [] }

fn rebalance<a>(q: Queue<a>): Queue<a> = match (q.front) {
  [] -> Queue { front = reverse(q.back), back = [] }
  _ -> q
}
```

| curly | 导出表条目 |
|---|---|
| `export fn f…`、`export let x…` | `Data.Queue.f`，**一律带本模块名**；`let (a, b) = …` 导出模式里的全部变量 |
| `export data T…`、`export newtype T…`、`export class C…` | `Data.Queue.T(..)`、`Data.Queue.C(..)`，含构造器、字段、方法、关联类型的名字；不含关联数据实例的构造器 |
| `export opaque data T…`、`export opaque newtype T…` | `Data.Queue.T`，构造器和字段不导出 |
| `export type T…`、`export type family F…` | `Data.Queue.T`；运算符名发射成 `type (Data.Queue.~>)` |
| `export import M`（可带 `hiding`） | `module M`。文件里若另有带来裸名的 `import M …`，或任何 `import X as M`，报错：Haskell 的 `module M` 按限定前缀取名字，会把那些名字也静默转出去（实测） |
| `export import M { a, B(..) }` | `M.a, M.B(..)`，带**来源**模块名。写裸名的话，`export import Data.Map { lookup }` 会与 Prelude 冲突（实测） |
| `export { a, T(A, B), pattern X }` | 原样。只用于声明上写不了的：宏生成的名字、只公开部分构造器、`data instance` 的构造器、转出已导入的名字 |
| 模块头写 `export module Models` | 不发射导出表，即导出本模块的全部定义（不含导入的名字）；文件里不得再有别的 `export` |

- **默认私有；要全部公开就在模块头明说** `export module Models`。初稿不提供整模块导出，复审推翻：persistent 一类由宏生成大量名字的模块没法逐个列出，语料里 29% 的模块也没有导出表。写在模块头就不会出现「加第一个 `export`，其余突然变私有」。一个 `export` 都没有的普通模块给警告。
- **条目要带模块名**：自己定义了 `lookup`、`filter` 时，裸条目会与隐式导入的 Prelude 冲突，GHC 报 `Ambiguous occurrence`；写成 `Data.Queue.lookup` 就没有问题（实测）。没有模块头时用 `Main.`。
- `data instance` 前不能写 `export`：Haskell 的导出条目只能按 family 写，会把其它实例的构造器一并公开。
- `Main` 模块的 `main` 自动导出：不导出时 GHC 直接报错（实测）。本文件定义了 `main` 就发射 `Main.main`；`main` 来自导入时（`import App { main }`）发射裸 `main`。
- 导入的别名不能等于本模块名，否则带模块名的条目仍会有歧义；由 curly 报错。
- `export data` 默认公开构造器，与 [Rust 的 `pub enum`](https://doc.rust-lang.org/reference/visibility-and-privacy.html) 相同；隐藏要写 `opaque`，取自 [Gleam 的 `pub opaque type`](https://tour.gleam.run/advanced-features/opaque-types/)。语料里导出的类型 191 个公开全部构造器、25 个不透明、3 个只公开一部分，所以默认值合适，`opaque` 值得一个词，「一部分」不值得专门语法。
- `export import` 不能带 `as`，从语法上消除「再导出却什么也没导出」。[C++20 模块](https://en.cppreference.com/w/cpp/language/modules)用同样的词序。
- `export instance` 报错：实例总是可见的，写了会让人误以为不写就是私有。
- 选 `export` 不选 `pub`：它与 `import` 成对，`export import`、`export { }` 也读得通。`_` 前缀表示私有不可行，Haskell 里它已有「不报未使用警告」的含义。

### 10.4 代价与验证

- **公开接口不再集中在一处。** 这是导出表真正的好处。替代是 Haddock 页面；日后可加一个列出公开签名的命令，不进本方案。
- **导出表里的节标题**：语料 66 个文件（17%）用 `-- * 标题` 给 Haddock 分节，curly 现在没有写法。合成导出表反而让它变容易：声明之间写 `/// * 标题`，发射进导出表的对应位置（reviewer 用三个版本的 haddock 实测，`{-* 标题 -}` 写在一行里也能渲染）。建议随 D13 一起做。条目按声明顺序排列。
- **P1 放宽**：发射模块头要先扫完全文件（§1.1）。
- **`data` 与类要区分有没有成员**：对没有构造器的类型或没有方法的类发射 `T(..)`，GHC 会报 `-Wdodgy-exports`（实测），这时发射 `T`。
- **同一条 import 拆成两条发射**，只用了其中一半时 GHC 会对另一半报未使用（实测），提示里出现的是 Haskell 写法；诊断层要改写成「去掉 `as Map`」或「去掉花括号里的名字」。

验证：两张表里主要条目的发射形态（含双重导入、`Data.Map as Data.Map`、宏所在模块）和上面 `Data.Queue` 的译文，在三个 GHC 版本上 `-Wall -Werror` 编译并运行通过；现有 curly 对 `import M { }`、`export …` 全部报语法错误，所以新写法不会静默改变任何现有代码的含义。现有的 `import M (x)` 在过渡期后报错，由改写器迁移。

### 10.5 否决的方案

| 方案 | 理由 |
|---|---|
| 保留模块头导出表，另加 `export` 修饰 | 两种写法并存（P7），还要定义冲突时以谁为准 |
| `import { a } from "Data.List"` | 见 §10.2 |
| 裸 `import M` 改为限定导入 | 见 §10.2 |
| 嵌套导入 `import Data.{List, Map}` | 省的字符少，Haskell 模块名的层级也不表示包含关系，检索 `import Data.Map` 会漏 |
| 省略 `module X`，由文件路径推出 | 翻译器要知道源码根目录，`-pgmF` 方式下拿不到；只省一行 |

---

## 11. `data` 的括号（D14，已采纳）

> 已并入 design.md §4.7–§4.10，以那里为准。

### 11.1 「方括号」的几种理解

| 理解 | 样子 | 评估 |
|---|---|---|
| **A. 构造器列表放进 `[ ]`** | `data Shape = [Circle(Double), Sq]` | 可以解析，但 `[ ]` 在 curly 里一律指列表：`type T = [Circle]` 是「`Circle` 的列表」，`data T = [Circle]` 却是「构造器 `Circle`」。**不推荐** |
| **B. 类型参数用 `[ ]`** | `data Tree[a]`、`Map[String, Int]` | 自洽的设计：Scala、[Go](https://go.dev/doc/faq) 都这样，Go 的理由正是 `<` 有歧义。但必须整门语言一起换，不能只换 `data`；curly 的 `<` 已由 `TIGHT_LT` 解决；列表类型会变成 `Maybe[[a]]`；`read[Int](s)` 像下标访问；也离 TS/Rust 读者更远。**不推荐** |
| **C. 给 `data` 加上一对包住内容的括号** | `data Shape { Circle(Double), Sq }` | `data` 是现在唯一没有边界的声明体：`fn`、`class`、`instance`、record 都有花括号，只有它靠 `=`、`\|` 和缩进。**推荐，用花括号** |

我把用户的意图理解为 C：让 `data` 像其它声明一样有明确的边界。若本意就是 A 的字面形式，只需把下面方案的 `{ }` 换成 `[ ]`，其余不变；若是 B，则是另一个影响全语言的决定。

### 11.2 方案

```text
data Color deriving Show, Eq { Red, Green, Blue }

data Tree<a> deriving Show, Functor {
  Leaf,
  Node(Tree<a>, a, Tree<a>),
}

data Person { name: String, age: !Int }      // 与现在相同
data Point(Double, Double)                   // 同名单构造器，按位置
newtype Age(Int) deriving newtype Eq, Ord

data Some { Some<a>(a) where (Show<a>, Eq<a>) }
data Void                                    // 没有构造器
```

| 写法 | 含义 |
|---|---|
| `data T { A, B(X), C { f: X } }` | 花括号里是构造器 |
| `data T { f: X, g: Y }` | 花括号里是字段，等于唯一的同名构造器 |
| `data T(X, Y)` | 唯一的同名构造器，字段按位置 |
| `data T` | 没有构造器。`data T {}` 仍报错，理由同 design.md §4.8 |

- **旧的 `data T = A | B` 删除**，不并存；`type T = …` 仍用 `=`，于是 `=` 只表示「等于」：类型别名是等式，`data` 是定义。
- **区分构造器与字段只看两个 token**：先跳过属性，小写名后跟 `:` 或 `,` 是字段，其余是构造器。Haskell 的大小写规则保证不重叠，中缀声明 `{ a :+ b }` 也分得开。
- **中缀构造器声明保留**：`data Complex { !Double :+ !Double }`。它与前缀声明不等价，`deriving Show` 按声明形式决定输出（实测 `1 :+ 2` 对 `(:-) 1 2`）。
- **用逗号分隔**，与字段表、导入导出列表一致，单行枚举也最短。**构造器的 `where` 后面必须有圆括号**，单个约束也写 `where (Show<a>)`。否则 `Some<a>(a) where Show<a>, Eq<a>` 里的 `Eq<a>` 恰好是合法的构造器声明，会静默多出一个叫 `Eq` 的构造器、少掉一条约束，GHC 只在 `-Wall` 下提示变量未使用（实测）。函数、类、实例的 `where` 没有这个问题，仍不加括号。
- **`data T(X, Y)` 是新增的一条简写**。没有它，最常见的 newtype 会退化成 `newtype Age { Age(Int) }`，名字写两遍。
- **能用简写时必须用简写**；零字段（`data Proxy<a> { Proxy }`）和带存在变量的同名构造器除外。注意 `data Some<a>(a)` 的 `<a>` 是类型参数，花括号里 `Some<a>(a)` 的 `<a>` 是存在量化，两者要在文档里并排讲。
- `newtype`、`data instance`、`newtype instance` 用同样的括号；后两者没有同名简写。
- GADT 不再需要单独的 `where { }`：每个构造器都写结果类型即可（§4）。

### 11.3 映射、验证与代价

- 普通形式逐 token 改写：`{` → `=`，`,` → `|`，`}` 删去，尾逗号丢弃；GADT 形式是 `{` → `where {`，`,` → `;`。没有 `where` 的构造器都留在原来的行；多行 record 构造器带 `where` 时，约束要搬到构造器名之前，属于 §5.3 未测的部分。这两种形态连同 newtype、存在量化在三个 GHC 版本上编译通过。
- 现有 curly 对上述每种新写法都报语法错误，所以不会静默改义。
- 代价：一眼看不出 `{ }` 里是「几选一」还是「都要有」，要看首个名字的大小写，Rust 用 `enum`/`struct` 两个关键字避免了这一点。没有采用两个关键字，因为 Haskell 的 `data` 允许几个构造器各带字段，硬分成两类会多出一条转换规则。
- 代价：离 Haskell 又远一步，Hackage 文档里的 `=`、`|` 要在脑中换算。这符合本次「不以透传为目标」的方向。

---

## 12. deriving 前置（D15，已采纳）

**结论：采用提案一（用户拍板）。** 我在第三轮复审后曾建议不做，理由保留在 §12.6，现在作为已知代价。完整规则在 §15.1。

### 12.1 语料里的形态

本机语料 545 个 `data`/`newtype`（含 2 个 instance 形式）：

| 项 | 数字 |
|---|---|
| 带 deriving 子句的声明 | 282（52%），全部只有一个子句 |
| 一个声明派生几个类 | 1–3 个占 216（77%），7 个以上 30（11%） |
| deriving 之前的声明体有多长 | 1 行 153（54%），2–5 行 75，6 行以上 54（19%） |
| 常见的类 | `Show` 205、`Eq` 177、`Ord` 108、`Typeable` 51、`Read` 46、`Generic` 42 |
| 子句上写明策略的 | **0** |
| 独立 deriving | 198，集中在 6 个包；写明策略的 17 个（`newtype` 16、`stock` 1） |

样本偏基础库，策略的用量被低估。Hackage 整体：`GeneralisedNewtypeDeriving` 19%、`StandaloneDeriving` 10%、`DeriveAnyClass` 3%、`DerivingStrategies` 1%、`DerivingVia` 0%（数据约 2020 年，后两者较新）。

### 12.2 提案

**提案一（采用）：`deriving` 子句写在头部，花括号之前，去掉圆括号。**

```text
data Color deriving Show, Eq { Red, Green, Blue }

export data Tree<a> deriving Show, Functor {
  Leaf,
  Node(Tree<a>, a, Tree<a>),
}

newtype Age(Int) deriving Show, Eq deriving newtype Num
newtype Score(Int) deriving (Semigroup, Monoid) via Sum<Int>
data Config deriving Show deriving anyclass ToJSON { port: Int, host: String }

instance deriving Eq<Box<a>> where Eq<a>
```

头部顺序固定为：名字、类型参数、（位置字段）、`deriving` 子句、花括号体。Scala 3 的 [`enum Tree[T] derives Eq, Ordering, Show:`](https://docs.scala-lang.org/scala3/reference/contextual/derivation.html) 是同一位置、同样不带括号。

**提案二（备选）：并入属性。** `@derive(Show, Eq) export data Color { … }`，同 Rust。好处是声明行最短；问题是 D9 的属性原本只影响优化和告警，不产生实例，策略与 `via` 也要在括号里另造写法。

**否决：冒号** `data Color: Show, Eq { … }`（Kotlin、Swift）。`:` 在 curly 里只表示「具有类型/kind」，`type family F<a>: K { … }` 和 GADT 构造器的 `IntE(Int): Expr<Int>` 都在用；而且 Kotlin 的冒号表示子类型，派生不是。

### 12.3 与「约束后置 where」的关系

- 两者占同一个位置：头部与花括号体之间。`class Pretty<a> where Show<a> { … }` 与 `data T<a> deriving Show { … }` 读法一致：先说它是什么，最后写内容。两个列表也同形，都是逗号分隔、不加括号。
- 两者不会同时出现：`data` 头部不能带约束（`DatatypeContexts` 已废弃），子句派生的上下文由 GHC 推断。需要手写上下文时用独立形式，那里约束照样后置：`instance deriving Eq<Box<a>> where Eq<a>`。

### 12.4 策略的取舍

| 策略 | 写法 | 发射 |
|---|---|---|
| `stock` | 不写就是它 | `deriving stock (Show, Eq)`，**总是显式发射** |
| `newtype` | `deriving newtype Num` | `deriving newtype (Num)` |
| `anyclass` | `deriving anyclass ToJSON`。保留理由见 A7 | `deriving anyclass (ToJSON)` |
| `via` | `deriving (Semigroup, Monoid) via Sum<Int>`，**圆括号必需** | 原样 |

**顺带发现 §5.1 的一处缺陷。** 固定方言常开 `DeriveAnyClass`，而没写策略的 `newtype Age(Int) deriving (Num)` 会被 GHC 当成 `anyclass`，得到空实例：编译只有警告，运行 `Age(1) + Age(2)` 抛 `No instance nor default method`（三个版本实测）。

我先想到的修法是「源码里出现 `anyclass` 才开扩展，再加 `-Werror=deriving-defaults`」，复审证明它不对：同一行 `deriving (C)` 是否合法会取决于文件别处写了什么，违反 P8。改为总是发射 `stock`：`Num` 立刻得到 `not a stock derivable class`，`Show`、`Read`、`Eq`、`Ord`、`Enum`、`Bounded`、`Generic`、`Lift` 都正常（实测）。代价是 `newtype` 上派生 `Num`、`Monad` 必须写 `deriving newtype`，诊断层把上面那条报错翻成这个提示。

带 `via` 的圆括号不能省：`deriving Show, Semigroup, Monoid via Sum<Int>` 读起来只有 `Monoid` 走 `via`，实际三个都走，连 `Show` 的输出也变了，而且没有任何警告（实测）。所以提案一「去掉圆括号」不适用于 `via`。独立形式统一为 `instance deriving Monoid<Score> via Sum<Int>`，约束的 `where` 在最后。

### 12.5 发射与代价

- Haskell 的 `deriving` 必须在构造器之后，所以这是一次**跨行搬移**：体结束后用 `LINE` 指回头部行，再用一条 `LINE` 恢复。三个版本实测：派生失败的报错落在头部那一行，其后的声明行号正确。与约束后置（§5.3）是同一种例外区段，但每个多行 `data` 都会用到，比约束跨行常见得多。列要对每个类名单独校正。
- 一半以上的声明体只有一行，那里前置没有收益，还把构造器推到了右边。真正受益的是体超过 5 行的 19%。
- 多个子句时头部会很长；`{` 不能另起一行，只能跟在最后一个子句后面。
- 现有 curly 对前置写法一律报语法错误，不会静默改义。旧的尾置写法删除，不并存。

### 12.6 第三轮反对前置的理由（现为已知代价）

- **没有让写法更统一，反而多出一处不一致。** `newtype Age(Int) deriving (Eq)` 的子句在字段之后，`data Config deriving (Show) { … }` 的却在字段之前；把位置字段改成命名字段还得搬动子句。尾置则两种都在末尾。（§15.1 的解释：规则是「`deriving` 属于头部，头部到 `{` 为止」，位置字段是头部的一部分。）
- **受益面小**：一行的声明体占 54%，前置把构造器推到右边；派生 7 个类以上的占 11%，头部必然折行。
- **代价落在每一个多行声明上**：现在的尾置是零搬移，前置后每个带 deriving 的多行声明都要两条 `LINE`。
- 剩下的理由是「与 Scala 同形、先看到能力再看到内容」，属于偏好。尾置、前置在三个版本上都验证可行，**用户选择了这一边。**

---

## 13. 其余语法面的候选（第三轮第二步）

「红线」指 P1：不需要类型信息和名字解析，也不在输出里引入用户没写的库名字。频率来自同一语料（379 个模块），正则统计。

### 13.1 采纳

| # | 现状 | 提案 | 收益 | 代价 | 红线内 |
|---|---|---|---|---|---|
| C1 尾随 lambda | `forM_(xs, x => { … })`。`forM_(xs) { x => a⏎ b }` 现在能解析，但 lambda 只管到第一条语句，靠 lint 提醒 | 尾随块以一层或几层 `参数 =>` 开头时，到 `}` 为止都是 lambda 的体：`forM_(xs) { x => print(x); log(x) }` | 语料里 `f $ \x -> do` 159 处（67 个文件），现有尾随块对应的 `f $ do` 是 329 处；Kotlin、Swift 有同类写法 | 同一文本改变含义（原含义基本无用且已有警告）；与写成普通实参的 `f(xs, { x => a; b })` 不再等价，所以非尾随块以裸 lambda 开头且后面还有语句时定为错误 | 是。发射 `(\x -> do { … })` |
| C2 类方法写成无体 `fn` | 类体内是唯一还留着独立签名 `name: T` 与前缀 `=>` 的地方；带默认实现时同一个名字写两次 | `fn pretty(x: a): String`，默认实现接 `= e` 或块；不是函数的值、以及类型是别名的方法写 `let mempty: a`，同样可带默认值 | 约束一律后置；带默认实现时只写一次名字 | 参数名被丢弃；比 `pretty: a -> String` 长；`let` 形式实质上还是独立签名，只是换了引导词 | 是 |
| C3 条件里的模式 | 只取一个构造器也要写完整的 `match`。守卫里写 `let Just(x) <- e`；写成 `let Just(x) = e` 现在能通过检查，但条件恒真，取不到时运行崩溃（实测） | `if` 与守卫的条件里，匹配一律写 `=`：`if (let Just(x) = e, x > 0) a else b`、`\| let Just(w) = f(v) -> …`。`<-` 只留给块和推导式 | 与 Rust、Swift 的 `if let` 同形；堵上现有的运行时陷阱；语料 462 个 `case` 里 182 个（39%）是「一支取值、一支兜底」 | 改动守卫的现行写法（用量小：行首守卫里的 `<-` 49 处） | 是。左边是单个变量时发射 `let`，否则发射模式守卫；`if` 发射 `case () of { _ \| quals -> a; _ -> b }` |
| C4 空体 | 没有成员的类和实例，`{}` 可写可不写 | 一律不写，写了报错；与 `data Void` 一致 | 少一处两可 | 看起来像没写完 | 是 |
| C5 多名字段 | `{ x, y: Double }` | 删除，每个字段各写类型 | 语料仅 17 处；读者容易把 `x` 看成 pun | 坐标类 record 稍长 | 是 |
| C9 部分标注（复审补充） | `fn f(x: Int, y) = …` 报「要么全标要么全不标」，文案让人改用独立签名，而 D3 正要删掉它 | 没有绑定表、`where` 和返回类型时，允许只标一部分参数，逐个发射成模式签名 `f (x :: Int) y` | 局部小函数最常见的需要；TypeScript、Kotlin 用户的默认预期 | 顶层这样写仍会触发 `-Wmissing-signatures` | 是（三个版本实测） |

C1、C2 的补充规则：

- **C1 的括号与 Kotlin 相反**：`{ (k, v) => … }` 是两个参数，解构一个二元组要写 `{ ((k, v)) => … }`。遍历 Map 时必然有人写错，GHC 报「有两个参数但类型只有一个」，诊断层要翻成这条提示。语料里多语句尾随 lambda 有 104 处是单个变量，单个元组或构造器参数 16 处。
- **C1 不扩到构造器**：`Eval { s => … }` 仍是错误，文案改为直接给出 `Eval(s => …)`。构造器后的 `{` 只表示 record，这条规则值得没有例外。
- **C2 的绑定表里不许出现类头的变量**：照搬顶层习惯写成 `class Pretty<a> { fn pretty<a>(x: a): String }` 会遮蔽类变量，方言常开 `AllowAmbiguousTypes`，定义处不报错，到使用处才出现歧义（实测）。由 curly 直接报错。
- **C2 的分工沿用 D1**：动作写 `fn getPrefs(): m<Prefs>`，值和别名类型写 `let`。带约束又没写绑定表时给 lint，因为约束搬到签名最前会改变 `f<T>` 的实参顺序。

### 13.2 第三轮列为缓做的（最终：C6 提前，C7 缓做，C8 不做，见 §15.4）

| # | 提案 | 收益 | 代价 | 红线内 |
|---|---|---|---|---|
| C6 块内匹配（当时叫「提前退出」，§15.4 已改名） | `let Just(x) = r else { … }`（记号与 C3 一致：`=` 是匹配，`<-` 是执行），其后的语句都在匹配成功的前提下执行 | 消除阶梯式嵌套；`x <- act` 后紧接 `case x of` 有 75 处（28 个文件）；Rust、Swift 都有 | 翻译要把块的剩余部分整个包进 `case`，块内声明成组的规则（design.md §2.7）也要让它断开 | 边缘：纯语法，但作用到块尾而不是局部 |
| C7 多行字符串 | `"""` 由 curly 展开成 string gap，三个 GHC 版本都能用（现在透传，要 9.12 的 `MultilineStrings`） | 语料 `unlines [` 28 处 | 要自己实现去缩进规则，并与 GHC 的保持一致 | 是 |
| C8 嵌套更新 | `{ ...p, addr.city = "x" }` | JS 用户常用 | 只有 `p` 是变量时才能直接展开，否则要引入新名字 | 部分 |

### 13.3 看过、不建议

| 面 | 想法 | 不做的理由 |
|---|---|---|
| 函数类型 | `(a, b) -> c` 表示两个参数，与 lambda `(x, y) => e` 对齐；元组参数写 `((a, b)) -> c` | 一致性收益是真的（语料 2350 个函数签名里只有 20 个用元组参数）。但同样的文本在 Haskell、Hackage 文档和 GHC 报错里是另一个意思，抄过来会静默变义，违反 P6。维持现状，理由见 §15.3 |
| instance | `instance Show for Tree<a>`（Rust） | 多参数类型类放不进去 |
| fixity | 并进运算符定义 | 构造器和类方法的运算符仍要单独声明，等于两种写法；语料仅 20 处 |
| 分支 | 多模式分支 `A, B -> e` | GHC 9.12 才有 OrPatterns；自己展开要复制右侧 |
| 守卫 | `otherwise` 改关键字 | 它是普通的库名字，可以写 `_` 分支代替 |
| pattern synonym | 恢复简单的双向定义 | 使用率 3%，§2.4 的结论不变 |
| 表达式标注、区间、元组、`newtype`/`type` | — | 没有找到比现状更清楚的写法 |
| GADT | — | §4 与 §11 已覆盖 |

C1–C3、C9 的发射形态、C7 的 string gap 展开与 C6 的纯形式，在三个 GHC 版本上 `-Wall -Werror` 编译运行通过。`if (let …)`、C2、C6、C9 的写法在现有 curly 里都报语法错误；C1 与守卫里的 `let P = e` 现在能解析，含义会改变。

---

## 14. 反方复审（第三轮第三步）

> 本节是当时的记录。D15 的裁决后来被用户推翻，§14.4 的三个分叉都已有结论，见 §15。

两个 reviewer 以反方立场各审一半，我再逐项裁决。**C** 攻击 import/export、`data`、deriving（前两项是第一次接受评审），**D** 攻击 D1–D12 与候选 C1–C8。标 ★ 的关键事实由我在三个 GHC 版本或现有 curly 上重跑过，其余是 reviewer 的实测或推演。

### 14.1 逐项裁决

| 项 | 裁决 | 反方最强的理由 | 为什么这样裁决 |
|---|---|---|---|
| D1 `f()` 保留 | 保留 | 没有新理由；但 §10.3 的示例自己违反了「零参 `fn` 只用于动作」 | 示例已改成 `let empty`；`let` 标注顶层的 `=>` 定为错误，带约束的值只剩一种写法 |
| D2 `let x <- e` 保留 | 保留 | `<-` 在块里是执行、在守卫里是匹配 | 问题不在 `let`。由 C3 解决：条件里一律用 `=`，`<-` 只表示「从动作或列表里取」，反而强化了 D2 |
| D3 砍多子句与独立签名 | **修改后保留** | 连带删掉了三种需要：只标一部分参数、给参数写文档、给顶层解构写签名 | 前两个补上：C9，以及 `///` 可写在参数前。第三个记为已知例外：`-Wall -Werror` 的项目不能在顶层解构，要拆成单个变量 |
| D4 砍声明组 `where` | 保留 | 试图找反例失败：45 处「守卫 + where」没有一处会穿透 | 独立统计支持原结论；改写真实函数后长度相当 |
| D5 砍 section、占位符、反引号中缀 | **修改后保留** | 推荐 `&` 管道的同时没提醒：`100 & div(7)` 是 `div 7 100`，得 0 而不是 14 ★ | 文档写明用 `n & (x => div(x, 7))`；对 `div`、`mod`、`quot`、`rem`、`shiftL`、`shiftR` 加 lint |
| D6–D12 | 保留 | 没有站得住的新理由 | §5.1 中与 deriving 有关的部分已按 D16 修正 |
| D13 import | 保留 | 双重发射没有找到报告未写到的后果 | — |
| D13 export | **修改后保留** | 定义了 `lookup` 的模块一导出就报歧义 ★；宏生成名字的模块写不了；`export import` 会泄漏另一条导入的名字 ★ | 三条都成立，改法见 §10.3。另推翻自己两处判断：「不提供整模块导出」「节标题更难补」 |
| D14 `data` 花括号 | **修改后保留** | `where Show<a>, Eq<a>` 会静默造出一个名为 `Eq` 的构造器 ★ | 构造器的 `where` 强制圆括号；同名简写的规则写清例外 |
| D15 deriving 前置 | **推翻** | 只有约两成声明受益，却让多行声明都要跨行搬移，还造出两种子句位置 | 同意，见 §12.6。这推翻了我在草稿里的推荐 |
| D16 默认 `stock` | 采纳 | 「按需开启扩展」违反 P8 ★ | reviewer 的改法比我的更简单，直接采用 |
| C1、C2 | 修改后保留 | 与 Kotlin 的解构含义相反；类变量会被静默遮蔽 ★ | 补充规则见 §13.1 |
| C3 | 修改后保留 | 条件里的 `let Just(x) = m` 恒真并在运行时崩溃 ★；草稿引用的「模式守卫 242 处」把列表推导也算了进去 | 数字已更正。reviewer 建议禁止 `=`，我改为让 `=` 表示匹配，同时满足与 Rust/Swift 同形和 C6 的记号 |
| C4、C5 | 保留 | 无 | — |
| C6–C8 | 维持「等有需求」 | C8 只在源是变量时成立，难以解释 | C8 倾向不做 |

### 14.2 没有采纳的批评

- **C1 扩到构造器**（`Eval { s => … }`）：语料里 `构造器 $ \s -> do` 只有 17 处，不值得给「构造器后的 `{` 是 record」开例外；改进报错文案即可。
- **把导出歧义之类的位置映射当作必须项**：采纳为推荐做法，但第一版可以先全部指向模块头，因为条目带上模块名之后，最常见的歧义错误已经消失。
- **去掉 deriving 的圆括号、只在 `via` 时保留**（C 的折中方案）：会出现两种写法，不如原样保留。

### 14.3 顺带发现的现有问题

都不属于本次改动，只记录，没有修：

- `forM_(xs) { ((k, v)) => … }` 与语句 `((a, b) & g)` 在现有 curly 里报语法错误 ★：语句开头的 `((a,` 被误判成运算符签名（design.md §5.3 的判定只看了第四个 token）。
- 守卫里的 `| let Just(x) = m -> …` 没有任何提示 ★，运行时可能崩溃。即使不做 C3，也应该加 lint。

### 14.4 留给最终复盘的分叉

1. **deriving 前置**：我建议不做，但这是你提出的方向，且技术上没有障碍。
2. **C3 把守卫里的 `<-` 改成 `=`**：`let` 仍在，不过它改变了 D2 保留下来的写法在守卫里的形式。
3. **`(a, b) -> c` 是否表示两个参数**：维持 Haskell 的含义，还是与 lambda 对齐（§13.3）。

新语法仍没有 parser，以上修改也没有再做一轮评审。

---

## 15. 第四轮：最终决定与补充规则

### 15.1 deriving 写在头部（D15，用户拍板）

**一条规则：`deriving` 属于头部，头部到 `{` 为止。** 顺序固定为：`export`/`opaque`、`data`/`newtype`、名字与类型参数、位置字段、`deriving` 子句（可多个）、花括号体。

| 形态 | 写法 |
|---|---|
| 构造器表 | `data Color deriving Show, Eq { Red, Green, Blue }` |
| 字段表 | `export opaque data Config deriving Show { port: Int }` |
| 位置字段 | `data Point(Int, Int) deriving Show, Eq` |
| newtype，多种策略 | `newtype Age(Int) deriving Show, Eq deriving newtype Num` |
| newtype，命名字段 | `newtype Parser<a> deriving newtype Functor { run: StateT<String, Maybe, a> }` |
| via | `newtype Score(Int) deriving Show deriving (Semigroup, Monoid) via Sum<Int>` |
| 没有构造器 | `data Void deriving Show` |
| data instance | `data instance Key<Int> deriving Show { IntKey(Int) }` |
| 独立形式 | `instance deriving Eq<Box<a>> where Eq<a>`、`instance deriving Monoid<Score> via Sum<Int>` |

- **括号**：类名列表不加圆括号，与 `where C, D` 同形。只有 `via` 子句例外，而且必须加（只有一个类也加），因为它要界定哪些类走 `via`（§12.4）。于是 `deriving` 后面见到 `(` 就一定是 `via` 子句，前瞻 1；`deriving (Show, Eq)` 后面没有 `via` 时报错，提示去掉圆括号。
- **与 D16 的组合**：没写策略就发射 `deriving stock (…)`，各种形态都一样，包括没有构造器的类型、独立形式和 data instance。上表的形态在三个 GHC 版本上都通过。
- **换行**：`deriving` 可以另起一行，逗号后可以换行；`{` 必须跟在最后一个子句同一行的末尾。把 `{` 放到下一行会在 `{` 处报错，不会静默变成没有构造器的类型。
- **旧的尾置写法报错**，提示移到 `{` 之前。
- **发射**：类名与声明体的结尾在同一行时用 `COLUMN` 就够；否则在体之后用 `LINE` 指回**该类名**所在的行（逗号后允许换行，所以按类名而不是按子句），最后恢复。每个类名前放一个 `COLUMN`，派生失败的报错就精确落在头部的那个类名上（三个版本实测）。`deriving` 的发射要求输出使用显式花括号布局，现行发射器本来就是这样。
- 结果类型被细化的 GADT，以及带存在变量的构造器（`data Some { Some<a>(a) where (Show<a>) }`），不能用头部的 `stock` 派生，GHC 会拒绝；诊断层提示改用 `instance deriving`。`deriving anyclass` 不受此限。

### 15.2 条件里的匹配（D18，用户拍板）

**`=` 是匹配，`<-` 是取值。** `<-` 只剩两处：块里从动作取值、推导式里从列表取值。

| 位置 | 写法 | 匹配失败时 | 发射 |
|---|---|---|---|
| 分支守卫 | `\| let Just(x) = m, x > 0 -> e` | **该守卫失败**，接着试下一条 `\|`；全部失败则试下一个分支 | `\| Just x <- m, x > 0 -> e` |
| `if` 条件 | `if (let Just(x) = m) a else b` | 走 `else` | `case () of { _ \| Just x <- m -> a; _ -> b }` |
| 推导式的限定子 | `[y \| let x <- xs, let Just(y) = x]` | **跳过这个元素** | `[y \| x <- xs, Just y <- [x]]` |
| 以上三处，左边是单个变量 | `let y = f(x)` | 不会失败 | `let { y = f x }` |

- **规则只看左边的写法**：恰为一个变量（可带类型标注）时发射 `let`，其余模式一律发射成匹配。不需要知道类型，在 P1 之内。元组模式因此会在条件求值时就被匹配，不再是惰性的。
- **修掉了什么**：现在守卫里的 `let Just(x) = m` 发射成惰性的 `let`，条件恒真，`m` 是 `Nothing` 时用到 `x` 才崩溃。推导式的限定子有同样的问题，一并按同一规则处理。
- **自引用是错误**：左边是变量时发射 `let`，右侧的同名变量就是它自己（`[x | let x <- xs, let x = x * 2]` 不终止）；左边是模式时右侧看到的是外层。为了不让两种作用域静默混用，限定子的右侧出现自己绑定的变量一律报错。块里已有的 lint L4 管不到限定子（实测），所以要新加。
- **只绑定变量的 `if` 条件是错误**：`if (let ok = isValid(u)) a else b` 永远走 `a`，却容易按 JS、C++ 的习惯读成「检查结果为真」。条件里全是这种限定子时报错，提示写 `if (isValid(u))`。守卫同样如此而后面还有别的 `|` 时给警告；只有一条守卫时是正当的局部命名。
- 带标注的模式发射时一律加括号 `(Just x :: Maybe Int)`，否则在 `case` 分支里是解析错误。
- 守卫或 `if` 里写 `<-` 报错，提示改成 `=`；写成没有 `let` 的 `| Just(x) = m` 也报错，提示加 `let`。用户的指示里写的是 `Just(x) = m`，我按「照上轮建议执行」理解为 `let Just(x) = m`：第二轮已经定下引入名字必有 `let`，少了它也容易读成比较。
- **块里没有 `else` 的 `let 模式 = e` 不变**，仍是惰性绑定，因为它与相邻声明互相递归成组。同样的崩溃在块里也存在（实测）。处理办法是：块内匹配用 C6；漏写时靠 GHC 的 `-Wincomplete-uni-patterns` 提醒，它按类型判断，只对真的可能失败的模式告警（实测，单构造器的解构不报）。这个警告平时要开 `-Wall` 才有，所以由发射器在文件头固定打开，诊断层翻成「加 `else { … }`」。

### 15.3 `(a, b) -> c` 维持 Haskell 的含义（D19，自决）

> **已推翻**：用户决定改为多参数类型，见 [research-modern-subset.md](research-modern-subset.md) §3.5。

它仍表示「接受一个元组的函数」，两个参数写 `a -> b -> c`。

- 对齐 lambda 的好处是真的：`(x, y) => e` 的类型写作 `(a, b) -> c` 更符合直觉，语料里也只有约 1% 的函数签名用到元组参数。
- 但 curly 的用户每天要读 GHC 报错和 Hackage 的类型，那里 `(a, b) -> c` 就是元组。改了之后，同一段文字在源码里和在报错里是两个意思，抄一段签名过来会静默变义。P6 保留 `->` 正是为了避免这个。
- 而且 `a -> b -> c` 无法废除：部分应用的结果类型还要用它，改了就是两种写法。
- 缓解：GHC 报「lambda 有两个参数，但类型只有一个」时，诊断层提示「接受元组写 `((a, b)) => …`，接受两个参数把类型写成 `a -> b -> c`」。

### 15.4 其余未决项（自决）

| 项 | 决定 | 理由 |
|---|---|---|
| C1 尾随 lambda、C2 类方法、C4 空体、C5 多名字段、C9 部分标注 | **采纳**，按 §13.1 的补充规则 | 第三轮复审没有推翻任何一项，修改意见都已并入 |
| **C6 块内匹配 `let … else`** | **提前，随 D18 一起做** | D18 之后「条件里匹配失败有去处」，块里却仍会崩溃；`else` 正好补上，用同一个 `=`。规则见下 |
| C7 多行字符串 | 缓做 | 只是便利，与其它改动无关；去缩进规则要与 GHC 9.12 的保持一致，值得单独做 |
| C8 嵌套更新 | **不做** | 只在源是变量时成立，其余情形要引入新名字 |
| 导出表节标题 `/// * 标题`、`fn` 参数前的 `///` | 做 | 前者 17% 的模块需要；后者补上 D3 删掉独立签名后的缺口 |
| `n & div(2)` 一类的 lint | 做 | 静默算错 |
| 导出条目的位置映射 | 第一版全部指向模块头，之后再逐条映射 | 条目带模块名之后，最常见的歧义错误已经没有了 |
| `data`、import/export 是否补评审 | 主体不再补；**本轮新规则补了一次** | 两节在 §14 已经评审过并按意见修改。但每次评审都找到过会静默改义的问题，所以 deriving 的组合、条件匹配、C6 和复审后改动的 export 规则另做了一轮，记录在 §15.5 |
| §14.3 的两个现有问题 | 实现 v0.6 时修 | 本轮不动代码。守卫恒真由 D18 从语义上消除；`((k, v)) =>` 的误判随独立签名删除而消失 |

**C6 的规则**

```text
fn load(path: FilePath): IO<Config> {
  let r <- readConfig(path)
  let Right(cfg) = r else {
    putStrLn("bad config")
    pure(defaultConfig)
  }
  print(cfg.port)
  pure(cfg)
}
```

- **它不是提前返回。** `else` 块的值就是**所在的块**的值，只跳过本块剩余的语句，外层照常继续。Rust 的 `let … else` 和 Swift 的 `guard` 都要求 `else` 离开作用域，这里做不到，所以文档和诊断不用「提前退出」这个说法。下面的写法在没有用户时打印 `denied`，然后照样删除（实测）：

```text
if (needAuth) {
  let Just(u) = user else { putStrLn("denied") }
  log(u)
} else pure(())
deleteEverything()
```

  所以加一条 lint：C6 所在的块不是函数体或 lambda 体，并且外层块在它之后还有语句时警告。
- 发射：`case r of { Right cfg -> do { 块的剩余语句 }; _ -> do { else 块 } }`，在三个 GHC 版本上通过。`else` 块在输出里要搬到块尾，同一块里有多条时逆序嵌套，所以它也是 §5.3 那种跨行搬移，列入 spike。
- 只能是块语句，不能是块的最后一条；`else` 后面必须是块，它的类型与所在的块相同。左边是单个变量或 `_` 时报错，因为 `else` 永远走不到。
- **它自成一组，不递归**：后面的语句能看到它绑定的名字，`else` 块和前面的声明看不到。给一条已有的 `let` 补上 `else` 因此可能让前面的声明静默换绑到外层的同名变量（实测，同一段代码从 `h:9` 变成 `h:80`）。同一块里更早的相邻声明若用到了它绑定的名字，由 curly 报错，提示把那条声明移到后面。
- `let Right(cfg) <- act else { … }` 不支持，要合成一个新名字；报错提示拆成上面的两行。
- P1：作用到块尾而不是单条语句，但这与 `let` 组、`<-` 在 `do` 里的作用域是同一回事，不需要类型或名字信息，也不引入新名字。

### 15.5 本轮的反方评审

一个 reviewer，只审本轮的新规则和第三轮复审后才改的 export 规则，不再争论已拍板的方向。九条全部成立，没有驳回；其中 1、2、3、5、6 的关键事实由我重跑过，三个版本结果一致。

| # | 批评 | 处理 |
|---|---|---|
| 1 | `export import M` 的冲突检查漏了 `import X as M`，会静默转出别的模块的名字 | 一并报错（§10.3） |
| 2 | 同一个 `=`，左边是变量时递归、是模式时不递归 | 限定子里自引用一律报错（§15.2） |
| 3 | 补上 `else` 会让前面的声明静默换绑 | 由 curly 报错（§15.4） |
| 4 | C6 叫「提前退出」是误导，外层会继续执行 | 改名，写明反例，加 lint（§15.4） |
| 5 | 我草稿里的「没有 `else` 就告警」的 lint 会误伤单构造器解构，加上 `else` 又触发冗余警告 | 删掉这条 lint，改用 GHC 自己的警告（§15.2） |
| 6 | 「导出条目带模块名」没有覆盖类型、转出的名字和导入来的 `main` | 补全（§10.3） |
| 7 | `if (let ok = isValid(u))` 恒真 | 报错（§15.2） |
| 8 | C6 的发射要搬移整段，草稿没写；带标注的模式要加括号 | 补上（§15.2、§15.4） |
| 9 | `COLUMN` 的适用条件、GADT 派生的限制写得不准；推导式里改用匹配后丢失多态 | 前两处改正；第三处不静默、影响很小，只在此记录 |

没有找到问题的部分：deriving 前置与自动分号、漏写花括号、`via` 的前瞻、总是发射 `stock`；`else` 的归属；`export module M`。

### 15.6 剩余风险

- **新语法没有 parser。** 文法结论都是推演，实测的只有手写的 Haskell 译文。按评审意见修改之后没有再评审。
- **跨行搬移变多了**：deriving 前置、约束后置、C6、（以后的）导出条目映射都靠 `LINE` 往回跳。单独都可行，叠在一起没有测过，HLS 和覆盖率工具上的表现也没有测。应当在动 parser 之前先做一次合并的 spike。
- **同形不同义的地方**：尾随 lambda `{ (k, v) => }` 与 Kotlin 相反；`let … else` 与 Rust、Swift 的退出语义不同；块里的 `let 模式 = e` 仍是惰性绑定，条件里却是匹配。都有报错、lint 或警告兜底，但要靠真人试用才知道够不够。
- **语料偏基础库**，各种使用率只能看量级。
