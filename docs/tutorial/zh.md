# curly 教程

[English](en.md) · [日本語](ja.md) · [中文](zh.md)

本教程面向熟悉 TypeScript、Rust、Kotlin 或 Go 这类语言、并希望编写运行在 GHC（Haskell 编译器）上的程序的程序员。它不要求读者懂 Haskell。curly 程序员绕不开的那些 Haskell 概念，会在第一次用到的地方讲解：没有副作用的函数、动作、`Maybe` 与 `Either`、类型类、惰性求值。

各章环环相扣。每章都有完整的程序，程序下方给出的输出就是它真实打印的内容：仓库里有一项测试会编译并运行其中的每一个程序。标有 *Haskell 写法* 的注记给出某个构造所对应的 Haskell 代码；它们是写给懂 Haskell 的读者看的，其他人可以跳过。

本教程重在讲解，不作规定。参考手册是 [language.md](../language.md)，两者不一致时以参考手册为准。工具的说明见 [tooling.md](../tooling.md)。

## 1. curly 是什么，如何运行

curly 是 Haskell 的一种记法。`.curly` 文件以文本方式被翻译成一个 Haskell 模块，再由 GHC 编译这个模块。运行时不会留下 curly 的任何痕迹：没有运行时库，也没有解释器。类型、库以及程序的求值方式都是 Haskell 的。curly 改变的是程序的样子：用花括号代替缩进，调用时带圆括号，还有 `return`、`for`、`while` 和 `var` 这几种语句。

由此而来的两点，从第一天起就值得了解。其一，所有 Haskell 库都可以原样使用。其二，类型错误由 GHC 报告，而不是 curly：curly 检查语法，并对一些很可能出错的写法给出警告，其余的交给 GHC，而 GHC 报告的位置是 `.curly` 文件中的行和列。

### 构建工具

需要 GHC 和 cabal；这些工具在 GHC 9.6.6 和 cabal 3.12 下测试过，用 [ghcup](https://www.haskell.org/ghcup/) 可以把两者都装上。在本仓库的检出目录中执行：

```sh
cabal build curly
cabal list-bin curly:exe:curly
```

第二条命令打印出 `curly` 程序构建到了哪里。把它复制到 `PATH` 中的某个目录。从这里开始，本教程假定可以直接用 `curly` 这个名字调用它。

### 第一个程序

把下面的内容保存为 `hello.curly`：

```curly
let main: IO<Unit> = do {
  putStrLn("hello, world")
}
```

```output
hello, world
```

程序从 `main` 开始。它的类型 `IO<Unit>` 表示它是一个执行输入输出、但不产生有意义结果的动作，`do { ... }` 里是这个动作的各个步骤；第 6 章会解释这是什么意思。`putStrLn` 打印一行。

`curly check hello.curly` 读入文件并报告其中的问题，不写出任何文件。对于没有问题的文件，它什么也不打印。现在像 Haskell 那样，把调用的圆括号去掉：

```curly-error
let main: IO<Unit> = do {
  putStrLn "hello, world"
}
```

```diagnostic
hello.curly:2:12: error: [syntax/juxtaposition]
    juxtaposition is not function application: a call is written `f(x)`, with several arguments `f(a, b)`
  |
2 |   putStrLn "hello, world"
  |            ^^^^^^^^^^^^^^
```

curly 的每条消息都是这个样子：文件、行和列，`error` 或 `warning` 一词，方括号里的规则名，以及一句说明应该怎么写的话。

### 运行文件

curly 本身从不运行程序。从 `.curly` 文件到运行起来的程序有两条路，实际项目中两条都会用到。

第一条是让 GHC 调用 curly。把程序复制到文件 `hello.hs` 中，并在最前面加一行：

```text
{-# OPTIONS_GHC -F -pgmF curly #-}
let main: IO<Unit> = do {
  putStrLn("hello, world")
}
```

这一行告诉 GHC，在编译之前先让文件经过 `curly` 程序处理。之后这个文件既可以当脚本运行，也可以编译：

```sh
runghc hello.hs
ghc hello.hs && ./hello
```

第二条路是先翻译，后编译。`curly build` 把 `src` 目录下的每个 `.curly` 文件翻译成 `gen` 目录下的一个 Haskell 文件：

```sh
mkdir src
cp hello.curly src/Main.curly
curly build
ghc -outputdir build gen/Main.hs -o hello
./hello
```

```text
src/Main.curly -> gen/Main.hs
curly: 1 file(s) translated, 1 written, 0 unchanged, 0 removed
[1 of 2] Compiling Main             ( gen/Main.hs, build/Main.o )
[2 of 2] Linking hello
hello, world
```

`gen` 中的文件是给 GHC 看的，不是给人读的。GHC 编译的虽然是 `gen/Main.hs`，消息里提到的却是 `src/Main.curly`：翻译结果记录了每一段代码的来源。

由多个文件组成的程序用 cabal 构建，采用上述两种方式之一；第 11 章会展示一个完整的项目。在那之前，每个例子都是单个文件，两种方法都能运行它。

## 2. 值与类型

`let` 给一个值起名字。

```curly
let width = 4
let height: Int = 3

let main: IO<Unit> = do {
  let area = width * height
  let ratio: Double = 4 / 3
  print((area, width > height, 'x'))
  print((div(area, 5), mod(area, 5), 2 ^ 64))
  print(fromIntegral(area) * ratio)
  print((round(ratio) : Int))
  print(area == 12 && not(area != 12))
}
```

```output
(12,True,'x')
(2,2,18446744073709551616)
16.0
1
True
```

`let` 可以写在文件顶层，也可以写在函数内部。类型可以写在名字后面，像 `height` 那样；省略时由 GHC 推导出来。这一点在 curly 中处处成立：类型总是会被检查，但只需在对读者有帮助的地方写出来。

一个名字在它存在的整个期间都代表同一个值。之后没有任何东西能改变 `width`。第 7 章里看起来像赋值的 `var`，也不需要会变化的内存。

| 类型 | 值 | |
|---|---|---|
| `Int` | `42`、`-7`、`1_000_000`、`0xff` | 机器整数，64 位 |
| `Integer` | `2 ^ 64` | 任意大小的整数 |
| `Double` | `1.5`、`2.0e-3` | 浮点数 |
| `Bool` | `True`、`False` | |
| `Char` | `'a'`、`'\n'` | 一个 Unicode 字符 |
| `String` | `"text"` | 字符的列表 |
| `[Int]` | `[1, 2, 3]` | 列表；所有元素类型相同 |
| `(Int, String)` | `(1, "one")` | 元组 |
| `Unit` | `Unit` | 只有一个值的类型，用在其他语言写 `void` 的地方 |

类型以及 `True` 这样的构造器以大写字母开头，值和函数以小写字母开头。这是规则，不是约定。

这个程序中有三处与大多数语言不同：

- 数值从不隐式转换。`area * ratio` 是类型错误，因为一个是 `Int`，另一个是 `Double`；`fromIntegral` 转换整数，`round`、`floor` 和 `truncate` 则是反方向的转换。字面量没有固定的类型：`4 / 3` 之所以是 `Double`，是因为这里需要一个 `Double`。
- `/` 只做小数的除法。整数用函数 `div` 来除，余数用 `mod`，它们的调用方式和所有函数一样。
- “不等于”是 `!=`，“非”是函数 `not`。没有前缀的 `!`。

`(round(ratio) : Int)` 是一个带类型的表达式；圆括号是这种记法的一部分。`round` 可以返回任意整数类型，所以要用标注说明想要的是哪一种。`print` 可以打印任何具有文本形式的值。

### 字符串

```curly
let main: IO<Unit> = do {
  let name = "Ada"
  let age: Int = 36
  putStrLn("name: " ++ name)
  putStrLn("${name} is #{age}; next year #{age + 1}")
  putStrLn(show(length(name)) ++ " letters, reversed: " ++ reverse(name))
  let letter = """
    Dear ${name},
      this costs $5 and has "quotes".
    """
  putStrLn(letter)
}
```

```output
name: Ada
Ada is 36; next year 37
3 letters, reversed: adA
Dear Ada,
  this costs $5 and has "quotes".
```

`++` 连接两个字符串，也可以连接两个任意类型的列表：`String` 就是 `Char` 的列表，所有列表函数，例如 `length` 和 `reverse`，都能用在它上面。

字符串中的 `${...}` 插入一个表达式的值，这个值本身必须是字符串。`#{...}` 则显示一个值：它插入的是 `show` 对这个值给出的结果，而 `show` 就是把值变成其文本形式的函数。所以字符串放进 `${}`，数值以及其他有文本形式的值放进 `#{}`。两者用反了会被报告：`${}` 里的数值不是字符串，`#{}` 里的字符串本来会连同引号一起显示出来。第 14 章会展示这两条消息。`#{}` 就是 `show`，仅此而已。没有格式说明：数值 0.01 显示为 `1.0e-2`。后面没有跟着 `{` 的 `$` 或 `#` 是普通字符。

写在 `"""` 之间的字符串可以跨多行。开头引号之后的换行、结尾引号之前的换行，以及所有行共有的缩进，都不属于字符串的内容。

## 3. 函数

```curly
fn square(x: Int): Int = x * x

fn hypotenuse(a: Double, b: Double): Double {
  let squares = a * a + b * b
  sqrt(squares)
}

fn describe(name: String, n: Int): String =
  if (n < 0) "${name} is negative" else "${name} squared is #{square(n)}"

let main: IO<Unit> = do {
  putStrLn(describe("seven", 7))
  print(hypotenuse(3, 4))
}
```

```output
seven squared is 49
5.0
```

参数的类型写在参数名之后，结果的类型写在参数列表之后。函数体是 `=` 加一个表达式，或者是花括号括起的块。块的值是它的最后一个表达式：`hypotenuse` 的末尾没有 `return`。（`return` 是有的，用来提前离开函数；见第 7 章。）`if (c) a else b` 是一个表达式，相当于其他语言里的 `c ? a : b`；curly 没有后一种写法。

文件中各个定义的顺序无关紧要。类型可以省略，写成 `fn square(x) = x * x`，这时 GHC 会找出最一般的类型；但是，写明了结果类型的函数必须写明所有参数的类型。请给文件顶层的函数写上类型：GHC 知道你的意图时，错误消息会好得多。

调用的写法是名字后面直接跟上圆括号里的参数，并且 `(` 要和名字在同一行。

### 函数是值

函数可以传给函数，可以存进列表，也可以作为结果返回。没有名字的函数用 `=>` 来写。

```curly
fn twice(f: Int -> Int, x: Int): Int = f(f(x))

let main: IO<Unit> = do {
  let addTen = x => x + 10
  print(twice(addTen, 1))
  print(map(f => f(5), [addTen, negate, x => x * 2]))
  print(filter(even, [1, 2, 3, 4, 5, 6]))
  print(zipWith((a, b) => a * b, [1, 2, 3], [10, 20, 30]))
  print(foldr((+), 0, [1, 2, 3, 4]))
}
```

```output
21
[15,-5,10]
[2,4,6]
[10,40,90]
10
```

`Int -> Int` 是从 `Int` 到 `Int` 的函数的类型；有两个参数的函数，类型是 `(Int, Int) -> Int`。`x => x + 10` 是一个单参数函数，`(a, b) => a * b` 是一个双参数函数。lambda 的函数体会尽可能地向右延伸。

写在圆括号里的运算符，例如 `(+)`，就是一个普通函数。反过来的写法并不存在：具名函数永远不会写在它的两个参数之间；而缺了一个参数的运算符（Haskell 所说的“section”）要写成 lambda，例如 `x => x - 1`。

### 柯里化与部分应用

有两个参数的函数，其实是一个只有一个参数的函数，它返回一个接受另一个参数的函数。`f(a, b)` 一次给出两个参数。少给参数并不是错误：得到的是一个等待其余参数的函数。

```curly
fn add(x: Int, y: Int): Int = x + y

let main: IO<Unit> = do {
  let increment = add(1)
  print(increment(41))
  print(map(add(100), [1, 2, 3]))
  print(map(max(3), [1, 5, 2, 8]))
  let prices = [("tea", 3), ("cake", 5)]
  print(map(((name, price)) => "${name}: #{price}", prices))
}
```

```output
42
[101,102,103]
[3,5,3,8]
["tea: 3","cake: 5"]
```

这叫做部分应用，标准库函数把“数据”放在最后一个参数，原因就在这里：`map(f)` 是一个作用于列表的函数，`filter(even)` 是一个保留偶数的函数。它也解释了两件容易让人意外的事。

参数给少了的调用，不会在调用处被报告。它的结果是一个函数，而报错来自那个想要一个数、却得到一个函数的地方。

圆括号里的一个二元组是一个参数：`f(a, b)` 传两个参数，`f((a, b))` 传一个元组。lambda 也一样：`(a, b) => ...` 接受两个参数，而 `((a, b)) => ...` 把一个二元组拆开，对二元组的列表做 `map` 时需要的正是后者，如上面最后一行所示。

> *Haskell 写法*：`f(a, b)` 即 `f a b`，`add(1)` 即 `add 1`，`f((a, b))` 即 `f (a, b)`，类型 `(Int, Int) -> Int` 即 `Int -> Int -> Int`。

### 管道与复合

嵌套的调用要从里向外读。管道把顺序倒了过来：`x |> f` 就是 `f(x)`，`x |> f(a)` 就是 `f(a, x)`；左边的值成为最后一个参数。

```curly
import Data.Char { toUpper }
import Data.List { sortOn }

fn shout(s: String): String = map(toUpper, s) ++ "!"

let main: IO<Unit> = do {
  let scores = [("ann", 82), ("bob", 55), ("cy", 91), ("di", 67)]
  let best = scores
    |> filter(((_, s)) => s > 60)
    |> sortOn(((_, s)) => -s)
    |> map(fst)
    |> take(2)
  print(best)
  let loud = shout . reverse
  putStrLn(loud("olleh"))
}
```

```output
["cy","ann"]
HELLO!
```

`import Data.Char { toUpper }` 把模块 `Data.Char` 中的一个名字引入作用域；其他形式见第 11 章。没有导入就能用的那些函数来自 `Prelude`，这是每个文件都会自动导入的模块。

圆点两侧带空格的 `f . g` 是函数复合：先应用 `g`，再应用 `f`。不带空格的圆点是字段访问（第 5 章）。由于管道传来的值排在最后，`n |> div(2)` 就是 `div(2, n)`；对这种写法 curly 会给出警告。

### 泛型函数

对所有类型都适用的函数带有类型变量，类型变量用小写字母书写。

```curly
fn swap<a, b>(pair: (a, b)): (b, a) = (snd(pair), fst(pair))

fn largest<a>(x: a, y: a, z: a): a where Ord<a> = max(x, max(y, z))

fn label<a>(name: String, x: a): String where Show<a> = "${name} = #{x}"

let main: IO<Unit> = do {
  print(swap((1, "one")))
  print(largest(3, 9, 4))
  putStrLn(largest("pear", "apple", "quince"))
  putStrLn(label("pair", (True, 'x')))
  print(read<Int>("42") + 1)
}
```

```output
("one",1)
9
quince
pair = (True,'x')
43
```

名字后面的 `<a, b>` 列出类型变量；这个列表可以省略。`swap` 只能把两个分量换个位置，因为它对它们的类型一无所知。`largest` 需要做比较，并且把这一点说了出来：`where Ord<a>` 把 `a` 限制为有序的类型。`Ord` 和 `Show` 是类型类，这是第 9 章的主题。在那之前，可以把 `where Show<a>` 读作“对每一个可以被显示的 `a`”，并且记住：`Eq` 对应 `==`，`Ord` 对应 `<`，`Show` 对应 `show`，`Num` 对应算术运算。

类型参数在任何地方都用 `<` 和 `>` 书写：在类型里（`Maybe<Int>`、`Map<String, Int>`），以及在必须说明所指类型的调用里，例如 `read<Int>("42")`。这个 `<` 紧跟在名字后面，中间没有空格；而比较运算的 `<` 前面有空格：`a < b`。

## 4. 数据类型与模式匹配

`data` 通过列出值可能具有的各种形式来声明一个类型。每种形式有一个名字，即构造器，并且可以携带值。

```curly
data Shape deriving Show, Eq {
  Circle(Double),
  Rect(Double, Double),
  Dot,
}

fn area(shape: Shape): Double = match (shape) {
  Circle(r) -> pi * r * r
  Rect(w, h) -> w * h
  Dot -> 0
}

let main: IO<Unit> = do {
  let shapes = [Circle(1), Rect(2, 3), Dot]
  print(shapes)
  print(map(area, shapes))
  print(Rect(2, 3) == Rect(2, 3))
}
```

```output
[Circle 1.0,Rect 2.0 3.0,Dot]
[3.141592653589793,6.0,0.0]
True
```

一个 `Shape` 要么是带半径的圆，要么是有两条边的矩形，要么是一个点。Rust 把这叫做变体带数据的枚举，Swift 叫做带关联值的枚举，TypeScript 用带标签对象的联合类型来表达它，Kotlin 则用密封类。构造器像函数一样构造出一个值，如 `Circle(1)`；如果什么都不携带，就单独出现，如 `Dot`。

`match` 把一个值拆开。每个分支在 `->` 的左边是模式，右边是结果；模式能匹配上的第一个分支被选中，模式中的名字代表值的各个部分。`match` 是表达式，在这里它就是 `area` 的整个函数体。

`deriving Show, Eq` 请 GHC 为这个类型写两段代码：`Show` 是 `print` 所需要的，`Eq` 就是 `==`。没有它，`print(shapes)` 无法通过编译。

一个 `match` 应当覆盖所有形式。如果少了一个分支，GHC 会接受这个程序，但会给出警告，前提是警告已经打开；每个项目都应该用选项 `-Wall` 把它打开。下面是 `curly diag` 打印出来的这条警告；`curly diag` 是第 13 章介绍的工具，它用 curly 的记法显示 GHC 的消息：

```curly-error
data Shape { Circle(Double), Rect(Double, Double), Dot }

fn area(shape: Shape): Double = match (shape) {
  Circle(r) -> pi * r * r
  Rect(w, h) -> w * h
}

let main: IO<Unit> = print(area(Dot))
```

```curly-diag
shapes.curly:3:33: warning: [GHC-62161] [-Wincomplete-patterns]
    Pattern match(es) are non-exhaustive
    In a `match`: Patterns of type ‘Shape’ not matched: Dot
  |
3 | fn area(shape: Shape): Double = match (shape) {
  |                                 ^^^^^^^^^^^^^^^...
```

如果无视这个警告，那么当 `area` 遇到 `Dot` 时，程序就会报错停止。请认真对待它：编译器会告诉你漏掉了哪种情况，几个月后有人添加构造器时也是如此。

### 模式

数值、字符串、元组和列表也可以匹配；模式可以嵌套；`_` 匹配任何东西。

```curly
fn describe(n: Int): String = match (n) {
  0 -> "zero"
  1, 2, 3 -> "small"
  _ | n < 0 -> "negative"
    | even(n) -> "even"
    | otherwise -> "odd"
}

fn total(xs: [Int]): Int = match (xs) {
  [] -> 0
  [x, ...rest] -> x + total(rest)
}

fn classify(point: (Int, Int)): String = match (point) {
  (0, 0) -> "origin"
  (x, 0) -> "on the x axis at #{x}"
  whole@(x, y) | x == y -> "on the diagonal: #{whole}"
  _ -> "somewhere"
}

let main: IO<Unit> = do {
  putStrLn(unwords(map(describe, [0, 2, -5, 10, 11])))
  print(total([1, 2, 3, 4]))
  putStrLn(classify((3, 0)) ++ "; " ++ classify((4, 4)))
}
```

```output
zero small negative even odd
10
on the x axis at 3; on the diagonal: (4,4)
```

- `1, 2, 3 -> ...` 是对应多个模式的一个分支。
- 模式之后的 `|` 引出一个守卫，也就是一个还必须同时成立的条件。如果一个分支的守卫都不成立，就尝试下一个分支。`otherwise` 就是 `True`。
- `[]` 是空列表，`[x, ...rest]` 是第一个元素加上其余部分，`[x, y]` 是恰好有两个元素的列表。
- `whole@(x, y)` 同时给整个值和它的各部分起名字，`@` 两侧不留空格。

`total` 展示了不用循环怎样处理列表：列表要么为空，要么是一个元素后面跟着一个列表，函数对其余部分调用它自己。递归是基本工具。第 7 章有 `for`，它读起来往往更顺；而在实际工作中，这件事由 `sum` 这样的库函数来做。

一个函数只定义一次。Haskell 为一个函数写多个等式的地方，curly 只写一个 `fn`，函数体里是一个 `match`。

### `Maybe` 与 `Either`

没有 `null`。可能缺失的值具有类型 `Maybe<a>`，标准库把它定义为

```curly
data Maybe<a> { Nothing, Just(a) }
```

一个 `Maybe<Int>` 要么是 `Nothing`，要么是 `Just(n)`，编译器保证，谁都得先看清它是两者中的哪一个，才能去用那个数。

```curly
import Data.Maybe { fromMaybe, mapMaybe }

fn safeDiv(a: Int, b: Int): Maybe<Int> = if (b == 0) Nothing else Just(div(a, b))

fn sign(m: Maybe<Int>): String = if (let Just(n) = m, n > 0) "positive" else "other"

fn half(n: Int): Either<String, Int> =
  if (even(n)) Right(div(n, 2)) else Left("#{n} is odd")

let main: IO<Unit> = do {
  let ages = [("ann", 31), ("bob", 27)]
  print((safeDiv(7, 2), safeDiv(7, 0)))
  print((lookup("bob", ages), lookup("cy", ages)))
  print(fromMaybe(0, lookup("cy", ages)))
  print(mapMaybe(name => lookup(name, ages), ["ann", "zed", "bob"]))
  putStrLn(sign(safeDiv(7, 2)))
  print((half(10), half(5)))
  print((mapM(half, [2, 4]), mapM(half, [2, 3, 5])))
}
```

```output
(Just 3,Nothing)
(Just 27,Nothing)
0
[31,27]
positive
(Right 5,Left "5 is odd")
(Right [1,2],Left "3 is odd")
```

`lookup` 在二元组的列表中查找，返回一个 `Maybe`。`fromMaybe` 为 `Nothing` 提供一个替代值，`mapMaybe` 只保留存在的结果。

`sign` 的条件表明 `if` 也可以做匹配：如果 `m` 具有那种形式，`let Just(n) = m` 就成立，并且 `n` 可以在它之后的条件里以及分支里使用。`match` 的守卫接受同样的条件。

`Either<e, a>` 要么是 `Left(e)`，要么是 `Right(a)`。按照约定，`Right` 装的是想要的结果，`Left` 说明出了什么问题。`mapM(half, xs)` 把 `half` 应用到每个元素上，给出装着全部结果的 `Right`，或者第一个 `Left`。第 10 章会回到错误这个话题。

### 带参数的类型、`newtype` 与 `type`

```curly
data Tree<a> deriving Show { Leaf, Node(Tree<a>, a, Tree<a>) }

newtype UserId(Int) deriving Show, Eq

type Scores = [(UserId, Int)]

fn insert<a>(x: a, tree: Tree<a>): Tree<a> where Ord<a> = match (tree) {
  Leaf -> Node(Leaf, x, Leaf)
  Node(left, y, right) | x < y -> Node(insert(x, left), y, right)
                       | x > y -> Node(left, y, insert(x, right))
                       | otherwise -> tree
}

fn toList<a>(tree: Tree<a>): [a] = match (tree) {
  Leaf -> []
  Node(left, x, right) -> toList(left) ++ [x] ++ toList(right)
}

fn winners(scores: Scores): [UserId] = [user | let (user, points) in scores, points >= 50]

let main: IO<Unit> = do {
  print(toList(foldr(insert, Leaf, [5, 2, 8, 2, 1])))
  print(insert("b", insert("a", Leaf)))
  print(winners([(UserId(1), 40), (UserId(2), 70)]))
}
```

```output
[1,2,5,8]
Node Leaf "a" (Node Leaf "b" Leaf)
[UserId 2]
```

类型可以带参数，像 `Maybe` 那样，也可以引用它自己，像 `Tree` 那样。`insert` 不会修改传给它的树：它返回一棵新树，新树与旧树共享没有被动过的部分。curly 中的所有数据都以这种方式不可变，标准的集合类型也按同样的原理工作。

`newtype` 声明一个只有一个构造器、一个字段的类型。它在运行时没有任何开销，却能防止 `UserId` 与别的 `Int` 相混淆。`type` 只是给已有的类型另起一个名字。

## 5. 记录

字段带有名字的构造器就是记录。

```curly
data Address deriving Show { street: String, town: String }

data Person deriving Show { name: String, age: Int, address: Address }

fn greeting(p: Person): String = "${p.name} from ${p.address.town}"

fn birthday(p: Person): Person = { ...p, age = p.age + 1 }

fn moveTo(town: String, p: Person): Person = { ...p, address.town = town }

fn isAdult(p: Person): Bool = match (p) {
  Person { age } | age >= 18 -> True
  _ -> False
}

let main: IO<Unit> = do {
  let address = Address { street = "1 Main St", town = "Bern" }
  let ann = Person { name = "Ann", age = 17, address }
  putStrLn(greeting(ann))
  let older = birthday(ann)
  print((ann.age, older.age, isAdult(ann), isAdult(older)))
  print(moveTo("Basel", older))
}
```

```output
Ann from Bern
(17,18,False,True)
Person {name = "Ann", age = 18, address = Address {street = "1 Main St", town = "Basel"}}
```

- `data Person { name: String, ... }` 声明一个类型，它有一个同名的构造器。在声明中，字段后面是 `:` 和它的类型；在值中，字段后面是 `=` 和它的值。如果有一个变量与字段同名，值可以省略，就像 `ann` 中的 `address` 那样。
- `p.name` 读取一个字段，`p.address.town` 则穿过两层记录。这个圆点两侧没有空格。
- `{ ...p, age = p.age + 1 }` 是 `p` 的一个副本，其中一个字段换成了别的值。`p` 没有变，`ann.age` 的输出说明了这一点。`address.town` 这样的路径更新的是字段的字段。
- 模式只写出它需要的字段：`Person { age }` 绑定变量 `age`，而 `Person { age = a }` 绑定的是 `a`。

如果函数的整个函数体就是一次更新，就必须写 `=`，像 `birthday` 那样；没有它，花括号会被当成一个块。

没有方法。`xs.map(f)` 并不是在 `xs` 上调用 `map`：它读取的是名为 `map` 的字段，而 GHC 会回答说没有这个字段。函数要按函数的方式调用，写成 `map(f, xs)`，或者用管道，写成 `xs |> map(f)`。

字段同时也是一个同名的函数：`name(p)` 就是 `p.name`，`map(name, people)` 得到所有的名字。因此，一个模块里如果有带 `name` 字段的记录，就不能再定义名为 `name` 的函数或值；如果定义的函数与导入的记录的某个字段同名，在使用这个名字的地方就会冲突。GHC 会报告 `Multiple declarations` 或 `Ambiguous occurrence`。

### 字段相同的两个记录

两个记录类型可以共用一个字段名。读取这个字段、构造记录以及对它们做匹配，都和预期的一样。更新是例外。

```curly
data City deriving Show { name: String, zip: Int }

data Country deriving Show { name: String, code: String }

fn label(c: City, k: Country): String = "${c.name} (${k.name})"

fn rename(c: City, new: String): City = City { name = new, zip = c.zip }

let main: IO<Unit> = do {
  let bern = City { name = "Bern", zip = 3000 }
  putStrLn(label(bern, Country { name = "Switzerland", code = "CH" }))
  print(rename(bern, "Berne"))
}
```

```output
Bern (Switzerland)
City {name = "Berne", zip = 3000}
```

`rename` 重新构造了这个城市，而没有写 `{ ...c, name = new }`。当作用域中有两个类型都带字段 `name` 时，GHC 仅凭这个更新无法判断指的是哪一个。没有类型标注时，它会以有歧义为由拒绝这个更新；有类型标注时，它接受这个更新，但在 `-Wall` 下会警告说将来的版本不再接受。出路有这样几条：像上面那样重新构造记录，给字段起各自的名字（`cityName`、`countryName`），或者把两个类型放进不同的模块。只有一个类型拥有的字段，例如 `zip`，更新时不需要这些手段。

## 6. 块与动作

到目前为止，`main` 是唯一有事情发生的地方。本章说明其中的原因。在这一章里，curly 与你熟悉的语言差别最大。

### 函数什么也做不了

函数根据参数计算出结果，除此之外什么也不做。它不能打印，不能读文件，不能修改别人看得见的变量，也不能询问当前时间。用相同的参数调用两次，得到的结果相同。这样的函数称为纯函数，前面各章中除 `main` 以外的所有函数都是纯函数。

可是程序终究要做事情，为此有第二种值：动作。动作是对要做的某件事的描述，例如“打印这一行”。`IO<a>` 是这样一类动作的类型：它们被运行时产生一个类型为 `a` 的值。`IO<String>` 产生一个字符串，`IO<Unit>` 不产生什么值得关心的东西。计算 `putStrLn("hi")` 并不会打印任何东西。它是一个类型为 `IO<Unit>` 的值，被运行时才会打印。

动作只有一种运行方式：作为一个本身被运行的块里的一步。一步可以是一条语句，或者语句里后面带 `?` 的动作；`?` 是接下来两节的内容。程序运行 `main`，`main` 运行它的语句，依此类推。

```curly
let main: IO<Unit> = do {
  let hello = putStrLn("hello")
  putStrLn("start")
  hello
  hello
  let actions = [putStrLn("one"), putStrLn("two"), hello]
  putStrLn("the list has #{length(actions)} actions")
  sequence_(reverse(actions))
}
```

```output
start
hello
hello
the list has 3 actions
hello
two
one
```

第一行给一个动作起了名字，什么也没有打印：“start”排在最前面。之后 `hello` 两次作为语句出现，于是运行了两次。动作可以像其他值一样放进列表、计数、反转，而 `sequence_` 按顺序运行一个列表中的动作。

好处体现在类型上。类型为 `(Int, Int) -> Int` 的函数无法触碰外部世界，而能够触碰外部世界的函数会在结果类型里说明这一点。编译器强制执行这条规则：动作只能从另一个动作里运行。

### 动作的结果

在块中，`let x = action?` 运行这个动作，并给它产生的值起名字。

```curly
fn countLines(path: String): IO<Int> {
  let text = readFile(path)?
  let n = length(lines(text))
  pure(n)
}

let main: IO<Unit> = do {
  writeFile("notes.txt", "milk\neggs\n")
  appendFile("notes.txt", "tea\n")
  let n = countLines("notes.txt")?
  putStrLn("#{n} lines")
}
```

```output
3 lines
```

有没有 `?` 区别很大。`let n = length(lines(text))` 给一个值起名字；什么也不会发生。`let text = readFile(path)?` 运行一个动作并给它的结果起名字：`readFile(path)` 是一个 `IO<String>`，而 `text` 是一个 `String`。

块的最后一条语句是块的结果。`countLines` 的块必须是一个 `IO<Int>`，而 `n` 只是一个 `Int`；`pure(n)` 是一个什么也不做、只产生 `n` 的动作。在 `main` 中，最后一条语句是 `putStrLn`，它本来就是 `IO<Unit>`。

名字后面的类型是结果的类型：在 `let n: Int = readLn?` 里，`Int` 是 `n` 的类型，而动作本身是 `IO<Int>`。`readLn` 读入一行，并把它当作所需类型的值，所以这里的类型也决定了读入的是什么。

> *Haskell 写法*：块就是 `do` 块，`let x = e?` 即 `x <- e`，而 `pure(n)` 就是 Haskell 程序里常写的 `return n`。curly 的 `return` 是另一回事：见第 7 章。

### 在表达式里使用结果

`let x = action?` 给结果起一个名字。但这个名字常常只在下一行用一次，本身并不说明什么。后面紧跟着一个 `?` 的动作，在语句里的任何位置都代表它的结果：

```curly
fn measure(what: String, value: Int): IO<Int> {
  putStrLn("measuring the ${what}")
  pure(value)
}

let main: IO<Unit> = do {
  writeFile("notes.txt", "milk\neggs\ntea\n")
  let n = length(lines(readFile("notes.txt")?))
  putStrLn("#{n} lines")
  let area = measure("width", 3)? * measure("height", 4)?
  putStrLn("area: #{area}")
  print(measure("volume", area * measure("depth", 2)?)?)
}
```

```output
3 lines
measuring the width
measuring the height
area: 12
measuring the depth
measuring the volume
24
```

`readFile("notes.txt")` 是一个动作，而 `readFile("notes.txt")?` 是文件的内容，是一个 `String`。含有它的那一行是下面两行的简写，只是用了一个谁也看不到的名字：

```text
let text = readFile("notes.txt")?
let n = length(lines(text))
```

`?` 做的事情仅此而已：它的动作变成所在语句前面单独的一个 `let`。因此，凡是带 `?` 的动作，都在所在语句做其他任何事情之前运行。同一条语句里的动作从左到右运行，位于另一个动作的参数里的动作先运行，输出说明了这一点。这正是你熟悉的语言计算调用参数的顺序。

`?` 紧贴着动作，中间没有空格：`readFile(path)?`。只由一个动作构成的语句会照原样运行，不需要 `?`。

由于 `?` 的动作在语句之前运行，在动作只该在某些情况下运行的地方写 `?` 就是错误。`&&` 的右侧就是这样的地方：

```curly-error
fn exists(path: String): IO<Bool> = pure(path == "notes.txt")

let main: IO<Unit> = do {
  let path = ""
  if (not(null(path)) && exists(path)?) { putStrLn("found") }
}
```

```diagnostic
exists.curly:5:38: error: [syntax/bind-mark-short-circuit]
    `?` after `&&`: its action would run even when the left side has decided the result. Write `if (a) { … }`, or take the result first with `let x = e?`
  |
5 |   if (not(null(path)) && exists(path)?) { putStrLn("found") }
  |                                      ^
```

在其他语言里，路径为空时不会调用 `exists(path)`。在这里它无论如何都会运行，所以 curly 要求你把意思写清楚。`||` 之后、用作值的 `if` 或 `match` 的分支，以及列表推导式也是如此；每种情况都有一条消息说明该怎么写。不过，curly 无法识别出所有这样的地方：如果某个库的运算符只是有时才查看它的右侧，那一侧的 `?` 仍然会运行。

`?` 还要求它所在的函数是一个动作。如果函数声明的结果是 `Int`、`Bool` 这样的普通值，curly 会自己报告这个 `?`，并说明该怎么办：把函数的类型改成动作的类型 `IO<Int>`，或者让调用者运行这个动作，再把结果传进来。对于其他结果类型，则由 GHC 报告类型，`curly diag` 会指出是哪一个 `?`。

> *Haskell 写法*：作为语句的 `f(g?)` 即 `do { x <- g; f x }`，其中的名字由 curly 生成。

### 动作不是函数

`fn` 定义函数，而函数总有参数。`main` 和从标准输入读取一行的动作 `getLine` 都没有参数。它们是值，所以用 `let` 定义，使用时也不带圆括号。`=` 后面的 `do { ... }` 是一个作为值的块：由若干步骤组成的动作。其他语言里的 `getLine()` 和 `fn main() { ... }` 在这里是错误，消息会说明应该怎么写。

单独一个名字不会运行任何东西。在其他语言里，`let name = askName()` 会调用函数并把回答保存下来。curly 中与它最接近的写法只是给这个动作另起了一个名字；到了需要字符串却得到动作的地方，GHC 就会拒绝这个程序：

```curly-error
let askName: IO<String> = do {
  putStrLn("What is your name?")
  getLine
}

let main: IO<Unit> = do {
  let name = askName
  putStrLn("hello, ${name}")
}
```

```curly-diag
ask.curly:8:22: error: [GHC-83865]
    • Couldn't match type: IO<String>
                     with: [Char]
      Expected: String
        Actual: IO<String>
    • In the second argument of ‘(<>)’, namely ‘name’
      In the first argument of ‘putStrLn’, namely ‘("hello, " <> name)’
      In the expression: putStrLn ("hello, " <> name)
    curly: `name` is bound with `let name = askName`, which names the action without running it. To run it and bind its result write `let name = askName?`.
  |
8 |   putStrLn("hello, ${name}")
  |                      ^^^^
```

写成 `let name = askName?`，程序就会提问并问候。给动作起名字而不运行它是允许的，因为这很有用，本章开头的 `hello` 就是例子。

### 尾随块

许多库函数把一个动作作为最后一个参数：条件成立时做这件事，对每个元素做这件事。紧跟在调用之后的块会作为又一个参数传进去，这样的调用读起来就像语句。

```curly
import Control.Monad { forM_, unless, when }

fn report(verbose: Bool, items: [(String, Int)]): IO<Unit> {
  when(verbose) {
    putStrLn("#{length(items)} items")
  }
  forM_(items) { ((name, count)) =>
    putStrLn("${name}: #{count}")
    when(count == 0) { putStrLn("  (out of stock)") }
  }
  unless(verbose) { putStrLn("done") }
}

let main: IO<Unit> = do {
  report(True, [("nuts", 4), ("bolts", 0)])
  report(False, [])
  mapM_(print, [1, 2])
}
```

```output
2 items
nuts: 4
bolts: 0
  (out of stock)
done
1
2
```

`when(c) { ... }` 就是调用 `when(c, { ... })`，`when` 是模块 `Control.Monad` 中的一个普通函数，条件成立时它运行这个块。`forM_(items) { x => ... }` 对每个元素运行这个块；块以它的参数和 `=>` 开头，由于这里的参数是一个二元组，所以带有第 3 章讲过的双层圆括号。`mapM_(f, xs)` 就是参数顺序反过来的 `forM_`。

第 7 章会介绍作为语句的 `if` 和 `for`。它们承担 `when` 和 `forM_` 的工作，而且通常是更好的选择，因为 `return`、`break` 和赋值在它们里面都能用。`for` 还可以给出各轮所得结果的列表，这是 `forM` 和 `mapM` 的工作。其他所有接受动作的场合仍然用尾随块来写：新线程、事务、库的回调。

### 没有动作的块

块也是书写较长的纯函数的方式：先是若干定义，然后是结果。这里不涉及任何动作，类型里也没有 `IO`。

```curly
fn priceWithTax(net: Double, rate: Double): Double {
  let tax = net * rate / 100
  fn roundTo(x: Double): Double = fromIntegral((round(x * 100) : Int)) / 100
  roundTo(net + tax)
}

let main: IO<Unit> = print(priceWithTax(19.99, 7.7))
```

```output
21.53
```

块是从上往下读的：`let` 定义的名字只能在它的定义之后使用。块里还可以定义 `fn`，与它相邻的定义可以在它的定义之前就使用它。有一点需要留意：`let x = x + 1` 并不会用旧的 `x` 造出一个新的 `x`。它是用 `x` 自身来定义 `x`，这从来不是本意，curly 会把它报告为错误（`lint/shadowing-let`）。请给新值起一个新名字，或者使用下一章的 `var`。

在纯的块里，只有定义和最后一个表达式起作用。一条仅仅是表达式的语句，它的值会被丢弃，而周围又没有动作，它也就做不了别的任何事。

### 惰性求值

值在被需要的时候才计算，不会提前。`let` 什么也不计算：它给一个表达式起名字，等到有什么东西要查看它的值时，这个表达式才被求值。

```curly
fn pick(useIt: Bool, value: Int): Int = if (useIt) value else 0

let main: IO<Unit> = do {
  let huge = sum([1 .. 10 ^ 12])
  let broken = div(1, 0)
  print((pick(False, huge), pick(False, broken)))
  print(take(5, [1 ..]))
  print(takeWhile(x => x < 40, map(x => x * x, [1 ..])))
}
```

```output
(0,0)
[1,2,3,4,5]
[1,4,9,16,25,36]
```

计算 `huge` 要花好几分钟，`broken` 会因为除以零而让程序停止，但两者都没有被用到，所以都没有被计算。`[1 ..]` 是全体正整数的列表，`take(5, ...)` 只查看其中的五个。

惰性在大多数时候是看不见的。只有在后面会遇到的两种情形中，它才有影响：藏在值里的错误出现在这个值被使用的地方，而不是定义它的地方（第 10 章）；一长串尚未执行的计算可能占用大量内存（第 8 章）。

## 7. 控制流

### `if` 与 `return`

`if (c) a else b` 是一个表达式。作为块中的语句时，`if` 的分支是块，并且可以没有 `else`。`return e` 立即离开函数，并以 `e` 作为函数的结果。

```curly
fn fee(age: Int, member: Bool): Int {
  if (age < 6) { return 0 }
  let base = if (member) 5 else 8
  if (age < 18) { return base - 2 }
  base
}

fn describe(m: Maybe<Int>): String = match (m) {
  Nothing -> "nothing"
  Just(n) -> {
    if (n < 0) { return "negative" }
    show(n)
  }
}

fn firstLine(path: String, verbose: Bool): IO<String> {
  if (verbose) { putStrLn("reading ${path}") } else { putStrLn("...") }
  let text = readFile(path)?
  if (null(text)) { return pure("(empty)") }
  pure(takeWhile(c => c != '\n', text))
}

let main: IO<Unit> = do {
  print(map(a => fee(a, True), [3, 12, 40]))
  putStrLn(describe(Just(-1)) ++ ", " ++ describe(Just(7)))
  writeFile("empty.txt", "")
  putStrLn(firstLine("empty.txt", True)?)
}
```

```output
[0,3,5]
negative, 7
reading empty.txt
(empty)
```

`return` 可以用在纯函数里，如 `fee`；也可以用在充当函数体的 `match` 的分支里，如 `describe`。

在本身是动作的函数里，有一点需要掌握。`firstLine` 的结果是一个类型为 `IO<String>` 的动作，而 `return` 接受的是函数结果本身。所以要写 `return pure("(empty)")`，即产生这个字符串的动作，而不是 `return "(empty)"`。类型为 `IO<Unit>` 的函数用 `return pure(Unit)` 提前离开，单独写一个 `return` 也是这个意思。在函数末尾不需要它，那里最后一个表达式本来就是结果；如果你在那里写了它，curly 会给出警告。

`return` 离开的是它所在的函数，而尾随块自身就是一个函数。`forM_(xs) { x => ... }` 的块里的 `return` 只是结束这个块针对当前元素的这一次运行。在 `when(c) { return ... }` 中，这从来不是本意，所以 curly 拒绝这种写法：

```curly-error
import Control.Monad { when }

fn firstLine(path: String): IO<String> {
  let text = readFile(path)?
  when(null(text)) { return pure("(empty)") }
  pure(takeWhile(c => c != '\n', text))
}
```

```diagnostic
lines.curly:5:22: error: [syntax/misplaced-return]
    `return` here would only end this block, and the statements after it would still run: write `if (c) { return … }` instead of `when`
  |
5 |   when(null(text)) { return pure("(empty)") }
  |                      ^^^^^^^^^^^^^^^^^^^^^^
```

### `let ... else`

常常有这样的情况：只有当一个值具有某种形式时，函数才继续往下走。`let pattern = e else { ... }` 把这个值拆开，而 `else` 块处理所有其他形式，它必须用 `return`（在循环中也可以用 `break` 或 `continue`）离开。

```curly
fn parseEntry(line: String): Either<String, (String, Int)> {
  let [key, value] = words(line) else { return Left("two words expected: ${line}") }
  let [(n, "")] = reads(value) else { return Left("not a number: ${value}") }
  if (n < 0) { return Left("negative: ${key}") }
  Right((key, n))
}

let main: IO<Unit> = do {
  print(map(parseEntry, ["apples 3", "apples", "apples three", "apples -3"]))
}
```

```output
[Right ("apples",3),Left "two words expected: apples",Left "not a number: three",Left "negative: apples"]
```

这个函数从上往下读，每一行要么带着它需要的东西继续，要么带着一个错误离开。`reads` 解析一个可能格式不对的值：它返回可能结果的列表，每个结果附带剩余的输入，而 `[(n, "")]` 这个模式表示恰好有一个结果、并且没有剩余。

### `for`

`for` 对集合中的每个元素运行它的循环体。

```curly
fn firstLong(limit: Int, items: [String]): Maybe<String> {
  for (let w in items) {
    if (length(w) > limit) { return Just(w) }
  }
  Nothing
}

fn printTable(entries: [(String, Maybe<Int>)]): IO<Unit> {
  for (let (name, value) in entries, let Just(n) = value, n > 0) {
    if (name == "skip") { continue }
    if (name == "stop") { break }
    putStrLn("${name} #{n}")
  }
  putStrLn("end")
}

let main: IO<Unit> = do {
  print(firstLong(4, ["a", "bb", "ccccc", "dddddd"]))
  printTable([("a", Just(1)), ("b", Nothing), ("c", Just(0)), ("skip", Just(5)), ("d", Just(2)),
    ("stop", Just(1)), ("e", Just(9))])
  for (let i in [1 .. 2], let c in "xy") {
    putStrLn("#{i}${[c]}")
  }
}
```

```output
Just "ccccc"
a 1
d 2
end
1x
1y
2x
2y
```

`let pattern in collection` 是生成器。集合可以是列表、`[1 .. 2]` 这样的区间、`Maybe`、集（set）或映射（遍历它的值）；没有三段式的计数循环。与模式不匹配的元素会被跳过。逗号之后还可以跟更多的部分：条件，它们类似第 4 章的守卫，会跳过不满足条件的元素；以及更多的生成器。

`continue` 继续处理下一个元素，`break` 结束循环，`return` 离开函数；`firstLong` 就这样做了，而它是一个纯函数。

这三者都是语句，不给出值；循环本身也不给出值，运行它是为了它所做的事。因此有结果的函数不能以循环结尾：结果写在循环之后，就像 `firstLong` 的 `Nothing` 那样。如果漏掉了它，GHC 会在循环的 `}` 处报告类型，`curly diag` 会说明结果应当写在循环之后。

有两个生成器的循环，例如最后那个，仍然是一个循环。`break` 结束的是整个循环，而不只是内层的那几轮。如果希望 `break` 只离开内层循环，就写两条 `for` 语句，一条套在另一条里面。

### `var` 与 `while`

`var` 声明一个变量，`name = value` 给它赋值。

```curly
fn collatz(start: Int): Int {
  var n = start
  var steps = 0
  while (n != 1) {
    n = if (even(n)) div(n, 2) else 3 * n + 1
    steps = steps + 1
  }
  steps
}

fn stats(xs: [Int]): (Int, Int) {
  var total = 0
  var largest = 0
  for (let x in xs) {
    if (x < 0) { continue }
    total = total + x
    if (x > largest) { largest = x }
  }
  (total, largest)
}

fn countdown(from: Int): IO<Unit> {
  var n = from
  while (True) {
    if (n == 0) { break }
    print(n)
    n = n - 1
  }
  putStrLn("lift-off")
}

let main: IO<Unit> = do {
  print((collatz(27), stats([3, -1, 10, 4])))
  countdown(2)
}
```

```output
(111,(17,10))
2
1
lift-off
```

`collatz` 和 `stats` 是纯函数：它们的类型里没有 `IO`，可以在任何地方调用。之所以能这样，是因为 `var` 并不是一个内存单元。curly 把赋值翻译成在块的剩余部分对这个名字的一次新绑定，把循环翻译成以这些变量为参数的函数。`collatz` 的翻译结果就是 Haskell 程序员会手写的那个递归函数，速度也一样快。

> *Haskell 写法*：`collatz` 本质上就是 `go start 0`，其中 `go n steps | n /= 1 = go (if even n then div n 2 else 3 * n + 1) (steps + 1) | otherwise = steps`。

因为变量不是内存单元，所以它有一些其他语言的变量所没有的规则。第 10 章还会针对 `try` 的块再加一条。

**变量属于它所在的函数**。lambda 或尾随块可以读取它，但不能给它赋值：

```curly-error
import Control.Monad { forM_ }

fn total(xs: [Int]): IO<Int> {
  var sum = 0
  forM_(xs) { x =>
    sum = sum + x
  }
  pure(sum)
}
```

```diagnostic
total.curly:6:5: error: [syntax/outer-variable]
    `sum` cannot be assigned to here: it is a variable of the code around this block, which gets its own copy: it can be read here but not changed. Let the block return the new value, or use `for` and `if`, which can assign to it, in the place of `forM_` and `when`
  |
6 |     sum = sum + x
  |     ^^^
```

这是优先选用 `for` 和 `if` 而不是 `forM_` 和 `when` 的主要原因。

**没有复合赋值**。赋值自成一条语句，既没有 `+=`，也没有自增 `i++`：

```curly-error
fn total(xs: [Int]): Int {
  var sum = 0
  for (let x in xs) {
    sum += x
  }
  sum
}
```

```diagnostic
total.curly:4:9: error: [syntax/compound-assignment]
    there are no compound assignments: a variable declared with `var x = …` gets a new value with `x = x + e`; an operator of a library that has this name is applied as a function, `(+=)(a, b)`
  |
4 |     sum += x
  |         ^^
```

**第一个值确定类型**。变量从声明到结束只有一个类型，赋给它另一种类型的值是错误。如果第一个值没有把类型定死，就像 `var total = 0` 中的 `0` 那样，那么由第一次使用来决定；想表明自己的意图，就把类型写出来：`var total: Double = 0`。

**名字已被占用**。变量在作用域内时，`let` 和 `var` 都不能再次定义它的名字。

循环的条件也可以询问外部世界。`while` 的条件里带 `?` 的动作，在每一轮之前都会运行：

```curly
fn size(path: String): IO<Int> = pure(length(lines(readFile(path)?)))

let main: IO<Unit> = do {
  writeFile("log.txt", "")
  var turns = 0
  while (size("log.txt")? < 3) {
    appendFile("log.txt", "turn #{turns}\n")
    turns = turns + 1
  }
  putStr(readFile("log.txt")?)
  print(turns)
}
```

```output
turn 0
turn 1
turn 2
3
```

在 `if` 的条件里，动作在做出选择之前运行一次；在 `for` 的条件里，它对每一个走到这一步的元素运行一次。带有多个条件的 `if` 或 `while` 只有第一个条件可以写 `?`：其余的条件只有在前面的条件成立时才会被检验。

### 给出列表的循环

值被用到的循环会给出一个列表。循环体中的 `yield e` 向这个列表加入一个值。

```curly
import Data.Char { isDigit }

fn spread(xs: [Int]): [Int] = for (let x in xs) {
  if (x < 0) { continue }
  yield x
  if (even(x)) { yield x * 10 }
}

fn digitsOf(text: String): ([Int], Int) {
  var others = 0
  let digits = for (let c in text) {
    if (c == '#') { break }
    if (not(isDigit(c))) {
      others = others + 1
      continue
    }
    yield fromEnum(c) - fromEnum('0')
  }
  (digits, others)
}

fn collatz(start: Int): [Int] {
  var n = start
  let steps = while (n != 1) {
    yield n
    n = if (even(n)) div(n, 2) else 3 * n + 1
  }
  steps ++ [1]
}

fn greetAll(names: [String]): IO<[Int]> {
  let sizes = (for (let name in names) {
    putStrLn("hello, ${name}")
    yield length(name)
  })?
  pure(sizes)
}

let main: IO<Unit> = do {
  print(spread([3, -1, 4, 6]))
  print(digitsOf("a1b22#9"))
  print(collatz(6))
  let sizes = greetAll(["ann", "bo"])?
  print(sizes)
  print(sum(for (let n in sizes) { if (odd(n)) { yield n * n } }))
}
```

```output
[3,4,40,6,60]
([1,2,2],2)
[6,3,10,5,16,8,4,2,1]
hello, ann
hello, bo
[3,2]
9
```

起决定作用的是循环所在的位置。`for` 或 `while` 处在需要值的地方时，就给出它的列表：像 `spread` 那样，在 `=` 之后作为函数的整个函数体；在 `let` 或 `var` 的右侧；以及在表达式里面，例如 `main` 最后一行中 `sum` 的参数。像前几节那样作为语句的循环，不给出列表。

循环的一轮可以不加入任何值，也可以加入一个或几个值，这些值按加入的先后顺序排列。`continue` 不加入值就进入下一轮。`break` 结束循环，循环给出到那时为止加入的值：`digitsOf` 在 `#` 处停下。位于 `let` 右侧的循环是它外面那个块的一部分，所以可以给那个块的变量赋值，`digitsOf` 和 `collatz` 就是这样做的。在那里 `return` 会离开函数，列表和其他东西一起被丢弃。

`spread`、`digitsOf` 和 `collatz` 是纯函数，它们的循环用 `=` 书写。`greetAll` 中循环的循环体每一轮都运行一个动作。这样的循环是一个给出列表的动作，它的结果和其他动作一样用 `?` 取得，循环要放在圆括号里。curly 从循环体读出这一点：由一个表达式构成的语句或者 `?`，都使循环成为动作。该写 `?` 而没有写是错误，循环不运行动作却写了 `?` 也是错误：

```curly-error
fn sizes(names: [String]): IO<[Int]> {
  let out = for (let name in names) {
    putStrLn(name)
    yield length(name)
  }
  pure(out)
}
```

```diagnostic
sizes.curly:2:13: error: [syntax/action-in-let]
    this loop runs actions, so its list comes out of an action: write `let ys = (for (…) { … })?`
  |
2 |   let out = for (let name in names) {
  |             ^^^
```

`yield` 属于循环。它可以写在 `if` 或 `match` 的分支里，也可以写在这个循环内部作为语句的循环里；它不能写在 lambda 或尾随块里，原因和赋值不能写在那里一样。作为语句的循环没有可以加入值的列表：

```curly-error
fn evens(xs: [Int]): [Int] {
  for (let x in xs) {
    if (even(x)) { yield x }
  }
}
```

```diagnostic
evens.curly:3:20: error: [syntax/yield-outside-loop]
    `yield` adds a value to the list a loop gives, and this loop is a statement whose value is not used: give the loop a name, `let ys = for (…) { … }`; a function called `yield` is called with `` `yield`(x) ``
  |
3 |     if (even(x)) { yield x }
  |                    ^^^^^
```

这里的循环是块的最后一条语句，而最后一条语句也还是语句。本来想写的函数是 `fn evens(xs: [Int]): [Int] = for (let x in xs) { ... }`。在这样的循环之外，`yield` 是一个普通的名字，这对含有同名函数的库很重要。

循环先建好整个列表，然后才给出它。第 8 章介绍列表推导式 `[x * x | let x in xs, odd(x)]`，以及 `map`、`filter` 这样的函数；当循环体只是一个 `yield` 时，列表推导式是更短的写法。循环适用于带有语句的循环体：一轮中有几个值、用到变量、`break`，或者运行动作。

> *Haskell 写法*：列表是循环函数多出来的一个参数，每个值加在它的前面，最后做一次 `reverse`。`greetAll` 中的循环，通常用 `forM` 或 `traverse` 来写。

### 什么也不做的分支

当 `if` 或 `match` 是一条语句时，分支可以为空。这在只关心其中几种情况的 `match` 里很常见。

```curly
data Command { Add(Int), Reset, Comment(String) }

fn run(commands: [Command]): Int {
  var acc = 0
  for (let c in commands) {
    match (c) {
      Add(k) -> { acc = acc + k }
      Reset -> { acc = 0 }
      Comment(_) -> { }
    }
  }
  acc
}

let main: IO<Unit> = print(run([Add(2), Comment("again"), Add(2), Reset, Add(5), Add(1)]))
```

```output
6
```

`{ }` 只允许出现在分支的值不被使用的地方。在值会被使用的地方，例如动作的最后一条语句或者 `let` 的右侧，什么也不做的分支要写成 `pure(Unit)`。

本章的语句在纯函数和动作中同样适用。区别在于循环体里可以有什么。在动作中，循环体可以运行其他动作。在纯函数中没有什么可运行的，所以循环体由定义、赋值、`if`、`match`、跳转和 `yield` 组成：纯的循环就是对它的变量和它的列表所做的一次计算。对许多循环来说，一个库函数用一行就能表达同样的意思（`sum`、`maximum`、`filter`、`any`）；哪种读起来更好就用哪种。循环并不会更慢。

## 8. 集合与标准库

GHC 自带一组库，curly 程序可以直接使用它们。本章带你浏览几乎每个程序都要用到的那些部分。

### 列表

列表是日常使用的序列。它是链表：在头部添加元素和从头到尾遍历都很便宜，按下标访问和在末尾追加则不然。

```curly
import Data.List { foldl', intercalate, nub, partition, sort, sortOn }

let main: IO<Unit> = do {
  let xs = [5, 3, 8, 1, 9, 3]
  print((length(xs), sum(xs), maximum(xs), elem(8, xs), any(x => x > 8, xs)))
  print((sort(xs), nub(xs), take(2, xs), drop(4, xs), xs !! 2))
  print(partition(even, xs))
  print([0, ...xs] ++ [10, 11])
  print(([1 .. 5], [2, 4 .. 10], zip("ab", [1 ..])))
  print([x * x | let x in xs, odd(x)])
  print(foldl'((acc, x) => acc * 10 + x, 0, [1, 2, 3]))
  putStrLn(intercalate(", ", sortOn(length, ["ccc", "a", "bb"])))
  print((words("to be  or not"), unwords(["to", "be"]), lines("a\nb")))
}
```

```output
(6,29,9,True,True)
([1,3,3,5,8,9],[5,3,8,1,9],[5,3],[9,3],8)
([8],[5,3,1,9,3])
[0,5,3,8,1,9,3,10,11]
([1,2,3,4,5],[2,4,6,8,10],[('a',1),('b',2)])
[25,9,1,81,9]
123
a, bb, ccc
(["to","be","or","not"],"to be",["a","b"])
```

- `[0, ...xs]` 是在 `xs` 前面加上 `0`，与模式中的记法相同。
- `[1 .. 5]` 是一个区间，`[2, 4 .. 10]` 是带步长的区间。`..` 两侧的空格要保留。
- `[x * x | let x in xs, odd(x)]` 是列表推导式：对 `xs` 中的每个奇数 `x`，取这个表达式的值。`|` 之后的各部分与 `for` 的相同。一个表达式不够用时，第 7 章中带 `yield` 的循环可以用带有语句的循环体来构造列表。
- `foldl'` 用一个累加器从左边开始把列表归约成一个值：相当于只有一个变量的循环。请优先使用它，而不是不带撇号的 `foldl`；后者在开始计算之前会惰性地把整个计算堆积起来，遇到很长的列表可能耗尽内存。
- `xs !! 2` 是按下标访问。如果经常需要它，那么列表就不是合适的集合。

### 映射与集

`Data.Map` 就是字典：一种有序的映射，用平衡树实现。和所有的值一样，它是不可变的；“插入”返回一个新的映射，它与旧映射共享大部分结构。

```curly
import Data.Map.Strict as Map { Map }
import Data.Set as Set

fn wordCounts(text: String): Map<String, Int> {
  var counts = Map.empty
  for (let w in words(text)) {
    counts = Map.insertWith((+), w, 1, counts)
  }
  counts
}

let main: IO<Unit> = do {
  let stock = Map.fromList([("nuts", 40), ("bolts", 12)])
  let more = Map.insert("gears", 3, stock)
  print((Map.lookup("nuts", more), Map.lookup("cogs", more), Map.findWithDefault(0, "cogs", more)))
  print((Map.size(stock), Map.size(more), Map.member("gears", more)))
  print(Map.toList(Map.adjust(n => n - 2, "bolts", more)))
  let counts = wordCounts("the cat and the hat and the bat")
  print(counts)
  for (let (word, n) in Map.toList(counts), n > 1) {
    putStrLn("${word}: #{n}")
  }
  print((sum(counts), fmap(n => n * 2, stock)))
  let seen = Set.fromList([3, 1, 3, 2, 1])
  print((Set.toList(seen), Set.member(2, seen)))
}
```

```output
(Just 40,Nothing,0)
(2,3,True)
[("bolts",10),("gears",3),("nuts",40)]
fromList [("and",2),("bat",1),("cat",1),("hat",1),("the",3)]
and: 2
the: 3
(8,fromList [("bolts",24),("nuts",80)])
([1,2,3],True)
```

如果一个库里的名字与列表函数的名字（`filter`、`lookup`、`map`）冲突，通常就像这里的导入那样把它引进来。`import Data.Map.Strict as Map` 使它的名字可以写成 `Map.insert` 等形式，而且只能以这种形式使用。花括号添加的是还可以不加前缀直接使用的名字：这里是类型 `Map`，这样签名里就可以写 `Map<String, Int>`。

和所有查找一样，`Map.lookup` 返回一个 `Maybe`。`Map.insertWith((+), w, 1, counts)` 插入 1，或者在已有的值上加 1。对映射做 `for`，和 `sum`、`fmap` 一样，看到的是它的值；如果还需要键，就对 `Map.toList` 做循环，它按键的顺序给出键值对。

映射和集属于 `containers` 包。用 `ghc` 编译的单个文件不需要额外操作就能找到它；项目则要在 cabal 文件中写出它的名字（第 11 章）。

### 文本

`String` 方便，但是浪费。实际的程序里，凡是长度超过几个字符的内容，都使用 `text` 包中的 `Text`。为了用起来顺手，项目可以决定让字符串字面量不固定为 `String`。这要在项目根目录下的文件 `curly.toml` 中声明：

```toml
overloaded-strings = true
```

这是 curly 唯一的一个设置项。本教程中需要它的例子，会在第一行的注释里说明。

```curly
// curly.toml: overloaded-strings = true
import Data.Text as T { Text }
import Data.Text.IO as TIO

fn initials(name: Text): Text = T.words(name) |> map(T.take(1)) |> T.concat |> T.toUpper

fn describe(name: Text, age: Int): Text = "${name} (#{age})"

let main: IO<Unit> = do {
  let name: Text = "grace brewster hopper"
  TIO.putStrLn(initials(name))
  TIO.putStrLn(describe(T.toTitle(name), 85))
  print((T.splitOn(",", "a,b,,c"), T.length(name), T.strip("  x  ")))
  putStrLn(T.unpack(T.replace("hopper", "HOPPER", name)))
}
```

```output
GBH
Grace Brewster Hopper (85)
(["a","b","","c"],21,"x")
grace brewster HOPPER
```

打开这个设置后，字面量的类型由它所在的位置决定。传给 `T.splitOn` 的 `","` 是一个 `Text`，因为这个函数要的是 `Text`；同样的字面量作为 `putStrLn` 的参数时则是 `String`。`Data.Text` 中的函数与列表函数同名，所以要带前缀导入。`T.pack` 和 `T.unpack` 在 `String` 与 `Text` 之间来回转换，`Data.Text.IO` 提供 `Text` 的输入输出。`describe` 中的 `#{age}` 在这里是一个 `Text`，正如它在 `String` 中是 `String`；只用 `${}` 的话就得写成 `${T.pack(show(age))}`，这正是这种写法存在的原因。

这个设置是有代价的。在没有任何东西要求某个特定类型的地方，仅凭字面量本身无法确定类型：`length("abc")` 会因为有歧义而被拒绝，因为 `length` 适用于任何集合。请写成 `T.length("abc")`，或者给字面量标上类型：`length(("abc" : String))`。

### 查找函数

各个库的文档在 [Hackage](https://hackage.haskell.org/package/base) 上，用的是 Haskell 的记法。那里的一个签名，`insertWith :: Ord k => (a -> a -> a) -> k -> a -> Map k a -> Map k a`，描述的是一个在 curly 中这样调用的函数：`Map.insertWith(f, key, value, map)`。各个参数之间用箭头分隔，最后一个类型是结果；类型参数用空格分隔书写，在 curly 中则用 `<>`；写在 `=>` 之前的内容就是 `where` 子句。

## 9. 类型类

`show` 适用于数值、字符串、列表以及你自己的类型。`==` 可以比较许多类型，但不能比较函数。`sort` 可以给元素类型有序的任何列表排序。这些功能的背后各有一个类型类：一组可以由类型来提供的函数。

类接近 Go 或 TypeScript 中的接口，与 Rust 中的 trait 更为接近。针对某个类型的实现称为实例，它与类型分开书写，也可以为别人的库中的类型编写。而且这里没有对象：类约束的是类型变量，它本身不是类型。

当类型写了 `deriving` 时，GHC 会替你写出最常用的那些类的实例：

| 类 | 提供 | |
|---|---|---|
| `Show` | `show` | 给人看的、用于调试的文本 |
| `Eq` | `==`、`!=` | |
| `Ord` | `<`、`compare`、`max`、`sort` | 构造器按声明的顺序排序，字段从左到右比较 |
| `Enum`、`Bounded` | `succ`、`[a .. b]`、`minBound`、`maxBound` | 用于构造器不带字段的类型 |

```curly
import Data.List { sort, sortOn }

data Suit deriving Show, Eq, Ord, Enum, Bounded { Clubs, Diamonds, Hearts, Spades }

data Card deriving Show, Eq, Ord { rank: Int, suit: Suit }

let main: IO<Unit> = do {
  print([minBound<Suit> .. maxBound])
  print((Hearts > Clubs, succ(Clubs), compare(3, 5)))
  let hand = [Card { rank = 10, suit = Hearts }, Card { rank = 3, suit = Spades },
    Card { rank = 10, suit = Clubs }]
  print(map(c => (c.rank, c.suit), sort(hand)))
  print(map(c => c.rank, sortOn(c => c.suit, hand)))
}
```

```output
[Clubs,Diamonds,Hearts,Spades]
(True,Diamonds,LT)
[(3,Spades),(10,Clubs),(10,Hearts)]
[10,10,3]
```

### 自己的类

```curly
class Shape<a> {
  fn area(shape: a): Double
  fn name(shape: a): String
  fn describe(shape: a): String = "${name(shape)} of area #{area(shape)}"
}

data Circle { radius: Double }

data Square { side: Double }

instance Shape<Circle> {
  fn area(c) = pi * c.radius * c.radius
  fn name(_) = "circle"
}

instance Shape<Square> {
  fn area(s) = s.side * s.side
  fn name(_) = "square"
  fn describe(s) = "square with side #{s.side}"
}

fn larger<a, b>(x: a, y: b): String where Shape<a>, Shape<b> =
  if (area(x) >= area(y)) name(x) else name(y)

let main: IO<Unit> = do {
  putStrLn(describe(Circle { radius = 1 }))
  putStrLn(describe(Square { side = 2 }))
  putStrLn(larger(Circle { radius = 1 }, Square { side = 2 }))
}
```

```output
circle of area 3.141592653589793
square with side 2.0
square
```

类列出它的函数及其类型。`describe` 带有函数体，这是没有定义它的实例所用的默认实现。实例为一个类型给出这些函数；参数的类型不必在那里重复。

`larger` 适用于任意两个属于形状的类型，调用哪个 `area` 在编译时就已确定。这里并没有“形状”这样一个类型：一个列表不能同时装 `Circle` 和 `Square`。当你想要一个具有多种形式的类型时，像第 4 章那样带多个构造器的 `data` 类型是直接的办法，也是通常的选择。类用于互不相关的类型所共有的行为。

### 标准类的实例

```curly
data Money { cents: Int }

instance Show<Money> {
  fn show(m) = "#{div(m.cents, 100)}.${pad(mod(m.cents, 100))}"
}

instance Semigroup<Money> {
  fn (<>)(a, b) = Money { cents = a.cents + b.cents }
}

instance Monoid<Money> {
  let mempty = Money { cents = 0 }
}

fn pad(n: Int): String = if (n < 10) "0#{n}" else show(n)

newtype Metres(Double) deriving Show, Eq, Ord deriving newtype Num

let main: IO<Unit> = do {
  let prices = [Money { cents = 250 }, Money { cents = 1999 }, Money { cents = 5 }]
  print(prices)
  print(mconcat(prices))
  print(Metres(1.5) + Metres(2) * 2)
}
```

```output
[2.50,19.99,0.05]
22.54
Metres 5.5
```

手写的 `Show` 实例让类型拥有自己的文本形式。`Semigroup` 是运算符 `<>` 所属的类，这个运算符把两个值合并起来；`Monoid` 再加上一个单位元。有了这两个实例，`mconcat` 这样的库函数就能用于 `Money`。字符串、列表、`Text` 和映射也都是幺半群，所以 `<>` 可以连接所有这些类型的值。`deriving newtype Num` 让 `Metres` 拥有它内部那个 `Double` 的算术运算，于是米只能与米相加，不能与别的东西相加。

有些类针对的是 `Maybe` 或列表这样的容器，而不是完整的类型，你其实已经用过它们了。`Functor` 是内容可以用 `fmap` 变换的容器所属的类，`fmap` 对列表、`Maybe` 和映射同样适用。`Foldable` 是可以遍历的容器所属的类：`sum`、`length`、`elem` 以及 `for` 语句对它们全都适用。这一家族的第三个成员是 `Monad`，也就是能用带 `?` 的块来书写的那些类型所属的类。`IO` 是其中之一，下一章还会用到另外两个。

## 10. 错误

处理失败有三种方式，按照应当优先考虑的顺序依次是：`Maybe`，用于对失败无话可说的情况；`Either`，用于有话可说的情况；异常，用于外部世界造成的失败。

### 串联 `Maybe` 与 `Either`

块并不只用于 `IO`。在返回 `Either` 的函数中，`let x = e?` 从 `Right` 里取出值；如果 `e` 是一个 `Left`，整个块就是那个 `Left`。`Maybe` 也一样：第一个 `Nothing` 就是结果。

```curly
import Text.Read { readMaybe }

data Order deriving Show { item: String, quantity: Int, price: Double }

fn field(name: String, fields: [(String, String)]): Either<String, String> =
  match (lookup(name, fields)) {
    Just(value) -> Right(value)
    Nothing -> Left("missing field: ${name}")
  }

fn number<a>(name: String, text: String): Either<String, a> where Read<a> =
  match (readMaybe(text)) {
    Just(n) -> Right(n)
    Nothing -> Left("${name} is not a number: ${text}")
  }

fn order(fields: [(String, String)]): Either<String, Order> {
  let item = field("item", fields)?
  let quantity = number("quantity", field("quantity", fields)?)?
  if (quantity <= 0) { return Left("nothing ordered") }
  let price = number("price", field("price", fields)?)?
  pure(Order { item, quantity, price })
}

fn quantities(orders: [[(String, String)]]): Either<String, Int> {
  var sum = 0
  for (let fields in orders) {
    sum = sum + number("quantity", field("quantity", fields)?)?
  }
  pure(sum)
}

fn ratio(xs: [Int]): Maybe<Int> {
  let [a, b, ..._] = xs else { return Nothing }
  let q = (if (b == 0) Nothing else Just(div(a, b)))?
  pure(q + 1)
}

let main: IO<Unit> = do {
  print(order([("item", "tea"), ("quantity", "2"), ("price", "3.5")]))
  print(order([("item", "tea"), ("price", "3.5")]))
  print(order([("item", "tea"), ("quantity", "two"), ("price", "3.5")]))
  print(order([("item", "tea"), ("quantity", "0"), ("price", "3.5")]))
  print(quantities([[("quantity", "2")], [("quantity", "3")]]))
  print(quantities([[("quantity", "2")], [("item", "tea")], [("quantity", "x")]]))
  print(map(ratio, [[7, 2, 0], [7, 0], [7]]))
}
```

```output
Right (Order {item = "tea", quantity = 2, price = 3.5})
Left "missing field: quantity"
Left "quantity is not a number: two"
Left "nothing ordered"
Right 5
Left "missing field: quantity"
[Just 4,Nothing,Nothing]
```

`order` 读起来像使用异常的代码，但它是一个纯函数，它的类型准确地说明了它可能怎样失败。每个 `?` 都是一个它可能带着 `Left` 停下来的地方：如果有这个字段，`field("quantity", fields)?` 就是它的文本；否则函数就在那里结束，`number` 不会被调用。在 `quantities` 里，这同时也结束了循环，发生在第二轮。

这看起来像 Rust 的 `?`，在 `Either` 或 `Maybe` 的块里，它做的事情也和那个运算符一样。但它们不是同一个运算符。curly 的 `?` 取出的是构成所在块的那一类动作的结果，它对错误一无所知：curly 没有 Rust 的 `?`。在 `IO` 的块里，写在 `Maybe` 或 `Either` 后面的 `?` 不会让函数返回，而是一个类型错误：

```curly-error
import Text.Read { readMaybe }

let main: IO<Unit> = do {
  let text = "12"
  let n: Int = readMaybe(text)? + 1
  print(n)
}
```

```curly-diag
parse.curly:5:16: error: [GHC-83865]
    • Couldn't match type ‘Maybe’ with ‘IO’
      Expected: IO<Int>
        Actual: Maybe<Int>
    curly: `readMaybe(text)` is a value of type `Maybe<Int>`, and the block is an action of another kind (`IO<Int>` is expected here). `?` takes the result of an action of the block's own kind; it does not look into a `Maybe` and leave the function. Take the value apart with `match`.
  |
5 |   let n: Int = readMaybe(text)? + 1
  |                ^^^^^^^^^^^^^^
```

出于同样的原因，`user?.name` 不是 JavaScript 或 Kotlin 的可选链。它是动作 `user` 的结果的字段 `name`。

末尾的 `pure(x)` 把结果包装起来：在 `Either` 的块中它是 `Right(x)`，在 `Maybe` 的块中是 `Just(x)`，在 `IO` 的块中是产生 `x` 的动作。`return` 还是原来的样子：它把给出的值原样作为函数的结果，所以要写 `return Left(...)` 和 `return Nothing`。

`readMaybe` 解析一个值，如果文本不是这种值就返回 `Nothing`。请用它代替 `read`，后者会让程序停止。

### 异常

动作可能以任何类型都没有预告的方式失败：文件不存在，网络断了。这样的失败就是异常。它们在 `IO` 中抛出和捕获。用来做这件事的语句是 `try`：它运行一个块，当块抛出异常时，由写明了这种异常类型的 `catch` 子句接手。

```curly
import Control.Exception {
  ArithException,
  ErrorCall(..),
  Exception,
  IOException,
  evaluate,
  throwIO,
  try
}

data BankError deriving Show { InsufficientFunds(Int) }

instance Exception<BankError>

fn withdraw(balance: Int, amount: Int): IO<Int> {
  try {
    putStrLn("withdrawing #{amount}")
    if (amount > balance) { throwIO(InsufficientFunds(amount - balance)) }
    pure(balance - amount)
  } finally {
    putStrLn("closing the books")
  }
}

let main: IO<Unit> = do {
  try {
    putStr(readFile("no-such-file.txt")?)
  } catch (e: IOException) {
    putStrLn("cannot read: #{e}")
  }
  let left = (try { withdraw(100, 300) } catch (InsufficientFunds(missing)) {
    putStrLn("refused: #{missing} missing")
    pure(0)
  })?
  print(left)
  let q = (try { pure(div(1, 0)) } catch (e: ArithException) {
    putStrLn("arithmetic: #{e}")
    pure(0)
  })?
  print((q : Int))
  let xs = (try { pure([1, 2, error("boom")]) } catch (ErrorCall(message)) {
    putStrLn("never printed: ${message}")
    pure([])
  })?
  putStrLn("a list of #{length(xs)} elements")
  let total = try(evaluate(sum(xs)))?
  match (total) {
    Left(ErrorCall(message)) -> putStrLn("no sum: ${message}")
    Right(n) -> print((n : Int))
  }
}
```

```output
cannot read: no-such-file.txt: openFile: does not exist (No such file or directory)
withdrawing 300
closing the books
refused: 200 missing
0
arithmetic: divide by zero
0
a list of 3 elements
no sum: boom
```

- `catch (e: IOException)` 写明它所捕获的异常的类型，而且类型不能省略：选定异常的正是它。别的类型的异常会穿过 `try`，交给调用这个函数的一方。子句可以有好几个；运行的是第一个合适的子句。
- `catch (InsufficientFunds(missing))` 用模式把异常拆开。构造器已经说明了指的是哪个类型，所以不用写类型。
- `instance Exception<BankError>` 让一个带有 `Show` 实例的类型成为异常类型，`throwIO` 抛出这个类型的一个值。
- `try` 有值：块的值，或者运行了的那个子句的值。`left` 要么是新的余额，要么是子句里的 `0`，所以块和各个子句都以同一类型的动作结尾。没有值可给的子句就改为离开：用 `return`，或者再次抛出。
- `withdraw` 的 `finally` 块在离开 `try` 时运行，不论以哪种方式离开：走到块的末尾，遇到 `return`，或者发生异常，不管异常有没有被捕获。在 `main` 得知取款被拒绝之前，账已经结好了。
- `catch (e: SomeException)` 捕获一切异常。只在程序的最外层使用它，别处不要用。

第三个和第四个 `try` 展示了惰性的实际影响。`div(1, 0)` 和 `error("boom")` 是纯表达式，在被求值时才失败。`try` 的块的值会在离开块之前求值，所以除法在内部失败，它的子句随之运行。但求值只进行到最外层的构造器为止。一个列表只要已知是列表，就算有了：那个含有 `error` 的列表原封不动地从 `try` 里出来，长度完全正常，因为 `length` 从不查看元素。那个元素要到后面 `sum` 需要它的时候才失败。

最后这一步用的是 `Control.Exception` 里的函数 `try`，它与语句并存。`try(action)` 运行一个动作并返回一个 `Either`：装着异常的 `Left`，或者装着结果的 `Right`。这里由模式 `Left(ErrorCall(message))` 说明指的是哪些异常；如果用变量来接，就写成 `Left((e : IOException))`。当结果是一个要留着的值，要放进列表或者交给别人时，用函数；当代码要当场说明失败了怎么办时，用语句。`try(...)` 和后面什么都不跟的 `try { ... }` 永远是函数；只有 `}` 后面跟着 `catch` 或 `finally`，才是语句。

子句从它前面那个 `}` 所在的行开始。写在行首的 `catch` 是一个函数的名字，和在别的任何地方一样：

```curly-error
import Control.Exception { IOException }

let main: IO<Unit> = do {
  try {
    putStr(readFile("no-such-file.txt")?)
  }
  catch (e: IOException) {
    putStrLn("cannot read: #{e}")
  }
}
```

```diagnostic
newline.curly:7:3: error: [syntax/clause-on-new-line]
    a `catch` belongs to the `try` only on the line of its `}`: write `} catch (e: T) {`
  |
7 |   catch (e: IOException) {
  |   ^^^^^
```

有一件事是 `try` 的块做不了的：给外面的变量赋值。

```curly-error
import Control.Exception { IOException }

let main: IO<Unit> = do {
  var count = 0
  try {
    let text = readFile("no-such-file.txt")?
    count = length(lines(text))
  } catch (e: IOException) {
    putStrLn("cannot read: #{e}")
  }
  print(count)
}
```

```diagnostic
count.curly:7:5: error: [syntax/outer-variable]
    `count` cannot be assigned to here: it is a variable of the code around this `try`, and an exception would leave it with the value it had before the block. Let the `try` give the new value, `let v = (try { … } catch …)?` and then `count = v`, or declare the variable inside the block; a `catch` clause can assign to it
  |
7 |     count = length(lines(text))
  |     ^^^^^
```

原因就是第 7 章讲过的那个：赋值不是改动内存，而是给后面的代码一个新值；异常把块打断之后，就没有能带着这个值走的“后面”了。子句看到的会是旧值，而且毫无提示。所以 curly 要求采用不会出错的写法，也就是让 `try` 把值交出来：

```curly
import Control.Exception { IOException }

let main: IO<Unit> = do {
  var count = 0
  let found = (try { pure(length(lines(readFile("no-such-file.txt")?))) } catch (e: IOException) {
    putStrLn("cannot read: #{e}")
    pure(0)
  })?
  count = count + found
  print(count)
}
```

```output
cannot read: no-such-file.txt: openFile: does not exist (No such file or directory)
0
```

出于同样的原因，块里的 `yield` 不能往 `try` 外面的循环里加入值。子句里可以赋值，也可以 `yield`，因为没有什么会把它撤销；`try` 后面的代码也一样。如果某个状态在块执行到一半发生异常后仍然要保留，比如到目前为止读了多少行，就把它放进 `IORef`（第 12 章），那才是内存。`finally` 块既不能给外面的变量赋值，也不能用 `return`、`break` 或 `continue` 离开：它是在离开的途中运行的，并不决定往哪里去。

这种语句是为 `IO` 准备的：在其他种类的块里，GHC 会把它报告为一个类型不匹配的 `IO` 动作。`Control.Exception` 的 `catch`、`handle`、`finally` 和 `bracket` 同 `try(...)` 一样是函数，要打开某个东西并确保把它关上，就用 `bracket`。

`error("message")` 可以在纯代码中让程序停止。它用于程序正确时不可能出现的情形。对于可能发生的失败，请返回 `Maybe` 或 `Either`。

## 11. 模块与项目

### 模块

每个文件都是一个模块。以 `module Name` 开头的文件就是叫这个名字的模块，它的路径与名字相对应：模块 `Bank.Account` 就是文件 `Bank/Account.curly`。没有模块头的文件是模块 `Main`，也就是含有 `main` 的那个模块。

模块中的任何东西，只有前面写了 `export`，其他模块才看得见。

```curly
module Bank.Account

import Data.Map.Strict { Map }

/// An account. Other modules can neither build one nor take one apart.
export opaque data Account { owner: String, cents: Int }

/// What can go wrong.
export data Problem deriving Show, Eq {
  Overdrawn { missing: Int },
  NotPositive,
}

export type Bank = Map<String, Account>

export fn open(owner: String): Account = Account { owner, cents = 0 }

export fn balance(account: Account): Int = account.cents

export fn deposit(amount: Int, account: Account): Either<Problem, Account> {
  check(amount)
  pure({ ...account, cents = account.cents + amount })
}

export fn withdraw(amount: Int, account: Account): Either<Problem, Account> {
  check(amount)
  if (amount > account.cents) { return Left(Overdrawn { missing = amount - account.cents }) }
  pure({ ...account, cents = account.cents - amount })
}

fn check(amount: Int): Either<Problem, Unit> = if (amount > 0) Right(Unit) else Left(NotPositive)
```

- `export fn` 和 `export let` 导出一个函数或一个值。`check` 没有 `export`，是私有的。
- `export data` 导出一个类型连同它的构造器和字段，这样其他模块就可以构造它的值并对其做匹配，`Problem` 就是如此。
- `export opaque data` 只导出类型的名字。其他模块可以持有一个 `Account` 并把它传给本模块的函数，但既不能构造它，也不能读取它的字段。模块由此掌握着它的不变式：任何账户的余额都不为负。
- `export type` 导出一个类型同义词，`export class` 导出一个类。实例总是可见的。
- 以 `///` 开头的注释是它后面那个声明的文档，并且会进入 Haddock，即 Haskell 的文档工具。`//` 和 `/* ... */` 是普通注释。

在 `deposit` 中，`check(amount)` 是 `Either` 块中的一条语句：如果它是一个 `Left`，函数就以它结束；如果它是 `Right(Unit)`，块就继续执行。下面是使用以上这些内容的模块：

```curly
module Main

import Bank.Account { Account, Problem(..), balance, deposit, open, withdraw }
import Bank.Account as Account
import Data.Map.Strict as Map

fn transfer(
  amount: Int,
  from: String,
  to: String,
  bank: Account.Bank
): Either<String, Account.Bank> {
  let Just(source) = Map.lookup(from, bank) else { return Left("no account: ${from}") }
  let Just(target) = Map.lookup(to, bank) else { return Left("no account: ${to}") }
  let source' = explain(from, withdraw(amount, source))?
  let target' = explain(to, deposit(amount, target))?
  pure(Map.insert(from, source', Map.insert(to, target', bank)))
}

fn explain(who: String, result: Either<Problem, Account>): Either<String, Account> =
  match (result) {
    Right(account) -> Right(account)
    Left(Overdrawn { missing }) -> Left("${who} is #{missing} cents short")
    Left(NotPositive) -> Left("the amount must be positive")
  }

let main: IO<Unit> = do {
  let Right(ann) = deposit(500, open("ann")) else { return putStrLn("no deposit") }
  let bank = Map.fromList([("ann", ann), ("bob", open("bob"))])
  let attempts = [transfer(200, "ann", "bob", bank), transfer(900, "ann", "bob", bank),
    transfer(1, "ann", "cy", bank), transfer(0, "ann", "bob", bank)]
  for (let attempt in attempts) {
    match (attempt) {
      Right(after) -> print(Map.toList(fmap(balance, after)))
      Left(problem) -> putStrLn("refused: ${problem}")
    }
  }
}
```

```output
[("ann",300),("bob",200)]
refused: ann is 400 cents short
refused: no account: cy
refused: the amount must be positive
```

| | |
|---|---|
| `import M` | `M` 导出的所有名字 |
| `import M { a, T(..), U }` | 函数 `a`，类型 `T` 连同它的构造器，以及只有类型本身的 `U` |
| `import M as N` | 所有名字，但只能写成 `N.a` 的形式 |
| `import M as N { T }` | 同上，另外 `T` 也可以不加前缀使用 |
| `import M hiding { a }` | 除 `a` 以外的所有名字 |

导入写在文件的开头，模块头之后。

### 使用 cabal 的项目

cabal 是 Haskell 的构建工具：它获取库、调用 GHC、运行测试。项目是一个含有 `.cabal` 文件的目录。对上面那两个模块来说：

```text
bank/
  bank.cabal
  cabal.project
  src/
    Main.curly
    Bank/
      Account.curly
```

`cabal.project` 只有一行，`packages: .`，而 `bank.cabal` 描述这个程序：

```cabal
cabal-version:      2.4
name:               bank
version:            0.1.0.0
build-type:         Simple
extra-source-files:
    src/Main.curly
    src/Bank/Account.curly

executable bank
    default-language: Haskell2010
    ghc-options:      -Wall
    hs-source-dirs:   gen
    main-is:          Main.hs
    other-modules:    Bank.Account
    build-depends:    base >=4.17 && <5, containers
```

cabal 对 curly 一无所知。它编译 `gen` 中的 Haskell 文件，这些文件由 `curly build` 根据 `src` 中的文件写出：

```sh
curly build
cabal run bank
```

`curly build` 会报告它翻译的每个文件，就像第 1 章那样，程序则打印出上面显示的内容。cabal 文件中需要写对的地方有：

- `hs-source-dirs` 是 `gen`，不是 `src`。
- 每个模块都要列出：主模块写在 `main-is` 中，带后缀 `.hs`，其余模块写在 `other-modules` 中。新增一个模块就要新增一项。
- `build-depends` 写出程序从中导入模块的那些包。`base` 里有 `Prelude` 以及 `Data.List`、`Control.Exception` 这样的模块，`containers` 里有 `Data.Map` 和 `Data.Set`，`text` 里有 `Data.Text`，`stm` 里有第 12 章的事务。
- `-Wall` 打开警告，其中就包括 `match` 缺少分支的那一条。

这种布局的麻烦之处在于，`gen` 的新旧程度只取决于上一次 `curly build`。修改了一个 `.curly` 文件之后只运行 `cabal build`，cabal 就会一声不吭地编译旧的翻译结果。工作时，请在另一个终端里让 `curly build --watch` 一直运行；每当有文件保存，它就会翻译这个文件。

[examples/gen-dir](../../examples/gen-dir) 是一个这种类型的完整项目，带有一个用于 `Text` 的 `curly.toml`。

### 另一种布局

第 1 章展示过第二种方式：一个以 `.hs` 为扩展名的文件，以 `{-# OPTIONS_GHC -F -pgmF curly #-}` 开头，内容是 curly 代码。项目可以由这样的文件组成。这时没有 `gen`，也就没有什么会过时的东西；`hs-source-dirs` 是 `src`，并且每次编译项目时 `curly` 都必须在 `PATH` 中。[examples/pgmf](../../examples/pgmf) 就是这样的项目，[tooling.md](../tooling.md#using-curly-in-a-cabal-project) 对各种布局作了比较，其中还有第三种，由 cabal 自己来运行 curly。

在任何一种布局中，curly 模块和普通的 Haskell 模块都可以共存于一个项目，并且相互导入。当你需要 Haskell 中某个 curly 没有对应记法的东西时，这就是出路。

## 12. 状态与并发

“纯”并不意味着程序不能有会变化的状态。它的意思是：改变状态是一个动作，而会变化的东西带有说明这一点的类型。

```curly
import Data.IORef { IORef, modifyIORef', newIORef, readIORef, writeIORef }

fn nextId(counter: IORef<Int>): IO<Int> {
  let n = readIORef(counter)?
  writeIORef(counter, n + 1)
  pure(n)
}

let main: IO<Unit> = do {
  let counter = newIORef(100)?
  let a = nextId(counter)?
  let b = nextId(counter)?
  print((a, b))
  let journal = newIORef([])?
  mapM_(word => modifyIORef'(journal, seen => [word, ...seen]), words("to be or not"))
  print(reverse(readIORef(journal)?))
}
```

```output
(100,101)
["to","be","or","not"]
```

`IORef<Int>` 是一个装着一个 `Int` 的盒子。`newIORef`、`readIORef` 和 `writeIORef` 都是动作，`modifyIORef'` 则把一个函数应用到盒子的内容上。盒子本身是一个普通的值：它可以到处传递，可以存进记录，也可以被 lambda 捕获，回调就是这样拿到 `var` 给不了它的状态的。当状态需要比一次函数调用活得更久，或者要在程序的几个部分之间共享时，就使用 `IORef`。如果只是在一个函数内部累计一个总数，`var` 更简单，而且函数仍然是纯的。另外，`try` 的块被异常打断之后，后面的代码要想看到块此前做了什么，靠的也是 `IORef`。

### 线程与事务

`forkIO` 在一个新线程中启动一个动作。GHC 的线程很轻量，一个程序可以有成千上万个线程。多个线程修改共享状态时，经典的工具是锁，经典的问题是忘记加锁和死锁。GHC 提供了更好的东西：软件事务内存。`TVar` 是共享变量，`atomically` 把一个读写若干 `TVar` 的块作为一个事务来运行，其他线程要么看到它的全部效果，要么一点也看不到。

```curly
import Control.Concurrent { forkIO }
import Control.Concurrent.MVar { newEmptyMVar, putMVar, takeMVar }
import Control.Concurrent.STM { STM, TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar }
import Control.Monad { forM_, replicateM_ }

fn transfer(amount: Int, from: TVar<Int>, to: TVar<Int>): STM<Bool> {
  let available = readTVar(from)?
  if (available < amount) { return pure(False) }
  writeTVar(from, available - amount)
  writeTVar(to, readTVar(to)? + amount)
  pure(True)
}

let main: IO<Unit> = do {
  let a = newTVarIO(1000)?
  let b = newTVarIO(0)?
  let done = newEmptyMVar?
  forM_([1 .. 4]) { (worker: Int) =>
    forkIO {
      replicateM_(100, atomically(transfer(2, a, b)))
      putMVar(done, worker)
    }
  }
  replicateM_(4, takeMVar(done))
  let left = readTVarIO(a)?
  let moved = readTVarIO(b)?
  print((left, moved, left + moved))
  print(atomically(transfer(5000, a, b))?)
}
```

```output
(200,800,1000)
False
```

`transfer` 的类型是 `STM<Bool>`：它是一个事务，是纯的块和 `IO` 的块之外的第三种块。事务可以读写 `TVar`，除此之外什么也不能做；它不能打印，也不能写文件，类型系统保证了这一点。`atomically` 把事务变成一个 `IO` 动作。这里有四个线程同时转移资金，一分钱也没有丢。

`MVar` 是一个要么空、要么满的盒子，从空盒子里取东西会一直等到另一个线程把它装满。每个线程完成后把自己的编号放进 `done`，而 `main` 取四次：这是等待线程结束的最简单的办法。

请注意出现在一个并非 `IO` 的函数里的 `return pure(False)`。第 7 章的规则是通用的：`return` 带着给定的结果离开函数，而 `transfer` 的结果是一个事务。`try` 语句则不是这样通用的：它只用于 `IO`。事务有 `orElse`，第一个事务无法继续时，可以接着做另一个。

## 13. 工具

`curly check FILE...` 打印文件的诊断信息，不写出任何文件；给它一个目录，它就检查该目录下的每一个 curly 源文件。它足够快，可以在每次保存时运行。

`curly build` 把 `src` 翻译到 `gen`，如第 11 章所述。`curly build --watch` 会一直运行，文件一有变化就翻译。`curly build --check` 不写出任何文件，如果 `gen` 不是最新的就失败，这正是 CI 任务需要的：

```text
gen/Main.hs: out of date (source src/Main.curly)
curly: gen is not up to date; run `curly build`
```

`curly fmt` 格式化源代码。给定下面这个文件，

```text
fn   area(w:Double,h:Double):Double=w*h

let main:IO<Unit> =do{
  let sizes=[(1,2),(3,4)]
  print(map(((w,h))=>area(w,h),sizes))
}
```

`curly fmt messy.curly` 打印出

```curly
fn area(w: Double, h: Double): Double = w * h

let main: IO<Unit> = do {
  let sizes = [(1, 2), (3, 4)]
  print(map(((w, h)) => area(w, h), sizes))
}
```

`curly fmt -w` 就地改写文件或整个目录，`curly fmt --check` 列出它会改动的文件。格式化工具负责整理空白，不动你的换行，只是会把超过 100 列的行折断。本教程中的每个例子都经过它的格式化。

`curly diag -- COMMAND` 运行一条构建命令，例如 `curly diag -- cabal build`，并打印它的输出，其中 GHC 的消息在两个方面得到改进：类型以 curly 的记法显示，是 `Maybe<Int>` 而不是 `Maybe Int`；许多典型的错误会多出一行，以 `curly:` 开头，说明应该怎么写。下一章会展示这样的行。

`curly-lsp` 是一个语言服务器。在编辑器中，它在你输入时显示 curly 的诊断信息，提供大纲，补全文件中定义的名字，并按需格式化；它还可以在文件保存时运行构建，并把 GHC 的消息显示在相应的位置上。[editors/](../../editors/README.md) 中有 VS Code 和 Neovim 的配置方法，以及用于语法高亮的语法定义。

每条命令都可以用 `--help` 打印它的选项，[tooling.md](../tooling.md) 对它们全部作了说明。

## 14. 阅读错误消息

curly 程序中的错误由两个程序报告。curly 找出记法上的问题；它的消息会指出是哪种构造，并说明应该怎么写，你已经见过几条了。所有与名字和类型有关的问题都由 GHC 发现。它的消息指向 `.curly` 文件中正确的位置，但措辞是写给 Haskell 程序员看的。本章说明怎样阅读它们。

拼错的名字是最简单的情况：

```curly-error
let main: IO<Unit> = do {
  let total = sum([1, 2, 3])
  print(totl)
}
```

```diagnostic
typo.curly:3:9: error: [GHC-88464]
    Variable not in scope: totl
    Suggested fix: Perhaps use ‘total’ (line 2)
  |
3 |   print(totl)
  |         ^^^^
```

位置之后依次是消息的代码（可以在 [errors.haskell.org](https://errors.haskell.org) 上查到）、消息本身，以及源代码行，出问题的部分下方带有标记。

大多数消息说的是类型对不上：

```curly-error
fn average(total: Double, count: Int): Double = total / count

let main: IO<Unit> = print(average(10, 4))
```

```diagnostic
average.curly:1:57: error: [GHC-83865]
    • Couldn't match expected type ‘Double’ with actual type ‘Int’
    • In the second argument of ‘(/)’, namely ‘count’
      In the expression: total / count
      In an equation for ‘average’: average total count = total / count
  |
1 | fn average(total: Double, count: Int): Double = total / count
  |                                                         ^^^^^
```

“Expected”（期望）是上下文所需要的，“actual”（实际）是被标记的表达式的类型：作用于 `Double` 的 `/` 需要一个 `Double`，而 `count` 是一个 `Int`。以“In the”开头的各行从被标记的表达式逐层向外。它们用 Haskell 的记法引用程序，在那种记法里调用不带圆括号和逗号；要看的是下面那一行源代码。修正的办法是 `total / fromIntegral(count)`。

本章其余的消息按 `curly diag` 打印的样子给出。在字符串的 `${}` 里写了数值：

```curly-error
let main: IO<Unit> = do {
  let n: Int = 3
  putStrLn("n is ${n}")
}
```

```curly-diag
show.curly:3:20: error: [GHC-83865]
    • Couldn't match type ‘Int’ with ‘[Char]’
      Expected: String
        Actual: Int
    • In the second argument of ‘(<>)’, namely ‘n’
      In the first argument of ‘putStrLn’, namely ‘("n is " <> n)’
      In the expression: putStrLn ("n is " <> n)
    curly: `${n}` is put into the string as it is and has to have the type of the string; there is no conversion. For a number or another value that can be shown write `#{n}`.
  |
3 |   putStrLn("n is ${n}")
  |                    ^
```

GHC 用它自己的说法解释这个错误，这些说法需要适应一下：`[Char]` 就是 `String`，而 `<>` 是把带 `${}` 的字符串的各个部分连接起来的东西。以 `curly:` 开头的那一行则用源代码的说法把它讲了出来。

反过来，在 `#{}` 里写了字符串：

```curly-error
let main: IO<Unit> = do {
  let name = "Ada"
  putStrLn("hello #{name}")
}
```

```curly-diag
quotes.curly:3:19: error: [GHC-64725]
    • `#{…}` shows a value, and a string would be shown with its quotes: insert a string with `${…}`; if the quotes are wanted, `${show(…)}`
  |
3 |   putStrLn("hello #{name}")
  |                   ^^^^^^^^^^
```

这里整条消息用的都是源代码的说法：`show("Ada")` 是带引号的文本 `"Ada"`，问候语并不需要引号。对单个字符也会这样报告；在打开了 `overloaded-strings` 的项目里，对 `Text` 也是如此。

在 `return` 之后，需要动作的地方写了一个普通的值：

```curly-error
fn count(path: String): IO<Int> {
  let text = readFile(path)?
  if (null(text)) { return 0 }
  pure(length(lines(text)))
}

let main: IO<Unit> = do {
  print(count("notes.txt")?)
}
```

```curly-diag
count.curly:3:28: error: [GHC-39999]
    • No instance for ‘Num<IO<Int>>’ arising from the literal ‘0’
    • In the expression: 0
      In a stmt of a 'do' block:
        if (null text) then 0 else pure (length (lines text))
      In the expression:
        do text <- readFile path
           if (null text) then 0 else pure (length (lines text))
    curly: `return` gives the result of the function as it is, and the result of this function is an action: write `return pure(0)`.
  |
3 |   if (null(text)) { return 0 }
  |                            ^
```

“No instance for `Num<IO<Int>>`”是 GHC 的说法，意思是一个数值字面量出现在需要 `IO<Int>` 的地方：它想找一种把 `0` 当作动作来读的办法，但没有找到。以“No instance for”开头的消息，意思是某个类型缺少函数所需要的某样东西。同样的错误如果出现在块的末尾，即最后一行写了 `n * 2` 而不是 `pure(n * 2)`，就会被报告为 `IO<Int>` 与 `Int` 不匹配，并附带一条专门的提示。

参数给少了的调用，会在它的结果被使用的地方报告：

```curly-error
fn add(x: Int, y: Int): Int = x + y

let main: IO<Unit> = print(add(1))
```

```curly-diag
add.curly:3:22: error: [GHC-39999]
    • No instance for ‘Show<Int -> Int>’ arising from a use of ‘print’
        (maybe you haven't applied a function to enough arguments?)
    • In the expression: print (add 1)
      In an equation for ‘main’: main = print (add 1)
  |
3 | let main: IO<Unit> = print(add(1))
  |                      ^^^^^
```

`print` 没有任何问题。它的参数是一个函数，即还在等待第二个参数的 `add`，而函数无法打印。如果一条本不该与函数有关的消息里出现了带 `->` 的类型，那就意味着少了一个参数；在需要以一个二元组为参数的函数 `((a, b)) => ...` 的地方写了 lambda `(a, b) => ...`，也是这种情况。

你自己的类型如果缺少实例，也会得到同一类消息：

```curly-error
data Shape { Circle(Double), Dot }

let main: IO<Unit> = print([Circle(1), Dot])
```

```curly-diag
shape.curly:3:22: error: [GHC-39999]
    • No instance for ‘Show<Shape>’ arising from a use of ‘print’
    • In the expression: print [Circle 1, Dot]
      In an equation for ‘main’: main = print [Circle 1, Dot]
  |
3 | let main: IO<Unit> = print([Circle(1), Dot])
  |                      ^^^^^
```

解决办法是在 `Shape` 的声明中加上 `deriving Show`。

最后是两条通用的建议。先读第一个错误：后面的错误往往是它的后果。另外，当一条消息让人摸不着头脑时，给相关的函数写上类型。没有类型的函数中的错误会在函数被使用的地方报告，往往离真正出错的地方很远。

## 15. 一个较大的程序

这个程序读取一个 Web 服务器的日志，每行一个请求，然后打印一张表格，列出各个路径及其统计数字。它用到了本教程讲过的大部分内容：数据类型和记录，用 `Either` 和 `let ... else` 做解析，一个实例，一个映射，纯函数中带变量的循环，以及一个在没有文件可读时用 `try` 退而使用内置数据的 `main`。

```curly
import Control.Exception { IOException }
import Data.List { isPrefixOf, sortOn }
import Data.Map.Strict as Map { Map }
import Text.Read { readMaybe }

data Method deriving Show, Eq { Get, Post }

data Request deriving Show {
  method: Method,
  path: String,
  status: Int,
  millis: Int,
}

/// What is known about one path.
data Stats { hits: Int, failures: Int, total: Int, slowest: Int }

instance Semigroup<Stats> {
  fn (<>)(a, b) = Stats {
    hits = a.hits + b.hits,
    failures = a.failures + b.failures,
    total = a.total + b.total,
    slowest = max(a.slowest, b.slowest),
  }
}

fn parseMethod(word: String): Either<String, Method> = match (word) {
  "GET" -> Right(Get)
  "POST" -> Right(Post)
  _ -> Left("unknown method ${word}")
}

fn parseNumber(what: String, word: String): Either<String, Int> {
  let Just(n) = readMaybe(word) else { return Left("${what} is not a number: ${word}") }
  if (n < 0) { return Left("${what} is negative") }
  pure(n)
}

fn parseRequest(line: String): Either<String, Request> {
  let [m, path, code, time] = words(line) else { return Left("four fields expected") }
  let method = parseMethod(m)?
  if (not(isPrefixOf("/", path))) { return Left("not a path: ${path}") }
  let status = parseNumber("the status", code)?
  let millis = parseNumber("the time", time)?
  pure(Request { method, path, status, millis })
}

/// The requests of a log, and a message for every line that is not one.
fn parseLog(text: String): ([Request], [String]) {
  var requests = []
  var problems = []
  for (let (number, line) in zip([(1 : Int) ..], lines(text))) {
    if (null(words(line)) || isPrefixOf("#", line)) { continue }
    match (parseRequest(line)) {
      Right(request) -> { requests = [request, ...requests] }
      Left(problem) -> { problems = ["line #{number}: ${problem}", ...problems] }
    }
  }
  (reverse(requests), reverse(problems))
}

fn statsOf(request: Request): Stats = Stats {
  hits = 1,
  failures = if (request.status >= 500) 1 else 0,
  total = request.millis,
  slowest = request.millis,
}

fn summarize(requests: [Request]): Map<String, Stats> {
  var table = Map.empty
  for (let r in requests) {
    table = Map.insertWith((<>), r.path, statsOf(r), table)
  }
  table
}

fn cell(text: String): String = replicate(9 - length(text), ' ') ++ text

fn row(path: String, s: Stats): String {
  let mean = div(s.total, s.hits)
  path ++ replicate(10 - length(path), ' ')
    ++ concatMap(cell . show, [s.hits, s.failures, mean, s.slowest])
}

fn report(requests: [Request]): [String] {
  let busiest = sortOn(((_, s)) => -s.total, Map.toList(summarize(requests)))
  let posts = length(filter(r => r.method == Post, requests))
  let header = "path      " ++ concatMap(cell, ["hits", "failed", "mean", "slowest"])
  [header, ...map(((path, s)) => row(path, s), busiest)]
    ++ ["#{length(requests)} requests, #{posts} of them POST"]
}

let sample = """
  # method path status milliseconds
  GET /index 200 12
  GET /search 200 250
  POST /login 302 40
  GET /search 500 900
  FETCH /index 200 10
  GET /index 200 8
  GET /search 200 fast

  POST /login 503 35
  GET /index 404
  """

let main: IO<Unit> = do {
  let text = (try { readFile("access.log") } catch (_: IOException) {
    putStrLn("no access.log here, using the built-in sample")
    pure(sample)
  })?
  let (requests, problems) = parseLog(text)
  mapM_(putStrLn, report(requests))
  if (null(problems)) { return putStrLn("every line was understood") }
  putStrLn("#{length(problems)} lines skipped:")
  for (let p in problems) { putStrLn("  ${p}") }
}
```

```output
no access.log here, using the built-in sample
path           hits   failed     mean  slowest
/search           2        1      575      900
/login            2        1       37       40
/index            2        0       10       12
6 requests, 2 of them POST
3 lines skipped:
  line 6: unknown method FETCH
  line 8: the time is not a number: fast
  line 11: four fields expected
```

阅读时值得注意的几点：

- 解析函数都是纯函数，返回 `Either`。`parseRequest` 混用了提前离开的三种方式：针对模式的 `let ... else`，针对自身可能失败的函数的 `?`，以及带 `return` 的 `if`。
- `parseLog` 在一个循环里收集两个列表，比带 `yield` 的循环给出的多一个。它在头部添加元素，这对列表来说很便宜，最后再反转。`zip([(1 : Int) ..], ...)` 用一个无穷列表给各行编号。
- `Stats` 是一个 `Semigroup`，这样 `Map.insertWith((<>), ...)` 就能把一个请求的数字与表中已有的数字合并起来。
- `cell . show` 把两个函数复合起来：先 `show`，再 `cell`。
- 只有 `main` 是动作。读文件和打印各行都在那里进行；所有做决定的代码都是纯的，不需要文件就能测试。
- 最后那个 `if` 提前离开 `main`。`return putStrLn(...)` 把一个动作作为结果，正如第 7 章所解释的。

## 16. curly 没有的东西，以及常见的陷阱

下面是一些从其他语言带来、在这里行不通的习惯，每一项都附有正确的写法。第三列中的名字是报告这些写法的规则。

| 你可能会写 | 在 curly 中 | |
|---|---|---|
| `f x y` | `f(x, y)` | `syntax/juxtaposition` |
| `c ? a : b` | `if (c) a else b` | `syntax/ternary` |
| `x += 1` | `x = x + 1`，针对 `var` 变量 | `syntax/compound-assignment` |
| `x := 1` | `let x = 1`；对 `var` 变量赋值写 `x = 1` | `syntax/walrus` |
| `if (a, b,) { ... }` | `if (a, b) { ... }` | `syntax/trailing-comma` |
| 在循环里写 `out.push(x)` | 在 `let out = for (...) { ... }` 里写 `yield x` | |
| `yield - x` | `yield -x` | `syntax/yield-operator` |
| `!done`、`a !== b` | `not(done)`、`a != b` | |
| `"a" + "b"`、`'text'` | `"a" ++ "b"`、`"text"` | 由 GHC 报告 |
| 对数值写 `"n = ${n}"` | `"n = #{n}"` | 由 GHC 报告 |
| 对字符串写 `"hi #{name}"` | `"hi ${name}"` | 由 GHC 报告 |
| `"${x:5.2f}"` | `"${showFFloat(Just(2), x, "")}"`，来自 `Numeric` | `syntax/interpolation-format` |
| `xs.map(f)`、`s.length` | `map(f, xs)`、`length(s)` | 由 GHC 报告 |
| `{ name: "x", age: 1 }` | `Person { name = "x", age = 1 }`，或者元组 | `syntax/object-literal` |
| `null` | `Maybe` 中的 `Nothing` | |
| 在动作中写 `return x` | `return pure(x)` | 由 GHC 报告 |
| `let x = x + 1` | 起一个新名字，或者用 `var` | `lint/shadowing-let` |
| `fn main() { ... }` | `let main: IO<Unit> = do { ... }` | `syntax/no-parameters` |
| `getLine()`、`() => e` | `getLine`、`e` | `syntax/empty-arguments` |
| `IO<()>`, `pure(())` | `IO<Unit>`, `pure(Unit)` | `syntax/unit` |
| `let line = getLine` | `let line = getLine?` | 由 GHC 报告 |
| `let line <- getLine` | `let line = getLine?` | `syntax/bind-arrow` |
| `putStrLn(getLine)` | `putStrLn(getLine?)` | 由 GHC 报告 |
| `ok && check(x)?` | 用 `if (ok) { ... }` 把使用 `check(x)?` 的地方包起来 | `syntax/bind-mark-short-circuit` |
| 在 `IO` 里对 `Either` 或 `Maybe` 写 `parse(s)?`，对 `Maybe` 写 `user?.name` | `match`，或者 `let ... else` | 由 GHC 报告 |
| 在结果为 `Int` 的函数里写 `readFile(p)?` | 把函数的类型改成动作的类型 `IO<Int>` | `syntax/bind-mark-pure` |
| `n = if (x < 0) continue else x` | 先写 `if (x < 0) { continue }`，然后 `n = x` | `syntax/misplaced-jump` |
| 有结果的函数以循环结尾 | 把结果写在循环后面的一行 | 由 GHC 报告（`hint/loop-end`） |
| `a -b`、`a<b` | `a - b`、`a < b` | `syntax/prefix-minus-after-operand`、`syntax/angle-in-expression` |
| `{` 单独占一行 | `{` 写在上一行的末尾 | `syntax/brace-on-new-line` |
| `catch (e) { ... }` | `catch (e: IOException) { ... }` | `syntax/catch-type` |
| `}` 之后另起一行写 `catch (...) {` | `} catch (...) {` | `syntax/clause-on-new-line` |
| 在 `try { }` 里写 `total = ...` | `let v = (try { ... } catch ...)?`，然后 `total = v` | `syntax/outer-variable` |
| `x: int` | `x: Int` | `lint/lowercase-type` |
| 对二元组写 `(a, b) => ...` | `((a, b)) => ...` | 由 GHC 报告 |
| `-- comment` | `// comment` | `lex/dash-comment` |

还有一些陷阱是任何规则都抓不住的，因为程序本身有合法的含义：

- 单独一个名字不会运行它的动作。动作在作为块中的语句，或者后面带 `?` 时才运行（第 6 章）。
- 一条语句里的每个 `?` 都会在这条语句之前、按从左到右的顺序运行它的动作。库里那些并不总是查看右侧的运算符，也拦不住写在右侧的 `?`（第 6 章）。
- 尾随块中的 `return` 结束的是这个块，而不是它外面的函数。想离开函数的地方请用 `if` 和 `for`（第 7 章）。
- 在有两个生成器的 `for` 中，`break` 结束整个循环（第 7 章）。
- 不能在 lambda 或尾随块中给 `var` 赋值，而且它的类型始终是第一个值的类型（第 7 章）。
- 只有值被用到的循环才给出列表。在作为语句的循环里，`yield(x)` 是对同名函数的调用（第 7 章）。
- 对两个记录类型共有的字段做更新 `{ ...r, name = x }` 是有歧义的（第 5 章）。
- 值在被需要时才计算。纯值中的异常出现在这个值被使用的地方。`try` 的值在它内部只求值到最外层的构造器，所以列表中会失败的元素要到以后才失败；函数 `try` 连这一步也需要借助 `evaluate`（第 10 章）。
- `catch (e: SomeException)` 捕获一切异常，包括从外部停止线程用的那种异常。请写明你预期的类型（第 10 章）。
- `x |> f(a)` 把 `x` 放在最后：`n |> div(2)` 就是 `div(2, n)`（第 3 章）。
- `#{x}` 就是 `show(x)`，仅此而已：数值 0.01 显示为 `1.0e-2`，列表或 `Just` 里的字符串仍然带着引号（第 2 章）。
- 没有 `i++`。`++` 连接两个列表，写在行尾时它会把下一行当作自己的右操作数。
- 以 `(` 或前缀 `-` 开头的行开始一条新语句，而以二元运算符、`.field`、`|>` 或 `else` 开头的行则接续上一行。请把调用的 `(` 留在函数所在的那一行。

有意不提供的东西：带继承的类，方法和 `this`，按参数个数重载，默认参数和具名参数，`null`，隐式转换，文件顶层的语句，以及把异常当作纯函数报告错误的常规方式。

## 17. 接下来读什么

- [language.md](../language.md) 是参考手册：其中有每一种构造，以及它所对应的 Haskell。它涵盖了本教程略去的内容，其中包括自定义运算符、严格字段、带有各自类型的构造器、类型族、属性、外部函数和 Template Haskell。它的最后一节是为从 Haskell 过来的读者准备的一份清单。
- [tooling.md](../tooling.md) 完整地介绍了各个工具：项目布局，lint 规则及其开关方法，位置是怎样映射的，`curly diag` 的提示，以及语言服务器。
- [examples/](../../examples) 中有四个小项目：第 11 章的两种布局，以及两个由 cabal 自己运行 curly 的项目。
- 关于各个库以及它们背后的思想（惰性、类型类、单子），为 Haskell 编写的资料原封不动地适用于 curly，只要你能读懂 Haskell 的记法。[language.md](../language.md#at-a-glance) 开头的那张表就是对照词典。
