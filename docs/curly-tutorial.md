# Curly Language Quick Start (Curly 语言速览)

This tutorial targets readers with some Haskell background. It introduces curly's core concepts in English, Japanese, and Chinese (translation, not literal). The reference is [language.md](language.md); where the two differ, the reference is right.

## English

- **Overview**: curly is another way to write Haskell. A `.curly` file is translated to a Haskell module and compiled by GHC, so the types, the libraries and the semantics are Haskell's. What changes is the surface: braces instead of layout, calls with parentheses, and statements such as `return`, `for` and `var`. Errors of GHC point to the line and column of the curly file.

- **Functions and calls**: a function is written `fn area(w: Double, h: Double): Double = w * h`; the type of a parameter follows it after `:`, the result type follows the parameter list. A body with several statements is a block: `fn main(): IO<()> { ... }`. A call is `f(a, b)`, which is Haskell's `f a b`; `f a b` itself is an error. Functions are curried, so `map(f)` is a partial application, and `f((a, b))` passes one pair. Type application is written `Maybe<Int>`, a lambda `x => x + 1` or `(a, b) => a + b`.

- **Data and records**: `data Shape { Circle(Double), Rect { width: Double, height: Double } }` declares a type with two constructors, `newtype Age(Int)` a newtype. Constructors are applied like functions, `Circle(1.5)`, and matched with `match (s) { Circle(r) -> ...; Rect { width, height } -> ... }`. A field is read with `r.width` and updated with `{ ...r, width = 2 }`.

- **Blocks and actions**: in a block, `let x = e` names a value, `let x <- action` takes the result of an action, and the last expression is the result, as in Haskell's `do`. `f()` is just `f`: an action runs when it is a statement of a block, not because of the parentheses. A block directly after a call is one more argument: `when(verbose) { putStrLn("...") }`, `forM_(xs) { x => print(x) }`.

- **Control flow**: `if (c) a else b` is an expression; `if (c) { ... }` without `else` is a statement. `return e` leaves the function with the result `e`; in an action that is `return pure(x)`, because the result of the function is the action. `for (let x <- xs) { ... }` loops over anything `Foldable`, `while (c) { ... }` loops on a condition, `break` and `continue` work in both, and `var n = 0` declares a variable that `n = n + 1` assigns to. All of this is also available in pure functions.

- **`return` in a trailing block**: the block after `forM_(xs)` or `atomically` is a function of its own, so a `return` in it would only end that block. In `when(c) { return ... }` and `unless(c) { return ... }` this is never what is meant, and curly reports an error there; write `if (c) { return ... }`.

- **Strings**: `"total: ${show(n)}"` puts the value of an expression into a string, and a string between `"""` goes over several lines. String literals are `String`; a project that wants `Text` says `overloaded-strings = true` in its `curly.toml`.

- **Modules**: a file starts with `module Name` (it can be left out for `Main`). `import Data.Map as M { Map, insert }` imports names and an alias. There is no export list in the header: `export fn`, `export data`, `export opaque data` (the type without its constructors) and `export import M` say what other modules see.

- **Tools**: `curly check FILE` prints the diagnostics of a file, `curly build` translates a source tree, `curly fmt` formats, and `curly diag -- cabal build` shows GHC's messages with types in curly notation and with hints. See [tooling.md](tooling.md).

## Japanese

- **概要**: curly は Haskell のもう一つの書き方です。`.curly` ファイルは Haskell のモジュールに変換され、GHC がコンパイルします。型、ライブラリ、意味論はすべて Haskell のものです。変わるのは表記だけで、レイアウトの代わりに波括弧、括弧付きの関数呼び出し、そして `return`、`for`、`var` などの文があります。GHC のエラーは curly ファイルの行と列を指します。

- **関数と呼び出し**: 関数は `fn area(w: Double, h: Double): Double = w * h` と書きます。パラメータの型は `:` の後に、結果の型はパラメータリストの後に書きます。複数の文を持つ本体はブロックです：`fn main(): IO<()> { ... }`。呼び出しは `f(a, b)` で、Haskell の `f a b` にあたります。`f a b` という書き方はエラーです。関数はカリー化されているので `map(f)` は部分適用、`f((a, b))` は一つの組を渡します。型の適用は `Maybe<Int>`、ラムダは `x => x + 1` や `(a, b) => a + b` と書きます。

- **データとレコード**: `data Shape { Circle(Double), Rect { width: Double, height: Double } }` は二つのコンストラクタを持つ型を、`newtype Age(Int)` は newtype を宣言します。コンストラクタは関数のように適用し（`Circle(1.5)`）、`match (s) { Circle(r) -> ...; Rect { width, height } -> ... }` でパターンマッチします。フィールドは `r.width` で読み、`{ ...r, width = 2 }` で更新します。

- **ブロックとアクション**: ブロックの中では `let x = e` が値に名前を付け、`let x <- action` がアクションの結果を受け取り、最後の式が結果になります。Haskell の `do` と同じです。`f()` は `f` そのものです。アクションが実行されるのはブロックの文として置かれたときであり、括弧のためではありません。呼び出しの直後のブロックはもう一つの引数です：`when(verbose) { putStrLn("...") }`、`forM_(xs) { x => print(x) }`。

- **制御フロー**: `if (c) a else b` は式で、`else` のない `if (c) { ... }` は文です。`return e` は結果 `e` で関数を抜けます。アクションでは `return pure(x)` と書きます。関数の結果がアクションだからです。`for (let x <- xs) { ... }` は `Foldable` なら何でも繰り返し、`while (c) { ... }` は条件で繰り返します。どちらでも `break` と `continue` が使え、`var n = 0` で宣言した変数には `n = n + 1` で代入できます。これらはすべて純粋な関数でも使えます。

- **末尾ブロックの `return`**: `forM_(xs)` や `atomically` の後のブロックはそれ自体が一つの関数なので、その中の `return` はそのブロックを終えるだけです。`when(c) { return ... }` と `unless(c) { return ... }` ではそれが意図であることはないので、curly はエラーを報告します。`if (c) { return ... }` と書いてください。

- **文字列**: `"total: ${show(n)}"` は式の値を文字列に埋め込み、`"""` で囲んだ文字列は複数行にわたります。文字列リテラルは `String` です。`Text` を使いたいプロジェクトは `curly.toml` に `overloaded-strings = true` と書きます。

- **モジュール**: ファイルは `module Name` で始まります（`Main` なら省略できます）。`import Data.Map as M { Map, insert }` は名前と別名をインポートします。ヘッダにエクスポートリストはありません。`export fn`、`export data`、`export opaque data`（コンストラクタを隠した型）、`export import M` が他のモジュールから見えるものを決めます。

- **ツール**: `curly check FILE` はファイルの診断を表示し、`curly build` はソースツリーを変換し、`curly fmt` は整形し、`curly diag -- cabal build` は GHC のメッセージを curly の型表記とヒント付きで表示します。[tooling.md](tooling.md) を参照してください。

## 中文 (Chinese)

- **概览**: curly 是 Haskell 的另一种写法。`.curly` 文件被翻译成 Haskell 模块，再由 GHC 编译，所以类型、库和语义都是 Haskell 的。改变的只是表面语法：用花括号代替缩进布局，函数调用带圆括号，并且有 `return`、`for`、`var` 这样的语句。GHC 的错误指向 curly 文件中的行和列。

- **函数与调用**: 函数写作 `fn area(w: Double, h: Double): Double = w * h`；参数的类型写在 `:` 之后，结果类型写在参数列表之后。有多条语句的函数体是一个块：`fn main(): IO<()> { ... }`。调用写作 `f(a, b)`，即 Haskell 的 `f a b`；直接写 `f a b` 是错误。函数是柯里化的，所以 `map(f)` 是部分应用，`f((a, b))` 传入一个二元组。类型应用写作 `Maybe<Int>`，lambda 写作 `x => x + 1` 或 `(a, b) => a + b`。

- **数据与记录**: `data Shape { Circle(Double), Rect { width: Double, height: Double } }` 声明一个有两个构造函数的类型，`newtype Age(Int)` 声明一个 newtype。构造函数像函数一样应用（`Circle(1.5)`），用 `match (s) { Circle(r) -> ...; Rect { width, height } -> ... }` 做模式匹配。字段用 `r.width` 读取，用 `{ ...r, width = 2 }` 更新。

- **块与动作**: 在块中，`let x = e` 给值命名，`let x <- action` 取得动作的结果，最后一个表达式是块的结果，与 Haskell 的 `do` 相同。`f()` 就是 `f`：动作在作为块的语句时才执行，而不是因为有括号。紧跟在调用之后的块是多出的一个参数：`when(verbose) { putStrLn("...") }`、`forM_(xs) { x => print(x) }`。

- **控制流**: `if (c) a else b` 是表达式；没有 `else` 的 `if (c) { ... }` 是语句。`return e` 以结果 `e` 离开函数；在动作中写作 `return pure(x)`，因为函数的结果就是那个动作。`for (let x <- xs) { ... }` 遍历任何 `Foldable`，`while (c) { ... }` 按条件循环，两者中都可以用 `break` 和 `continue`，`var n = 0` 声明的变量可以用 `n = n + 1` 赋值。这些在纯函数中同样可用。

- **尾随块中的 `return`**: `forM_(xs)` 或 `atomically` 之后的块本身是一个函数，所以其中的 `return` 只会结束那个块。在 `when(c) { return ... }` 和 `unless(c) { return ... }` 中这绝不是本意，curly 会在那里报错；请写 `if (c) { return ... }`。

- **字符串**: `"total: ${show(n)}"` 把表达式的值放进字符串，`"""` 之间的字符串可以跨多行。字符串字面量是 `String`；想用 `Text` 的项目在 `curly.toml` 中写 `overloaded-strings = true`。

- **模块**: 文件以 `module Name` 开头（`Main` 可以省略）。`import Data.Map as M { Map, insert }` 导入名称和别名。模块头没有导出列表：`export fn`、`export data`、`export opaque data`（只导出类型，不导出构造函数）和 `export import M` 决定其他模块能看到什么。

- **工具**: `curly check FILE` 输出一个文件的诊断，`curly build` 翻译整个源码树，`curly fmt` 负责格式化，`curly diag -- cabal build` 显示 GHC 的消息，其中的类型用 curly 记法，并附带提示。详见 [tooling.md](tooling.md)。
