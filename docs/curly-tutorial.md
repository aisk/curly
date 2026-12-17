# Curly Language Quick Start (Curly 语言速览)

This tutorial targets readers with some Haskell background. It introduces curly's core concepts in English, Japanese, and Chinese (translation, not literal).

## English

- **Overview**: curly is a minimal functional language whose syntax resembles Haskell but compiles to GHC. It emphasizes simple, predictable semantics and position‑precise error messages.

- **Basic syntax**: function application `f a b` is curried; `f(a, b) -> c` defines a function with a tuple parameter. Tuples are written `(a, b)`. Type annotations follow the parameter, e.g. `f :: Int -> String`.

- **Data records**: `data Shape { Circle(Double), Rect { width: Double } }` declares a datatype with two constructors. A concise newtype is written `newtype Age(Int)`. Constructors can be pattern‑matched; fields are accessed via `self.width` (no dot‑prefix needed in most contexts).

- **Functions and currying**: `f a b` applies `f` to `a` then `b`. Partial application works as in Haskell: `(f 1)` returns a function expecting `b`. The arrow `->` separates parameters from the result type.

- **Trailing block return**: A `return` statement inside a `when` or `unless` block only exits that block, not the surrounding function. The same applies to `atomically { }`‑style blocks. This design avoids accidental early exits while keeping the semantics clear.

- **Control flow**: curly provides `return`, `for` loops, `break`, `continue`, and `if` expressions without an obligatory `else`. The `if e then a else b` form is an expression that returns the selected branch.

- **Position precision**: diagnostics report line and column numbers. The compiler tracks source locations so that errors point to the exact token, which is useful for editing‑tool integration.

- **Export declarations**: the module header no longer lists exported names. Instead, use `export fn`, `export data`, `export opaque data`, or `export import M` to control what is visible outside the module. A bare `import Data.Map as Map { Map }` brings `Map` into scope without a separate export list.

## Japanese

- **概要**: curly は Haskell 風の構文を持ちつつ GHC にコンパイルされる最小限の関数型言語です。シンプルで予測可能なセマンティクスと、正確な位置情報を持つエラー報告を重視しています。

- **基本構文**: 関数適用 `f a b` はカリー化されています；`f(a, b) -> c` はタプルパラメータを持つ関数を定義します。タプルは `(a, b)` で書きます。型アノテーションはパラメータの後に続きます、例：`f :: Int -> String`。

- **データレコード**: `data Shape { Circle(Double), Rect { width: Double } }` は二つのコンストラクタを持つデータ型を宣言します。簡潔な newtype は `newtype Age(Int)` で書きます。コンストラクタはパターンマッチできます；フィールドは `self.width`（ほとんどのコンテキストでドット前置不要）でアクセスできます。

- **関数とカリー化**: `f a b` は `f` に `a` を適用し、その結果に `b` を適用します。部分適用も Haskell と同様に機能します：`(f 1)` は `b` を待機する関数を返します。`->` はパラメータと結果型を分離します。

- **末尾ブロックの return**: `return` 文が `when` や `unless` ブロック内にある場合、それはそのブロックのみを抜け、周囲の関数は抜けません。`atomically { }`‑style ブロックでも同様です。この設計は誤った早期脱出を防ぎつつセマンティクスを明確に保ちます。

- **コントロールフロー**: curly は `return`、`for` ループ、`break`、`continue`、および必須でない `else` を持つ `if` 表現を提供します。`if e then a else b` はブランチが選択された値を返す式です。

- **位置精度**: デイアグノスティクスは行と列の番号を報告します。コンパイラはソース位置を追跡し、エラーは正確なトークンを指します。これはエディタ統合に便利です。

- **エクスポート宣言**: モジュールヘッダはもはやエクスポート名のリストを持ちません。代わりに `export fn`、`export data`、`export opaque data`、あるいは `export import M` を使ってモジュールの可視性を制御します。裸の `import Data.Map as Map { Map }` は `Map` をスコープに持ち込みつつ別途のエクスポートリストは不要にします。

## 中文 (Chinese)

- **概览**: curly 是一个语法类似 Haskell 但编译到 GHC 的最小化函数式语言。它强调简单、可预测的语义和精确的位置信息错误消息。

- **基本语法**: 函数应用 `f a b` 是柯里化的；`f(a, b) -> c` 定义了一个带元组参数的函数。元组写作 `(a, b)`。类型注解紧随参数之后，例如 `f :: Int -> String`。

- **数据记录**: `data Shape { Circle(Double), Rect { width: Double } }` 声明了两个构造函数的数据类型。简洁的 newtype 写作 `newtype Age(Int)`。构造函数可以模式匹配；字段通过 `self.width`（大多数上下文中不需要点前缀）访问。

- **函数和柯里化**: `f a b` 先对 `f` 应用 `a`，再对结果应用 `b`。部分应用如 Haskell 同样生效：`(f 1)` 返回一个等待 `b` 的函数。`->` 将参数与结果类型分隔。

- **尾随块 return**: `return` 语句位于 `when` 或 `unless` 块内时，仅退出该块，不退出外围函数。`atomically { }`‑style 块同样适用。这种设计防止了意外的早期退出，同时保持语义清晰。

- **控制流**: curly 提供 `return`、`for` 循环、`break`、`continue`，以及没有必需 `else` 的 `if` 表达式。`if e then a else b` 是返回所选分支的表达式。

- **位置精度**: 诊断报告行和列号。编译器会追踪源码位置，使错误精确指向具体的标记，这对编辑器集成很有用。

- **导出声明**: 模块头不再列出导出的名称。取而代之，使用 `export fn`、`export data`、`export opaque data` 或 `export import M` 来控制模块的可见性。裸的 `import Data.Map as Map { Map }` 将 `Map` 置于作用域内，无需单独的导出列表。
