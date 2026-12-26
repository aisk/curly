# curly チュートリアル

[English](en.md) · [日本語](ja.md) · [中文](zh.md)

このチュートリアルは、TypeScript、Rust、Kotlin、Go といった言語に慣れていて、Haskell のコンパイラである GHC の上で動くプログラムを書きたいプログラマに curly を教えるものです。Haskell の知識は前提としません。curly のプログラマにとって欠かせない Haskell の考え方、すなわち副作用のない関数、アクション、`Maybe` と `Either`、型クラス、遅延評価は、それが最初に必要になる箇所で説明します。

各章は前の章を土台にして進みます。どの章にも完全なプログラムが載っており、プログラムの下に示した出力は実際に表示されるものです。リポジトリのテストが、そのすべてをコンパイルして実行しています。*Haskell では* と記した注記は、その構文が表している Haskell のコードを示します。Haskell を知っている読者のためのものなので、それ以外の方は読み飛ばしてかまいません。

このチュートリアルは教えるためのものであり、仕様を定めるものではありません。リファレンスは [language.md](../language.md) で、両者に食い違いがあればリファレンスが正しいものとします。ツールについては [tooling.md](../tooling.md) で説明しています。

## 1. curly とは何か、どう実行するか

curly は Haskell のための記法です。`.curly` ファイルはテキストとして Haskell のモジュールに変換され、そのモジュールを GHC がコンパイルします。実行時には curly のものは何も残りません。ランタイムライブラリもインタプリタもありません。型も、ライブラリも、プログラムの評価のされ方も、すべて Haskell のものです。curly が変えるのはプログラムの見た目です。インデントの代わりに波括弧を使い、呼び出しは丸括弧で書き、`return`、`for`、`while`、`var` という文を備えています。

ここから導かれる二つのことは、初日から知っておく価値があります。まず、Haskell のライブラリはどれもそのまま使えます。そして、型エラーを報告するのは curly ではなく GHC です。curly は構文を検査し、ありがちな間違いのいくつかに警告を出します。それ以外は GHC が受け持ち、`.curly` ファイルの行と列を示して報告します。

### ツールのビルド

GHC と cabal が必要です。ツールは GHC 9.6.6 と cabal 3.12 でテストされており、どちらも [ghcup](https://www.haskell.org/ghcup/) でインストールできます。このリポジトリをチェックアウトしたディレクトリで、次を実行します。

```sh
cabal build curly
cabal list-bin curly:exe:curly
```

二つ目のコマンドは、プログラム `curly` がビルドされた場所を表示します。それを `PATH` の通ったディレクトリにコピーしてください。以降、このチュートリアルでは `curly` をその名前で呼び出せるものとします。

### 最初のプログラム

次の内容を `hello.curly` として保存します。

```curly
let main: IO<Unit> = do {
  putStrLn("hello, world")
}
```

```output
hello, world
```

プログラムは `main` から始まります。その型 `IO<Unit>` は、入出力を行い、意味のある結果を持たないアクションであることを表します。`do { ... }` には、そのアクションのステップが並びます。これが何を意味するかは 6 章で説明します。`putStrLn` は 1 行を表示します。

`curly check hello.curly` はファイルを読み、何も書き出さずに、どこが間違っているかを報告します。正しいファイルに対しては何も表示しません。では、Haskell の書き方にならって、呼び出しの丸括弧を省いてみましょう。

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

curly のメッセージはどれもこの形をしています。ファイル、行と列、`error` または `warning` という語、角括弧に入ったルール名、そして代わりに何を書けばよいかを述べる文です。

### ファイルの実行

curly 自身がプログラムを実行することはありません。`.curly` ファイルから動くプログラムに至る道は二つあり、実際のプロジェクトでは両方が使われています。

一つ目は、GHC に curly を呼び出させる方法です。プログラムを `hello.hs` というファイルにコピーし、先頭に 1 行を追加します。

```text
{-# OPTIONS_GHC -F -pgmF curly #-}
let main: IO<Unit> = do {
  putStrLn("hello, world")
}
```

この行は、コンパイルの前にファイルをプログラム `curly` に通すよう GHC に指示します。こうしておけば、ファイルはスクリプトとして実行することも、コンパイルすることもできます。

```sh
runghc hello.hs
ghc hello.hs && ./hello
```

二つ目は、先に変換してからコンパイルする方法です。`curly build` は、ディレクトリ `src` 以下のすべての `.curly` ファイルを、`gen` 以下の Haskell ファイルに変換します。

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

`gen` にあるファイルは GHC のためのものであり、人が読むためのものではありません。GHC がコンパイルするのは `gen/Main.hs` ですが、メッセージでは `src/Main.curly` のほうを示します。変換の際に、各部分がどこから来たかが記録されているからです。

複数のファイルからなるプログラムは、この二つの方法のどちらかを使って cabal でビルドします。完全なプロジェクトは 11 章で示します。それまでの例はすべて単一のファイルで、どちらの方法でも実行できます。

## 2. 値と型

`let` は値に名前を付けます。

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

`let` はファイルのトップレベルにも関数の中にも書けます。型は `height` のように名前の後ろに書けます。省略した場合は GHC が推論します。これは curly のどこでも同じです。型は常に検査され、書くのは読み手の助けになるところです。

名前は、それが存在するあいだ一つの値を表します。あとから `width` を変更する手段はありません。7 章に出てくる、代入のように見える `var` も、書き換えられるメモリを必要とするわけではありません。

| 型 | 値 | |
|---|---|---|
| `Int` | `42`, `-7`, `1_000_000`, `0xff` | 64 ビットの機械整数 |
| `Integer` | `2 ^ 64` | 任意の大きさの整数 |
| `Double` | `1.5`, `2.0e-3` | 浮動小数点数 |
| `Bool` | `True`, `False` | |
| `Char` | `'a'`, `'\n'` | Unicode の 1 文字 |
| `String` | `"text"` | 文字のリスト |
| `[Int]` | `[1, 2, 3]` | リスト。すべての要素が同じ型を持つ |
| `(Int, String)` | `(1, "one")` | タプル |
| `Unit` | `Unit` | 「ユニット」。値を一つだけ持つ型で、他の言語なら `void` を使うところに現れる |

型と、`True` のようなコンストラクタは大文字で始まり、値と関数は小文字で始まります。これは慣習ではなく規則です。

このプログラムには、多くの言語と異なる点が三つあります。

- 数値が暗黙に変換されることはありません。`area * ratio` は型エラーです。一方が `Int` で他方が `Double` だからです。`fromIntegral` は整数を変換し、`round`、`floor`、`truncate` は逆方向に変換します。リテラルには決まった型がありません。`4 / 3` が `Double` になるのは、`Double` が求められているからです。
- `/` は小数どうしの除算だけを行います。整数の除算には関数 `div` を、剰余には `mod` を使い、これらは他の関数と同じように呼び出します。
- 「等しくない」は `!=` で、「否定」は関数 `not` です。前置の `!` はありません。

`(round(ratio) : Int)` は型を添えた式で、丸括弧はこの記法の一部です。`round` はどの整数型でも返せるので、どれを意図しているかをこの注釈で示します。`print` は、テキスト表現を持つ値なら何でも表示します。

### 文字列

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

`++` は二つの文字列を連結します。文字列に限らず、どんなリストでも二つを連結できます。`String` は `Char` のリストなので、`length` や `reverse` といったリストの関数はすべて文字列にも使えます。

文字列の中の `${...}` は式の値を埋め込みます。その式自体が文字列でなければなりません。`#{...}` は値を表示します。つまり、その値から `show` が作るテキストを埋め込みます。`show` は、値をそのテキスト表現に変える関数です。したがって、文字列は `${}` に、数値など、テキスト表現を持つその他の値は `#{}` に入れます。二つを取り違えると報告されます。`${}` の中の数値は文字列ではありませんし、`#{}` の中の文字列は引用符付きで表示されてしまうからです。どちらのメッセージも 14 章で示します。`#{}` は `show` そのものであり、それ以外のことはしません。書式の指定はなく、数値 0.01 は `1.0e-2` と表示されます。後ろに `{` が続かない `$` や `#` は通常の文字です。

`"""` で囲んだ文字列は複数行にわたります。開始の引用符の直後の改行、終了の引用符の直前の改行、そしてすべての行に共通するインデントは、文字列に含まれません。

## 3. 関数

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

引数の型はその名前の後ろに、結果の型は引数リストの後ろに書きます。本体は、`=` と一つの式か、波括弧で囲んだブロックです。ブロックの値はその最後の式です。`hypotenuse` の末尾に `return` はありません。（`return` は存在し、関数を途中で抜けるのに使います。7 章を参照してください。）`if (c) a else b` は式で、他の言語の `c ? a : b` にあたります。後者は curly にはありません。

ファイル内の定義の順序は問いません。型は `fn square(x) = x * x` のように省略でき、その場合は GHC が最も一般的な型を見つけます。ただし、結果の型を書く関数は、すべての引数の型も書かなければなりません。ファイルのトップレベルにある関数には型を書きましょう。何を意図していたかを GHC が知っていると、エラーメッセージがずっとわかりやすくなります。

呼び出しは、名前の直後に丸括弧で囲んだ引数を続けて書きます。`(` は名前と同じ行に置きます。

### 関数は値である

関数は、関数に渡すことも、リストに入れることも、返すこともできます。名前のない関数は `=>` を使って書きます。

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

`Int -> Int` は `Int` から `Int` への関数の型です。引数が二つの関数の型は `(Int, Int) -> Int` です。`x => x + 10` は引数が一つの関数で、`(a, b) => a * b` は引数が二つの関数です。ラムダの本体は、右方向へ可能なかぎり長く続きます。

丸括弧に入れた演算子 `(+)` は通常の関数です。その逆はありません。名前の付いた関数を引数のあいだに書くことはできません。また、引数を一つ欠いた演算子（Haskell の「セクション」）は、`x => x - 1` のようにラムダで書きます。

### カリー化と部分適用

引数が二つの関数は、実際には、引数を一つ取って、もう一方の引数を取る関数を返す関数です。`f(a, b)` は両方の引数を一度に与えます。引数を少なく与えてもエラーにはなりません。残りを待つ関数が得られます。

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

これを部分適用と呼びます。標準の関数が「データ」を最後に取るのはこのためです。`map(f)` はリストに対する関数であり、`filter(even)` は偶数だけを残す関数です。部分適用を知っていれば、意外に感じられる次の二つの点にも説明がつきます。

引数が足りない呼び出しは、その呼び出しの場所では報告されません。呼び出しの結果は関数であり、エラーが出るのは、数値を求めていたのに関数を受け取った場所です。

丸括弧に入れた組は一つの引数です。`f(a, b)` は二つの引数を渡し、`f((a, b))` は一つのタプルを渡します。ラムダも同じです。`(a, b) => ...` は二つの引数を取り、`((a, b)) => ...` は一つの組を分解します。上の最後の行のように、組のリストに対する `map` に必要なのは後者です。

> *Haskell では：* `f(a, b)` は `f a b`、`add(1)` は `add 1`、`f((a, b))` は `f (a, b)` であり、型 `(Int, Int) -> Int` は `Int -> Int -> Int` です。

### パイプと関数合成

入れ子になった呼び出しは、内側から外側へ読むことになります。パイプはこれを逆向きにします。`x |> f` は `f(x)` であり、`x |> f(a)` は `f(a, x)` です。左側の値が最後の引数になります。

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

`import Data.Char { toUpper }` は、モジュール `Data.Char` の名前を一つスコープに取り込みます。他の形式は 11 章で扱います。インポートなしで使っている関数は、すべてのファイルが自動的にインポートするモジュール `Prelude` のものです。

ドットの両側に空白を置いた `f . g` は関数合成で、`g` を適用してから `f` を適用します。空白のないドットはフィールドアクセスです（5 章）。パイプで渡される値は最後に来るので、`n |> div(2)` は `div(2, n)` です。これについては curly が警告を出します。

### ジェネリックな関数

あらゆる型に対して働く関数は、小文字で書く型変数を持ちます。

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

名前の後ろの `<a, b>` は型変数を列挙したものです。この列挙は省略できます。`swap` にできるのは二つの成分を入れ替えることだけです。それらの型について何も知らないからです。`largest` は比較をしなければならず、そのことを明示しています。`where Ord<a>` は、`a` を順序を持つ型に制限します。`Ord` と `Show` は型クラスで、9 章の主題です。それまでは、`where Show<a>` を「表示できるすべての `a` について」と読んでください。そして、`==` には `Eq`、`<` には `Ord`、`show` には `Show`、算術には `Num` と覚えておいてください。

型引数はどこでも `<` と `>` で書きます。型の中（`Maybe<Int>`、`Map<String, Int>`）でも、`read<Int>("42")` のようにどの型を意図しているかを示す必要のある呼び出しでも同じです。`<` は空白を置かずに名前の直後に書きます。比較では、`a < b` のように `<` の前に空白を置きます。

## 4. データ型とパターンマッチ

`data` は、値が取りうる形を列挙することで型を宣言します。それぞれの形にはコンストラクタと呼ばれる名前があり、値を持たせることができます。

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

`Shape` は、半径を持つ円か、二辺を持つ長方形か、点のいずれかです。Rust ではこれを、バリアントがデータを持つ enum と呼び、Swift では関連値を持つ enum と呼びます。TypeScript ではタグ付きオブジェクトのユニオンとして、Kotlin では sealed class として表現します。コンストラクタは `Circle(1)` のように関数と同じ形で値を作り、何も持たない場合は `Dot` のように単独で書きます。

`match` は値を分解します。分岐は `->` の左にパターン、右に結果を持ちます。パターンが合う最初の分岐が選ばれ、パターンの中の名前は値の各部分を表します。`match` は式で、ここでは `area` の本体全体になっています。

`deriving Show, Eq` は、この型のためのコードを二つ書くよう GHC に求めます。`Show` は `print` が必要とするもので、`Eq` は `==` です。これがないと `print(shapes)` はコンパイルできません。

`match` はすべての形を網羅すべきです。分岐が欠けていても GHC はプログラムを受け付けますが、警告が有効であれば警告を出します。警告は、どのプロジェクトでもオプション `-Wall` で有効にしておくべきです。次の警告は `curly diag` が表示する形で示しています。`curly diag` は GHC のメッセージを curly の記法で表示するツールで、13 章で取り上げます。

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

この警告を無視すると、`area` が `Dot` に出会ったときにプログラムはエラーで止まります。警告には従いましょう。コンパイラは、どの場合を忘れたのかを教えてくれます。何か月も後になって誰かがコンストラクタを追加したときにも、同じように教えてくれます。

### パターン

数値、文字列、タプル、リストにもマッチできます。パターンは入れ子にできます。`_` は何にでも合います。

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

- `1, 2, 3 -> ...` は、複数のパターンに対する一つの分岐です。
- パターンの後ろの `|` はガードを始めます。ガードは、パターンに加えて成り立たなければならない条件です。ある分岐のガードがどれも成り立たなければ、次の分岐が試されます。`otherwise` は `True` です。
- `[]` は空リスト、`[x, ...rest]` は先頭の要素と残り、`[x, y]` はちょうど二つの要素を持つリストです。
- `whole@(x, y)` は値とその各部分に名前を付けます。`@` の前後に空白は置きません。

`total` は、ループを使わずにリストを処理する方法を示しています。リストは、空であるか、一つの要素の後ろにリストが続いたもののどちらかであり、この関数は残りのリストに対して自分自身を呼び出します。再帰は基本の道具です。7 章で扱う `for` のほうが読みやすいことも多く、実際には `sum` のようなライブラリ関数がこの仕事をしてくれます。

関数を定義するのは一度だけです。Haskell なら一つの関数に複数の等式を書くところを、curly では本体に `match` を持つ一つの `fn` で書きます。

### `Maybe` と `Either`

`null` はありません。存在しないかもしれない値は `Maybe<a>` という型を持ち、標準ライブラリはこれを次のように定義しています。

```curly
data Maybe<a> { Nothing, Just(a) }
```

`Maybe<Int>` は `Nothing` か `Just(n)` のどちらかです。どちらであるかを確かめないままその数値を使うことは、コンパイラが許しません。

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

`lookup` は組のリストを検索し、`Maybe` を返します。`fromMaybe` は `Nothing` の場合の値を与え、`mapMaybe` は存在する結果だけを残します。

`sign` の条件は、`if` でマッチができることを示しています。`let Just(n) = m` は `m` がその形をしていれば成り立ち、`n` はその後ろの条件と分岐の中で使えます。`match` のガードにも同じ条件が書けます。

`Either<e, a>` は `Left(e)` か `Right(a)` のどちらかです。慣習として、`Right` は求めていた結果を持ち、`Left` は何がうまくいかなかったかを伝えます。`mapM(half, xs)` はすべての要素に `half` を適用し、すべての結果を持つ `Right` か、最初の `Left` を返します。エラーについては 10 章であらためて扱います。

### 型引数を持つ型、`newtype` と `type`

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

型は、`Maybe` のように型引数を持つことも、`Tree` のように自分自身を参照することもできます。`insert` は与えられた木を変更しません。手を付けなかった部分を元の木と共有する新しい木を返します。curly のデータはすべてこの意味で不変であり、標準のコレクションも同じ原理で働きます。

`newtype` は、コンストラクタを一つ、フィールドを一つ持つ型を宣言します。実行時のコストはなく、`UserId` が他の `Int` と取り違えられるのを防ぎます。`type` は、既存の型に別名を与えるだけです。

## 5. レコード

フィールドに名前のあるコンストラクタがレコードです。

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

- `data Person { name: String, ... }` は、同じ名前のコンストラクタを一つ持つ型を宣言します。宣言ではフィールドに `:` とその型を書き、値では `=` とその値を書きます。変数がフィールドと同じ名前を持つ場合は、`ann` の中の `address` のように値を省略できます。
- `p.name` はフィールドを読み、`p.address.town` は二つのレコードをたどります。このドットの前後に空白は置きません。
- `{ ...p, age = p.age + 1 }` は、一つのフィールドの値を入れ替えた `p` のコピーです。`ann.age` の出力が示すとおり、`p` は変わりません。`address.town` のようなパスは、フィールドの中のフィールドを更新します。
- パターンには必要なフィールドだけを書きます。`Person { age }` は変数 `age` を束縛し、`Person { age = a }` なら `a` を束縛します。

本体全体が一つの更新である関数には、`birthday` のように `=` が必要です。これがないと、波括弧はブロックになってしまいます。

メソッドはありません。`xs.map(f)` は `xs` に対して `map` を呼び出すのではありません。`map` という名前のフィールドを読むことになり、GHC はそのようなフィールドはないと答えます。関数は、`map(f, xs)` のように関数として呼び出すか、`xs |> map(f)` のようにパイプを使って呼び出します。

フィールドは、その名前の関数でもあります。`name(p)` は `p.name` と同じで、`map(name, people)` は名前のリストになります。そのため、フィールド `name` を持つレコードがあるモジュールでは、`name` という名前の関数や値を別に定義できません。また、インポートしたレコードのフィールドと同じ名前の関数を定義すると、その名前を使う箇所で衝突します。GHC は `Multiple declarations` または `Ambiguous occurrence` と報告します。

### 同じフィールドを持つ二つのレコード

二つのレコード型が同じフィールド名を持つこともできます。フィールドの読み取り、レコードの構築、レコードへのマッチは期待どおりに働きます。例外は更新です。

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

`rename` は、`{ ...c, name = new }` と書く代わりに、都市を新しく作り直しています。どちらもフィールド `name` を持つ二つの型がスコープにあると、GHC は更新だけを見てもどちらを指しているのか判断できません。型注釈がなければ、GHC はその更新を曖昧であるとして拒否します。型注釈があれば更新を受け付けますが、`-Wall` のもとでは、将来のバージョンでは受け付けなくなるという警告を出します。回避策は次のとおりです。上のようにレコードを新しく作り直すか、フィールドにそれぞれ固有の名前（`cityName`、`countryName`）を付けるか、二つの型を別々のモジュールに置きます。`zip` のように一方の型だけが持つフィールドは、こうした手間なしに更新できます。

## 6. ブロックとアクション

ここまでは、何かが起こる場所は `main` だけでした。この章ではその理由を説明します。curly が、みなさんの知っている言語と最も大きく異なるのがこの章です。

### 関数は何も実行できない

関数は引数から結果を計算し、それ以外のことは何もしません。表示することも、ファイルを読むことも、他の誰かから見える変数を変更することも、時刻を尋ねることもできません。同じ引数で二度呼び出せば、同じ結果を返します。このような関数は純粋であるといい、これまでの章の関数は `main` を除いてすべて純粋でした。

それでもプログラムは何かを実行しなければなりません。そのために二つ目の種類の値、アクションがあります。アクションは、「この行を表示する」のような、行うべきことの記述です。`IO<a>` は、実行されると型 `a` の値をもたらすアクションの型です。`IO<String>` は文字列をもたらし、`IO<Unit>` は意味のあるものを何ももたらしません。`putStrLn("hi")` を計算しても何も表示されません。それは型 `IO<Unit>` の値であり、実行されたときに表示を行います。

アクションが実行される形は一つしかありません。それ自体が実行されるブロックのステップになっている場合です。ステップとは、文、または文の中で後ろに `?` を付けたアクションのことです。`?` は、続く節で扱います。プログラムは `main` を実行し、`main` はその文を実行し、以下同様に続きます。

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

最初の行はアクションに名前を付けるだけで、何も表示しません。先に出るのは「start」です。その後 `hello` は、文として二度置かれることで二度実行されます。アクションは他の値と同じように、リストに入れたり、数えたり、逆順にしたりできます。そして `sequence_` は、リストのアクションを順に実行します。

利点は型に現れます。型 `(Int, Int) -> Int` の関数は外の世界に触れることができず、触れることのできる関数は結果の型でそのことを示します。コンパイラがこれを強制します。アクションは別のアクションからしか実行できません。

### アクションの結果

ブロックの中で、`let x = action?` はアクションを実行し、それがもたらすものに名前を付けます。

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

`?` があるかないかの違いは重要です。`let n = length(lines(text))` は値に名前を付けます。何も起こりません。`let text = readFile(path)?` はアクションを実行し、その結果に名前を付けます。`readFile(path)` は `IO<String>` であり、`text` は `String` です。

ブロックの最後の文が、そのブロックの結果です。`countLines` のブロックは `IO<Int>` でなければなりませんが、`n` はただの `Int` です。`pure(n)` は、何もせずに `n` をもたらすアクションです。`main` では最後の文が `putStrLn` で、これはすでに `IO<Unit>` です。

名前の後ろに書く型は、結果の型です。`let n: Int = readLn?` では、`Int` は `n` の型であり、アクションのほうは `IO<Int>` です。`readLn` は一行を、求められた型の値として読み取るので、ここでは型が何を読み取るかも決めています。

> *Haskell では：* ブロックは `do` ブロック、`let x = e?` は `x <- e` であり、`pure(n)` は Haskell のプログラムでよく `return n` と書かれるものです。curly の `return` はそれとは別のものです。7 章を参照してください。

### 式の中で結果を使う

`let x = action?` は結果に名前を付けます。けれども、その名前が次の行で一度使われるだけで、何も語らないこともよくあります。アクションのすぐ後ろに `?` を付けると、それは文の中のどこででも、そのアクションの結果を表します。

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

`readFile("notes.txt")` はアクションであり、`readFile("notes.txt")?` はファイルの中身、つまり `String` です。これを含む行は、誰にも見えない名前を使った次の 2 行を縮めたものです。

```text
let text = readFile("notes.txt")?
let n = length(lines(text))
```

`?` がするのはこれだけです。そのアクションは、それを含む文の前に置かれた独立した `let` になります。したがって、`?` の付いたアクションはすべて、その文が他の何かをする前に実行されます。一つの文の中では左から右へ実行され、別のアクションの引数の中にあるものが先に実行されます。出力がそれを示しています。これは、みなさんの知っている言語が呼び出しの引数を計算する順序と同じです。

`?` は、空白を入れずにアクションに付けます。`readFile(path)?` のように書きます。アクションだけからなる文は、そのまま実行されるので、`?` は付けません。

`?` のアクションは文の前に実行されるので、アクションが場合によってしか実行されないはずの場所に `?` を書くとエラーになります。`&&` の右辺がそのような場所です。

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

他の言語では、空のパスに対して `exists(path)` は呼び出されません。ここではどちらの場合にも実行されてしまうので、curly は意図をはっきり書くように求めます。`||` の後ろ、値として使われる `if` や `match` の分岐、リスト内包表記でも同じで、それぞれのメッセージが何を書けばよいかを示します。ただし、curly がそのような場所をすべて見分けられるわけではありません。ライブラリの演算子が右辺をいつも見るとは限らない場合でも、その側の `?` は必ず実行されます。

`?` には、それを囲む関数がアクションであることも必要です。宣言された結果が `Int` や `Bool` のような普通の値である関数では、curly 自身がその `?` を報告し、どうすればよいかを示します。関数の型をアクションの型 `IO<Int>` にするか、呼び出し側でアクションを実行して結果を渡すかです。それ以外の結果型では GHC が型を報告し、`curly diag` がどの `?` のことかを示します。

> *Haskell では：* 文としての `f(g?)` は `do { x <- g; f x }` であり、その名前は curly が作ります。

### アクションは関数ではない

`fn` は関数を定義し、関数には必ず引数があります。`main` や、標準入力から 1 行を読むアクション `getLine` には引数がありません。これらは値なので、`let` で定義し、丸括弧を付けずに使います。`=` の後ろの `do { ... }` は、値としてのブロック、つまりいくつかのステップからなるアクションです。他の言語にある `getLine()` や `fn main() { ... }` はエラーになり、代わりに何を書けばよいかがメッセージに示されます。

名前だけを書いても、何も実行されません。他の言語では、`let name = askName()` は関数を呼び出してその答えを保持します。curly でこれに最も近い書き方は、アクションに別の名前を付けるだけです。そして、文字列が必要な場所にアクションがあるところで、GHC がプログラムを拒否します。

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

`let name = askName?` と書けば、プログラムは名前を尋ねて挨拶します。アクションを実行せずに名前を付けることが許されているのは、それが役に立つからです。この章の初めの `hello` がその例です。

### 末尾ブロック

ライブラリ関数の多くは、最後の引数としてアクションを取ります。条件が成り立てばこれを行う、すべての要素についてこれを行う、といったものです。呼び出しの直後に置いたブロックは、追加の引数として渡されます。そのため、こうした呼び出しは文のように読めます。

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

`when(c) { ... }` は、モジュール `Control.Monad` の通常の関数の呼び出し `when(c, { ... })` であり、この関数は条件が成り立てばブロックを実行します。`forM_(items) { x => ... }` はすべての要素についてブロックを実行します。ブロックはその引数と `=>` で始まり、ここでは引数が組なので、3 章で見た二重の丸括弧が付いています。`mapM_(f, xs)` は、引数の順序を逆にした `forM_` です。

7 章では、文としての `if` と `for` を導入します。これらは `when` や `forM_` と同じ働きをし、たいていはこちらを選ぶほうがよいでしょう。`return`、`break`、代入がその中で使えるからです。`for` は、繰り返しごとに得られたもののリストを与えることもでき、これは `forM` や `mapM` の働きにあたります。末尾ブロックは、アクションを取るそれ以外のあらゆるもの、つまり新しいスレッド、トランザクション、ライブラリのコールバックといったもののための記法であり続けます。

### アクションのないブロック

ブロックは、長めの純粋関数を書く方法でもあります。いくつかの定義を書き、その後に結果を書きます。アクションは関わらず、型に `IO` はありません。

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

ブロックは上から下へ読みます。`let` の名前は、その定義より下でしか使えません。ブロックの中では `fn` も定義でき、隣り合う定義からは、`fn` の定義より上でも使えます。一つ注意が必要です。`let x = x + 1` は、古い `x` から新しい `x` を作るのではありません。`x` を自分自身を使って定義することになり、これが意図したものであることは決してないので、curly はこれをエラーとして報告します（`lint/shadowing-let`）。新しい値には新しい名前を付けるか、次の章の `var` を使ってください。

純粋なブロックで意味を持つのは、定義と最後の式だけです。式だけからなる文は、値が捨てられるだけです。アクションがない以上、ほかにできることは何もありません。

### 遅延評価

値は必要になったときに計算され、それより前には計算されません。`let` は何も計算しません。式に名前を付けるだけで、その式は、何かがその値を見たときに評価されます。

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

`huge` は計算に何分もかかり、`broken` はゼロ除算でプログラムを止めてしまうはずですが、どちらも必要とされないので、どちらも計算されません。`[1 ..]` はすべての正の整数のリストで、`take(5, ...)` はそのうちの五つだけを見ます。

遅延評価は、ほとんどの場合、目に見えません。これが効いてくるのは、後の章で出てくる二つの状況です。値の中に隠れたエラーは、その値が定義された場所ではなく使われた場所で現れます（10 章）。また、未評価の計算が長く連なると、大量のメモリを使うことがあります（8 章）。

## 7. 制御フロー

### `if` と `return`

`if (c) a else b` は式です。ブロックの文としての `if` は、分岐としてブロックを持ち、`else` を省くことができます。`return e` は、`e` を結果として、ただちに関数を抜けます。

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

`return` は、`fee` のように純粋関数の中でも、`describe` のように関数の本体である `match` の分岐の中でも使えます。

アクションである関数では、覚えておくべきことが一つあります。`firstLine` の結果は型 `IO<String>` のアクションであり、`return` は関数の結果をそのままの形で受け取ります。したがって、書くべきものは文字列をもたらすアクションである `return pure("(empty)")` であり、`return "(empty)"` ではありません。型 `IO<Unit>` の関数は、`return pure(Unit)` で途中から抜けます。`return` とだけ書いても同じ意味です。関数の末尾では必要ありません。そこでは最後の式がすでに結果だからです。末尾に書くと curly が警告を出します。

`return` は、それが置かれている関数を抜けます。そして、末尾ブロックはそれ自体が一つの関数です。`forM_(xs) { x => ... }` のブロックの中の `return` は、現在の要素についてそのブロックを終えるだけです。`when(c) { return ... }` では、これが意図したものであることは決してないので、curly はこれを拒否します。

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

値が特定の形をしているときにだけ関数が先へ進む、ということがよくあります。`let pattern = e else { ... }` は値を分解し、それ以外のすべての形は `else` ブロックが処理します。`else` ブロックは `return`（ループの中なら `break` か `continue`）で抜けなければなりません。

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

この関数は上から下へ読むことができ、どの行も、必要なものを得て先へ進むか、エラーとともに抜けるかのどちらかです。`reads` は、形式が正しくないかもしれない値を解析します。返すのはありうる結果のリストで、それぞれの結果に入力の残りが付いています。`[(n, "")]` は、残りが何もない結果がちょうど一つある場合のパターンです。

### `for`

`for` は、コレクションの各要素について本体を実行します。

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

`let pattern in collection` がジェネレータです。コレクションには、リスト、`[1 .. 2]` のような範囲、`Maybe`、集合、マップ（その値）が使えます。三つの部分からなるカウンタ式のループはありません。パターンに合わない要素は飛ばされます。カンマの後ろには、さらに部分を続けられます。4 章のガードのような条件と、追加のジェネレータです。条件は、それが成り立たない要素を飛ばします。

`continue` は次の要素に進み、`break` はループを終え、`return` は関数を抜けます。`firstLong` は、純粋関数の中でこの `return` を使っています。

この三つは文であり、値を与えません。ループそのものも値を与えず、その働きのために実行されます。そのため、結果を持つ関数はループで終わることができません。結果は `firstLong` の `Nothing` のようにループの後ろに書きます。それがない場合は、GHC がループの `}` の位置で型を報告し、`curly diag` が結果をループの後ろに書くように示します。

最後の例のようにジェネレータを二つ持つループも、やはり一つのループです。`break` は内側の繰り返しだけでなく、その全体を終えます。`break` で内側のループだけを抜けたい場合は、二つの `for` 文を入れ子にして書いてください。

### `var` と `while`

`var` は変数を宣言し、`name = value` はその変数に代入します。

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

`collatz` と `stats` は純粋関数です。型に `IO` がなく、どこからでも呼び出せます。これが可能なのは、`var` がメモリセルではないからです。curly は、代入を、ブロックの残りの部分に対するその名前の新しい束縛に変換し、ループを、変数を引数とする関数に変換します。`collatz` を変換した結果は、Haskell のプログラマが手で書く再帰関数そのものであり、速さも同じです。

> *Haskell では：* `collatz` は、本質的には `go start 0` であり、`go` は `go n steps | n /= 1 = go (if even n then div n 2 else 3 * n + 1) (steps + 1) | otherwise = steps` と定義されます。

変数はメモリセルではないので、他の言語の変数にはない規則があります。10 章では、`try` のブロックについての規則がもう一つ加わります。

**変数はその関数に属します。** ラムダや末尾ブロックは、変数を読むことはできますが、代入することはできません。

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

これが、`forM_` や `when` よりも `for` や `if` を選ぶべき主な理由です。

**複合代入はありません。** 代入はそれ自体が一つの文であり、`+=` もインクリメントの `i++` もありません。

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

**最初の値が型を決めます。** 変数は宣言から最後まで一つの型を持ち、別の型の値の代入はエラーです。`var total = 0` の `0` のように最初の値が型を決めない場合は、最初の使用が型を決めます。意図を示すには、`var total: Double = 0` のように型を書いてください。

**その名前は使えなくなります。** 変数がスコープにあるあいだは、`let` でも `var` でも、その名前を再び定義することはできません。

ループの条件は、外の世界に問い合わせることもできます。`while` の条件の中で `?` を付けたアクションは、繰り返しのたびに、その前に実行されます。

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

`if` の条件の中では、アクションは選択の前に一度だけ実行されます。`for` の条件の中では、そこまで進んだ要素ごとに実行されます。条件がいくつもある `if` や `while` では、`?` を書けるのは最初の条件だけです。残りの条件は、それより前の条件が成り立つときにしか調べられないからです。

### リストを与えるループ

値が使われるループは、リストを与えます。本体の中の `yield e` は、そのリストに値を一つ加えます。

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

リストを与えるかどうかは、ループが置かれた場所によって決まります。`for` や `while` は、値が求められる場所でリストを与えます。`spread` のように `=` の後ろで関数の本体全体になっているとき、`let` や `var` の右辺にあるとき、そして `main` の最後の行で `sum` の引数になっているように、式の中にあるときです。これまでの節のように文であるループは、リストを与えません。

ループの 1 回の繰り返しでは、値を一つも加えないことも、一つだけ加えることも、いくつも加えることもできます。値は、加えられた順に並びます。`continue` は値を加えずに次へ進みます。`break` はループを終え、ループはそれまでに加えられた値を与えます。`digitsOf` は `#` のところで止まります。`let` の右辺にあるループは、それを囲むブロックの一部なので、`digitsOf` や `collatz` のように、そのブロックの変数に代入できます。そこでの `return` は関数を抜け、リストは他のものと一緒に捨てられます。

`spread`、`digitsOf`、`collatz` は純粋関数であり、そのループは `=` で書かれています。`greetAll` のループの本体は、繰り返しのたびにアクションを実行します。そのようなループは、リストをもたらすアクションであり、その結果は、他のアクションと同じように `?` で受け取ります。ループは丸括弧で囲みます。curly はこれを本体から読み取ります。式だけからなる文、または `?` があれば、そのループはアクションです。必要な `?` がないとエラーになり、アクションを実行しないループに `?` を付けてもエラーになります。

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

`yield` はループに属します。`if` や `match` の分岐の中にも、そのループの内側にある、文としてのループの中にも書けます。ラムダや末尾ブロックの中には書けません。代入が書けないのと同じ理由です。文であるループには、値を加える先のリストがありません。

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

ここでは、ループがブロックの最後の文になっていますが、それも文です。意図していたのは `fn evens(xs: [Int]): [Int] = for (let x in xs) { ... }` という関数です。このようなループの外では、`yield` は通常の名前です。このことは、その名前の関数を持つライブラリを使うときに意味を持ちます。

ループは、リスト全体を作り終えてからそれを与えます。8 章では、リスト内包表記 `[x * x | let x in xs, odd(x)]` と、`map` や `filter` のような関数を紹介します。本体が `yield` 一つだけになるなら、リスト内包表記のほうが短く書けます。ループは、文を持つ本体のためのものです。1 回の繰り返しでいくつもの値を加える、変数を使う、`break` する、アクションを実行する、といった場合です。

> *Haskell では：* リストは、ループの関数の引数がもう一つ増えたものです。値はその先頭に加えられ、最後に `reverse` されます。`greetAll` のループは、たいてい `forM` や `traverse` で書かれます。

### 何もしない分岐

`if` や `match` が文であるとき、分岐は空にできます。これは、一部の場合にしか関心のない `match` でよく使われます。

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

`{ }` が許されるのは、分岐の値が使われない場所だけです。アクションの最後の文や `let` の右辺のように値が使われる場所では、何もしない分岐は `pure(Unit)` です。

この章の文は、純粋関数でもアクションでも同じように使えます。違いは、ループの本体に何を書けるかです。アクションの中では、本体で他のアクションを実行できます。純粋関数には実行するものがないので、本体は定義、代入、`if`、`match`、ジャンプ、そして `yield` からなります。純粋なループは、その変数とそのリストについての計算です。多くのループは、ライブラリ関数（`sum`、`maximum`、`filter`、`any`）を使えば同じことを 1 行で書けます。読みやすいほうを使ってください。ループのほうが遅いということはありません。

## 8. コレクションと標準ライブラリ

GHC には一群のライブラリが付属しており、curly のプログラムはそれらを直接使います。この章では、ほとんどすべてのプログラムが必要とする部分をひととおり見ていきます。

### リスト

リストは、ふだん使いのシーケンスです。実体は連結リストなので、先頭への要素の追加と先頭からの走査は安価ですが、添字によるアクセスと末尾への追加はそうではありません。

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

- `[0, ...xs]` は、先頭に `0` を付けた `xs` です。パターンと同じ記法です。
- `[1 .. 5]` は範囲で、`[2, 4 .. 10]` は刻み幅のある範囲です。`..` の前後の空白は省かないでください。
- `[x * x | let x in xs, odd(x)]` はリスト内包表記で、`xs` の奇数の `x` それぞれについての式の値を並べたものです。`|` の後ろの部分は `for` のものと同じです。一つの式では足りないときは、7 章の `yield` を使うループが、文を持つ本体からリストを作ります。
- `foldl'` は、アキュムレータを使ってリストを左から一つの値に畳み込みます。変数が一つのループにあたります。アポストロフィのない `foldl` よりもこちらを使ってください。`foldl` は、計算を始める前に計算全体を遅延的に積み上げるので、長いリストではメモリを使い果たすことがあります。
- `xs !! 2` は添字によるアクセスです。これが頻繁に必要になるなら、リストは適切なコレクションではありません。

### マップと集合

`Data.Map` は辞書です。平衡木として実装された、順序付きのマップです。すべての値と同じく不変で、「挿入」は、構造の大部分を古いマップと共有する新しいマップを返します。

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

このインポートは、リスト用の名前（`filter`、`lookup`、`map`）と名前が衝突するライブラリを取り込むときの、通常の方法を示しています。`import Data.Map.Strict as Map` は、その名前を `Map.insert` などの形で、かつその形でのみ使えるようにします。波括弧は、修飾なしでも使える名前を追加します。ここでは型 `Map` を追加しており、シグネチャに `Map<String, Int>` と書けるようにしています。

検索の関数の例にもれず、`Map.lookup` は `Maybe` を返します。`Map.insertWith((+), w, 1, counts)` は 1 を挿入するか、すでにある値に 1 を加えます。マップに対する `for` は、`sum` や `fmap` と同じく、その値を見ます。キーも必要なら、`Map.toList` に対してループしてください。これは組をキーの順に返します。

マップと集合はパッケージ `containers` に属します。`ghc` でコンパイルする単一のファイルなら、何もしなくてもこのパッケージが見つかります。プロジェクトの場合は、cabal ファイルにその名前を書きます（11 章）。

### テキスト

`String` は便利ですが、無駄の多い型です。実際のプログラムでは、数文字程度に収まらないものにはすべて、パッケージ `text` の `Text` を使います。これを快適に行えるよう、プロジェクト単位で、文字列リテラルを `String` に固定しないと決めることができます。そのことは、ルートディレクトリのファイル `curly.toml` に書きます。

```toml
overloaded-strings = true
```

これは curly が持つただ一つの設定です。このチュートリアルの例のうち、この設定を必要とするものは、最初の行のコメントでそのことを示しています。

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

この設定を有効にすると、リテラルは、それが置かれた場所の求める型になります。`T.splitOn` に与えた `","` は、この関数が `Text` を求めるので `Text` になり、同じリテラルが `putStrLn` の引数であれば `String` になります。`Data.Text` の関数はリストの関数と同じ名前を持つので、接頭辞を付けてインポートします。`T.pack` と `T.unpack` は `String` との相互変換を行い、`Data.Text.IO` には `Text` 用の入出力があります。`describe` の中の `#{age}` は、`String` の中では `String` になるのと同じように、ここでは `Text` になります。`${}` だけで書くなら `${T.pack(show(age))}` となるところで、この形があるのはそのためです。

この設定には代償があります。特定の型を求めるものが何もない場所では、リテラルだけでは型が決まりません。`length("abc")` は曖昧であるとして拒否されます。`length` はどんなコレクションにも使えるからです。`T.length("abc")` と書くか、`length(("abc" : String))` のようにリテラルに型を与えてください。

### 関数を探す

ライブラリのドキュメントは [Hackage](https://hackage.haskell.org/package/base) にあり、Haskell の記法で書かれています。そこにあるシグネチャ `insertWith :: Ord k => (a -> a -> a) -> k -> a -> Map k a -> Map k a` は、curly では `Map.insertWith(f, key, value, map)` と呼び出す関数を表しています。引数は矢印で区切られ、最後の型が結果です。型引数は、curly なら `<>` を使うところを空白で区切って書かれ、`=>` の前にあるものが `where` 節にあたります。

## 9. 型クラス

`show` は、数値にも、文字列にも、リストにも、自分で定義した型にも使えます。`==` は多くの型を比較できますが、関数は比較できません。`sort` は、要素が順序を持つリストなら何でも整列します。これらのそれぞれの背後に型クラスがあります。型クラスとは、型が提供できる関数の集まりです。

クラスは Go や TypeScript のインターフェースに近く、Rust のトレイトにはさらに近いものです。ある型に対する実装はインスタンスと呼ばれ、型とは別のところに書きます。他人のライブラリの型に対しても書けます。また、オブジェクトはありません。クラスは型変数を制約するものであって、それ自体は型ではありません。

最もよく使われるクラスのインスタンスは、型に `deriving` と書いておけば GHC が書いてくれます。

| クラス | 提供するもの | |
|---|---|---|
| `Show` | `show` | 人が読むため、またデバッグのためのテキスト |
| `Eq` | `==`, `!=` | |
| `Ord` | `<`, `compare`, `max`, `sort` | コンストラクタは宣言された順に、フィールドは左から右へ順序付けられる |
| `Enum`, `Bounded` | `succ`, `[a .. b]`, `minBound`, `maxBound` | コンストラクタがフィールドを持たない型のためのもの |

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

### 自分でクラスを定義する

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

クラスは、その関数を型とともに列挙します。`describe` には本体があり、これは `describe` を定義しないインスタンスのためのデフォルトです。インスタンスは、一つの型に対してそれらの関数を与えます。引数の型をそこで繰り返す必要はありません。

`larger` は、図形である任意の二つの型に対して働き、どの `area` が呼び出されるかはコンパイル時に決まります。ここには「図形」という型はありません。リストに `Circle` と `Square` を一緒に入れることはできません。複数の形を持つ一つの型が欲しいときは、4 章のように複数のコンストラクタを持つ `data` 型を使うのが素直な方法で、通常はこれを選びます。クラスは、互いに無関係な型が共有する振る舞いのためのものです。

### 標準クラスのインスタンス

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

`Show` のインスタンスを手で書くと、型に独自のテキスト表現を与えられます。`Semigroup` は二つの値を結合する演算子 `<>` のクラスであり、`Monoid` はそれに単位元を加えます。この二つがそろうと、`mconcat` のようなライブラリ関数が `Money` に対して使えるようになります。文字列、リスト、`Text`、マップもモノイドであり、`<>` がそれらすべてを連結できるのはそのためです。`deriving newtype Num` は、内側にある `Double` の算術を `Metres` に与えます。これにより、メートルはメートルにだけ加算でき、他のものには加算できません。

クラスの中には、完全な型ではなく、`Maybe` やリストのようなコンテナについてのものがあり、みなさんはすでにそれらを使っています。`Functor` は、`fmap` で中身を変換できるコンテナのクラスです。`fmap` は、リストにも、`Maybe` にも、マップにも同じように使えます。`Foldable` は、順にたどることのできるコンテナのクラスです。`sum`、`length`、`elem`、そして `for` 文は、それらすべてに使えます。この仲間の三つ目が `Monad` で、`?` を持つブロックが使える型のクラスです。`IO` はその一つで、次の章ではさらに二つを使います。

## 10. エラー

失敗を扱う方法は三つあります。先に検討すべき順に挙げると、失敗について伝えることが何もないときの `Maybe`、伝えることがあるときの `Either`、そして外の世界の失敗のための例外です。

### `Maybe` と `Either` を順につなぐ

ブロックは `IO` のためだけのものではありません。`Either` を返す関数の中では、`let x = e?` は `Right` から値を取り出し、`e` が `Left` であれば、ブロック全体がその `Left` になります。`Maybe` でも同じで、最初の `Nothing` が結果になります。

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

`order` は例外を使うコードのように読めますが、どのように失敗しうるかを型が正確に示している純粋関数です。それぞれの `?` は、`Left` で止まるかもしれない地点です。`field("quantity", fields)?` は、そのフィールドがあればその文字列であり、なければ関数はそこで、`number` が呼び出される前に終わります。`quantities` では、それによってループも 2 回目の繰り返しで終わります。

これは Rust の `?` に似ていて、`Either` や `Maybe` のブロックの中では同じ働きをします。しかし、同じ演算子ではありません。curly の `?` は、そのブロックと同じ種類のアクションの結果を取り出すものであり、エラーについては何も知りません。curly に Rust の `?` はありません。`IO` のブロックの中で `Maybe` や `Either` の後ろに `?` を付けても、関数を抜けることはありません。型エラーになります。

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

同じ理由で、`user?.name` は JavaScript や Kotlin のオプショナルチェイニングではありません。アクション `user` の結果のフィールド `name` です。

末尾の `pure(x)` は結果を包みます。`Either` のブロックでは `Right(x)`、`Maybe` のブロックでは `Just(x)`、`IO` のブロックでは `x` をもたらすアクションです。`return` はこれまでと変わりません。関数の結果をそのままの形で与えるので、`return Left(...)` や `return Nothing` と書きます。

`readMaybe` は値を解析し、テキストがその値として読めなければ `Nothing` を返します。プログラムを止めてしまう `read` の代わりに、こちらを使ってください。

### 例外

アクションは、どの型にも表れない形で失敗することがあります。ファイルが存在しない、ネットワークが落ちている、といった場合です。このような失敗が例外です。例外は `IO` の中で送出し、捕捉します。そのための文が `try` です。`try` はブロックを実行し、ブロックが例外を送出すると、その例外の型を挙げている `catch` 節が後を引き継ぎます。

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

- `catch (e: IOException)` は、捕捉する例外の型を挙げます。型は省略できません。どの例外を捕捉するかを決めるのが型だからです。別の型の例外は `try` を素通りして、その関数を呼び出した側へ届きます。節はいくつ書いてもかまいません。当てはまる最初の節が実行されます。
- `catch (InsufficientFunds(missing))` は、パターンで例外を分解します。どの型のことかはコンストラクタからわかるので、型は書きません。
- `instance Exception<BankError>` は、`Show` インスタンスを持つ型を例外型にし、`throwIO` はその型の値を送出します。
- `try` には値があります。ブロックの値か、実行された節の値です。`left` は新しい残高か、節の `0` のどちらかになります。そのため、ブロックと節は同じ型のアクションで終わります。返す値のない節は、その代わりに `return` するか、例外をもう一度送出して抜けます。
- `withdraw` の `finally` ブロックは、`try` を抜けるときに必ず実行されます。ブロックの終わりに達したときも、`return` のときも、例外のときも、その例外が捕捉されてもされなくても同じです。`main` が拒否を知るより前に、帳簿は締められています。
- `catch (e: SomeException)` はすべてを捕捉します。プログラムの最も外側でだけ使い、それ以外の場所では使わないでください。

三つ目と四つ目の `try` は、遅延評価が働いている様子を示しています。`div(1, 0)` と `error("boom")` は、評価されたときに失敗する純粋な式です。`try` のブロックの値は、ブロックを抜ける前に評価されます。除算が内側で失敗し、その節が実行されるのはそのためです。ただし、評価されるのは最も外側のコンストラクタまでです。リストは、リストであるとわかった時点でもう値として成り立っています。`error` を含むリストは手つかずのまま `try` から出てきて、まったく問題なく長さがあります。`length` は要素を決して見ないからです。その要素が失敗するのはもっと後、`sum` がそれを必要としたときです。

その最後の部分では、`Control.Exception` の関数 `try` を使っています。この関数は、`try` 文とは別のものです。`try(action)` はアクションを実行し、`Either` を返します。例外を持つ `Left` か、結果を持つ `Right` です。ここではパターン `Left(ErrorCall(message))` が、どの例外のことかを示しています。変数で受けるなら `Left((e : IOException))` と書きます。結果を値として取っておきたいとき、リストに入れたいとき、他の誰かに渡したいときには関数を使い、失敗したらどうするかをその場で書くときには文を使ってください。`try(...)` と、後ろに何も続かない `try { ... }` は、常に関数です。文になるのは、`}` の後ろに `catch` か `finally` が続くときです。

節は、その前の `}` と同じ行で始まります。行頭の `catch` は、他のどこでもそうであるように、関数の名前です。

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

`try` のブロックにできないことが一つあります。外側の変数への代入です。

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

理由は 7 章で述べたとおりです。代入はメモリの書き換えではなく、コードの残りの部分に対する新しい値です。例外がブロックを途中で打ち切ると、その値を運ぶ「残り」がありません。節は、何の知らせもなく古い値を見ることになります。そこで curly は、間違いようのない書き方を求めます。`try` に値を返させるのです。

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

同じ理由で、ブロックの中の `yield` は、`try` の外側のループに値を加えられません。節の中では代入も `yield` もできます。それを取り消してしまうものが何もないからです。`try` の後のコードでも同じです。ブロックの途中で例外が起きても残っていなければならない状態、たとえばそこまでに読んだ行数は、`IORef`（12 章）に入れます。こちらはメモリです。`finally` ブロックは、外側の変数に代入することも、`return`、`break`、`continue` で抜けることもできません。抜けていく途中で実行されるものであって、行き先を決めるものではないからです。

この文は `IO` のためのものです。他の種類のブロックでは、GHC が、型の合わない `IO` アクションとして報告します。`Control.Exception` の `catch`、`handle`、`finally`、`bracket` は、`try(...)` と同じく関数です。何かを開いて確実に閉じるには、`bracket` を使います。

`error("message")` は、純粋なコードからプログラムを止めます。これは、プログラムが正しければ起こりえない状況のためのものです。起こりうる失敗については、`Maybe` か `Either` を返してください。

## 11. モジュールとプロジェクト

### モジュール

すべてのファイルは一つのモジュールです。`module Name` で始まるファイルはその名前のモジュールであり、パスは名前に対応します。モジュール `Bank.Account` はファイル `Bank/Account.curly` です。ヘッダのないファイルはモジュール `Main`、すなわち `main` を持つモジュールです。

モジュールの中のものは、前に `export` を付けないかぎり、他のモジュールからは見えません。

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

- `export fn` と `export let` は、関数または値をエクスポートします。`check` には `export` がないので、非公開です。
- `export data` は、型をそのコンストラクタとフィールドとともにエクスポートします。そのため、`Problem` のように、他のモジュールがその値を構築したり、マッチしたりできます。
- `export opaque data` は、型の名前だけをエクスポートします。他のモジュールは `Account` を保持し、このモジュールの関数に渡すことはできますが、構築することもフィールドを読むこともできません。モジュールは、口座の残高が負になることはないという不変条件を、自分の管理下に置き続けられます。
- `export type` は型シノニムを、`export class` はクラスをエクスポートします。インスタンスは常に見えます。
- `///` で始まるコメントは、その後ろの宣言のドキュメントになり、Haskell のドキュメントツールである Haddock に渡されます。`//` と `/* ... */` は通常のコメントです。

`deposit` では、`check(amount)` が `Either` のブロックの文として置かれています。それが `Left` であれば関数はその値で終わり、`Right(Unit)` であればブロックは先へ進みます。これらすべてを使うモジュールは次のとおりです。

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
| `import M` | `M` がエクスポートするすべての名前 |
| `import M { a, T(..), U }` | 関数 `a`、型 `T` とそのコンストラクタ、型 `U` のみ |
| `import M as N` | すべての名前。ただし `N.a` の形でのみ |
| `import M as N { T }` | 同上。加えて `T` は修飾なしでも使える |
| `import M hiding { a }` | `a` 以外のすべての名前 |

インポートは、ファイルの先頭、ヘッダの後ろに置きます。

### cabal を使ったプロジェクト

cabal は Haskell のビルドツールです。ライブラリを取得し、GHC を呼び出し、テストを実行します。プロジェクトは、`.cabal` ファイルを持つディレクトリです。上の二つのモジュールの場合は次のようになります。

```text
bank/
  bank.cabal
  cabal.project
  src/
    Main.curly
    Bank/
      Account.curly
```

`cabal.project` は `packages: .` の 1 行だけで、`bank.cabal` がプログラムを記述します。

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

cabal は curly について何も知りません。`gen` にある Haskell ファイルをコンパイルするだけで、そのファイルは `curly build` が `src` のファイルから書き出します。

```sh
curly build
cabal run bank
```

`curly build` は、1 章のときと同じく、変換したファイルを一つずつ報告し、プログラムは上に示したものを表示します。cabal ファイルで間違えてはならない点は次のとおりです。

- `hs-source-dirs` は `src` ではなく `gen` です。
- すべてのモジュールを列挙します。メインモジュールは拡張子 `.hs` を付けて `main-is` に、それ以外は `other-modules` に書きます。新しいモジュールを作ったら、項目を一つ追加します。
- `build-depends` には、プログラムがインポートしているパッケージの名前を書きます。`base` には `Prelude` と、`Data.List` や `Control.Exception` などのモジュールがあり、`containers` には `Data.Map` と `Data.Set` が、`text` には `Data.Text` が、`stm` には 12 章のトランザクションがあります。
- `-Wall` は警告を有効にします。その中には、`match` の分岐が欠けていることについての警告も含まれます。

この構成の落とし穴は、`gen` が最後に `curly build` を実行した時点の内容でしかないことです。`.curly` ファイルを編集して `cabal build` だけを実行すると、cabal は何の文句も言わずに古い変換結果をコンパイルします。作業中は、別のターミナルで `curly build --watch` を動かしたままにしておいてください。ファイルが保存されるたびに変換が行われます。

[examples/gen-dir](../../examples/gen-dir) はこの種類の完全なプロジェクトで、`Text` のための `curly.toml` も含まれています。

### もう一つの構成

1 章では二つ目の方法を示しました。拡張子は `.hs` で、`{-# OPTIONS_GHC -F -pgmF curly #-}` で始まり、中身は curly であるファイルです。プロジェクトをこのようなファイルで構成することもできます。その場合は `gen` がなく、古くなりうるものもありません。`hs-source-dirs` は `src` になり、プロジェクトをコンパイルするときには常に `curly` が `PATH` 上になければなりません。[examples/pgmf](../../examples/pgmf) はそのようなプロジェクトです。[tooling.md](../tooling.md#using-curly-in-a-cabal-project) では、cabal 自身が curly を実行する三つ目の構成も加えて、各構成を比較しています。

どの構成でも、curly のモジュールと通常の Haskell のモジュールは一つのプロジェクトに共存でき、互いにインポートできます。curly に記法のない Haskell の機能が必要になったときは、これが解決策になります。

## 12. 状態と並行性

純粋であるということは、プログラムが変化する状態を持てないという意味ではありません。状態の変更はアクションであり、変化しうるものはそのことを示す型を持つ、という意味です。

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

`IORef<Int>` は、`Int` を一つ保持する箱です。`newIORef`、`readIORef`、`writeIORef` はアクションであり、`modifyIORef'` は中身に関数を適用します。箱そのものは通常の値です。受け渡すことも、レコードに格納することも、ラムダでキャプチャすることもできます。`var` では与えられない状態をコールバックに持たせるには、この方法を使います。状態が関数呼び出しよりも長く生き続けなければならないとき、あるいはプログラムの複数の部分で共有されるときには、`IORef` を使ってください。一つの関数の中で累計を取るだけなら、`var` のほうが簡単で、関数を純粋なままにできます。また、`try` のブロックが例外で打ち切られたとき、それまでにブロックがしていたことを後のコードから見えるようにするのも `IORef` です。

### スレッドとトランザクション

`forkIO` は、新しいスレッドでアクションを開始します。GHC のスレッドは軽量で、プログラムは何千ものスレッドを持つことができます。複数のスレッドが共有状態を変更するとき、古典的な道具はロックであり、古典的な問題はロックの取り忘れとデッドロックです。GHC はもっとよいものを提供しています。ソフトウェアトランザクショナルメモリです。`TVar` は共有変数であり、`atomically` は、`TVar` の読み書きからなるブロックを一つのトランザクションとして実行します。他のスレッドからは、その効果のすべてが見えるか、まったく見えないかのどちらかです。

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

`transfer` は型 `STM<Bool>` を持ちます。これはトランザクションであり、純粋なブロックと `IO` のブロックに並ぶ三つ目の種類のブロックです。トランザクションは `TVar` を読み書きできますが、それ以外のことはできません。表示することも、ファイルに書くこともできず、型システムがそれを保証します。`atomically` は、トランザクションを `IO` のアクションに変えます。ここでは四つのスレッドが同時にお金を動かしていますが、1 セントも失われません。

`MVar` は、空であるか中身が入っているかのどちらかである箱で、空の箱から取り出そうとすると、別のスレッドが中身を入れるまで待ちます。各スレッドは終了したときに自分の番号を `done` に入れ、`main` は四回取り出します。これはスレッドを待つ最も簡単な方法です。

`IO` ではない関数の中に `return pure(False)` があることに注目してください。7 章の規則は一般的なものです。`return` は与えられた結果とともに関数を抜けます。そして `transfer` の結果はトランザクションです。`try` 文は、そのように一般的なものではありません。`IO` のためのものです。トランザクションには `orElse` があり、最初のトランザクションが先へ進めないときに別のトランザクションを続けられます。

## 13. ツール

`curly check FILE...` は、ファイルの診断を表示し、何も書き出しません。ディレクトリを渡すと、その下にある curly のソースをすべて調べます。保存のたびに実行できるほど高速です。

`curly build` は、11 章のとおり `src` を `gen` に変換します。`curly build --watch` は動き続け、ファイルが変更されるたびに変換します。`curly build --check` は何も書き出さず、`gen` が最新でなければ失敗します。CI のジョブに必要なのはこれです。

```text
gen/Main.hs: out of date (source src/Main.curly)
curly: gen is not up to date; run `curly build`
```

`curly fmt` はソーステキストを整形します。次のファイルが与えられると、

```text
fn   area(w:Double,h:Double):Double=w*h

let main:IO<Unit> =do{
  let sizes=[(1,2),(3,4)]
  print(map(((w,h))=>area(w,h),sizes))
}
```

`curly fmt messy.curly` は次を表示します。

```curly
fn area(w: Double, h: Double): Double = w * h

let main: IO<Unit> = do {
  let sizes = [(1, 2), (3, 4)]
  print(map(((w, h)) => area(w, h), sizes))
}
```

`curly fmt -w` は、ファイルやディレクトリ全体をその場で書き換え、`curly fmt --check` は、変更することになるファイルを列挙します。フォーマッタは空白を整え、改行には手を加えません。ただし、100 桁を超える行は折り返します。このチュートリアルの例はすべて、このフォーマッタで整形されています。

`curly diag -- COMMAND` は、たとえば `curly diag -- cabal build` のようにビルドコマンドを実行し、GHC のメッセージを二つの点で改善したうえで、その出力を表示します。型は `Maybe Int` ではなく `Maybe<Int>` のように curly の記法で表示され、多くの典型的な間違いには、`curly:` で始まり、何を書けばよいかを述べる行が追加されます。次の章でそのような行を示します。

`curly-lsp` は言語サーバです。エディタの中で、入力中に curly の診断を表示し、アウトラインを提供し、ファイル内で定義された名前を補完し、要求に応じて整形します。ファイルの保存時にビルドを実行し、GHC のメッセージをその場に表示することもできます。[editors/](../../editors/README.md) に、VS Code と Neovim の設定方法と、シンタックスハイライト用の文法があります。

どのコマンドも `--help` でオプションを表示します。また、[tooling.md](../tooling.md) がそのすべてを説明しています。

## 14. エラーメッセージの読み方

curly のプログラムの間違いは、二つのプログラムによって報告されます。curly は記法の誤りを見つけます。そのメッセージは構文の名前を挙げ、何を書けばよいかを述べるもので、すでにいくつか見てきました。名前と型に関することはすべて GHC が見つけます。GHC のメッセージは `.curly` ファイルの正しい位置を指しますが、文面は Haskell のプログラマに向けて書かれています。この章では、その読み方を示します。

名前の綴り間違いが最も単純な場合です。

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

位置の後ろには、メッセージのコード、メッセージ本体、そして問題の箇所の下に印を付けたソース行が続きます。コードは [errors.haskell.org](https://errors.haskell.org) で調べられます。

ほとんどのメッセージは、型が合わないことについてのものです。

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

「Expected」は周囲が必要としているもの、「actual」は印の付いた式が実際に持っているものです。`Double` に対する `/` は `Double` を必要としますが、`count` は `Int` です。「In the」で始まる行は、印の付いた式から外側へと順にたどっていきます。これらの行はプログラムを Haskell の記法で引用しており、そこでは呼び出しが丸括弧もカンマもなしで書かれます。見るべきなのは、その下のソース行です。修正は `total / fromIntegral(count)` です。

この章の残りのメッセージは、`curly diag` が表示する形で示します。文字列の `${}` の中に数値を書いた場合は次のとおりです。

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

GHC は間違いを GHC 自身の用語で説明するので、慣れるまでに少し時間がかかります。`[Char]` は `String` のことであり、`<>` は `${}` を含む文字列の各部分を連結するものです。`curly:` で始まる行は、同じことをソースの用語で述べています。

逆に、`#{}` の中に文字列を書いた場合は次のとおりです。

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

こちらは、メッセージ全体がソースの用語で書かれています。`show("Ada")` は引用符の付いたテキスト `"Ada"` であり、挨拶文には不要なものです。1 文字に対しても、また `overloaded-strings` を有効にしたプロジェクトでは `Text` に対しても、同じように報告されます。

`return` の後ろで、アクションが必要な場所にただの値がある場合は次のとおりです。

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

「No instance for `Num<IO<Int>>`」は、`IO<Int>` が必要な場所に数値リテラルがあることを伝える GHC 流の言い方です。GHC は `0` をアクションとして読む方法を探しましたが、見つかりませんでした。「No instance for」で始まるメッセージは、関数が必要とする何かを型が欠いていることを意味します。同じ間違いがブロックの末尾にある場合、つまり最後の行が `pure(n * 2)` ではなく `n * 2` である場合は、`IO<Int>` と `Int` の不一致として報告され、専用のヒントが付きます。

引数が足りない呼び出しは、その結果が使われる場所で報告されます。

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

`print` には何の問題もありません。その引数が関数、つまり二つ目の引数を待っている `add` であり、関数は表示できないのです。関数についてのものではないはずのメッセージに `->` を含む型があれば、それは引数が足りないことを意味します。一つの組を取る関数 `((a, b)) => ...` が必要な場所にラムダ `(a, b) => ...` を書いた場合も同様です。

インスタンスを欠いた自分の型でも、同じ種類のメッセージが出ます。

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

対処は、`Shape` の宣言に `deriving Show` を書くことです。

一般的な助言を二つ挙げます。まず、最初のエラーを最初に読んでください。後のエラーは、多くの場合その結果として生じたものです。そして、メッセージの意味がわからないときは、関係する関数に型を書いてください。型のない関数の中のエラーは、その関数が使われる場所で報告され、間違いのある場所から遠く離れていることがよくあります。

## 15. もう少し大きなプログラム

このプログラムは、1 行に 1 リクエストが記録された Web サーバのログを読み、パスごとの集計値の表を表示します。このチュートリアルで扱ったことの大半を使っています。データ型とレコード、`Either` と `let ... else` による解析、インスタンス、マップ、純粋関数の中で変数を使うループ、そして読むべきファイルがないときに `try` で組み込みのデータに切り替える `main` です。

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

読むときに注目してほしい点をいくつか挙げます。

- 解析の関数は純粋で、`Either` を返します。`parseRequest` は、途中で抜ける三つの方法を組み合わせています。パターンに対する `let ... else`、それ自体が失敗しうる関数に対する `?`、そして `return` を伴う `if` です。
- `parseLog` は、一つのループで二つのリストを集めます。`yield` を使うループが与えるリストは一つなので、それより一つ多いことになります。リストでは安価な先頭への追加を行い、最後に逆順にしています。`zip([(1 : Int) ..], ...)` は、無限リストを使って行に番号を付けます。
- `Stats` は `Semigroup` なので、`Map.insertWith((<>), ...)` は、一つのリクエストの数値を、すでに表にある数値と結合できます。
- `cell . show` は二つの関数を合成します。先に `show`、次に `cell` です。
- アクションは `main` だけです。ファイルを読み、行を表示するのはそこです。何かを判断する部分はすべて純粋で、ファイルなしでテストできます。
- 最後の `if` は、`main` を途中で抜けます。7 章で説明したとおり、`return putStrLn(...)` はアクションを結果として与えます。

## 16. curly にないものと、よくある落とし穴

他の言語の習慣のうち curly では通用しないものを、それぞれ何を書けばよいかとともに挙げます。3 列目の名前は、それを報告するルールです。

| 書いてしまいがちなもの | curly では | |
|---|---|---|
| `f x y` | `f(x, y)` | `syntax/juxtaposition` |
| `c ? a : b` | `if (c) a else b` | `syntax/ternary` |
| `x += 1` | `x = x + 1`（`var` に対して） | `syntax/compound-assignment` |
| `x := 1` | `let x = 1`、`var` への代入は `x = 1` | `syntax/walrus` |
| `if (a, b,) { ... }` | `if (a, b) { ... }` | `syntax/trailing-comma` |
| ループの中の `out.push(x)` | `let out = for (...) { ... }` の中の `yield x` | |
| `yield - x` | `yield -x` | `syntax/yield-operator` |
| `!done`, `a !== b` | `not(done)`, `a != b` | |
| `"a" + "b"`, `'text'` | `"a" ++ "b"`, `"text"` | GHC が報告 |
| 数値に対する `"n = ${n}"` | `"n = #{n}"` | GHC が報告 |
| 文字列に対する `"hi #{name}"` | `"hi ${name}"` | GHC が報告 |
| `"${x:5.2f}"` | `"${showFFloat(Just(2), x, "")}"`（`Numeric` の関数） | `syntax/interpolation-format` |
| `xs.map(f)`, `s.length` | `map(f, xs)`, `length(s)` | GHC が報告 |
| `{ name: "x", age: 1 }` | `Person { name = "x", age = 1 }`、またはタプル | `syntax/object-literal` |
| `null` | `Maybe` の `Nothing` | |
| アクションの中の `return x` | `return pure(x)` | GHC が報告 |
| `let x = x + 1` | 新しい名前、または `var` | `lint/shadowing-let` |
| `fn main() { ... }` | `let main: IO<Unit> = do { ... }` | `syntax/no-parameters` |
| `getLine()`、`() => e` | `getLine`、`e` | `syntax/empty-arguments` |
| `IO<()>`, `pure(())` | `IO<Unit>`, `pure(Unit)` | `syntax/unit` |
| `let line = getLine` | `let line = getLine?` | GHC が報告 |
| `let line <- getLine` | `let line = getLine?` | `syntax/bind-arrow` |
| `putStrLn(getLine)` | `putStrLn(getLine?)` | GHC が報告 |
| `ok && check(x)?` | `check(x)?` を使う箇所を `if (ok) { ... }` で囲む | `syntax/bind-mark-short-circuit` |
| `IO` の中で `Either` や `Maybe` に付けた `parse(s)?`、`Maybe` に対する `user?.name` | `match`、または `let ... else` | GHC が報告 |
| 結果が `Int` の関数の中の `readFile(p)?` | 関数にアクションの型 `IO<Int>` を与える | `syntax/bind-mark-pure` |
| `n = if (x < 0) continue else x` | `if (x < 0) { continue }` の後に `n = x` | `syntax/misplaced-jump` |
| 結果を持つ関数をループで終える | ループの後の行に結果を書く | GHC が報告（`hint/loop-end`） |
| `a -b`, `a<b` | `a - b`, `a < b` | `syntax/prefix-minus-after-operand`, `syntax/angle-in-expression` |
| 単独の行に置いた `{` | 前の行の末尾に置いた `{` | `syntax/brace-on-new-line` |
| `catch (e) { ... }` | `catch (e: IOException) { ... }` | `syntax/catch-type` |
| `}` の次の行に置いた `catch (...) {` | `} catch (...) {` | `syntax/clause-on-new-line` |
| `try { }` の中の `total = ...` | `let v = (try { ... } catch ...)?` の後に `total = v` | `syntax/outer-variable` |
| `x: int` | `x: Int` | `lint/lowercase-type` |
| 組に対する `(a, b) => ...` | `((a, b)) => ...` | GHC が報告 |
| `-- comment` | `// comment` | `lex/dash-comment` |

プログラムとして意味を持ってしまうために、どのルールでも検出できない落とし穴があります。

- 名前だけではアクションは実行されません。アクションが実行されるのは、ブロックの文であるとき、または後ろに `?` が付いているときです（6 章）。
- 文の中の `?` はすべて、その文の前に、左から右へアクションを実行します。右辺をいつも見るとは限らないライブラリの演算子であっても、そこにある `?` を止めることはありません（6 章）。
- 末尾ブロックの中の `return` は、そのブロックを終えるのであって、周囲の関数を終えるのではありません。関数を抜けたいところでは `if` と `for` を使ってください（7 章）。
- ジェネレータを二つ持つ `for` の中の `break` は、ループ全体を終えます（7 章）。
- `var` には、ラムダや末尾ブロックから代入することができません。また、`var` は最初の値の型を保ち続けます（7 章）。
- リストを与えるのは、値が使われるループだけです。文であるループの中では、`yield(x)` はその名前の関数の呼び出しです（7 章）。
- 二つのレコード型が共有するフィールドに対する更新 `{ ...r, name = x }` は曖昧です（5 章）。
- 値は必要になったときに計算されます。純粋な値の中の例外は、その値が使われた場所で現れます。`try` の値がその内側で評価されるのは最も外側のコンストラクタまでなので、リストの要素が失敗するのはもっと後です。関数の `try` では、そこまで評価するのにも `evaluate` が必要です（10 章）。
- `catch (e: SomeException)` はすべてを捕捉します。スレッドを外から止めるための例外も捕捉してしまいます。想定している型を挙げてください（10 章）。
- `x |> f(a)` は `x` を最後に置きます。`n |> div(2)` は `div(2, n)` です（3 章）。
- `#{x}` は `show(x)` そのものであり、それ以外のことはしません。数値 0.01 は `1.0e-2` と表示され、リストや `Just` の中の文字列には引用符が付いたままです（2 章）。
- `i++` はありません。`++` は二つのリストを連結するもので、行末にあると次の行を右辺として取ります。
- `(` または前置の `-` で始まる行は新しい文を始め、二項演算子、`.field`、`|>`、`else` で始まる行は前の行の続きになります。呼び出しの `(` は関数と同じ行に置いてください。

意図的に備えていないものは次のとおりです。継承を持つクラス、メソッドと `this`、引数の個数によるオーバーロード、デフォルト引数と名前付き引数、`null`、暗黙の変換、ファイルのトップレベルの文、そして純粋関数からエラーを報告する通常の手段としての例外です。

## 17. 次に読むもの

- [language.md](../language.md) はリファレンスです。すべての構文を、それが表す Haskell とともに載せています。このチュートリアルが省いたことも扱っており、たとえば独自の演算子、正格フィールド、独自の型を持つコンストラクタ、型族、属性、外部関数、Template Haskell があります。最後の節は、Haskell から来た読者のための一覧です。
- [tooling.md](../tooling.md) は、ツールを詳しく説明しています。プロジェクトの構成、lint ルールとその切り替え方、位置の対応付けの仕組み、`curly diag` のヒント、そして言語サーバです。
- [examples/](../../examples) には四つの小さなプロジェクトがあります。11 章の二つの構成と、cabal 自身が curly を実行する二つです。
- ライブラリと、その背後にある考え方（遅延評価、型クラス、モナド）については、Haskell 向けに書かれた資料が、その記法さえ読めれば、そのまま curly にも当てはまります。[language.md](../language.md#at-a-glance) の冒頭にある表が、そのための対訳表です。
