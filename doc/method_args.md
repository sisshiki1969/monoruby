# メソッド引数の処理

## pos_num

位置仮引数の数。req の他に optional, rest 引数を含み、子引数（分割代入で用いられる仮引数）は含まない。

ex. def f(a,(b,c),d,e=42,f:100) => pos_num = 4

## Caller

- 位置引数を callee のフレームにコピー（あふれた引数はメソッド呼び出しの場合は rest に集める）
  - splat 引数を展開
  - callerにkeyword 引数・hash splat引数があり、かつcalleeにkeyword 仮引数・keyword rest仮引数がない場合、渡されるkeyword 引数をHashオブジェクトとし、１個の位置引数として引き渡す。
  - callee がブロックかつ必須仮引数＋rest仮引数が複数の場合、もし引数が１個の Array なら展開する（下の「ブロックへの値 1 個の受け渡し」）。
  - 余ったreqは nil 、余ったoptは None で埋める
  - 位置引数の個数をチェックして不正ならエラーを返す
- keyword・hash splat 引数の割り当て
- 余った keyword 引数を keyword rest 仮引数に集める

## ブロックへの値 1 個の受け渡し

位置仮引数が 2 個以上あるブロック（`FuncInfo::single_arg_expand`）に値を 1 個だけ渡すとき（`yield x`、`proc.call(x)`）、束縛は `x` だけで決まる。

| `x` | 束縛 |
|---|---|
| Array（サブクラスを含む） | 要素を展開する |
| `to_ary` に応答するオブジェクト | `to_ary` を呼び、Array なら展開、nil ならそのまま、それ以外は TypeError |
| それ以外 | 最初の仮引数に `x`、残りは nil / 既定値 / 空の rest |

ほとんどの値は 3 行目にあたる。「このクラスのインスタンスは `to_ary` で変換されない」は `Store::no_conversion(class, :to_ary, class_version)` が答える（`to_ary` が無く、`respond_to?` / `respond_to_missing?` / `method_missing` が組み込みのまま。クラスバージョンごとにメモされる）。Ruby を実行する必要があるのは 2 行目だけなので、1 行目と 3 行目は汎用の束縛処理を通さない。

- **ランタイム**（`codegen/runtime/args.rs` の `bind_lone_block_arg`）: 呼び出し側の `set_callee_frame_arguments` と、Rust から呼ぶ側の `invoker_arguments_inner` が、キーワードの無い呼び出しについて最初に試す。インタプリタ、`Proc#call`、Rust で書かれたイテレータがここを通る。
- **JIT、`x` のクラスが分かっている場合**（`JitContext::yield_lone_arg`）: `yield x` の呼び出しサイトには、展開しない印（`CallSiteInfo::no_expand`）の付いた双子のサイト（`CallSiteInfo::yield_scalar`）がある。クラスが変換されないと分かれば双子のサイトでコンパイルする。`Store::is_simple_call` が真になるので、引数の直接コピー、ブロックのフレームなし化、ブロック側への型の受け渡しがそのまま効く。
- **JIT、`x` のクラスが分からない場合**（`AsmInst::YieldArrayExpand`）: 実行時に、Array なら要素をインラインで展開し、それ以外は `runtime::yield_arg_is_scalar`（メモを引くだけ）に尋ねて、変換されないクラスなら最初の仮引数に書く。即値の 6 クラス（Integer、Float、Symbol、nil、true、false）がどれも変換されないことをコンパイル時に確認できたときは、即値は尋ねずに書く（`imm_scalar`）。必須仮引数だけのブロックが対象で、それ以外は汎用の束縛処理（上のランタイムの近道を含む）に進む。

JIT の 2 つは「クラスが変換されない」という前提をコードに焼き込むので、`no_conversion` が見た 4 つのメソッド解決を `JitContext::assume_no_conversion` で記録し、クラスバージョンのガードを置く。あとから `to_ary` や `method_missing` が定義されると、サルベージ（`doc/jit_invalidation.md` §3）がその解決を問い直して再コンパイルになる。オブジェクトが特異クラスを得る場合は `doc/singleton_class_facts.md` の仕組みがクラスの証明ごと取り消す。

## Callee側の処理

### prologue での処理 (InitMethod)

- スタックの調整
- 一時変数スロットを nil で初期化。

### bytecode での処理 (bytecode.rs/compile_func())

- 分割代入がある場合は分割されるスロットを再帰的に展開（余った子引数は nil で埋める）

```text
        +--------------+
        |   +----------+----+
  a , ( b , c ) , d    |    |
  |     |   |     |    |    |
  v     +-+-+     v    v    v
  0       1       2    3    4

```

- opt引数がある場合は実引数が引き渡されていなければ初期化

```text
               <------pos_num------>
               <---reqopt_num---->
               <-req_num->
               +---------+-------+-+----+-+-----+-
               |   req   |  opt  |r| kw |b|decon|
               +---------+-------+-+----+-+-----+-
               +---------+-------+---+-----
ARG >= pos_num |         ARG         |
               +---------+-------+---+-----
               |         |       |  /
               +---------+-------+-+--------
               |   req   |  opt  |r|  
               +---------+-------+-+--------

               +---------+--+----+-+--------
req_num <= ARG |     ARG    | 0  | |  
               +---------+--+----+-+--------
               +---------+--+----+=+--------
ARG < req_num  | ARG |nil|   0   | |  
               +---------+--+----+-+--------
```
