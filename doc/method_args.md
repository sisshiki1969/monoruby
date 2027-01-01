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

## インタプリタの呼び出しでの束縛

インタプリタ（x86-64 は `vm_send` / `vm_yield` の `vm_call`、aarch64 は `a64_op_send` / `a64_op_yield`）は、引数を次の 3 か所のどれかで束縛する。上のものほど安い。

1. **その場でのコピー**。呼び出しサイトが位置引数だけを渡し（`SendSimple` / `SuperSimple` / `YieldSimple`：キーワード、splat、ブロックリテラル、`&arg` が無い）、呼び出し先が必須仮引数だけを持ち（`Meta::is_simple`）、個数が一致するとき。
2. **2 つ目のインライン束縛**（`JitModule::vm_bind_args`、ハンドラから `call` / `bl` で呼ぶ共有サブルーチン）。1 と同じ種類のサイトで、呼び出し先が次のどちらかのとき。
   - 省略可能仮引数、既定値のあるキーワード仮引数、`&block` 仮引数を持つメソッドまたはネイティブ関数（rest・post・必須キーワード・`**rest`・`**nil` が無いもの。`FuncData::inl_min` が必須仮引数の個数、対象外の関数では `u16::MAX`）。渡された値をコピーし、その後ろの省略可能仮引数とキーワード仮引数のスロット（`FuncData::inl_fill` まで）を `None` にする。`None` は呼び出し先の prologue（ネイティブ関数では引数の読み出し）が「渡されなかった」と読む値である。`&block` のスロットは prologue が自分で初期化する。
   - 必須仮引数だけのブロックに、仮引数と違う個数の値を渡すとき。入る分だけコピーし、残りの仮引数を nil にする。値 1 個を仮引数 2 個以上のブロックに渡す場合は、Array なら展開するのでここでは扱わない。
3. **ランタイム**（`runtime::vm_handle_arguments` → `args::set_frame_arguments`）。その先頭に近道が 2 つある。どちらも splat と `**hash` の無いサイトが対象で、変換・展開・問い合わせが要らないので値をそのままスロットに書く。
   - 位置引数だけのサイト（`CallSiteInfo::positional_only`）: `fill_positional_args` のあと、キーワード仮引数を未設定にする（`handle_keyword_simple`）。ブロックリテラルつきの呼び出し（`a.each { }` は `SendSimple` にならない）や rest 仮引数を持つ呼び出し先がここを通る。
   - 位置引数とリテラルの `k: v` だけのサイト（`CallSiteInfo::literal_keywords`）: `bind_literal_keywords` が呼び出し先のキーワード仮引数ごとにサイトのキーワードを探して書く。仮引数に無いキーワードは `**rest` があれば Hash に集め、無ければ一般の経路に戻して「unknown keyword」を作らせる。

   どちらにも当てはまらない呼び出し（splat、`**hash`、`...` の転送、`**nil` の呼び出し先、`ruby2_keywords` の呼び出し先にキーワードを渡すもの、値 1 個を展開しうるブロック）は `set_callee_frame_arguments` に進む。

JIT がコンパイルしたコードの呼び出しは、この節の 1・2 を通らない（コンパイル時に束縛を決める）。実行時に解決する汎用の呼び出しだけが 3 を通る。

例外は、ブロックが分からないままコンパイルされた `yield`（汎用の `yield`、`AsmInst::Yield`。メソッドやループのユニットのルートフレームの `yield`）で、位置引数だけを 8 個まで渡すサイトはインタプリタと同じ順に束縛する（x86-64 は `gen_yield`、aarch64 は `emit_yield`）。

- 必須仮引数だけのブロックに同じ個数の値: その場でコピーする（1 と同じ）。
- 必須仮引数だけのブロックに違う個数の値: 仮引数の無いブロック（`n.times do .. end`）には何も書かない。それ以外は `vm_bind_args` を呼ぶ（2 の後半と同じ）。値 1 個を仮引数 2 個以上のブロックに渡す場合は `vm_bind_args` を呼ばずにランタイムへ進む。
- それ以外（省略可能・rest・キーワード仮引数のあるブロック、個数の合わない lambda）: ランタイム（`jit_handle_arguments_no_block_for_yield`）。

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
- **JIT、`x` のクラスが分からない場合**（`AsmInst::YieldArrayExpand`）: 実行時に、Array なら要素をインラインで展開し、それ以外は `runtime::yield_arg_is_scalar`（メモを引くだけ）に尋ねて、変換されないクラスなら最初の仮引数に書く。即値の 6 クラス（Integer、Float、Symbol、nil、true、false）がどれも変換されないことをコンパイル時に確認できたときは、即値は尋ねずに書く（`imm_scalar`）。対象は位置仮引数だけのブロック（キーワードを受け取らないもの）で、展開しない値の束縛はコンパイル時に決まる（`YieldFrameFill`: 値の入る仮引数、nil にする必須・post 仮引数、未設定のままにする省略可能仮引数、空の Array を作る rest 仮引数）。Array の要素は先頭の仮引数から順に入れ、足りない必須仮引数は nil、省略可能仮引数は未設定、余りは rest の Array にする（`SpreadFill`。rest が無ければ捨てる。`|a,|` の暗黙の rest も捨てるだけで、Array は作らない）。post 仮引数のあるブロックへの Array だけは汎用の束縛処理（上のランタイムの近道を含む）に進む。

### splat のある `yield`

`yield(*v)` の値の個数は `v` を展開して初めて決まり、1 個だけになれば上の規則が適用される（`yield(*[x])` は `yield x` と同じ）。

- **ランタイム**（`bind_splat_args`）: `set_callee_frame_arguments` が、キーワードの無い splat つきの呼び出しを、キーワードを受け取らない呼び出し先について最初に試す。splat が 1 個だけなら Array のバッファからそのまま束縛する。Array でない splat 対象、`ruby2_keywords` の Hash で終わる並び、`to_ary` を尋ねる必要のある 1 個の値は一般の経路に残す。メソッド呼び出し（`f(*a)`）もここを通る。
- **JIT、ブロックがコンパイル時に分かっている場合**: `YieldArrayExpand` を splat の対象に使う（`method_call::yield_fill`）。splat は最後の引数で 1 個だけ、キーワード無しが条件で、手前に普通の引数があってよい（`yield(x, *v)`）。対象が Array で、最後の要素が `ruby2_keywords` の Hash でなければ、手前の引数に続けて要素をそのまま並べる。ブロックが 1 個の値を展開するもの（`{ |a, b| }`）で、値が全部で 1 個になるとき（`yield(*v)` の要素が 1 個、`yield(x, *v)` の `v` が空）だけは、その値を「1 個の値」として上の経路に流す（後者で `x` が Array のときはランタイム）。
- **JIT、ブロックが分からない場合**（汎用の `yield`、`AsmInst::Yield::splat`）: 引数が `*v` だけのとき、ブロックが必須仮引数だけで `v` の要素数がその個数に等しく、最後の要素が `ruby2_keywords` の Hash でなければ、要素を機械語でコピーする。必須仮引数だけのブロックに同じ個数の値を渡すなら展開は起きない（1 個の値は 1 個の仮引数に入る）ので、`to_ary` を尋ねる場面は無い。それ以外は `jit_handle_arguments_no_block` に進む。 `f.call(*v)` も `Proc#call` が汎用の `yield` としてコンパイルされる（`doc/block_call.md`）ので同じ経路を通り、lambda は個数が一致したときだけコピーされる（一致しなければ汎用の束縛が ArgumentError を出す）。

### ブロックがフレームなしで走る場合

上の JIT の経路はどれもブロックのフレームを作る。ブロックの本体がフレームを必要としないとき（`compile/frameless_call.rs`）は、単純な呼び出しでなくても、引数の展開だけが理由ならフレームなしで走らせる（`frameless_call::yield_expand_eligible`）。対象は必須仮引数だけのブロックへの次の 4 つで、ブロックの窓にある仮引数のスロットを `AsmInst::YieldExpandWindow` が直接埋める（`YieldFill`）。

| `yield` | ブロック | 埋め方 |
|---|---|---|
| `yield x` | `{ \|a, b\| }` | Array なら要素（足りない分は nil、余りは捨てる）。変換されないクラスの値なら最初の仮引数に書き、残りは nil |
| `yield(*xs)` | `{ \|a, b\| }` | `xs` の要素が 1 個ならその要素を上と同じに扱い、それ以外の個数なら要素をそのまま並べる |
| `yield(*xs)` | `{ \|a\| }`、`{ }` | 要素をそのまま並べる |
| `yield(x, *xs)` | どちらも | `x` に続けて要素を並べる。`xs` が空で、ブロックが `{ \|a, b\| }` なら、`x` を 1 行目と同じに扱う（`x` が Array なら出口） |

窓にはランタイムへ渡すフレームが無いので、インラインで決められないもの（`to_ary` を尋ねる必要のある値、Array でない splat 対象、`ruby2_keywords` の Hash で終わる Array の splat）は、`yield` に何も手を付けないうちにインタプリタへ抜けて、インタプリタが `yield` を実行する。この出口はサイトに印を付け（`RecompileReason::ImpureHelper`。出口が 50 回使われると再コンパイルされる）、印の付いたサイトは次のコンパイルからフレームつきのブロック（上の `YieldArrayExpand`）に戻る。印は `yield` のあるバイトコードに付くので、組み込みのイテレータ（`Array#each` など）の `yield` は、そういう値が一度通ると、どの呼び出し元からもフレームつきになる。

`yield(*xs)` や `yield(x, *xs)` だけが理由でフレームなしになれないメソッドも同じ扱いで、splat の `to_a`（`TraceIr::ToA`）を「Array ならそのまま、それ以外は同じ出口」としてコンパイルする。

1 回の `yield` あたりの命令数（x86-64）は、`yield(*a)` を `{ |x, y| }` へが 190 → 61、`yield(a)`（`a` は Array）を `{ |x, y| }` へが 171 → 52、`PAIRS.each { |a, b| }` が 98 → 54、`yield(*a)` を `{ |x| }` へが 187 → 53、`yield(x, *a)` を `{ |x, y| }` へが 699 → 57。フレームつきのブロックでは、`yield(*a)` を `{ |x, *r| }` へが 733 → 373、`PAIRS.each { |a,| }` が 634 → 95。

JIT の経路は「クラスが変換されない」という前提をコードに焼き込むので、`no_conversion` が見た 4 つのメソッド解決を `JitContext::assume_no_conversion` で記録し、クラスバージョンのガードを置く。あとから `to_ary` や `method_missing` が定義されると、サルベージ（`doc/jit_invalidation.md` §3）がその解決を問い直して再コンパイルになる。オブジェクトが特異クラスを得る場合は `doc/singleton_class_facts.md` の仕組みがクラスの証明ごと取り消す。

### 末尾が splat のメソッド呼び出し

`g(*v)`、`g(x, *v)`、転送の `g(...)`、暗黙の `super` のように、最後の位置引数が splat でキーワードを渡さない呼び出しは、呼び出し先に post 仮引数が無ければ JIT が機械語で束縛する（`AsmInst::SetArgumentsForwarded`、配置は `FuncInfo::splat_layout`）。`v` が Array で、その要素数を呼び出し先が受け取れ（必須仮引数の数以上、`*rest` が無ければ必須 + 省略可能の数以下）、最後の要素が `ruby2_keywords` の Hash でないとき、要素を必須・省略可能の仮引数へコピーし、届かなかった省略可能仮引数は未設定のまま残し（デフォルト式は呼び出し先の prologue が実行する）、余りを `*rest` の Array にする。キーワード仮引数（必須のものが無いこと）は未設定、`**kwrest` は nil になる。ネイティブメソッドも同じフレームの規約なので対象になる。それ以外（Array でない対象、受け取れない要素数、フラグつきの Hash）はランタイムの束縛に進む。`g(*v, **h)` のように splat のあとに `**h` が 1 個だけ続く呼び出しも、`h` が nil か空の Hash である間は同じ束縛に乗る（`h` に中身があればランタイムの束縛）。詳細は `doc/arg_forwarding_jit.md` §3.1。

`def f(*a, **k, &b) = g(*a, **k, &b)` のように `*rest` と `**kwrest`（と `&blk`）を受けてそのまま渡すだけのメソッドは、構文の段階で `def f(...) = g(...)` と同じバイトコードになり（`parser/prism_backend/delegator.rs`）、上の束縛に乗る。`parameters` と `arity` は書かれたとおりのまま。詳細は `doc/arg_forwarding_jit.md` §3.8。

転送側の呼び出しがキーワードを自分で渡す場合（`def m(*a, k: 1) = super` の暗黙の `super` は `k:` を渡す）だけは転送用のヘルパー（`jit_forwarded_set_arguments`）が束縛する。`g(...)` が必ず持つ `**kwrest` のレジスタはこれに当たらない（機械語側のガードが nil かどうかを見る）ので、判定は「リテラルのキーワード引数があるか」（`kw_args()`）で行う。キーワード窓の大きさ（`kw_len()`）で判定すると、インライン化されない `g(...)` がすべてヘルパーに回る（#2853）。

### `send(:name, *args)` / `send(name, *args, &blk)`

`send` / `__send__` の呼び出しは、名前より後ろが「通常の位置引数、そのあとに splat が高々 1 個（末尾）、ブロック引数があってもよい、キーワードなし」の形（`CallSiteInfo::send_twin_shape`）なら、JIT が呼び出し先そのものの呼び出しとしてコンパイルする。名前がリテラルの Symbol ならバイトコード生成時に、変数ならインタプリタがその呼び出しで見た名前ごとに、名前を除いた引数を持つ「双子」の呼び出しサイトを用意しておき（`CallSiteInfo::send_direct`、`Store::note_symbol_send`）、JIT は `send` が組み込みのままであることを確かめたうえで双子のほうをコンパイルする。双子は末尾 splat つきの普通の呼び出しサイトなので、Array は上の経路で機械語のまま束縛される。`def method_missing(name, *args, &blk) = @target.send(name, *args, &blk)` のような委譲がこの形になる。リテラルのブロックつき、キーワードつき、名前自体が splat に含まれる `send(*args)`、`public_send` は対象外で、組み込みの `send` を呼ぶ。

`def m(name, ...) = @target.send(name, ...)` の `send`（`def m(name, *a, **k, &b) = @target.send(name, *a, **k, &b)` と書いた委譲も同じバイトコードになる）も対象で、双子は転送の呼び出し `target(...)` になる（`Store::new_send_twin`）。転送される rest が双子の splat、`send` が持つ `**kwrest` のレジスタ（位置引数の外にあり、双子と共有する）が双子のキーワード窓で、ブロックも同じものを渡す。束縛は上の転送の経路なので、キーワードが実際に渡された呼び出しは機械語側のガードからヘルパーに回る。名前が rest に含まれる `send(...)` は対象外。

### `method_missing` で応答する呼び出し

`o.foo(1)` の `foo` がレシーバのクラスに無く、Ruby で書かれた `method_missing` が応答する呼び出しは、JIT が `method_missing(:foo, 1)` の普通の呼び出しとしてコンパイルする（`JitContext::compile_method_missing`）。インタプリタがその呼び出しを `method_missing` に回したときに双子の呼び出しサイトを用意しておき（`CallSiteInfo::missing_twin`、`Store::note_method_missing`）、JIT は双子のほうをコンパイルする。インライン化、`*rest` の Array の省略、名前の定数畳み込み（本体の `@target.send(name, *args)` が `send` の双子に乗る）は、名前で呼んだときと同じように効く。

双子の引数は先頭に名前が 1 個増えるが、引数のレジスタの手前に空きは無い（レシーバか呼び出し元のローカル変数が入っている）。そこで双子は手前のレジスタを「第 1 引数の位置」として数え、実際に渡す値は定数の Symbol だと `CallSiteInfo::lead` に書いておく。引数を束縛する側は、レジスタを読む前に `lead_at` を見て定数を渡す（`AbstractFrame::arg_mode`、`fetch_arg_for_callee`、`LinkMode::from_caller`、`fill_window`）。残りの引数の位置と引数の個数は、数え方を変えずにそのまま正しい。

`method_missing` の本体が `super` で既定の `BasicObject#method_missing` に進むと、元の呼び出しの書き方（`foo`、`foo()`、`o.foo`）で例外のクラスとメッセージが変わる。インタプリタが `Executor::set_method_missing_call` で残すこの情報は、コンパイルした呼び出しでは 32 ビットの即値 1 個のストアになる（`AsmIr::method_missing_call`）。

対象外は、splat・キーワード・転送のある呼び出し、`super`、リファインメントが有効な場所、`method_missing` が `define_method` やネイティブで定義されている場合、引数の個数が合わない場合。これらは今までどおりランタイム（`runtime::invoke_method_missing`）が応答する。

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
