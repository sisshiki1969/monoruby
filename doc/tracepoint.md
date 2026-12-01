# TracePoint

`TracePoint` と、その C 側の入口である `ruby/debug.h`（TracePoint C API と
debug inspector）の設計。段階を分けて入れており、この文書は**第 1 段**（遅い
経路から上がるイベント）までを実装済みとして書く。残りの段階は §5。

- 実装: `monoruby/src/builtins/tracepoint.rs`（フック表、イベントの発火、
  プリミティブ）、`monoruby/builtins/tracepoint.rb`（`TracePoint` クラス）、
  `monoruby_capi/include/ruby/debug.h` と `monoruby_capi/src/capi.c` の末尾
  （C API）。
- テスト: `monoruby/tests/tracepoint.rs`、`monoruby/tests/capi/capi_trace.{c,rb}`。

## 1. 何が動くか

| イベント | 状態 | 上がる場所 |
| --- | --- | --- |
| `:raise` | 済 | `handle_error`（例外が最初に到達したフレーム）、ネイティブメソッドのエラー出口 |
| `:class` / `:end` | 済 | `runtime::enter_classdef` / `exit_classdef` |
| `:thread_begin` / `:thread_end` | 済 | `scheduler/native.rs`（本体の前）、`scheduler::thread_body_exit` |
| `:call` `:return` `:b_call` `:b_return` `:line` `:rescue` | 未（第 2 段） | インタプリタと JIT の trace mode が要る |
| `:c_call` `:c_return` | 未（第 3 段） | 同上 |
| `:script_compiled` `:fiber_switch` | 未 | `:script_compiled` は iseq オブジェクトが無いと使い道が無い |

`TracePoint.new` はどのイベント名でも CRuby と同じ検査（未知の名前は
ArgumentError、Symbol に変換できない引数は TypeError、ブロック無しは
ArgumentError）で受け付ける。**未対応のイベントを含む TracePoint は `enable` の
時点で `NotImplementedError`**（`TracePoint events not supported yet: line`）に
なる。一部だけ黙って上げないより、頼まれたものを上げられないと言う方が、
デバッガやカバレッジツールの側で扱いやすい。`enable(target:)` と
`enable(target_line:)` も未対応（第 4 段）で、`target:` は
`NotImplementedError`、`target_line:` だけの指定は CRuby と同じ ArgumentError。

`Kernel#set_trace_func` は従来どおりハンドラを受け取って返すだけ（呼び出し・
行イベントが無いので何も上げない）。

## 2. 構成

### 2.1 フック表とコスト

`Globals::trace`（`TraceHooks`）が有効な TracePoint の表を持つ。

```rust
pub(crate) struct TraceHooks {
    pub(crate) events: u32,   // 有効な TracePoint が求めるイベントの和
    hooks: Vec<TraceHook>,    // 新しく enable したものが先頭（CRuby の呼び出し順）
}
```

イベントを上げる場所はどれも最初に `globals.trace.events & BIT` を見る。
何もトレースしていないプログラムが払うのはこのロードと分岐 1 つだけで、
それも例外の送出・クラス本体の出入り・スレッドの開始と終了という元々遅い
経路にしか無い。インタプリタのディスパッチにも JIT の出すコードにも手を
入れていない（計測は §8）。表は GC のルート（`Globals::mark`）。

ビットの値は CRuby の `rb_event_flag_t`（`RUBY_EVENT_RAISE == 0x80` など）と
同じにしてあり、C API はそのまま渡す。

### 2.2 実行コンテキストごとの状態

`Executor` に 3 つ持つ。

- `trace_args: Vec<TraceArg>` — 走っているフックのイベント（CRuby の
  `rb_trace_arg_t`）。`TracePoint#lineno` などの属性はここから答える。
- `trace_active: bool` — フックの中にいる。**フックの中で起きたイベントは
  上げない**（CRuby と同じ。`TracePoint.allow_reentry { }` の中だけ解除）。
- `classdef_bodies` — 入っているクラス本体（`:end` を上げるかどうかと、その
  本体の FuncId）。

CRuby と同じく、イベントは個々の TracePoint ではなく実行コンテキストのもの
である。フックの中ではどの TracePoint オブジェクトに尋ねても同じ答えが返り、
フックの外では `RuntimeError: access from outside`。

### 2.3 クラスは Ruby、起動時には読まない

`TracePoint` クラスは `builtins/tracepoint.rb`。状態（イベントのビット、
ブロック、対象スレッド）は隠しインスタンス変数（`doc/hidden_ivars.md`）。
`startup.rb` が `TracePoint` を autoload として登録するだけなので、定数に
触れないプログラムはファイルを読まない。Rust 側は `Kernel` の特異メソッドと
してプリミティブを出す:

| プリミティブ | 役割 |
| --- | --- |
| `__tp_event_flag(sym)` | イベント名 → ビット（未知なら nil） |
| `__tp_enable(tp, events, proc, thread)` / `__tp_disable(tp)` / `__tp_enabled(tp)` | フック表の出し入れ。未対応イベントの拒否はここ |
| `__tp_attr(name)` | 走っているフックのイベントの属性 |
| `__tp_allow_reentry { }` | `TracePoint.allow_reentry` |
| `__debug_frames` | debug inspector 用。フレームごとの `[self, class, binding]`（§6） |

## 3. Ruby のフレームと C のフレーム

イベントが「どのメソッドで起きたか」（`method_id` / `callee_id` /
`defined_class` / `self`）と、`:call` と `:c_call` のどちらになるか（第 2 段
以降）は、次の 1 本の規則で決める。

> **monoruby で Ruby で書かれているメソッドは Ruby のフレーム（`:call`）、
> Rust で書かれているメソッドは C のフレーム（`:c_call`）として扱う。**

`builtins/*.rb` にある core メソッド（`Array#each`、`Integer#times` など）は、
CRuby では C（あるいは `Primitive` 付きの Ruby）でも、monoruby では Ruby の
フレームである。逆に CRuby で Ruby、monoruby で Rust のものは C のフレームに
なる。CRuby の区分に合わせるためにメソッドごとに印を付けることはしない。
この点は CRuby との非互換として許容する（プロジェクトの決定、2026-12-01）。

第 1 段で見える影響は `:raise` だけ: Rust 製メソッドが上げた例外は
そのメソッドのフレームで、Ruby 製メソッド（`builtins/*.rb` を含む）が
上げた例外はその Ruby フレームで報告される。

## 4. イベントごとの詳細

### 4.1 `:raise`

CRuby は例外オブジェクトを送出の準備をした時点（`rb_threadptr_setup_exception`
の直後）で 1 回上げる。monoruby では例外は `MonorubyErr` として巻き戻って
いくので、**その例外が最初に到達したフレーム**で上げる。

- **Ruby フレーム**: `handle_error` が、エラー位置をバックトレースに積んだ
  直後に `tracepoint::raise` を呼ぶ。`raise` / `fail` は透過（フレームを
  持たないものとして扱う）なので、`raise "x"` は呼んだ Ruby フレームのイベント
  になる。
- **Rust 製メソッドのフレーム**: `#[monoruby_builtin]` のトランポリンの
  エラー出口（`tracepoint::builtin_raised`。C 拡張のメソッドは `ext.rs`）で
  上げる。`method_id` はそのメソッド、`self` はレシーバ、`path` / `lineno` /
  `binding` は呼び出した Ruby フレームのもの（CRuby の C フレームと同じ）。
  次のものはこのフレームでは上げず、下の Ruby フレームに任せる
  （`raise_passes_through`）: 透過トランポリン（`send` など）、`raise` /
  `fail`、`const_missing`、Rust 製の `method_missing`、および呼び出し元の pc を
  復元できないフレーム（invoker 経由で入ったもの）。

1 回の送出につき 1 回だけ上げるために `MonorubyErr::raise_traced` を立てる。
立つのは、上げた後、`ensure` の終わりと `rescue` 節に一致しなかったときの
再送出（`Raise` 命令、`runtime::raise_err`）、フックの中から外へ出た例外。
`raise e` と素の `raise` は新しい送出なのでもう一度上がる（CRuby と同じ）。
スレッドを終わらせた例外を `Thread#join` / `#value` が再送出するときも、
join した側で改めて上がる。

**フックに渡す例外オブジェクト**: 保留中の `MonorubyErr` をここで例外
オブジェクトにし（`take_ex_obj`）、以後はそのオブジェクトの再送出として
巻き戻りを続ける。バックトレースは巻き戻りながら集めている途中なので、
フックには「上のフレームから組み立てた完成形」を見せ、フックが終わったら
暫定のものを消す（フックが `#backtrace` を呼んでメモ化した分も）。最終的な
バックトレースと `cause` はフックが無いときと同じになる。`$!` はフックの
前の値に戻す。

**フックが例外を上げたとき**: その例外が保留中の例外に置き換わり、同じ
フレームから巻き戻る（元の例外を捕まえるはずだった `rescue` が、型が合えば
フックの例外を捕まえる）。

### 4.2 `tp.binding` とフレームのキャプチャ

`Binding` はフレームをヒープへ移す。移した後もそのフレームで走るコードが
移動先を見てくれる場合にだけ渡せる（`tracepoint::frame_binding`、
`Codegen::convert_caller_for_capture`）。

| フレームの状態 | 扱い |
| --- | --- |
| イベントで止まったフレーム（`:raise` を上げた Ruby フレーム） | そのまま渡せる。`handle_error` の `goto`（`rescue` / `ensure` へ跳ぶ経路）が LFP を読み直す |
| インタプリタが call 命令で中断しているフレーム | そのまま渡せる（戻り番地が VM のコード内で invoker の範囲外） |
| コンパイル済みコードが call site で中断しているフレーム | chain deopt でインタプリタのフレームに変換してから渡す（戻り番地が `chain_deopt_table` にある）。`Kernel#binding` が JIT の知らない経路で呼ばれたときと同じ |
| ランタイムヘルパの中（演算子、`[]`、文字列補間など）から invoker 経由で Ruby を呼んでいるフレーム | **nil**。どちらの tier でも、ヘルパが戻った後のコードは移動先を見ない |

コンパイル済みフレームで `:raise` のフックが `tp.binding.local_variable_set`
したローカルは、そのフレームの `rescue` 節から見える
（`raise_event_binding_writes_the_frame`）。

### 4.3 `:class` / `:end`

`class` / `module` の本体に入るとき（`enter_classdef`）と出るとき
（`exit_classdef`）に上げる。VM と JIT の定義命令は両方ともこの 2 つの
ランタイム関数を通るので、機械語側の変更は「`enter_classdef` が失敗したら
本体を飛ばす」分岐と、`exit_classdef` に結果を渡して受け取る形にしたこと
だけ（x86-64 と aarch64、VM と JIT の 4 箇所）。

- `self` はクラス／モジュール、`lineno` は `:class` が `class` の行、`:end` が
  `end` の行。`method_id` などは nil。
- `class << obj` の本体では上げない（CRuby と同じ）。`Class.new { }` も同じ。
- `:end` は本体を**どう出ても**上がる: 例外や `throw` で抜けたとき、`:class`
  のフックが例外を上げて本体が走らなかったときも。例外で抜けたときの
  `lineno` は抜けた行（バックトレースに積んだ本体のエントリから取る）。
- `:class` のフックが例外を上げると本体は走らない（定数は定義済み）。`:end`
  のフックが巻き戻り中に例外を上げると、それが保留中の例外に置き換わる。

### 4.4 `:thread_begin` / `:thread_end`

新しいスレッド自身の中で、本体の前（`scheduler/native.rs`）と終了フックの
前（`scheduler::thread_body_exit`）に上げる。`self` は Thread、`path` は nil、
`lineno` は 0、`binding` と `parameters` は nil。`:thread_begin` のフックの
例外はそのスレッドの例外になり、`:thread_end` のフックの例外は捨てる。

`enable(target_thread:)`（ブロック付きの `enable` の既定値は現在のスレッド）
は表の `thread` に入り、発火のときに現在のスレッドと比べる。

## 5. 今後の段階

1. **第 1 段（済）**: クラス、遅い経路のイベント、`ruby/debug.h`。VM と JIT の
   通常経路は無変更。
2. **第 2 段: trace mode**。`:call` `:return` `:b_call` `:b_return` `:line`
   `:rescue`。これらは通常経路の上にあるので、「フックが有効か」を新しい
   グローバルな不変条件として立てる（`doc/jit_invariants.md` I7）:
   有効化のときに全 JIT コードをエビクトし（BOP 再定義と同じ形、実行中の
   フレームは chain 変換）、インタプリタはイベントを上げるディスパッチ表に
   切り替え、JIT はコンパイルしないか、イベント付きのコードを出す。無効の
   間のコストはゼロのまま。`:rescue` は `rescue` 節が一致した後に上がる
   イベントで、monoruby ではその判定がバイトコード（`gen_rescue_teq_condbr`）
   なので `handle_error` からは上げられず、ここに入る。
3. **第 3 段**: `:c_call` / `:c_return`（Rust 製メソッドの呼び出し。§3 の
   規則どおり）。
4. **第 4 段**: `enable(target:)` / `target_line:`（iseq 単位の有効化）。

`Kernel#set_trace_func` は第 2・3 段のイベントの上に載せる。

## 6. C API（`ruby/debug.h`）

`monoruby_capi/include/ruby/debug.h`。`RUBY_EVENT_*` と `rb_event_flag_t` は
CRuby と同じく `ruby.h` から見える。

### 6.1 TracePoint

- `rb_tracepoint_new(target_thread, events, func, data)` — C 関数をブロックに
  した Proc（`block_proc_new`。関数ポインタと `data` は Integer として運ぶ）を
  作り、`TracePoint.__new(flags, proc)`（`TracePoint.new` のイベント名の変換を
  飛ばした private な入口）を呼ぶ。できるのは `TracePoint.new` と同じ
  オブジェクト。`target_thread` は nil のみ。
- `rb_tracepoint_enable` / `_disable` / `_enabled_p` — `TracePoint#enable` /
  `#disable` / `#enabled?`。未対応のイベント（`RUBY_INTERNAL_EVENT_*` を含む）
  は `rb_tracepoint_enable` が `NotImplementedError`。
- `rb_tracearg_from_tracepoint` と `rb_tracearg_*` — イベントは実行コンテキスト
  のものなので、ハンドルは何も運ばない（元の TracePoint をそのまま返す）。
  各関数は `Kernel.__tp_attr` を呼ぶだけで、フックの外や、そのイベントに無い
  属性では Ruby のアクセサと同じ RuntimeError になる。

### 6.2 debug inspector

`rb_debug_inspector_open(func, data)` は、開いた時点で

- `locations` = `caller_locations(0)`
- `frames` = `Kernel.__debug_frames`（`locations` と同じフレームの並びで、
  1 フレームにつき `[self, class, binding]`）

を取り、`func(dc, data)` を呼ぶ。2 つは同じ歩き方（透過ネイティブフレームを
飛ばす規則も同じ）なので添字が揃う。

- `rb_debug_inspector_frame_binding_get` は、Rust / C のフレームでは nil、
  Ruby のフレームでは §4.2 の規則で取れるときだけ Binding。`:raise` のフックの
  中から開いたときは、イベントで止まったフレームが「そのまま渡せる」扱いに
  なるので、送出したフレームから外側の Binding が並ぶ（bindex の使い方）。
- `rb_debug_inspector_frame_class_get` はフレームのメソッドが定義されている
  クラス（メソッドの外は nil）。
- `rb_debug_inspector_frame_iseq_get` は**常に nil**（InstructionSequence
  オブジェクトが無い）。
- `rb_debug_inspector_frame_depth` / `rb_debug_inspector_current_depth` は
  相対的な深さとしてだけ意味を持つ（CRuby と同じく差を取って使う）。

### 6.3 動くようになった gem

- **bindex**（web-console の依存）: `:raise` のフックで例外にスタックの
  Binding を付ける。`Exception#bindings` と `Skiptrace.current_bindings` が
  CRuby と同じ結果になる。
- **debug_inspector**: `DebugInspector.open { |dc| ... }`。
- **debug** の C 拡張: ビルドでき、`DEBUGGER__.capture_frames` /
  `frame_depth` が動く。gem の Ruby 側は `:line` などの TracePoint と
  `RubyVM::InstructionSequence` を使うので、デバッガとして動くのは第 2 段以降。

未実装: `rb_profile_frames` の系列、`rb_add_event_hook` の系列、postponed
job。参照するだけならロードでき、呼ぶと `NotImplementedError`
（`doc/c_api.md` §3.16）。

## 7. CRuby との違い

意図したもの:

- 未対応のイベントは `enable` で `NotImplementedError`（§1）。
- Ruby フレームと C フレームの区分は monoruby での実装言語で決まる（§3）。
  例: `Kernel#Integer` は monoruby では Rust なので、`Integer("z")` の `:raise`
  は `method_id == :Integer` の C フレームとして報告され、`path` は呼び出し元。
- `rb_debug_inspector_frame_iseq_get` は常に nil（§6.2）。

実装上の制約によるもの:

- `:class` / `:end` の `tp.binding` は nil（本体のフレームの外で上げている）。
  CRuby は本体の Binding。
- `:class` / `:end` のフックが上げた例外のバックトレースに `<class:X>` の行が
  無い。
- `throw` でクラス本体を抜けたときの `:end` の `lineno` は `class` の行
  （CRuby は抜けた行）。`throw` はバックトレースを集めないため。
- `1 / 0` のように、フレームを作らない基本演算が上げた例外は、演算を書いた
  Ruby フレームのイベントになる（`method_id` はそのメソッド、`self` はその
  フレームの self）。CRuby は `Integer#/` の C フレーム。
- ランタイムヘルパの中から呼ばれている Ruby フレームの Binding は nil（§4.2）。
- C のフックが `:raise` の中から例外を上げた後、CRuby は次のトレース対象の
  `raise` を `exception reentered (fatal)` にする。monoruby はしない。
- `TracePoint.singleton_methods(false)` に `:allocate` が入る（`allocate` を
  TypeError にするために定義しているため。`Thread` と同じ）。

## 8. 検証

- `monoruby/tests/tracepoint.rs` — 属性、1 回の送出に 1 回、フックの順序と
  再入、フックが上げる例外、Binding への書き込み、コンパイル済みの呼び出し元、
  `target_thread`、クラス本体のあらゆる出方、スレッドのイベント。スナップ
  ショットオラクルで CRuby 4.0.9 と比較（JIT を温めた 25 回の繰り返し込み）。
  未対応イベントの拒否だけは monoruby 固有なので直接検査。
- `monoruby/tests/capi/capi_trace.{c,rb}` — 同じ C ソースを CRuby と monoruby
  でビルドして出力を比較（`tests/capi.rs`）。C のフック、`rb_tracearg_*`、
  debug inspector、bindex と同じ「`:raise` のフックから inspector を開く」形。
- ruby/spec: `core/tracepoint` は 79 例中 18 例（導入前は 0。残りは第 2 段の
  イベントが要るものと、スレッドの開始順に依存する 2 例 = #2345）。
  `optional/capi` の `debug_spec` は全通過、`tracepoint_spec` は
  `RUBY_EVENT_LINE` を使う 4 例が残る。
- コスト（何もトレースしていないとき。cachegrind の Ir、release、導入前 → 後）:
  起動（`-e ''`）+0.11%、`benchmark/app_fib.rb` +0.04%、
  `benchmark/so_nbody.rb` −0.02%。計装した遅い経路そのもののマイクロベンチ
  では、Ruby の `raise` + `rescue` 1 回あたり約 30 Ir（+0.28%）、Rust 製
  メソッドが上げる例外 1 回あたり約 50 Ir（+0.52%）、クラス本体の出入り 1 回
  あたり約 80 Ir（+2.2%）。
