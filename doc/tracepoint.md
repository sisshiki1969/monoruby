# TracePoint

`TracePoint` と、その C 側の入口である `ruby/debug.h`（TracePoint C API と
debug inspector）の設計。段階を分けて入れており、この文書は**第 3 段**（遅い
経路から上がるイベント、trace mode が上げる呼び出し・行のイベント、Rust 製
メソッドの `:c_call` / `:c_return`）と、ランタイムが上げる
`:script_compiled` / `:fiber_switch`、`set_trace_func` までを実装済みとして
書く。残りは §5。

- 実装: `monoruby/src/builtins/tracepoint.rs`（フック表、イベントの発火、
  プリミティブ）、`monoruby/builtins/tracepoint.rb`（`TracePoint` クラス）、
  `monoruby/src/parser/trace_lines.rs`（`:line` の位置を決めるためのノード表）、
  `Codegen::set_trace_level` と各アーキテクチャの `gen_trace_*`（trace mode の
  ハンドラ）、`monoruby_capi/include/ruby/debug.h` と
  `monoruby_capi/src/capi.c` の末尾（C API）。
- テスト: `monoruby/tests/tracepoint.rs`、`monoruby/tests/capi/capi_trace.{c,rb}`。

## 1. 何が動くか

| イベント | 状態 | 上がる場所 |
| --- | --- | --- |
| `:raise` | 済 | `handle_error`（例外が最初に到達したフレーム）、ネイティブメソッドのエラー出口 |
| `:class` / `:end` | 済 | `runtime::enter_classdef` / `exit_classdef` |
| `:thread_begin` / `:thread_end` | 済 | `scheduler/native.rs`（本体の前）、`scheduler::thread_body_exit` |
| `:call` `:return` `:b_call` `:b_return` | 済 | trace mode（§4.5）: `Init` の後、`Ret` の前、`handle_error`（巻き戻りで出るフレーム） |
| `:line` | 済 | trace mode: 各命令の前のスタブ（§4.7） |
| `:rescue` | 済 | `runtime::rescue_matched`（`rescue` 節の一致判定。インタプリタだけが実行する命令なので trace mode は要らない。§4.8） |
| `:script_compiled` | 済 | `eval` 系の組み込みと `require` / `load`（コンパイルの後、実行の前。§4.10） |
| `:fiber_switch` | 済 | ファイバの切り替えから戻った側（Rust の切り替え関数、ファイバ invoker、コンパイル済みの `Fiber.yield`。§4.11） |
| `:c_call` `:c_return` | 済 | Rust 製メソッドの呼び出し。トレース中は全ネイティブメソッドを共通のスタブ経由で呼ぶ（§4.14） |

`TracePoint.new` はどのイベント名でも CRuby と同じ検査（未知の名前は
ArgumentError、Symbol に変換できない引数は TypeError、ブロック無しは
ArgumentError）で受け付ける。`TracePoint` のイベントはすべて上がる
（`:a_call` / `:a_return` は `:call` `:b_call` `:c_call` / `:return`
`:b_return` `:c_return` の組）。未対応のイベントを含む TracePoint を `enable`
の時点で `NotImplementedError` にする仕組み（`event::SUPPORTED`）は、C API の
`RUBY_INTERNAL_EVENT_*` のために残っている。

**イベントを 1 つも書かない `TracePoint.new { }`** は、CRuby と同じく
全イベント（`RUBY_EVENT_TRACEPOINT_ALL`、`Kernel.__tp_event_flag(:__all)`）。

`enable(target:)` と `enable(target:, target_line:)` は動く（§4.9）。
`TracePoint#instruction_sequence` は命令列オブジェクト
`TracePoint::InstructionSequence` を返す（§4.12）。これと `objspace` の代わりで
debug gem がデバッガとして動く（§6.3）。

`Kernel#set_trace_func` / `Thread#set_trace_func` / `Thread#add_trace_func` も
動く（§4.15）。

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
それも例外の送出・クラス本体の出入り・スレッドの開始と終了・`eval` と
`require`・ファイバの切り替えという元々遅い経路にしか無い。呼び出し・行のイベントは trace mode（§4.5）の中でだけ
上がり、trace mode の外ではインタプリタのハンドラも JIT の出すコードも
導入前と同じである（計測は §8）。表は GC のルート（`Globals::mark`）。

ビットの値は CRuby の `rb_event_flag_t`（`RUBY_EVENT_RAISE == 0x80` など）と
同じにしてあり、C API はそのまま渡す。

### 2.2 実行コンテキストごとの状態

`Executor` に 4 つ持つ。

- `trace_args: Vec<TraceArg>` — 走っているフックのイベント（CRuby の
  `rb_trace_arg_t`）。`TracePoint#lineno` などの属性はここから答える。
- `trace_active: bool` — フックの中にいる。**フックの中で起きたイベントは
  上げない**（CRuby と同じ。`TracePoint.allow_reentry { }` の中だけ解除）。
  ファイバは `Executor` を 1 つずつ持つので、この状態はファイバごとである。
  **フックの中で作ったファイバは、作られたときの状態（フックの中）を
  引き継ぎ、フックが終わった後もイベントを上げない**（`Fiber.new` と、
  外部列挙のファイバを作る最初の `Enumerator#next`）。CRuby が実行
  コンテキストを写して作るのと同じ結果で、`:fiber_switch` のフックが
  ファイバを動かしても自分を呼び続けることが無いのはこのため。フックの
  外で作ったファイバをフックの中で動かした場合は、CRuby と同じくイベントが
  上がる。
- `classdef_bodies` — 入っているクラス本体（`:end` を上げるかどうかと、その
  本体の FuncId）。
- `trace_prev` — trace mode が最後に通った `(フレーム, pc)`。ループの `:line`
  を 1 回だけ上げるために使う（§4.7）。

CRuby と同じく、イベントは個々の TracePoint ではなく実行コンテキストのもの
である。フックの中ではどの TracePoint オブジェクトに尋ねても同じ答えが返り、
フックの外では `RuntimeError: access from outside`。

### 2.3 クラスは Ruby、起動時には読まない

`TracePoint` クラスは `builtins/tracepoint.rb`。状態（イベントのビット、
ブロック、対象スレッド、`target:` 付きで有効にしたか）は隠しインスタンス変数
（`doc/hidden_ivars.md`）。
`startup.rb` が `TracePoint` を autoload として登録するだけなので、定数に
触れないプログラムはファイルを読まない。Rust 側は `Kernel` の特異メソッドと
してプリミティブを出す:

| プリミティブ | 役割 |
| --- | --- |
| `__tp_event_flag(sym)` | イベント名 → ビット（未知なら nil。`:__all` は対応済みの全イベント） |
| `__tp_enable(tp, events, proc, thread, target, target_line)` / `__tp_disable(tp)` / `__tp_enabled(tp)` | フック表の出し入れと trace mode の切り替え。未対応イベントの拒否と `target:` の解決はここ |
| `__tp_attr(name)` | 走っているフックのイベントの属性 |
| `__tp_allow_reentry { }` | `TracePoint.allow_reentry` |
| `__debug_frames` | debug inspector 用。フレームごとの `[self, class, binding]`（§6） |

**`tracepoint.rb` 自身はイベントを上げない。** CRuby の `enable` / `disable` は
C 関数で、トレーサは自分を有効にしたメソッドの行を知らされない。ファイル
先頭の `# monoruby-untraced: true`（`SourceInfo::untraced`）がその印で、
このソースのフレームは `:call` / `:return` / `:b_call` / `:b_return` /
`:line` / `:rescue` のどれも上げない（`frame_events`、`TraceSites::of`、
`rescued`）。
`enable { }` のブロックは利用者のソースなので普通に上がる。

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

見える影響:

- `:raise` — Rust 製メソッドが上げた例外はそのメソッドのフレームで、Ruby 製
  メソッド（`builtins/*.rb` を含む）が上げた例外はその Ruby フレームで
  報告される。
- `:call` / `:return` / `:line` — `[1, 2].each { }` は `Array#each` の
  `:call`（`path` は `<internal:array>` の形）と、その本体の `:line`、ブロックの
  `:b_call` を上げる。CRuby では `Array#each` は `:c_call`（4.0 では
  `Primitive` 付きの Ruby で `:call` のものもある）。利用者のコードだけを
  見たいフックは `tp.path` で絞る（デバッガやカバレッジツールが普通にやって
  いること）。
- `:c_call` / `:c_return` — Rust 製メソッド（属性と `Struct` のアクセサを
  含む）の呼び出しが上げる。Ruby 製の core メソッドの中から呼ばれた Rust 製
  メソッドも上げ、`path` はその `<internal:...>` になる（`Array#each` の中の
  `size` など。CRuby では `each` の 1 組だけ）。逆に CRuby で Ruby、
  monoruby で Rust のもの（`Kernel#Integer`、`Integer#-@` など）は
  `:c_call` になる。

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

### 4.5 trace mode

`:call` / `:return` / `:b_call` / `:b_return` / `:line` は通常の
実行経路の上にあるイベントで、JIT は呼び出しそのものを消す（trivial method の
畳み込み、frameless 展開、インライン化）。そこで「これらのイベントを求める
フックが無い」をグローバルな不変条件にし（`doc/jit_invariants.md` I7）、
破れている間は **trace mode** に入る。`Store::trace_level` がその状態:

| レベル | 入る条件 | インタプリタ |
| --- | --- | --- |
| 0 | 該当イベントを求める有効な TracePoint が無い | 通常のハンドラ |
| 1 | `:call` `:return` `:b_call` `:b_return` のどれかが求められている | `Init` と `Ret` だけ trace 用 |
| 2 | `:line` が求められている | 全命令の前にスタブ |

`TracePoint#enable` / `#disable` のたびに `Globals::set_trace_level` が表から
レベルを計算し直す。

割り当ての記録中（`ObjectSpace.trace_object_allocations`, `doc/gc.md` §6.12）は、
レベルに `TRACE_ALLOC` のビットが加わる。イベントを求めるフックが無くても
trace mode に入り、全命令の前に別のスタブ（`gen_alloc_step`。フレームの位置を
メモリに書くだけで、Rust は呼ばない）が付く。その先は、残りのレベルが求める
ハンドラへ進む。

**入るとき（0 → 1, 2）** は BOP 再定義（I3）と同じ形で、範囲が全コードに
なっただけである。

1. `Store::evict_all_jit_code` — 全 iseq のコンパイル済みコードを捨て、
   名前による無効化の索引を空にする。
2. `Store::revert_evicted_entries` — 各メソッドの入口をウォームアップの
   スタブへ戻す（BOP のエビクションから切り出した共通部）。
3. `Store::trace_unhint` — trivial な本体のヒント（`ISeqHint`）を外す。
   ヒント付きのメソッドは Rust の invoker と `Class#new` がフレーム無しで
   答えてしまい、イベントが上がらないため。フレームレスのラッパを持つ
   メソッドは入口を `vm_entry` に向ける。外したヒントと入口は覚えておき、
   出るときに戻す（`trace_rehint`）。
4. `Codegen::evict_compiled_frames` — BOP のバージョンワードを進め（フレームを
   積まないヘルパの中にいるコンパイル済みフレームは `CheckBOP` で、
   セーフポイントのポーリングで止まっているフレームはポーリングの deopt
   出口で抜ける）、全スレッドのスタック上のコンパイル済みフレームを chain
   deopt でインタプリタのフレームに変換する。

**trace mode の間はコンパイルしない。** `jit_profile_patch` はカウンタを
戻して帰り、`LoopStart` はポーリングだけの版（`gen_trace_loop_start`）に
差し替える（通常のハンドラは、コンパイルを断られたループを「以後
コンパイルしない」と印を付けてしまう）。

**インタプリタの切り替え** は `dispatch` 表の書き換えだけである。どの
ハンドラも次の命令を `dispatch` を引いて飛ぶので、表を書き換えれば全
スレッドのインタプリタが次の命令から切り替わる。`Codegen` は 3 つの表を持つ:
`vm_dispatch`（通常）、`trace_base`（通常 + ポーリングだけの `LoopStart`）、
実際に引かれる `dispatch`。

- レベル 1: `dispatch = trace_base`、`Init` → `gen_trace_init`、`Ret` →
  `gen_trace_step`。
- レベル 2: 全エントリが `gen_trace_step`、`Init` だけ `gen_trace_init`。
- `gen_trace_init` は通常の `Init`（フレームの初期化とポーリング）の後で
  `tracepoint::trace_enter` を呼ぶ。フックは Ruby を走らせ GC も起きるので、
  フレームが出来上がってからでなければならない。
- `gen_trace_step` は `tracepoint::trace_step(vm, globals, pc)` を呼び、
  `trace_base` を引いて本来のハンドラへ飛ぶ。フックが `tp.binding` で
  フレームをヒープへ移していることがあるので、戻ったら LFP を読み直す。
  フックが例外を上げたら、その命令から送出する。

**出るとき（→ 0）** は表を `vm_dispatch` に戻し、ヒントを戻すだけ。捨てた
コードは温まり直して普通にコンパイルされる。

制限: trace mode の間に定義されたメソッドには trivial ヒントが付かないまま
になる（遅くなるだけ）。サスペンド中の Fiber のコンパイル済みフレームは
変換されず、再開後もそのフレームの間はコンパイル済みコードが走る
（その Fiber のそのフレームのイベントが落ちる。BOP 再定義と同じ制限）。

### 4.6 `:call` / `:return` / `:b_call` / `:b_return`

どのフレームが何を上げるか（`frame_events`）:

| フレーム | 入るとき | 出るとき |
| --- | --- | --- |
| メソッド（`def`） | `:call` | `:return` |
| ブロック、lambda | `:b_call` | `:b_return` |
| `define_method` の本体（ブロックがメソッドとして走る） | `:call`、`:b_call` の順 | `:b_return`、`:return` の順 |
| クラス本体、スクリプト、`eval` | 無し（クラス本体は `:class` / `:end`） | 無し |
| `tracepoint.rb` のフレーム | 無し | 無し |

- **入るとき**: `trace_enter`。`lineno` は `def` / ブロックの始まる行。
  `tp.parameters` は `Method#parameters` / `Proc#parameters` と同じ
  （`define_method` の本体は lambda として）。
- **`Ret` で出るとき**: `trace_step` が `Ret` の前で上げる。`return_value` は
  `Ret` のオペランドのスロット。`lineno` は、`return` 文（と lambda の `break`）
  の `Ret` ならその文の行（`TraceSiteKind::Return`）、本体を最後まで走って
  出るなら本体の終わりの行（`end` / `}` の行）。ブロックの `next` も終わりの
  行（CRuby と同じ）。
- **巻き戻りで出るとき**: 例外、`throw`、ブロックからの `return` / `break` で
  フレームを出るのは `handle_error` で、行き先（`rescue` / `ensure`）がその
  フレームに無いと分かったところで `tracepoint::frame_left` を呼ぶ。
  `return_value` は nil、ただしメソッドに届いた `return` はその値、`break` を
  書いたブロックの `:b_return` は `break` の値。`lineno` は出た命令の行。
  `ensure` を通って出るフレームは `ensure` の最後の文の行になる（再送出の
  `Raise` をそこに置いている）。
- フックが例外を上げると、入るときはその `Init` から、出るときは保留中の
  例外（や `return`）に置き換わってそのフレームから巻き戻る。

### 4.7 `:line`

CRuby のコンパイラ（`pm_compile_node`）は、prism が `PM_NODE_FLAG_NEWLINE` を
付けたノード（文の並びの各要素と `if` / `unless`）に入るとき、「直前に
イベントを出した行と違う行で始まるなら、次に出す命令に `:line` を付ける」
という規則で行イベントを置く。イベントが報告する行はその**命令**の行である。

monoruby はこの規則を**バイトコードを作るときには何も記録せず**、行を
トレースするときに初めて再現する。コンパイル時に記録すると、トレースしない
全プログラムが iseq ごとの表のメモリとコンパイル時間を払うことになる。
必要な情報は既に iseq のソースマップ（命令ごとの `Loc`）にある。

1. **ノード表**（`parser::SourceLines`）: iseq のソースを prism でもう一度
   パースし、フラグ付きノードと、`while` / `until` / `for`、`return` /
   `break` の範囲を集める。ソース 1 つにつき 1 回（`TraceSites::sources`）。
   prism がフラグを付けないもの（`#{}` の中の 1 文、endless def の本体、
   条件が静的リテラルの `if`）は CRuby と同じく対象外。
2. **サイトの表**（`TraceSites::build`）: iseq の命令を先頭から順に見て、
   各命令の `Loc` を含むノードの鎖（外側から内側）を前の命令の鎖と比べる。
   **新しく入ったフラグ付きノード**があり、その開始行が直前に出した行と
   違えば、その命令に Line サイトを置く。iseq ごとに 1 回（最初に
   その iseq の命令を踏んだとき）。
3. **実行時**（`step`）: レベル 2 のスタブが命令ごとに `trace_step` を呼び、
   pc から命令番号を出してサイトの表を二分探索する。

細部:

- **報告する行**はノードの開始行ではなく、そのノードが最初に評価するものの
  行（`report`）。代入は右辺、括弧は最初の文、配列・ハッシュは最初の要素
  （全部が静的リテラルなら自分）、`if` は条件、メソッド呼び出しはレシーバ、
  `&&` / `||` は左辺、`case` は対象か最初の `when` の条件、`return` は
  最初の引数。複数行にまたがる式で CRuby と同じ行になる。
- **命令にならない文はイベントを上げない**（使われないリテラルや変数だけの
  文）。CRuby も同じ。入ったノードが無いので自然にそうなる。
- **ループ**: `LoopStart` は一番内側のループノードの最初の命令として扱う
  （ループ本体の中のノードには入れない）。ループの先頭は後退辺の行き先でも
  あるので、`LoopStart` の Line サイトは「同じフレームのもっと後ろの命令から
  来た」（`trace_prev`）ときには上げない。`Br` と `LoopEnd` はイベントを
  運ばない（CRuby の対応する位置には命令が無い）。
- **ソースマップを密にした**: これまで `Loc::default()` で出していた命令
  （式の途中の補助的な命令）に、いまコンパイルしている式の位置
  （`BytecodeGen::cur_loc`、`gen_expr` / `gen_store_expr` が設定）を入れる
  ようにした。位置を持たないままの命令は `emit_unplaced`（`begin` の
  `$!` 退避）だけ。バックトレースの行は命令ごとに明示した位置から出て
  いるので変わらない。
- **iseq 自身を含むノード**（ブロックを含む文など）は外側の本体のものなので
  鎖から外す。`def` / `class` の本体と同じ範囲の文も同様。

### 4.8 `:rescue`

`rescue` 節が一致した後、節の本体の前に上がる。**trace mode は要らない**
（レベル 0 のまま、コンパイル済みコードもそのまま走り続ける）。理由は
monoruby の例外処理の形にある:

- コンパイル済みコードで起きた例外は `entry_raise` から `handle_error` へ
  出て、ハンドラがあればそのフレームは**インタプリタで**ハンドラから続く
  （x86-64 / aarch64 とも）。JIT の基本ブロックのグラフにはハンドラへの
  辺が無く、ハンドラのブロックはコンパイルされない。
- 節の一致判定は専用の命令で、インタプリタしか実行しない: `RescueTEq`
  （opcode 157。クラスを 1 つずつ。クラスを書かない `rescue` も
  `::StandardError` に対するこの命令）と、`rescue *list` の `ArrayTEq`
  （opcode 44）。`TraceIr::from_pc` はどちらも `unreachable!` である。

そこで、この 2 つの命令のランタイムヘルパー（`runtime::rescue_teq` /
`rescue_array_teq`）が、一致したときに `globals.trace.events` の `:rescue`
ビットを見てフックを呼ぶ（`rescue_matched` → `tracepoint::rescued`）。
追跡していないときのコストは、節が一致するたびにロードと分岐 1 つである。

- 例外は命令のオペランド（`rhs`）。`rescue => e` の代入は一致した後、
  つまりフックの後なので、フックの `binding` からは `e` はまだ前の値である
  （CRuby と同じ。以前は代入が一致判定の前にあり、一致しない節でも代入
  していた: #2350）。
- `lineno` は `rescue => e` があればその行、無ければ節の本体の行（CRuby と
  同じ）。バイトコード生成が節ごとに `(一致した先の最初の命令の番号, 位置)`
  を記録してあり（`BytecodeGen::rescue_sites` → `ISeqRare::rescue_sites`（`ISeqInfo::rare`）。
  行に直すのはイベントを上げるとき）、一致判定の命令より後ろで最初のものが
  その節である（節の一致判定は、その節の本体の直前に並ぶ）。
- `:line` も追跡しているときは `:rescue` が先（一致判定は本体の最初の命令
  より前にある）。
- フックが例外を上げると、一致判定の命令で上がった例外になる（その節は
  実行されず、外側の `ensure` / `rescue` へ行く）。

第 2 段の最初の版は一致した先の最初の命令にサイトを置き、`:line` と同じ
レベル 2 のスタブから上げていたので、`:rescue` だけのフックでも全コードを
捨てていた。

### 4.9 `enable(target:)` / `enable(target:, target_line:)`

CRuby は対象の iseq の命令列にだけイベントを埋め込む。monoruby では
**フック表の上のフィルタ**である（`Target`）: フックは他と同じく表に載り、
イベントのフレームの iseq が対象の範囲（同じソース、対象の範囲に字句的に
含まれる）にあるときだけ呼ばれる。

- 対象は Ruby で書かれた `Method` / `UnboundMethod` / `Proc`（`define_method`
  のメソッドはそのブロック）と、命令列オブジェクト
  `TracePoint::InstructionSequence`（§4.12。debug gem の行ブレークポイントは
  これを `target:` に、行を `target_line:` に渡す）。それ以外は ArgumentError
  `specified target is not supported`（CRuby と同じ）。
- 対象とその中のブロックが上げ得るイベントだけに絞る。1 つも残らなければ
  ArgumentError `can not enable any hooks`（例: メソッドに `:b_call` だけ）。
- `target_line:` は、その行を報告するイベントだけ。`:call` / `:b_call` は
  本体の最初の `:line` がその行のとき（CRuby は「その行の命令に付いた
  イベント」を有効にし、`:call` は本体の最初の命令に付いているため）。
  ただし `can not enable any hooks` の判定で行が効くのは `:line` だけで
  ある（CRuby の `iseq_add_local_tracepoint` は行で `:line` だけを外す）:
  対象のどこかに `:line` 以外の求められたイベントがあれば、何も上がらない
  行でも `enable` は通り、何も上がらない。
- 対象付きのフックは対象無しのフックの後に呼ぶ（CRuby と同じ順）。
- ネストした有効化、ブロック付きの `disable` などの検査とメッセージは
  CRuby と同じ（`tracepoint.rb`）。

対象付きでも trace mode は VM 全体で入る。対象の外のコードもインタプリタで
走るので、CRuby の「対象以外は無コスト」にはならない。

### 4.10 `:script_compiled`

ソースをコンパイルした後、実行する前に上がる。**trace mode は要らない**。
コンパイルはどれも Rust の組み込みの中で起きるので、そこで
`globals.trace.events` のビットを見て `tracepoint::script_compiled` を呼ぶ
だけである。

| 入口 | 上げる場所 | `eval_script` |
| --- | --- | --- |
| `Kernel#eval`（Binding 付きを含む）、`Binding#eval` | `builtins/kernel.rs` `eval`、`builtins/binding.rs` `eval` | 渡した String |
| `instance_eval(str)`、`class_eval(str)` / `module_eval(str)` | `builtins/object.rs`、`builtins/module.rs` | 渡した String |
| `require` / `require_relative` / `load`（`load(path, true)` を含む） | `Executor::exec_script_inner` / `exec_script_with_wrap`（`load_impl` から） | nil |

- イベントは**コンパイルした組み込みのフレーム**のものである（§3 の C
  フレームと同じ形。`TraceArg::native`）: `method_id` は `:eval` /
  `:instance_eval` / `:class_eval` / `:require` / `:load`、`self` はその
  レシーバ、`path` / `lineno` は呼び出した Ruby フレームの位置、`binding` は
  その Ruby フレーム。CRuby と同じ。
- `eval_script` は渡された String そのもの（`#to_str` で変換された引数は
  変換後の内容）。追跡していないときに String を作らないよう、コンパイルの
  前に `tracepoint::eval_script`（ビットを見るだけ）で取っておく。
- 構文エラーのソース、ブロックを渡した `instance_eval { }`、2 回目以降の
  `require` では上がらない。フックが例外を上げると、そのソースは実行されない。
- `instruction_sequence` はコンパイルしたスクリプト（ファイル、`eval` の
  ソース）の命令列オブジェクト（§4.12）。
- 埋め込み側が渡すスクリプト（`Executor::exec_script`）とメインスクリプトは
  上げない。

### 4.11 `:fiber_switch`

**切り替えた先のファイバで、切り替えの直後に**上がる（CRuby の
`fiber_switch` が `fiber_store` から戻った所、および `rb_fiber_start`）。
`self` は現在の Thread。**trace mode は要らず、コンパイル済みコードも
捨てない。**

ファイバが「戻ってくる」場所は 4 つあり、それぞれでビットを見る:

| 戻る場所 | 何から戻ったか | 上げる所 |
| --- | --- | --- |
| `FiberInner::receive_switch_back` | `Fiber#resume` / `#transfer` / `#raise` / `#kill`、`Enumerator#next` の側（相手が yield した、終了した、transfer で戻ってきた） | Rust。切り替え後の後始末（`switched_back`）の後 |
| `Executor::yield_fiber` | `Fiber.yield`（組み込みとして呼ばれたもの）、外部列挙の yielder | Rust。スタブから戻った後 |
| コンパイル済みの `Fiber.yield` | JIT がフレーム無しでインライン展開した yield（`fiber_yield_inline`） | 出したコードがスタブの戻りの後でビットを見て `fiber_yield_traced` を呼ぶ |
| ファイバ invoker（`fiber_invoker_inner` / `a64_fiber_invoker`） | 新しいファイバの開始 | asm。スタックを切り替えた後、本体のフレームを作る前に `tracepoint::fiber_started` を呼ぶ |

- **戻ってきたファイバ**は、切り替えて出ていったメソッドの中にいる。
  イベントはそのネイティブフレームのもので（`TraceArg::native`）、
  `method_id` は `:resume` / `:yield` / `:transfer` / `:raise`、`path` /
  `lineno` / `binding` は呼び出した Ruby フレーム。**始まるファイバ**には
  まだフレームが無いので、`method_id` / `path` / `binding` は nil、`lineno`
  は 0。どちらも CRuby と同じ。`parameters` は nil。
- **切り替えが運んできたものより先にフックが走る。** 例外で終わった
  ファイバの例外や `Fiber#raise` の例外は、フックの後で上がる（CRuby と
  同じ順）。フックが例外を上げると、それが切り替えの結果に取って代わる。
  始まるファイバのフックが上げた例外はそのファイバを終わらせる（本体は
  走らない）。
- **コンパイル済みの `Fiber.yield`** にはネイティブフレームが無い。出した
  コードはスタブから戻った後に `[r12 + GLOBALS_TRACE_EVENTS]` のビットを
  見て（x86-64 は `testb` 1 つ、aarch64 は 4 命令）、立っていれば
  `fiber_yield_traced(vm, 戻り値, globals, pc, iseq)` を呼ぶ。pc と iseq は
  コンパイル時に分かっている呼び出し位置で、これでインタプリタのときと同じ
  `method_id == :yield`・同じ行のイベントを組み立てる（`TraceArg::inlined`）。
  ビットを**戻った後で**見るので、コンパイル済みの yield で中断している間に
  フックを有効にしても、戻ったときに上がる。`binding` だけは nil になる
  （yield の途中のコンパイル済みフレームはその場でキャプチャできない。
  §4.2 のランタイムヘルパの中のフレームと同じ扱い）。
- 新しいファイバのフックは、本体のフレームが引数を受け取る前に走る。
  その間、引数と self は起動した側の `temp` スタックで生かす
  （`FiberInner::invoke_fiber_inner`）。
- 外部列挙（`Enumerator#next` / `#peek`）のファイバでも上がる。列挙側の
  ファイバが yielder の中に戻ったときは、CRuby に合わせて `method_id` を
  `:next` と報告する。内部イテレーション（`each`、`to_a`、lazy）はファイバを
  切り替えないので上がらない。
- あわせて、**ファイバを終わらせた例外の `:raise`** を CRuby と同じにした:
  例外は切り替えで戻った側でもう一度上がる（`rb_exc_raise`）ので、
  `Fiber#resume` などのフレームで `:raise` がもう 1 回上がる
  （`switched_back` が `raise_traced` を倒す）。以前は最初の 1 回だけだった。

### 4.12 命令列オブジェクト（`TracePoint::InstructionSequence`）

debug gem はブレークポイントを置くコードを命令列で探す
（`ObjectSpace.each_iseq`、`iseq.traceable_lines_norec`、
`enable(target: iseq, target_line:)`）。monoruby には `RubyVM` が無い
（ライブラリは `defined?(RubyVM)` を「CRuby の VM」の意味で使う。bootsnap は
`RubyVM::InstructionSequence.load_iseq` を使い、debug の extconf.rb は
CRuby 用の分岐に入って失敗する）ので、命令列は
**`TracePoint::InstructionSequence`**（`builtins/tracepoint.rb`）として
渡す。中身は iseq の番号（`ISeqId`）だけで、iseq ごとに 1 つ
（`ObjectSpace::WeakMap` でキャッシュ）。`new` / `allocate` は無い。

- 情報は `builtins/iseq.rs` の `Kernel.__iseq_*` から取る:
  `path` / `absolute_path`（`eval` は nil）/ `label` / `base_label` /
  `first_lineno` / `code_location`（`first_line` / `last_line`）/ `type`
  （`:main` `:top` `:eval` `:method` `:class` `:block`）/ `each_child`（字句的に
  直接含まれる本体、ソース順）/ `parameters_symbols` /
  `traceable_lines_norec` / `traceable_lines_rec`（`{行 => [イベント名, ...]}`。
  `:line` は TraceSites（§4.7）と同じもの、入口と出口のイベントは本体の
  最初の `:line` の行と `end` の行）。値は CRuby の `to_a` から debug gem が
  読むものと同じ（ファイルとメインの `first_lineno` は 0、`eval` の `label` は
  `<compiled>` も含めて）。
- 入手先: `TracePoint#instruction_sequence`（`:script_compiled`）、
  `TracePoint::InstructionSequence.of(method / proc)`、
  `rb_debug_inspector_frame_iseq_get`（§6.2）、それと
  `ObjectSpace.each_iseq`。
- builtins/*.rb の本体（Ruby で書いた core メソッド）も、ほかの Ruby の
  メソッドと同じく命令列を持つ（path は `<internal:array>` の形、
  `absolute_path` は nil）。CRuby も自分の `<internal:*.rb>` のメソッド
  （`Kernel#tap` など）には命令列を返す。どの core メソッドが Ruby かは
  CRuby と違い、その差は許容する（§3）。命令列を持たないのは
  `# monoruby-untraced: true` のファイル（`tracepoint.rb`）の本体だけ。
- `ObjectSpace.each_iseq` と debug gem の `RubyVM` は
  `stdlib/monoruby_hooks/debug_session.rb` が定義する。gem の
  `debug/session.rb` を読んだ直後に `Executor::run_load_hooks` が読む
  （どのコピーの gem でも）。`RubyVM` は `DEBUGGER__` の private 定数
  （error_highlight の `RubyVM` と同じ形）で、外からは見えない。
- debug gem の C 拡張（非 MRI 用のビルド）がフレームのファイルを得るのに使う
  `rb_iseqw_to_iseq` / `rb_iseq_realpath`（と `rb_iseq_path`）は C API 層に
  ある。`rb_iseq_t *` は命令列オブジェクトそのもの。
- CRuby との差: `rescue` / `ensure` 節は別の命令列にならない（本体の命令列に
  含まれる）。debug gem は行で探すので、節の中の行にもブレークポイントは
  置ける。

### 4.13 フックの中のバックトレース

フックは止まったフレームの上でブロックとして走る。`caller_locations` /
`caller` / `Thread#backtrace` は呼び出し元フレームの行を「そのフレームが
次のフレームを呼んだ pc」から求めるので、フックを普通に呼ぶと、止まった
フレームは行を持たない（以前は本体の先頭行、`1` などになった）。`fire` は
フックを

- 命令に付いたイベント（`:line`、`:call` / `:b_call`、`:raise` など）では、
  その pc を呼び出し位置として（`Executor::at_site_pc`）、
- 命令の無い行のイベント（`:return` / `:b_return` は `end` の行、`:rescue`
  は節の行、行の無い本体の `:call` は `def` の行）では、その行を
  `HookSite::Line` として（`method_added` 型のフックと同じ仕組み）

呼ぶ。`:call` / `:b_call` のフレームは本体の最初の `:line` の命令に立つ
（CRuby の pc はプロローグの後の最初の命令）。debug gem の `bt` /
`up` / `down` やステップの位置はこれを読む。

### 4.14 `:c_call` / `:c_return`

Rust で書かれたメソッド（§3）の出入り。呼び出しは JIT の中で一番形を変える
（基本演算の展開、`Array#[]` などのインライン生成、属性と `Struct` の
アクセサの展開、呼び出しの畳み込み）ので、`:call` と同じく trace mode の
レベル 1 に入って全コンパイル済みコードを捨てる（§4.5）。そのうえで
インタプリタ側に 2 つの切り替えを入れる（`Globals::set_native_trace`。
`enable` / `disable` のたびに表から決め直す）。

1. **全ネイティブメソッドの入口を共通のスタブにする。**
   ネイティブメソッドは `FuncData::codeptr` を、呼び出し側が積んだフレームの
   上で呼ばれる（invoker、`call_funcdata`）。そこで、フックが有る間は
   iseq でも Proc でもない全関数の `codeptr` を 1 本のスタブ
   （`Codegen::native_trace_stub`、`gen_native_trace_stub`。x86-64 と
   aarch64）に差し替え、元の入口を `Store::native_trace_entries` に覚えて
   おく（`Store::trace_natives`）。トレース中に定義されたメソッド
   （`attr_reader` など）も `gen_wrapper` の後で同じく差し替える。
   スタブは次の 3 つを順に呼ぶ。
   - `tracepoint::native_enter(vm, globals, lfp)`。`:c_call` を上げ、
     元の入口を返す（フックが例外を上げたら 0 を返し、スタブはそのまま
     エラーで帰る。CRuby と同じく `:c_return` は上がらない）。
   - 元の入口。呼び出し側から来たレジスタ（x86-64 の `rcx`、aarch64 の
     `x3` = 呼び出し位置の pc）をそのまま渡す。
   - `tracepoint::native_leave(vm, globals, lfp, result)`。値が
     あれば `:c_return`（`return_value` はその値）。例外で抜けたときも、
     保留中のエラーを抱えたまま（`with_pending_error_held`）`return_value`
     nil で上げる。CRuby と同じく `:raise` の後になる。`:c_return` の
     フックが上げた例外は保留中のエラーを置き換える。

   `disable` では覚えておいた入口を全部戻す（`untrace_natives`）。
   トレース中に入口が変わるのはメソッドの定義だけで、そのときは新しい
   入口を覚え直している。
2. **基本演算の高速経路を止める。** インタプリタは `1 + 2` や `a[0]` を
   メソッドを呼ばずに計算する（`bop_flags` を見て、再定義されていなければ
   その場で計算）。トレース中は `bop_flags` の語を全ビット立てた値にして
   全ハンドラが一般経路（メソッドを呼ぶ）を通るようにし、Rust 側の判定
   （`BasicOpTable::redefined` / `redefined_pair`）も「再定義あり」と
   答えるようにする（`traced`）。CRuby もトレース中は `opt_plus` などを
   使わずにメソッドを呼ぶ。例外は `<=>`（`Array#sort` などライブラリの中の
   比較で、CRuby の C も呼ばない）と、リテラルの `.freeze`
   （`opt_str_freeze`）。トレース中に本当に再定義された演算は、保存して
   ある語にもビットを足す（`set_bop_redefine`）ので、`disable` の後も
   再定義として効く。`a != b` は `BasicObject#!=` を呼び、その中の `==` も
   `rb_funcall` と同じく呼び出しとして上がる（`ne_values_vis`、
   `default_ne_in_frame`）。

**上げないもの**（`native_traced`）:

- フックの実行中（`trace_active`）。
- `send` / `__send__` / `public_send`、`Proc#call` / `===` / `yield` /
  `[]` / `()`。CRuby ではフレームを持たずに対象を呼ぶ（`vm_call_opt_send`
  など）ので、対象の呼び出しだけが見える。
- `builtins/*.rb` から呼ぶ `__` で始まる Rust のヘルパ
  （`kernel::is_hidden_builtin_helper`。CRuby の `Primitive` に当たる）。
- `# monoruby-untraced` なソース（`tracepoint.rb`）からの呼び出し（§2.3）。

**属性**: `method_id` / `callee_id` / `defined_class` / `self` /
`parameters` はそのメソッドのもの（ネイティブのフレームから取る。
名前は、呼び出しに使われた名前で引いたメソッドがそのフレームの `FuncId`
なら、その定義の名前と呼ばれた名前。`alias foo size` の `foo` は
`:size` / `:foo`、`String#length` は `:length` / `:length`。#3211）、
`path` / `lineno` は呼び出した Ruby のフレームの位置、`binding` は nil
（CRuby と同じ）。

**`enable(target:)`** は CRuby と同じく C のイベントを上げない（対象の
命令のイベントだけを有効にする）。求めても例外にはならない。

### 4.15 `set_trace_func`

`Kernel#set_trace_func(proc)` / `Thread#set_trace_func(proc)` /
`Thread#add_trace_func(proc)` は Rust のメソッドで（CRuby と同じく C の
メソッドなので、自分の `c-call` / `c-return` が見える）、ハンドラを
TracePoint に載せるのは `TracePoint.__trace_func`
（`builtins/tracepoint.rb`）。イベントは `line` `class` `end` `call` `return`
`c-call` `c-return` `raise` で、ハンドラには
`(event, path, lineno, method_id, binding, defined_class)` を渡す（`b_call` 等は
渡さない。CRuby と同じ）。`set_trace_func` はプログラム全体の、
`Thread#set_trace_func` はそのスレッドのハンドラを入れ替え（nil で外す）、
`add_trace_func` は足す。足したハンドラは新しいものから呼ばれる（フック表の
順）。最初のイベントは自分を有効にした `set_trace_func` の `c-return`
（スタブを通っていない呼び出しなので `trace_func` が手で上げる）、最後は
外す `set_trace_func(nil)` の `c-call`。Proc でも nil でもない引数は
TypeError（`trace_func needs to be Proc`）。`add_trace_func` は nil も
TypeError。

## 5. 今後の段階

1. **第 1 段（済）**: クラス、遅い経路のイベント、`ruby/debug.h`。VM と JIT の
   通常経路は無変更。
2. **第 2 段（済）**: trace mode と `:call` `:return` `:b_call` `:b_return`
   `:line`、および `:rescue`（§4.5〜§4.8）。当初は第 4 段にしていた
   `enable(target:)` / `target_line:` も、フィルタとして入れた（§4.9）。
3. **第 3 段（済）**: `:c_call` / `:c_return`（Rust 製メソッドの呼び出し。§3 の
   規則どおり）と、それを含む `:a_call` / `:a_return`（§4.14）。
4. **`:script_compiled` / `:fiber_switch`（済）**: どちらもランタイムの中で
   起きるので、第 3 段を待たずに入れた（§4.10、§4.11）。
5. **`set_trace_func`（済）**: 第 3 段の上に載せた（§4.15）。
6. **その後**: trace mode で走るコードをイベント付きでコンパイルすること
   （いまはインタプリタだけ）、`:line` を安くすること（§8）。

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

- `locations` = `Kernel.__inspector_locations`（`caller_locations(0)` と同じ
  並びだが、`<internal:...>` のフレームを隠さず、呼び出し元の行にも移さない。
  CRuby の debug inspector と同じで、irb の `debug` はこの path で
  `Binding#irb` のフレームを除く）
- `frames` = `Kernel.__debug_frames`（`locations` と同じフレームの並びで、
  1 フレームにつき `[self, class, binding, iseq]`）

を取り、`func(dc, data)` を呼ぶ。2 つは同じ歩き方（透過ネイティブフレームを
飛ばす規則も同じ）なので添字が揃う。

- `rb_debug_inspector_frame_binding_get` は、Rust / C のフレームでは nil、
  Ruby のフレームでは §4.2 の規則で取れるときだけ Binding。`:raise` のフックの
  中から開いたときは、イベントで止まったフレームが「そのまま渡せる」扱いに
  なるので、送出したフレームから外側の Binding が並ぶ（bindex の使い方）。
- `rb_debug_inspector_frame_class_get` はフレームのメソッドが定義されている
  クラス（メソッドの外は nil）。
- `rb_debug_inspector_frame_iseq_get` は Ruby のフレーム（Ruby で書いた
  core メソッドのフレームを含む）では命令列オブジェクト（§4.12）、C / Rust
  のフレームでは nil。命令列の無いフレームは Binding も nil（CRuby の C
  フレームと同じ）。
- `rb_debug_inspector_frame_depth` / `rb_debug_inspector_current_depth` は
  相対的な深さとしてだけ意味を持つ（CRuby と同じく差を取って使う）。

### 6.3 動くようになった gem

- **bindex**（web-console の依存）: `:raise` のフックで例外にスタックの
  Binding を付ける。`Exception#bindings` と `Skiptrace.current_bindings` が
  CRuby と同じ結果になる。
- **debug_inspector**: `DebugInspector.open { |dc| ... }`。
- **debug**（1.11.1）: C 拡張がビルドでき、命令列オブジェクト（§4.12）と
  `objspace` の代わり（`stdlib/objspace.rb`）で、デバッガとして動く。
  `debugger` / `binding.break` で止まり、`p` / `info locals` / `bt` / `up` /
  `down` / `n` / `s` / `finish` / `b 行` / `watch` / `c` の出力と止まる位置は
  CRuby 4.0.9 と同じ（Rails の `bin/rails runner` の中でも）。`trace call`
  は `:c_call` が要るので第 3 段待ち。

未実装: `rb_profile_frames` の系列、`rb_add_event_hook` の系列、postponed
job。参照するだけならロードでき、呼ぶと `NotImplementedError`
（`doc/c_api.md` §3.16）。

## 7. CRuby との違い

意図したもの:

- Ruby で書かれた core メソッド（`Array#each`、`Integer#times`、`Kernel#loop`
  など）は `:call` / `:return` と本体の `:line` を上げる（§3）。
- Ruby フレームと C フレームの区分は monoruby での実装言語で決まる（§3）。
  例: `Kernel#Integer` は monoruby では Rust なので、`Integer("z")` の `:raise`
  は `method_id == :Integer` の C フレームとして報告され、`path` は呼び出し元。
  同じ理由で、`Integer#-@` や `Kernel#Integer` は `:c_call` を上げ、Ruby 製の
  core メソッド（`Array#each`、`Class#new`）の中で呼ばれた Rust 製メソッドの
  `:c_call` が `<internal:...>` の位置で見える（§3）。そのため、フックが
  要素を足していく配列に Ruby 製の core メソッド（`Array#tally` など）を
  トレース中に使うと、走査の中の呼び出しが配列を伸ばし続けて終わらない
  （CRuby では C なので起きない。`:line` のフックでも同じ）。
- 命令列は `RubyVM::InstructionSequence` ではなく
  `TracePoint::InstructionSequence`（§4.12）。`rescue` / `ensure` 節は別の
  命令列にならない。
- debug inspector の `backtrace_locations` で、C フレームの位置が呼び出し元の
  行になる（CRuby は path が nil、行が 0。debug gem の `bt` では
  `#<none>:0` と出る所）。
- Ruby で書いた core メソッド（`Array#each` など）のフレームは、debug
  inspector で Binding と命令列を持ち、Binding の `source_location` は
  `<internal:array>` の行になる。`backtrace_locations` もその行を示す。
  CRuby でも Ruby で書かれた内部メソッドは同じ（YJIT の `Array#each`、
  `Kernel#tap`。#2386）。

実装上の制約によるもの:

- `raise` が例外を作るときに CRuby が呼ぶ `exception` / `initialize` /
  `backtrace` の `:c_call` は上がらない（Rust の中で直接作る）。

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
- `:line` は「命令にならない文は上げない」点は同じだが、何が命令にならないかは
  コンパイラごとに違う。分かっている差: 値を使わない静的な配列リテラル
  （`[1, 2]` だけの文）で monoruby は `:line` を上げる（monoruby は使わない
  配列も作る命令を出し、CRuby は何も出さない）。
  `ensure` 節の最後の文が値を使わない式のとき、CRuby はその行を次の
  `leave` の行として報告する。`for` の本体が変数 1 つだけのとき。
- UTF-8 として不正なバイトを含むソースは、保持しているソース文字列が
  置換文字入り（`from_utf8_lossy`）なので、再パースしたノードの位置が
  ソースマップとずれ、`:line` が落ちたりずれたりし得る。
- `enable(target:)` でも対象の外のコードがインタプリタで走る（§4.9）。
- trace mode に入った時点でサスペンド中の Fiber のコンパイル済みフレームは、
  そのフレームを出るまでイベントを上げない（§4.5）。
- `:script_compiled` の `method_id` は、`module_eval` で呼んでも
  `:class_eval`（monoruby では別名。CRuby は別々に定義している）。
  `require` の `path` / `lineno` は `require` を書いた場所（CRuby は rubygems
  が `Kernel#require` を包んでいるので `kernel_require.rb` の行になる）。
  autoload で読まれたファイルは、定数を参照した Ruby フレームのイベントに
  なる（`require` のフレームが無い）。
- `:fiber_switch` でコンパイル済みの `Fiber.yield` に戻ったとき、
  `tp.binding` は nil（§4.11）。同じ場所に `Fiber#raise` で注入された例外の
  `:raise` は、コンパイル済みのときは yield を書いた Ruby フレームのイベント
  になる（`method_id` がそのメソッド。インタプリタと CRuby は `:yield`）。
- 外部列挙のファイバの中の Ruby 製 core メソッド（`Array#each` など）の
  フレームは Ruby フレームとして見える（§3）。CRuby では `path` が nil の所で
  `<internal:array>` になる。

## 8. 検証

- `monoruby/tests/tracepoint.rs` — 属性、1 回の送出に 1 回、フックの順序と
  再入、フックが上げる例外、Binding への書き込み、コンパイル済みの呼び出し元、
  `target_thread`、クラス本体のあらゆる出方、スレッドのイベント、メソッドと
  ブロックの出入り（巻き戻りで出るフレームを含む）、`:line`（複数行の式、
  ループ、`begin` / `rescue` / `ensure`）、`:rescue`（節のあらゆる形、
  `:raise` との順、`binding`、例外を上げるフック、`target:`）、
  コンパイル済みフレームの途中からの
  有効化と無効化、trivial メソッド、スレッドと Fiber、`enable(target:)` と
  `target_line:`、`:script_compiled`（`eval` 系の全入口、`require` / `load`、
  上がらない場合、属性、例外を上げるフック）、`:fiber_switch`（開始、
  resume / yield / transfer、例外で終わるファイバ、`Fiber#raise`、別スレッド、
  `target_thread`、コンパイル済みの `Fiber.yield`、中断中に有効化した場合、
  例外を上げるフック、外部列挙）、ファイバをまたぐ `:raise`、フックの中で
  作ったファイバ、フックの中の `caller_locations` / `caller` の行、
  `load` / `require` したファイルと `eval` の 1 行目の `:line`、
  `:script_compiled` の命令列（種類、位置、引数、イベントの行、子。CRuby 側は
  `to_a` から同じ形にして比べる）、`objspace`、`:c_call` / `:c_return`（JIT を
  温めた後の演算子・インデックス・属性・`Struct` のアクセサ、`!=` の中の
  `==`、`send` / `Proc#call`、例外で抜ける場合と例外を上げるフック、
  `target:`、トレース中に定義したメソッド、トレース中の演算子の再定義）、
  `set_trace_func` と `Thread#set_trace_func` / `#add_trace_func`。
  スナップショットオラクルで CRuby 4.0.9 と比較（JIT を温めた
  25 回の繰り返し込み。つまり毎回 trace mode に入って出る）。全イベントを
  受け付けること、イベント無しの `TracePoint.new`、`tracepoint.rb` を追跡
  しないこと、`TracePoint::InstructionSequence.of` と `enable(target: iseq)`、
  debug gem 用の `ObjectSpace.each_iseq` / `DEBUGGER__::RubyVM` は直接検査。
- `monoruby/src/builtins/tracepoint.rs` の単体テスト — `:rescue` のフック、
  `:fiber_switch` と `:script_compiled` のフックでは trace mode に入らず
  コンパイル済みコードが残ること、`:line` では消えること
  （`Store::trace_level` と `ISeqInfo::has_jit_code` を直接見る）、
  `:c_call` で消え、`disable` でネイティブの入口と基本演算の判定が戻って
  再びコンパイルされること。
- `monoruby/src/parser/trace_lines.rs` の単体テスト — どのノードがフラグ付きか。
- `monoruby/tests/capi/capi_trace.{c,rb}` — 同じ C ソースを CRuby と monoruby
  でビルドして出力を比較（`tests/capi.rs`）。C のフック、`rb_tracearg_*`
  （`return_value` を含む）、debug inspector（フレームごとの命令列を
  `rb_iseq_realpath(rb_iseqw_to_iseq(iseq))` まで）、bindex と同じ「`:raise` の
  フックから inspector を開く」形。
- ruby/spec: `core/tracepoint` は 79 例すべて（第 1 段では 18）、
  `core/kernel/set_trace_func_spec` も全通過。`optional/capi` の
  `tracepoint_spec` は全通過。
- コスト（何もトレースしていないとき。cachegrind の Ir、release）:

  | | 導入前 | 第 1 段 | 第 2 段 |
  | --- | ---: | ---: | ---: |
  | 起動（`-e ''`） | 234,256,509 | 234,520,271 (+0.11%) | 234,813,443 (+0.24%) |
  | `benchmark/app_fib.rb` | 856,617,867 | 856,955,130 (+0.04%) | 856,930,129 (+0.04%) |
  | `benchmark/so_nbody.rb` | 1,770,310,922 | 1,769,883,591 (−0.02%) | 1,770,137,149 (−0.01%) |

  第 2 段の起動の増分（約 30 万 Ir）はバイトコード生成の側にある
  （`cur_loc` の出し入れ、`rescue` 節の記録、`# monoruby-untraced` の検出。
  検出は `# monoruby-hidden-ivars` と 1 回の走査にまとめてある）。実行中の
  コードは変わらない。遅い経路のマイクロベンチは第 1 段から、Ruby の
  `raise` + `rescue` 1 回あたり約 45 Ir（+0.4%。`handle_error` が出るフレームの
  `:return` を見る分）、クラス本体の出入りは変わらず。
- 速度（トレース中。`fib(27)`、release、秒。イベント数は CRuby と一致）:

  | | monoruby | CRuby 4.0.9 | CRuby + YJIT |
  | --- | ---: | ---: | ---: |
  | トレース無し（`fib(32)`） | 0.020 | 0.148 | 0.020 |
  | `:call` のフック（64 万イベント） | 0.062 | 0.046 | 0.046 |
  | `:line` のフック（127 万イベント） | 0.176 | 0.078 | 0.081 |
  | フックを外した後（`fib(32)`） | 0.019 | 0.130 | 0.148 |

  `:line` は全命令の前で Rust の関数を呼ぶので CRuby の 2 倍強かかる（iseq
  ごとにサイトのある命令だけを止めるようにすれば縮む。未着手）。フックを
  外した後は、捨てたコードが温まり直して元の速度に戻る。
- `:rescue` を trace mode から外した効果（release。`:rescue` のフックを
  有効にしたまま、`fib(27)` を 10 回、うち 5 回は `rescue` 節の中から）:

  | | trace mode で上げていた版 | 一致判定から上げる版 | CRuby 4.0.9 | CRuby + YJIT |
  | --- | ---: | ---: | ---: | ---: |
  | フック無し | 0.019 | 0.019 | 0.118 | 0.020 |
  | `:rescue` のフック（5 イベント） | 0.52 | 0.019 | 0.121 | 0.019 |

  追跡していないときのコストは節の一致 1 回につき、クラスを書いた節で
  約 16 Ir、クラスを書かない `rescue` で約 35 Ir（`RescueTEq` に揃えた分を
  含む。`raise` + `rescue` 1 回の 0.3〜0.6%）。起動は +0.05%（約 11 万 Ir。
  `bytecodegen` 内のインライン化のされ方が変わった分で、処理は増えて
  いない）。
- `:script_compiled` / `:fiber_switch` のコスト（release。cachegrind の Ir は
  追跡していないときの、導入直前の master との差）:

  | | 導入前 | 導入後 | 1 回あたり |
  | --- | ---: | ---: | --- |
  | 起動（`-e ''`） | 234,758,685 | 234,753,584 | |
  | `Fiber#resume` + コンパイル済みの `Fiber.yield` を 20 万往復 | 456,559,032 | 458,451,588 (+0.41%) | 1 往復 +9.5 Ir（約 1,110 Ir 中） |
  | `Enumerator#next` を 10 万回 | 370,079,823 | 373,371,659 (+0.89%) | 1 回 +33 Ir（約 1,350 Ir 中。大半は周辺のインライン化のされ方の変化） |
  | `Fiber.new { 1 }.resume` を 2 万回 | 982,286,392 | 983,250,400 (+0.10%) | 1 回 +48 Ir |
  | `eval("1 + 1")` を 2 万回 | 1,186,246,662 | 1,185,330,742 (−0.08%) | 差なし |
  | `benchmark/app_fib.rb` | 856,884,615 | 856,828,368 (−0.01%) | |
  | `benchmark/so_nbody.rb` | 1,770,134,772 | 1,770,194,065 (+0.00%) | |

  コンパイル済みの `Fiber.yield` に足したのは `testb` と分岐 1 つ。Rust 側は、
  追跡していないとき `Result<Value>`（この計測の時点では `MonorubyErr` を値で含み、約 200 バイト）
  を余計に動かさないよう、ビットを見てから結果を作る関数を末尾で呼ぶ形に
  してある（素直に書いた最初の版は 1 往復 +47 Ir だった）。

  フックを有効にしたとき（秒。`fib(27)` を 10 回と、その間に resume と
  `eval` を 1 回ずつ / resume + yield を 20 万往復。イベント数は CRuby と
  一致）:

  | | monoruby | CRuby 4.0.9 | CRuby + YJIT |
  | --- | ---: | ---: | ---: |
  | フック無し | 0.019 / 0.019 | 0.119 / 0.017 | 0.018 / 0.024 |
  | `:fiber_switch` のフック（40 万イベント） | 0.019 / 0.052 | 0.118 / 0.033 | 0.018 / 0.039 |
  | `:script_compiled` のフック（10 イベント） | 0.019 / 0.019 | 0.120 / 0.017 | 0.018 / 0.025 |

  どちらのフックでも `fib` はコンパイル済みのまま走る。
- `:c_call` / `:c_return` と `set_trace_func` のコスト（release）。追跡して
  いないときの cachegrind の Ir（導入直前の master 0065118 との差）:

  | | 導入前 | 導入後 | |
  | --- | ---: | ---: | --- |
  | 起動（`-e ''`） | 238,101,482 | 237,598,737 (−0.21%) | |
  | `benchmark/app_fib.rb` | 859,857,750 | 859,769,229 (−0.01%) | |
  | `benchmark/so_nbody.rb` | 1,738,579,323 | 1,739,048,297 (+0.03%) | |
  | 6 種の値に対する `x != "a"` を 20 万回 | 344,496,813 | 345,423,449 (+0.27%) | 1 回 +4.6 Ir（`BasicObject#!=` が `native_traced` を見る分） |

  インタプリタと JIT のコードは変わらない（切り替えは `codeptr` と
  `bop_flags` の書き換えだけ）。

  フックを有効にしたとき（秒。`fib(27)` の間だけ有効にし、外した後に
  `fib(32)`。イベント数は CRuby と一致）:

  | | monoruby | CRuby 4.0.9 | CRuby + YJIT |
  | --- | ---: | ---: | ---: |
  | `:c_call` / `:c_return` のフック（318 万イベント） | 0.57 | 0.25 | 0.25 |
  | 外した後（`fib(32)`） | 0.022 | 0.46 | 0.32 |
  | `set_trace_func`（508 万イベント） | 5.3 | 1.04 | 1.01 |
  | 外した後（`fib(32)`） | 0.024 | 0.33 | 0.35 |

  `:c_call` は 1 イベントあたり CRuby の 2 倍強。`set_trace_func` は 5 倍で、
  1 イベントごとにハンドラへ渡す 6 つの属性を `Kernel.__tp_attr` で 1 つずつ
  取り、`binding` を作るため（属性をまとめて取る入口を作れば縮む。未着手）。
