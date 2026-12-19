# Coverage

`Coverage`（CRuby の `ext/coverage`）の実装。段階 1 として lines、methods、eval、`line_stub` と API 一式を持つ。branches と oneshot_lines はまだ無い（`Coverage.setup` が `NotImplementedError` を投げ、`Coverage.supported?` が `false` を返す）。

関係するファイル:

| ファイル | 役割 |
|---|---|
| `monoruby/src/coverage.rs` | 計数の状態（`Coverage`、`Store::coverage`）。ファイルごとのカウンタ、メソッドのカウンタ、suspend / resume、結果のスナップショット |
| `monoruby/src/bytecodegen/coverage.rs` | 計測中にコンパイルされる本体へ `Cover` 命令を差し込む |
| `monoruby/src/parser/trace_lines.rs` | `SourceLines::line_sites`: 行の数え場所。TracePoint の `:line` と共通 |
| `monoruby/src/builtins/coverage.rs` | ネイティブ側のプリミティブ（`__setup`、`__peek` など） |
| `monoruby/stdlib/coverage.rb` | `coverage.so` と `lib/coverage.rb` の代わり。オプションの解釈と結果の形は coverage.c をなぞる |

## 1. 方式: 計数命令

CRuby は計測開始後にコンパイルした iseq にカウンタ配列を持たせ、イベントフック（`RUBY_EVENT_COVERAGE_LINE`、メソッドは `RUBY_EVENT_CALL`）で数える。フックが入ると YJIT は実質止まる（optcarrot で 177 fps → 9 fps）。

monoruby では、`Coverage.setup` の後にコンパイルされる単位（`require` / `load` したファイル、`eval: true` のときパスを渡した `eval`）のバイトコードに `Cover(addr)` 命令を入れ、VM も JIT もその場の `u64` に 1 を足す。JIT コードは捨てない。

- 命令: opcode 9、wl 形式で第 2 ワードがカウンタのアドレス。VM ハンドラは x86-64 で `mov rax, [r13-8]; add qword [rax], 1`、aarch64 で load / add / store。
- JIT: `TraceIr::Cover` → `AsmInst::Cover`。x86-64 は `movabs rax, addr; add qword [rax], 1`。純粋な副作用なので型の状態に影響せず、frameless インライン化の許可リストにも入る。
- 単位全体（中の `def` 本体も）はロード時にバイトコードになるので（遅延するのは AST の lowering だけ）、行が `nil` か `0` かはロード時に決まる。
- 計測中にコンパイルした本体には `ISeqHint`（定数返しなど自明な本体の畳み込み）を付けない。付けると呼び出しが消えて数えられない。
- カウンタは解放しない。`Coverage.result` で止めても、コンパイル済みのコードはそのアドレスに足し続けるので、止めたファイルのカウンタは `retired` に移すだけにする。

### 1.1 suspend / resume

`Cover` は計測状態を見ずに常に足す（分岐を入れないため）。報告する値は「生の値 − 基準」で、suspend 時に生の値を `snap` に写し、その間は `snap − 基準` を報告する。resume 時に、停止中に増えた分（生 − snap）を基準に足す。`clear` は基準を今の値にする。

### 1.2 行

数える場所は TracePoint の `:line` と同じ規則（CRuby の `pm_compile_node` の改行フラグの規則を、iseq のソースマップの上で再現したもの。`doc/tracepoint.md` §4.7）。CRuby の行カバレッジもこの場所に置かれる。

- 行の場所が分かるのは命令列が出来上がってからなので、`Cover` はエンコードの直前にまとめて差し込む（`BytecodeGen::insert_coverage`）。ラベルはまだ記号なので、動かすのは命令番号を持つ表（ラベル、merge_info、rescue_sites、replay_spans、detached）だけ。
- ジャンプは飛び先の `Cover` に着地する（その文の行を数える）。ループ先頭（`LoopStart`）への後ろ向きジャンプはループの `Cover` を飛ばす（ループの行は入るときに 1 回）。メソッド入口の `Cover` も飛ばす（`redo` で呼び出しを数え直さない）。
- `Cover` はソースマップ上 `Loc::default()` を持つ。TracePoint の `:line` は元の命令に残る。
- ファイルの行数は改行の数（CRuby と同じく、改行で終わらない最後の行は数えない）。`SourceInfo` はコードの末尾に改行を足すので、足したかどうかを `newline_added` に持つ。

### 1.3 メソッド

`methods: true` のとき、計測中にコンパイルしたメソッド本体の入口（引数のデフォルト値の評価の後、CRuby の `:call` の位置）に `Cover` を置く。キー `[owner, name, 開始行, 開始桁, 終了行, 終了桁]` は `def` の範囲から作り、owner と name は定義のたびに記録する（`Coverage::method_defined`: `def`、`def obj.m`、`module_function`、`define_method`）。別名（`alias`）は CRuby と同じく出さない。

- `define_method` にブロックを渡したメソッド（bmethod）は、ブロック本体ではなくメソッドの呼び出しを数える（ブロックとしての呼び出しは数えない）。カウンタはエントリの `FuncKind::Proc` に付け、ラッパ（VM、多相呼び出し）と JIT の呼び出し側（単相呼び出しで本体へ直接入る経路）で足す。
- 計測していない `eval` でも、パスが計測中のファイルと同じなら中のメソッドの呼び出しは数える（CRuby は `:call` をどこでコンパイルされたメソッドでも数え、パスで振り分けるため）。

### 1.4 eval

CRuby の `pm_iseq_new_eval` と同じく、`eval: true` のとき、`eval` はそのパスのエントリが無ければ「改行の数 + first_lineno − 1」行のエントリを作る。数えるのはパスを渡した `eval` だけで、既定の `(eval at …)` はエントリだけ作って中身は `nil` のまま。

### 1.5 line_stub

CRuby の `lib/coverage.rb` は `RubyVM::InstructionSequence.compile_file` の `trace_points` を使うが、monoruby には `RubyVM` が無い。`Coverage.__line_stub` はファイルを `require` と同じようにコンパイルし（実行はしない）、行の場所だけを取り出す（`Coverage::request_stub` / `take_stub`）。

## 2. 行の規則で直したこと（TracePoint の `:line` にも効く）

- リテラル条件の `if` / `unless`（`if false`、`x unless true`、`if nil`）は、取る側の腕だけをコンパイルする。CRuby は `pm_compile_branch_condition` でジャンプにし、通らない腕は到達不能として消すので、その行は数えない。
- 値を使わない文のうち、インスタンス変数の読み出しと、リテラルだけの配列リテラルは命令を出さない（CRuby と同じく行にならない）。
- `ensure` 本体の例外経路のコピーは、CRuby では別の iseq になる。monoruby では同じ命令列の中にあるので、その範囲（再 raise まで）を `ISeqInfo::detached` に記録し、行の規則はそこで状態を退避して新しく始め、抜けたら戻す。以前は例外経路のコピーが行を取り、通常経路の `ensure` 本体の行に `:line` が出ていなかった。

## 3. コスト

release ビルド、cachegrind の Ir と壁時計（2026-12-19、x86-64）。

| ワークロード | 計測なし | lines を計測 | CRuby 4.0.9（計測なし → あり） |
|---|---|---|---|
| optcarrot（180 フレーム） | 5.30G Ir、930 fps | 5.92G Ir（+11.7%）、570 fps | interp 38 → 8.5 fps、YJIT 177 → 9 fps |
| fib(30) + ループ | 751M Ir、0.031 s | 879M Ir（+17%、起動 213M を除くと +24%）、0.045 s | interp 0.63 → 2.59 s、YJIT 0.21 → 2.68 s |

行ヒット数（optcarrot 276,921,250、fib + ループ 62,693,042）は CRuby と一致する。Ir の増分はほぼ「行ヒット × 2 命令」。壁時計の落ち方が Ir より大きいのは、行ごとのメモリへの read-modify-write（ストア）が律速になるため。

## 4. CRuby との違い

- branches と oneshot_lines は未実装。`Coverage.setup(:all)` も `NotImplementedError`。
- メソッドの回数は本体ごとに 1 つ。CRuby はメソッドエントリごとに数えるので、本体を共有するエントリ（`module_function` のインスタンス側と特異クラス側、`define_method(:x, instance_method(:y))`）はどちらにも合計の回数が出る（CRuby は呼ばれた側だけ）。
- `Coverage.setup` の前に読み込んだファイル、monoruby の組み込み（`builtins/`）は数えない。

ruby/spec の library/coverage は 186 例中 144 例が通る（残りは branches / oneshot_lines / `:all` の 40 例と、上のメソッドエントリ単位の回数の 2 例）。
