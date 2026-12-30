# Coverage

`Coverage`（CRuby の `ext/coverage`）の実装。lines、branches、methods、eval、`line_stub` と API 一式を持つ。oneshot_lines はまだ無い（`Coverage.setup` が `NotImplementedError` を投げ、`Coverage.supported?` が `false` を返す）。

関係するファイル:

| ファイル | 役割 |
|---|---|
| `monoruby/src/coverage.rs` | 計数の状態（`Coverage`、`Store::coverage`）。ファイルごとのカウンタ、メソッドのカウンタ、suspend / resume、結果のスナップショット |
| `monoruby/src/bytecodegen/coverage.rs` | 計測中にコンパイルされる本体へ `Cover` 命令を差し込む |
| `monoruby/src/parser/trace_lines.rs` | `SourceLines::line_sites`: 行の数え場所。TracePoint の `:line` と共通 |
| `monoruby/src/parser/branch_sites.rs` | `branch_bases`: 分岐（条件式とその腕）を CRuby が宣言する順に、CRuby の位置で列挙する |
| `monoruby/src/parser/prism_backend/lower.rs` | `Lowerer::mark_branch`: branches の計測中、各腕の先頭に `NodeKind::CoverBranch` を置く |
| `monoruby/src/builtins/coverage.rs` | ネイティブ側のプリミティブ（`__setup`、`__peek` など） |
| `monoruby/stdlib/coverage.rb` | `coverage.so` と `lib/coverage.rb` の代わり。オプションの解釈と結果の形は coverage.c をなぞる |

## 1. 方式: 計数命令

CRuby は計測開始後にコンパイルした iseq にカウンタ配列を持たせ、イベントフック（`RUBY_EVENT_COVERAGE_LINE`、メソッドは `RUBY_EVENT_CALL`）で数える。フックが入ると YJIT は実質止まる（optcarrot で 177 fps → 9 fps）。

monoruby では、`Coverage.setup` の後にコンパイルされる単位（`require` / `load` したファイル、`eval: true` のときパスを渡した `eval`）のバイトコードに `Cover(addr)` 命令を入れ、VM も JIT もその場の `u64` に 1 を足す。JIT コードは捨てない。

- 命令: opcode 9、wl 形式で第 2 ワードがカウンタのアドレス。VM ハンドラは x86-64 で `mov rax, [r13-8]; add qword [rax], 1`、aarch64 で load / add / store。
- JIT: `TraceIr::Cover` → `AsmInst::Cover`。x86-64 は `movabs rax, addr; add qword [rax], 1`。型の状態には影響せず、frameless インライン化の許可リストにも入る。ただし数えたことは観測できる副作用なので、`side_effect_guard` を下ろす。frameless の本体が何もしないうちに抜ける「やり直し（redo）」の出口は呼び出し側が呼び出しを丸ごとやり直すので、`Cover` の後で使うと二重に数える（`@fetch[addr][addr]` が `Method` を見つけたときなど）。`Cover` の後の出口はフレームを作る出口になる。
- frameless 化のサイズ制限（`FRAMELESS_MAX_BYTECODES`、チェーンの予算）は `Cover` を数えない（`ISeqInfo::covers`、`code_size`）。数えると、計測中は本体が制限を超えて frameless でなくなり、行+分岐の optcarrot で Ir が 1.2G 余計にかかっていた。
- 単位全体（中の `def` 本体も）はロード時にバイトコードになるので（遅延するのは AST の lowering だけ）、行が `nil` か `0` かはロード時に決まる。
- 計測中にコンパイルした本体には `ISeqHint`（定数返しなど自明な本体の畳み込み）を付けない。付けると呼び出しが消えて数えられない。
- カウンタは解放しない。`Coverage.result` で止めても、コンパイル済みのコードはそのアドレスに足し続けるので、止めたファイルのカウンタは `retired` に移すだけにする。

### 1.1 suspend / resume

`Cover` は計測状態を見ずに常に足す（分岐を入れないため）。報告する値は「生の値 − 基準」で、suspend 時に生の値を `snap` に写し、その間は `snap − 基準` を報告する。resume 時に、停止中に増えた分（生 − snap）を基準に足す。`clear` は基準を今の値にする。

### 1.2 行

数える場所は TracePoint の `:line` と同じ規則（CRuby の `pm_compile_node` の改行フラグの規則を、iseq のソースマップの上で再現したもの。`doc/tracepoint.md` §4.7）。CRuby の行カバレッジもこの場所に置かれる。

- 行の場所が分かるのは命令列が出来上がってからなので、`Cover` はエンコードの直前にまとめて差し込む（`BytecodeGen::insert_coverage`）。ラベルはまだ記号なので、動かすのは命令番号を持つ表（ラベル、merge_info、rescue_sites、replay_spans、detached）だけ。
- ジャンプは飛び先の `Cover` に着地する（その文の行を数える）。ループ自身の後ろ向きジャンプ（と `next`）の飛び先ラベル（`BytecodeGen::loop_heads`）はループの `Cover` を飛ばす（ループの行は入るときに 1 回）。同じ場所を指す別のラベル（直前の `if` の出口など）は飛ばさない。命令番号で見分けていたときは `g if c` の直後の `while` の行が 0 回になっていた。メソッド入口の `Cover` も飛ばす（`redo` で呼び出しを数え直さない）。
- `Cover` はソースマップ上 `Loc::default()` を持つ。TracePoint の `:line` は元の命令に残る。
- ファイルの行数は改行の数（CRuby と同じく、改行で終わらない最後の行は数えない）。`SourceInfo` はコードの末尾に改行を足すので、足したかどうかを `newline_added` に持つ。

### 1.3 メソッド

`methods: true` のとき、計測中にコンパイルしたメソッド本体の入口（引数のデフォルト値の評価の後、CRuby の `:call` の位置）に `Cover` を置く。キー `[owner, name, 開始行, 開始桁, 終了行, 終了桁]` は `def` の範囲から作り、owner と name は定義のたびに記録する（`Coverage::method_defined`: `def`、`def obj.m`、`module_function`、`define_method`）。別名（`alias`）は CRuby と同じく出さない。

- `define_method` にブロックを渡したメソッド（bmethod）は、ブロック本体ではなくメソッドの呼び出しを数える（ブロックとしての呼び出しは数えない）。カウンタはエントリの `FuncKind::Proc` に付け、ラッパ（VM、多相呼び出し）と JIT の呼び出し側（単相呼び出しで本体へ直接入る経路）で足す。
- 計測していない `eval` でも、パスが計測中のファイルと同じなら中のメソッドの呼び出しは数える（CRuby は `:call` をどこでコンパイルされたメソッドでも数え、パスで振り分けるため）。

### 1.4 eval

CRuby の `pm_iseq_new_eval` と同じく、`eval: true` のとき、`eval` はそのパスのエントリが無ければ「改行の数 + first_lineno − 1」行のエントリを作る。数えるのはパスを渡した `eval` だけで、既定の `(eval at …)` はエントリだけ作って中身は `nil` のまま。

### 1.5 分岐

`branches: true` のとき、条件式の腕ごとにカウンタを 1 つ持ち、腕の先頭の `Cover` で数える。対象は CRuby と同じく `if` / `unless`（三項演算子、修飾子形を含む）、`while` / `until`、`case` / `when`、`case` / `in`、`&.` の呼び出し。

- **分岐表**（`parser::branch_bases`）: 単位の開始時（`Coverage::begin_unit`）にソースを prism でもう一度パースし、CRuby のコンパイラ（`prism_compile.c` の `decl_branch_base` / `add_trace_branch_coverage`）が分岐を宣言する順に木を辿る。結果の通し番号はこの順で決まる。順番はソース順と違うところがある: `if` は条件式の後、`while` は本体と条件式の前、主語のある `case` は各節の後に主語、`begin` は `ensure` 本体 → `rescue` 節 → 本体 → `else`、`a rescue b` は `b` が先、`unless` は `else` 節が先（CRuby は `unless c; a; else; b; end` を `if c; b; else; a; end` としてコンパイルする）。位置（行、桁はバイト）も CRuby が選ぶノードから取る（`then` の腕が空の `if` は条件式の終わり、`else` の無い `if` / `case` の `else` は条件式全体、`&.` は呼び出しの先頭から名前・引数・閉じ括弧のいちばん後ろまで）。
- **リテラル条件**: CRuby は条件式が片側にしか飛ばない `if` / `unless`（`if true`、`if nil`、`if (1)`、`if x && false` など、`pm_compile_branch_condition` の規則）を分岐として宣言せず、通らない側はコンパイルもしない（中の分岐も出ない）。`cond_refs` がこの規則をなぞる。`while` / `case` / `&.` は常に宣言する。`in` 節のガード（`in x if c`）と `defined?(a&.b)` の中は分岐にならない。
- **マーカー**: 腕の先頭がどこかは lowerer が知っている（`case` / `in` は if の連鎖に展開されるので、bytecodegen からは見えない）。branches の計測中（`vm::BRANCH_MARKERS`、パース時に `DeferCtx::branch_markers` に写す）は、lowerer が腕の本体の先頭に `NodeKind::CoverBranch(キー, 腕番号)` を置く。キーはノードの種類と範囲。bytecodegen はこれを分岐表で引いて `Cover` を出す（ソースマップは `Loc::default()` なので行の規則には見えない）。`else` の無い `if` / `case` には空の `else` の腕を作ってそこに置く。
- **`&.`**: 腕が式の中にあるので、bytecodegen（`gen_method_call`、`gen_safe_nav_attr_assign`）が呼び出しの範囲をキーにして引き、nil 判定の後（`then`）と nil の飛び先（`else`）に `Cover` を置く。nil の飛び先が呼び出しの後ろと合流する形では、計測中だけ `else` 用の小さなブロックを作る。
- 同じノードを 2 回コンパイルするところ（`ensure` 本体の通常経路と例外経路）は、同じキーで同じカウンタを引く。

### 1.6 line_stub

CRuby の `lib/coverage.rb` は `RubyVM::InstructionSequence.compile_file` の `trace_points` を使うが、monoruby には `RubyVM` が無い。`Coverage.__line_stub` はファイルを `require` と同じようにコンパイルし（実行はしない）、行の場所だけを取り出す（`Coverage::request_stub` / `take_stub`）。

## 2. 行の規則で直したこと（TracePoint の `:line` にも効く）

- `in` 節のガード（`in x if c`）に `:line` を出していた（prism はどこにある `if` にも改行フラグを付ける）。CRuby はガードをパターンと一緒にコンパイルし、行にしない。ただしパターンが値だけ（`in String unless s.empty?` の `String` など、CRuby の単純パターンのノード）のときは、その文の行を数える（`trace_lines.rs` の `is_value_pattern`）。
- リテラル条件の `if` / `unless`（`if false`、`x unless true`、`if nil`）は、取る側の腕だけをコンパイルする。CRuby は `pm_compile_branch_condition` でジャンプにし、通らない腕は到達不能として消すので、その行は数えない。
- 値を使わない文のうち、インスタンス変数の読み出しと、リテラルだけの配列リテラルは命令を出さない（CRuby と同じく行にならない）。
- `ensure` 本体の例外経路のコピーは、CRuby では別の iseq になる。monoruby では同じ命令列の中にあるので、その範囲（再 raise まで）を `ISeqRare::detached`（`ISeqInfo::rare`） に記録し、行の規則はそこで状態を退避して新しく始め、抜けたら戻す。以前は例外経路のコピーが行を取り、通常経路の `ensure` 本体の行に `:line` が出ていなかった。

## 3. コスト

release ビルド、cachegrind の Ir と壁時計（2026-12-19、x86-64）。壁時計は 5 回の中央値（揺れは ±15% ほど）。

| ワークロード | 計測なし | lines | lines + branches | CRuby 4.0.9 YJIT（なし → lines → lines + branches） |
|---|---|---|---|---|
| optcarrot（180 フレーム） | 5.36G Ir、884 fps | 6.16G Ir（+14.9%）、540 fps | 6.52G Ir（+21.6%）、346 fps | 191 → 8.6 → 7.5 fps |
| fib(30) + ループ | 754M Ir | 879M Ir（+16.7%） | 945M Ir（+25.4%） | |

ヒット数は CRuby と一致する（optcarrot: 行 276,965,005、分岐 457 個で 139,742,194。fib + ループ: 行 62,693,042、分岐 32,692,537）。Ir の増分は行ヒットあたり約 2.9、分岐ヒットあたり約 2.5 命令。壁時計の落ち方が Ir より大きいのは、カウンタごとのメモリへの read-modify-write（ストア）が律速になるため。lines の Ir が段階 1 の測定（+11.7%）より増えたのは、§1 の redo の修正で、計測中の frameless 本体が redo の出口を使えなくなったため。

## 4. CRuby との違い

- oneshot_lines は未実装。
- 分岐表は単位のソースを eval の外側のスコープ無しでパースし直して作るので、外側のローカル変数でパースが変わる eval（`a [1]` など）では、分岐の範囲が lowerer の見たものとずれて数えられないことがあり得る。
- メソッドの回数は本体ごとに 1 つ。CRuby はメソッドエントリごとに数えるので、本体を共有するエントリ（`module_function` のインスタンス側と特異クラス側、`define_method(:x, instance_method(:y))`）はどちらにも合計の回数が出る（CRuby は呼ばれた側だけ）。
- 腕が値を使わないリテラルだけのとき（`if c; 1; else; ...; end`、branches も計測しているときは `if c; 2; end` も）、CRuby はその腕の行イベントを腕の終わりの `jump` 命令に付け、`jump` の行、つまり `if` の行として数える（`if` の行がもう 1 回数えられ、腕の行は `nil`）。monoruby は再現しない（腕の行は `nil`、`if` の行は 1 回）。TracePoint の `:line` も同じ。
- `Coverage.setup` の前に読み込んだファイル、monoruby の組み込み（`builtins/`）は数えない。

ruby/spec の library/coverage は 186 例中 182 例が通る（残りは oneshot_lines の 2 例と、上のメソッドエントリ単位の回数の 2 例）。
