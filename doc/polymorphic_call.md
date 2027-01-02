# レシーバ多相なコールサイト

**Kind**: reference。レシーバのクラスが実行ごとに変わるコールサイトを JIT が
どう扱うかをまとめる。観測（VM の多相検出と PMC）、消費（集合ガード、PIC、
二項演算・`[]` の dispatch、generic send の残余）、残っている設計上の論点の
順に述べる。

自フレームの self クラスによる本体の切り替え（メソッド入口のクラス dispatch
stub と megamorphic gate）は別の仕組みで、`docs/src/jit-compiler.md` と
`globals/store/class_dispatch.rs` を参照。

---

## 1. 背景: 単相前提のガード

JIT のメソッド呼び出しは、VM のインラインキャッシュ（receiver class →
FuncId、1 エントリ）を元に組み立てる。キャッシュされたクラスでレシーバ
クラスガードを発行し、ガードの内側で FuncId を確定させ、インライン生成器
（`inline_info.get_inline`）か直接呼び出しへ落とす。単相のサイトではこれで
十分だが、多相のサイトではガード失敗のたびに side exit する。

典型は nil との二相である。Ruby の慣用句はレシーバが nil かもしれない
場所でこそメソッドを呼ぶ。

```ruby
return 1 if left.nil?        # left は Array か nil（binarytrees の item_check）
limit = to unless to.nil?    # to は Numeric か nil（numeric.rb の step）
if by == nil ...
```

二項演算子でも同じことが起きる。rubykon の `group_id_of(id) ==
captured.identifier` は左辺が `Array` の要素で、ヒットなら `Integer`、
ミスなら `NilClass` になる。

## 2. VM による多相の検出

VM は実行時に多相を検出し、バイトコードの `opcode_sub` バイトに書き込む。
TraceIR はそれを `polymorphic` として読む。

| 経路 | クラスの保存 | `opcode_sub` の検出 |
|---|---|---|
| メソッド呼び出し slow path（`vmgen/method_call.rs`） | ✓ | ✓ |
| binop / cmp generic（`vm_generic_binop` → `vm_save_binary_class`） | ✓ | ✓ |
| binop / cmp fixnum fast path（`vm_save_binary_integer`） | 上書きのみ | ✗（多相サイトは必ず generic を通るので無害） |
| x86-64 の単項 `+` / `-` の fixnum fast path（`vm_save_unary_integer`） | 初回のみ | 別の型を初めて置き換えるときは generic へ |
| unop generic（`vm_save_lhs_class` / `a64_save_lhs_class`） | ✓ | ✓ |
| Index / StoreIndex（VM 命令内で `vm_save_binary_class` を流用） | ✓ | ✓ |

callsite はメソッド呼び出しのほか UnOp / BinOp / Cmp / Index / StoreIndex
にもあり（`bytecodegen/encode.rs` の `new_callsite` +
`new_callsite_map_entry`）、`ISeqInfo::callsite_map` で `CallSiteInfo` に
届く。例外は `RescueTEq` だけである（rescue 節のマッチ専用で IC を持たない）。

### 単項演算の PIC

x86-64 の単項 `+` / `-` は、初めて fixnum を観測したことを、単項演算の
メソッド解決では使わない `CLASS2` に記録する。先に fixnum が来た場合は
`CLASS1` にも記録し、別の型が来た時点で `vm_save_lhs_class` が両方の型を
PMC に入れる。別の型が先に来た場合は、初回の fixnum を generic 経路で処理して
両方を記録する。以後の fixnum は `CLASS1` を更新しない。このため型が交互に
現れても、毎回 PMC を更新する必要がない。

`unary_op` は静的に確定した型を優先する。型が未確定で `polymorphic` が
立っていれば、通常の呼び出しと同じ `compile_pic_call` を試す。Ruby で
実装された組み込み処理は起動時の演算子定義を使うため、この処理から除外する。
単相でコンパイルした後に型が変わると、ガード失敗が一定回数に達した時点で
`BecamePolymorphic` により再コンパイルする。整数の符号反転でオーバーフロー
しただけでは多相フラグが立たないため、これによる再コンパイルは起きない。

`Integer#-@` と `Float#-@` は別の分岐でそれぞれのインライナを使う。
単項プラスは両クラスとも `Numeric#+@` を継承するので、メソッド解決後の
`FuncId` は同じになる。ただし、`numeric_pos_gen` はレシーバの型を使って
Integer と Float の処理を選ぶ。分岐を統合すると型を一つに確定できず、
このインライナを使えない。

そこで `pic_groups` は `InlineGenUnary` が登録された Integer と Float の
分岐をそれぞれ独立させる。`PicGroup::foldable` を確認することで、先に
作った分岐にも後から別の型が加わらない。ほかの型で同じ builtin を呼ぶ
分岐は引き続き共有できる。Ruby 側の定義は `Numeric` に残るため、
`Numeric#+@` の再定義は Integer と Float の両方に反映される。

`benchmark/jit_unary.rb` では `plus_mixed` で交互に型が変わる場合、
`plus_late_float` と `plus_late_integer` で単相から多相に変わる場合を測れる。

## 3. 集合ガード — 観測クラスが同じメソッドに解決するサイト

観測したクラスがすべて同じメソッドに解決するサイト（`nil?`、`is_a?`、
`frozen?` …）は、クラス集合のメンバーシップガード `GuardClassIn`
（`pmc_same_target_classes`）の後で通常呼び出しを出す。FuncId は
`jit_check_call` で再計算し、PMC が保存した値は使わない。ガードを通った
クラスはすべて同じメソッドに解決し直してあるので、クラスごとに呼び分ける
必要がない。

対象から外れるのは、**このサイトから特殊化しうる iseq ターゲット**
（`is_iseq()` かつ `is_simple_call()`）である。集合ガードは「レシーバは
このクラス 1 つ」という証明を手放すので、呼び先をそのクラス専用に展開する
ことができなくなる。その利益のほうが大きいため（activerecord では集合ガード
にすると deopt が 40% 減っても 7% 遅くなった）、こうしたサイトは
インラインキャッシュのクラス 1 つの高速アームと、generic send の残余（§10）
の 2 アームになる。splat 付きの呼び出しのように特殊化できない形なら、
iseq ターゲットも集合ガードになる。

メンバーの候補は次の 3 つの和集合である。

- **前回のコンパイルで選んだメンバー**（`Store::set_guard_members`）。先頭に
  同じ順で残す。
- **PMC のエントリと IC のクラス**。
- **generic send の残余が捌いたクラス**（`Store::generic_send_hits`、§10）。
  PMC の 4 way に入れなかった 5 個目以降のクラスは、ここでだけ名前が分かる。

新しい候補は、サイトの観測（PMC の観測数 + 残余のヒット数）に占める割合が
`1 / PMC_SET_SHARE_DIVISOR`（1/8）以上のものだけを採る。IC のクラスは割合に
よらず入れる。`jit_check_call` が別のメソッドを返すクラスと可視性で呼べない
クラスは落とし、全体は `SET_GUARD_MAX`（8）個までにする。

前回のメンバーを割合で選び直さないのは、数える場所がないからである。PMC の
count はミスの回数で、メンバーになったクラスはミスしない。残余のヒット数も
メンバー以外のクラスの数である。選び直すとメンバーは必ず「まれ」に見え、
再コンパイルのたびに集合が入れ替わる。チェーンは線形の比較列なので、後ろに
足したメンバーが前のメンバーのコストを増やすことはない。

集合ガードの後でもインライン生成器は発火しうる（§9）。

### 3.1 解決先だけを確かめるガード — どのクラスでも同じ builtin を呼ぶサイト

集合ガードは「どのクラスか」を確かめるが、`nil?` や `is_a?` のように受け手の
クラスを必要としない builtin（登録時に `.any_receiver()` と宣言したもの、
§10.1）には、「受け手のクラスがこのメソッドを再定義していないか」だけで足りる。
PMC の観測がすべてその builtin のサイトは、PIC や集合ガードより先に
`JitContext::native_target_call` が次の形に展開する。

```text
        guard_class_version
        即値                       -> ok   ; 6 クラスの解決先はコンパイル時に確認済み
        クラスの NativeTargets の bit -> ok
        jit_native_target(recv)    -> ok   ; まだ確認していないクラス。bit を立てる
        再コンパイル付きの deopt            ; 再定義しているクラス
  ok:   <builtin のインライン形>            ; recv_class = None
```

- **クラスごとの 1 語。** `ClassInfoTable::native_targets` は `ClassId` で引く
  平らな配列で、1 語が（クラスバージョン、bit 集合）である。bit は builtin の
  名前ごとに 1 つ（`InlineTable::native_target_bit`）。クラスバージョンが
  動けば、すべての bit は確認し直しになる。クラスの数が増えても命令数は
  変わらない。
- **残余が無い。** 合流も generic send も出さないので、サイトを囲む短い
  メソッドはフレームなしでインライン化できる。§10.1 の形ではこれができず、
  2 クラスのサイトでも 1 呼び出しに約 50 命令を払っていた。
- **外れたら dispatch に戻る。** 再定義しているクラスが来ると、サイトに印を
  付けて（`RecompileReason::ImpureHelper`）再コンパイルし、以後は集合ガード・
  PIC・残余で捌く。VM が既に別の解決先を見ているサイトは最初からそうなる。
- **salvage。** 焼き込むのは即値のクラスの解決先だけで、`assume_call` で
  記録する。
- **対象外。** リファインメントが有効なスコープ、dispatch のアームの中、
  ブロック・splat・キーワード付きの呼び出し。

`respond_to?` は名前（と第 2 引数）がコンパイル時に決まるサイトだけを扱う。
答えはクラスごとに違うので、bit ではなく、サイトと質問ごとの表
（`Store::respond_to_cache`。`GenericSendCache` と同じ 32 エントリの表で、fid の
欄に答えを入れる）を引く（`AsmInst::RespondTo`）。ミスは `jit_respond_to` が
メソッド表から答えを求める。クラスだけでは答えが決まらないとき（`respond_to?`
を自分で定義している、`respond_to_missing?` が定数を返すだけでない）は、上と
同じ出口で dispatch に戻る。

テストは `tests/native_target_guard.rs`。

## 4. PIC — クラスごとに解決先が違うサイト

観測クラスが別々のメソッドに解決するサイトは、`compile/pic.rs` が N-way の
クラス dispatch を出す（`compile_pic_call`、最大 `PIC_WAYS` = `PMC_WAYS`
アーム）。

```text
        load recv -> rdi
        guard_class_version                 (全アームを支配する 1 回)
        br_class_ne rdi, C0 -> L1
        <call C0#name>
        br merge
  L1:   br_class_ne rdi, C1 -> L2
        <call C1#name>
        br merge
  L2:   guard_class rdi, C2 -> 残余         (最終アーム)
        <call C2#name>
  merge:
```

合流は `compile/dispatch.rs` のブロック内マージで、**宣言型**である。分岐の
前にオペランドをスタックへ flush し、`dst` を未知の `Value` とし、アームが
任意の Ruby を実行しうるのでキャッシュ済みの invariant をすべて落とした
状態を合流状態として先に決める。各アームはそこへ bridge する
（`AbstractState::gen_bridge_all`）。アームの事後状態が揃っている必要は
ないので、ゲートは健全でない形とコンパイルを abort させる形だけを除外すれば
よい。

最終アームのミスの行き先は、PMC に空きがあるかどうか（`PicPlan::can_learn`）
で変わる。上の図は PMC が埋まった後の形である。空きがあるうちは残余を持たず、
カウンタ付きの再コンパイル出口（`BecamePolymorphic`）になる。抜けたクラスを
VM が PMC に記録するので、作り直したチェーンはアームが増える。

| PMC | 本体 | 初めてのクラスが来ると |
|---|---|---|
| 1 クラス | 単一クラスガード | 11 回の deopt の後に再コンパイル |
| 2〜3 クラス | 2〜3 アーム | 10 回の deopt の後に再コンパイル |
| 4 クラス以上 | 4 アーム + generic send | 残余が捌く。deopt も再コンパイルもしない |

- 最初の遷移だけ 1 回多いのは、サイトに多相の印（`OPCODE_SUB_POLY`）が付く
  まで出口がカウンタを減らさないためである。印を付けるのは、1 回目の deopt の
  後に命令を実行し直す VM である。
- 回数は `COUNT_DEOPT_RECOMPILE`（10）で、特殊化された本体の中の出口では
  `COUNT_DEOPT_RECOMPILE_SPECIALIZED`（50）になる。
- その間に複数のクラスが来れば、1 回の再コンパイルでまとめてアームになる。
- アームになるのは PMC に先に入った 4 クラスで、頻度は問わない。PMC の
  エントリは追い出されない。
- `BecamePolymorphic` の再コンパイルは、コンパイル単位（iseq + self クラス、
  ループならループ先頭も）ごとに `MAX_RECOMPILES_PER_METHOD`（4）回まで。
  1 つのサイトが 1 クラスずつ増えても 3 回で足りるが、予算は単位内の全サイトで
  共有する。使い切ると、空きのあるチェーンのまま残った本体は、アームの無い
  クラスが来るたびに deopt し続ける。

PMC が 1 クラスしか持たないサイトは、abstract state がレシーバを特定でき
なくても単相とみなして単一ガードのままにする。実測ではこれがゲートの拒否
理由の大半を占める。

## 5. 設計上の論点

### 5.1 合流状態の精度

宣言型の合流は精度を失う。2 つのアームがどちらもレジスタに `Fixnum` を
残しても合流でボックス化される。結果が不透明な `Value` で終わる呼び出しの
dispatch では損失はないが、数値の dispatch（fixnum アーム / float アーム /
generic 残余）では効く。格子には `LinkMode::Sf(fpr, SfGuarded::FixnumOrFloat)`
（ボックス化したスロット + 生きた float の影）という要素があるので、
`declare_merge` に呼び出し側が合流形を渡せるようにするのが次の段階である
（fixnum と Float が混在する算術の 3 アームは §6.2）。

### 5.3 abstract state に union を持たせるか

`Guarded` 格子は単一クラス（+ Fixnum/Float 系の特例）しか表現しない。
`recv_class ∪ NilClass` のような 2 要素 union を表現できれば、非 nil 側の
下流（`unless to.nil?` の then 側など）を分岐条件から `recv_class` 単相へ
絞り直せる。truthiness 分岐で nil を落とす flow-sensitive な絞り込みは、
集合ガードとも PIC とも直交する改善である。ただし格子の拡張は merge / bridge
全体に波及するので、工数は最も大きい。未実装。

### 5.5 採らない案

- **`nil?` のガード全廃（値比較のみ）** — 「どのクラスも `nil?` を再定義して
  いない」というグローバル性質が必要で、`Kernel` を include しない
  `BasicObject` 系レシーバ（`nil?` は NoMethodError になるべき）で誤答する。
  クラスガードは第三のクラスに対する安全網として残す。

## 6. 二項演算子と `[]` の dispatch

### 通常の PIC との統合

`compile_binary` は、左辺に異なるクラスが現れ、その中に数値以外の
クラスがあるとき、通常のメソッド呼び出しと同じ `compile_pic_call` を使う。
例えば次の 4 組を観測した `a + b` は、左辺で 3 つに分岐する。

| PMC の観測（左辺, 右辺） | PIC のレシーバ | 右辺の扱い |
|---|---|---|
| (String, String) | String | String を予測 |
| (Array, Array) | Array | Array を予測 |
| (Integer, Integer), (Integer, Float) | Integer | 予測なし |

`pic_groups` は左辺ごとに観測回数を足し、頻度の高い順に解決先を調べる。
複数のレシーバを同じアームにまとめたときや PMC が overflow したときも、
右辺の型を推測しない。解決先の検証、メソッド再定義の検出、未観測の
レシーバへの対応、結果の合流は通常の PIC と共通になる。

右辺の予測は型の証明には使えない。例えば (Integer, Integer) だけを見て
生成した数値アームに後から (Integer, Float) が来ても、左辺のガードは通る。
そこで `guarded_numeric_dispatch` は、数値インライナの型チェックや
オーバーフロー判定が失敗したら、同じアーム内で解決済みの組み込み
メソッドを呼び、結果を合流させる。

数値だけのサイトは従来の数値 dispatch を使う。比較は数値や nil などの
専用 dispatch を先に試し、分岐と融合した比較は通常の PIC の対象から外す。
各ケースの性能は `benchmark/jit_binary_pic.rb` で測定できる。

### 専用の dispatch

`binary_dispatch` は、ホットなクラスをインラインのアームに、それ以外を
generic な C 呼び出しの残余に振り分ける（`binary_dispatch`、
`dispatch_inline_class`）。片方だけでは足りない。単一クラスガードで
インライン化すると他のクラスで毎回 side exit し（rubykon の `==` 1 箇所で
180 万回）、generic な比較だけにするとホットなクラスまで C 呼び出しになる。

- アームのクラスはインラインキャッシュではなく PMC から選ぶ。キャッシュは
  最後に来たクラスを持つだけで、交互に来るサイトでは偶然に左右される。
- nil が観測されたサイトは、nil に生ビット比較のアームを与える。nil の
  シェアが小さくても、単相ガードのままなら現れるたびに side exit するため、
  2 番手のシェアによらず dispatch する。nil 以外の少数派は 1/8 のシェア規則に
  従う（そのアームは generic な呼び出しなので、相応の頻度が要る）。
- `Integer` のアームガードは fixnum タグを見るので、`Bignum` は deopt せず
  残余アームに落ちる。`IntegerOverflow` の exit が印を付けたサイト
  （`compile_binary` 2a）は、PMC によらず Integer のアームを持つ。

単相の BinCmp サイトは、ガード失敗が温まると
`RecompileReason::BecamePolymorphic` で再コンパイルし、上の dispatch に移る
（`RecvMissMode::PartB`）。

多相な `[]` サイトは、インライン化するクラスのアームと
`invoke_method(:[])` の残余からなる 2 アームの dispatch になる
（`compile/index.rs`）。

### 6.1 `<=>` — 引数のクラスを推測する dispatch

`<=>` は演算子命令ではなく通常のメソッド呼び出しとしてコンパイルされる
ので、VM は引数のクラスを記録しない（PMC はレシーバだけを持つ）。組み込みの
`Integer#<=>` / `Float#<=>` に解決したサイトで、引数のクラスが abstract
state から分からないとき（ブロックやメソッドの仮引数どうしの比較がこれに
当たる）、JIT は引数がレシーバと同じクラスだと推測して 2 アームにする
（`cmp3_dispatch`）。

```text
        <レシーバのクラスどうしのインライン比較>   ガード失敗 -> slow
        br merge
  slow: <組み込み <=> の通常の呼び出し>           どの引数でも正しい
  merge:
```

プロファイルが無いので、ガード失敗で deopt しても再コンパイル後のコードは
同じことしか知らない。そこで外れた引数（Bignum、2**53 を超える整数と
Float、数値以外）は deopt させず、生成器が無ければこのサイトが行っていた
通常の呼び出しに送る。外れのコストは従来の呼び出しにガード 1 個分を足した
ものになる。引数のクラスが分かっているサイトは dispatch を作らず、生成器を
直接使う。インラインの形は fixnum どうしが整数比較と条件付き移動 2 個、
Float を含む組が xmm 比較と条件付き移動 3 個（`AsmInst::FloatCmp3`、NaN は
`nil`）。

引数が fixnum のことも Float のこともあるサイト（#2812）のために、推測
するのは「レシーバと同じクラス」だけではない。

- レシーバが Float のとき、アームは引数を「fixnum か Float」として fpr に
  読む（`AsmInst::NumericToFpr`、§6.2）。xmm 比較 1 回がどちらの引数にも
  答えるので、アームは 1 本のままである。
- レシーバが fixnum のとき、整数比較のアームの後ろに Float の引数のアームを
  もう 1 本置く。整数比較のガードが外れた引数はまずそこへ行き、Float でも
  なければ残余へ行く。

```text
        <fixnum どうしの整数比較>                  ガード失敗 -> float
        br merge
 float: <fixnum と Float の xmm 比較>              Float 以外、2**53 超 -> slow
        br merge
  slow: <組み込み <=> の通常の呼び出し>
  merge:
```

フレームなしで展開された本体（`def cmp(a, b) = a <=> b`。
`compile/frameless_call.rs`）では、通常の呼び出しはエラー出口を持つので本体にフレームが
要ることになる。そこでは残余アームを pure ヘルパー `op::cmp_values_pure`
にする（`wants_pure_helper`）。ヘルパーは数値どうしをすべて答え、Ruby の
コードが要る引数（`coerce`）には 0 を返して deopt する。deopt はサイトに
印を付けるので、`nil` との比較を繰り返すサイトは再コンパイル後に通常の
呼び出し（とフレーム）に戻る。

レシーバがちょうど `String` のサイトは、呼び出しの代わりにヘルパー
`op::string_cmp_values` を呼ぶ（`string_cmp3_gen`、呼び出し先のフレームを
作らない）。String の引数はその場で比較し、それ以外の引数にはメソッドを
呼び出す。

### 6.2 fixnum と Float が混在する `+ - * /` と比較

`a - b` のオペランドが fixnum のことも Float のこともあるサイト
（`s += x` で `s` が Float、`x` がどちらか、という形を含む）は、
上の 2 アームの dispatch では扱えない。アームの引数ガードが外れ続けるか、
アームごとに結果の種類が違って合流でボックス化するかのどちらかになるので、
`binary_dispatch` はこの形を断り、以前はインラインキャッシュに最後に入った
組だけの単相コードが残って、他の組が来るたびに deopt していた（#2651）。
フレームなしで展開されたメソッドの中では、その deopt が呼び出し元の
ループごとコンパイル済みコードを抜ける。

`numeric_dispatch` は、両方のオペランドを「fixnum か Float」として fpr に
読み込む（`AsmInst::NumericToFpr`、`AbstractState::load_fpr_numeric`。
fixnum は変換し、それ以外は出口へ）。スロットはボックス化した値を保った
まま `Sf(fpr, SfGuarded::FixnumOrFloat)` になる。プロファイルは PMC と、
インラインキャッシュにいま入っている組を合わせたものである（インタプリタの
fixnum どうしの高速パスはキャッシュに書くだけで PMC に記録しないので、
その組は別の組に追い出されるまで PMC に現れない）。abstract state が
クラスを証明しているオペランドは、プロファイルよりそちらを優先する。

- **形 A**（観測された組がすべて Float を含み、fixnum と Float 以外が
  無い）: アームも合流も無い Float 演算 1 本。結果は単相の Float サイトと
  同じくボックス化しない。両方のオペランドが fixnum になりうるときだけ、
  「両方 fixnum なら出口へ」の検査が前に付く。出口はカウンタ付きの
  再コンパイルで、抜けた組はインタプリタが実行してキャッシュか PMC に
  入るので、再コンパイル後は形 B か、より広い形 A になる。
- **形 B**（fixnum どうしの組か、他のクラスが観測された）: fixnum アーム
  （出口は残余へ）、Float アーム（fixnum / Float 以外は残余へ）、generic な
  ヘルパーの残余の 3 アーム。合流はボックス化した値になる（§5.1）。

```text
        lhs fixnum? rhs fixnum?   -> float   （その組が観測されたときだけ）
        <Integer#op>              オーバーフロー、0 除算 -> slow
        br merge
 float: lhs, rhs -> fpr           fixnum / Float 以外 -> slow
        op
        br merge
  slow: <generic ヘルパー>
 merge:
```

**サイトの印と出口。** サイトの profile バイトには、この dispatch のための
印が 2 つある。

- `OPCODE_SUB_NUMERIC`（`RecompileReason::NumericMix` の出口が付ける）:
  コンパイル済みのコードが扱えない組に出会った。1 組だけを見てコンパイル
  された単相サイト（`Float - Float` など、Float を含む組）のオペランド
  ガードと、印の無いサイトの形 A の出口がこの理由になる。
  `BecamePolymorphic` では足りない: fixnum どうしが来た場合、インタプリタは
  高速パスで答えてサイトに多相の印を付けない。印の付いたサイトは多相の印が
  無くても `numeric_dispatch` を試し、形 A の出口は `BecamePolymorphic`
  （ユニットごとの再コンパイル予算で上限がある）になる。
- `OPCODE_SUB_OVERFLOW`（`IntegerOverflow`、§6 の fixnum サイトと共通）:
  fixnum アームがオーバーフローや 0 除算で抜けた。

印の無いサイトでは、Float を含まない組のうち「一続きで 1 回だけ観測され
（PMC の count が 1 以下）、いまインラインキャッシュに入っていない」ものを
履歴とみなして数えない。整数でウォームアップした後は Float だけを計算する
サイト（アキュムレータの最初の値など）を 3 アームにすると、以後のすべての
結果をボックス化することになるためである。その組が戻ってきたら出口が
`OPCODE_SUB_NUMERIC` を付け、印の付いたサイトは観測した組をすべて数える。

**フレームなしの本体。** generic なヘルパーはエラーの出口を持つので、
フレームなしで展開される本体（`frameless_call`）には置けない。fixnum と
Float しか観測されておらず `OPCODE_SUB_OVERFLOW` も無いあいだ、
フレームなしの本体の形 B は残余のアームを持たず、他のアームが残余へ
分岐するところで `IntegerOverflow` の再コンパイル出口から抜ける。実際に
オーバーフローしたり他のクラスに出会ったりしたサイトは、その再コンパイル
からヘルパー（とフレーム）を持つ。`OPCODE_SUB_NUMERIC` はこの判断に
関わらないので、Float だけを見てコンパイルされた後で混在に出会った
メソッドもフレームなしのまま展開される。

aarch64 では、形 B の本体は出口のハンドラ込みで 1 演算子あたり 1 KiB を
超えることがあり、多段に展開された本体が `tbz` / `tbnz` の届く範囲
（±32 KiB）より長くなる。外側のフレームが本体の前で参照した出口ラベルは、
本体の中の island が中継する（`A64OuterSideExits`、
`Codegen::a64_thunk_outer_side_exits`）。

#### 比較 `< <= > >= == != ===`

比較の答えは、どの組でも true / false である。算術の形 B が要るのは
fixnum どうしの結果が Integer、他が Float と種類が分かれるからで、比較には
その事情が無い。そこで混在サイトの比較（#2812）は、fixnum どうしの組が
観測されていても形 A と同じ 1 本になる（`numeric_cmp`）。アームも合流も
無く、条件分岐に融合した比較（`if a < b`）では答えをフラグに残す。

```text
        lhs, rhs -> fpr           fixnum / Float 以外、2**53 を超える fixnum -> 出口
        compare
```

- プロファイルは算術と同じ `numeric_profile`。fixnum と Float 以外の組が
  観測されたサイトは断り、従来の経路（`binary_dispatch`、融合した比較の
  残余など）に任せる。
- 前提は `Integer#op` と `Float#op` の両方が組み込みのままであること
  （`numeric_cmp_licence`）。`!=` は両クラスとも `BasicObject#!=` で、
  refinement なしの `==` が組み込みであることも確かめて記録する
  （`object_ne` と同じ）。`===` は両クラスとも `==` と同じ比較になる。
- fixnum を f64 に変換して比べてよいのは `[-2**53, 2**53)` の範囲だけ
  （それを超えると変換が丸める。Ruby は Integer と Float を正確に比べる）。
  そこで比較のための読み込みは範囲検査付きになる
  （`NumericToFpr` の `exact`）。算術のサイトで既に fpr に載っている
  オペランド（`Sf(_, FixnumOrFloat)`）は、スタック上のボックス化した値で
  検査する（`guard_numeric_f64_exact`）。

**出口と印。** この 1 本の出口はカウンタ付きの再コンパイルで、サイトに
`OPCODE_SUB_OVERFLOW` を付ける（比較にはオーバーフローが無いので、この
ビットは比較サイトでは「float 比較の出口から抜けた」を表す）。抜けた原因が
他のクラスなら、インタプリタがそれをプロファイルに入れるので、再コンパイル
後のサイトは `numeric_cmp` を断られて従来の経路になる。原因が 2**53 を
超える fixnum なら、プロファイルには何も現れない。印の付いたサイトは
同じ比較をアームにして、出口を generic なヘルパーへ向ける。fixnum どうしの
組が観測されていれば、その前に整数比較のアームを置く（fixnum どうしは
大きさによらず正確に比べられる）。

```text
        [lhs fixnum? rhs fixnum?  -> float
         <Integer#op>
         br merge]
 float: lhs, rhs -> fpr           それ以外 -> slow
        compare
        br merge
  slow: <generic ヘルパー>
 merge:
```

**混在する前にコンパイルされたサイト。** 1 組だけを見てコンパイルされた
比較（ステップ 4 の単相の本体）は、レシーバと引数のどちらのガードが外れても
`NumericMix` の出口から抜けて `OPCODE_SUB_NUMERIC` を付ける（算術と違い、
fixnum どうしの本体も対象になる。比較には `IntegerOverflow` の出口が無い）。
以前は引数のガードがただの deopt で、`Float < Float` としてコンパイルされた
サイトに fixnum の引数が来るたびにコンパイル済みコードを抜け、再コンパイルも
されなかった。印の付いたサイトは多相の印が無くても `numeric_cmp` を試す。

### 6.3 `==` / `!=` — 同一性で比べるクラスのアーム

`==` を定義していないクラス（解決先が `BasicObject#==`）のインスタンスは、
両辺のビットを比べれば答えが出る。レシーバが複数クラスの `==` / `!=`
サイトでは、PMC が観測したクラスのうちこれに当たるものを集め
（`identity_cmp_classes`）、クラス集合の分岐とレジスタ比較のアームを
generic な残余の手前に置く（`emit_identity_cmp_arm`、#2652）。

```text
        br_class_not_in rdi, {C0, C1, ..} -> slow
        cmp rdi, rsi
        br merge
  slow: <generic ヘルパー>                 どのオペランドでも正しい
  merge:
```

- 対象はヒープ上のクラスだけ。即値（Integer、nil、true / false、Symbol）は
  残余の先頭にあるインライン比較（`opt_eq_cmp`）が答えるので、アームに
  入れても分岐が増えるだけになる（Symbol を入れた試作は rubykon で +0.2%）。
- 前提は「このクラスの `==` は `BasicObject#==` で、サイトから呼べる」。
  `!=` のサイトでは「`!=` は `BasicObject#!=` で、refinement なしの `==` は
  `BasicObject#==`」。クラスバージョンのガードの下に置き、解決先と可視性を
  `inline_method_cache` に記録する。後からの `def ==` や `private :==` は
  salvage の再確認で不一致になり、再コンパイルされる。
- 数値のインラインアームを持つサイト（`binary_dispatch`）では nil アームの
  後ろに入り、持たないサイトでは単独の dispatch
  （`binary_identity_dispatch`）になる。条件分岐に融合した比較
  （`if a == b`）でも使い、そのときは答えをフラグに残してアームごとに
  分岐する。
- 残余のヘルパー（`eq_values_vis` / `eq_values_pure`）も、数値・String・即値
  以外のレシーバについてはメソッドキャッシュを引かず、クラスごとのメモ
  （`Store::funcall_eq_entry`）から `==` を取り、`BasicObject#==` なら呼ばずに
  比べる（`Executor::plain_eq`）。PMC に入りきらなかったクラスと
  インタプリタ実行はこちらを通る。

## 7. PMC の記録と profile ダンプ

- **格納**: `CallSiteInfo::pmc: PolyCache`（`globals/store/sites.rs`）。最大
  `PMC_WAYS` = 4 エントリの `PolyCacheEntry { recv, arg, fid, count }` と、
  5 個目以降の観測を数える overflow カウンタ（megamorphic）。キーは
  **MethodCall / UnOp = レシーバのみ、BinOp / Cmp / Index / StoreIndex =
  レシーバ + 第一引数**。
- **記録点（すべて slow path、定常状態のコストはゼロ）**:
  - MethodCall: `runtime::find_method`（単一エントリキャッシュのミス時）で
    `class_for_ic` と解決済み FuncId を記録する。`cacheable = false`
    （frame-dependent な super）は記録しない。
  - BinOp / Cmp / Index / StoreIndex: `vm_save_binary_class` /
    `a64_save_binary_class` の「初回 population」と「多相への遷移」の 2 分岐
    から `runtime::pmc_record_binary(vm, globals, pc, old_lhs, old_rhs)` を
    呼ぶ。置き換えられた旧ペアも一緒に記録する。fixnum fast path は IC に
    記録せずスタンプするので、置き換えの瞬間がそのペアを PMC に残す唯一の
    機会である。一度も置き換えられなかったスタンプは PMC に載らないが IC には
    残るので、消費側は **IC の現内容と PMC の和集合**を観測集合として扱う。
  - UnOp: `vm_save_lhs_class` / `a64_save_lhs_class` から
    `pmc_record_unary`。
- **count** は slow path での観測数であって呼び出し総数ではない。
- **ダンプ**: `--features profile` の終了時統計（`Store::show_stats`）の
  「polymorphic method cache」節。サイト数（recorded / polymorphic /
  megamorphic）と、観測数順の多相サイト上位 40 件を
  `class(/arg)(=resolved-func) xN` の形で表示する。

PMC のエントリは class-version ガードの傘の下にある（再定義でサイトを
含む本体が無効化される）ので、エントリ個別の無効化は要らない。

## 9. 集合ガードの背後のインライン生成器

`InlineGen`（`globals.rs`）は受け手と引数のクラスを `Option<CachedClass>`
で受け取る。生成器を発火させること自体が「実行時に受け手がどのクラスでも、
このサイトの名前はこの生成器のメソッドに解決する」という呼び出し側の保証で
あり、集合ガードと PIC のアームはこれを満たす。`Some(class)` はクラスが
静的にも確定していることを加え、`None` は確定していないことを示す。生成する
コードがクラスに依存する生成器は `None` で辞退し（`false` を返す）、値の
表現だけを読む生成器（`nil?`、`frozen?`（`emit_frozen_pred`）、`__id__`、
`object_id`）は発火し続ける。登録経路は 1 つで、クラス非依存版を別に
登録する必要はない。

`is_a?` / `kind_of?` / `instance_of?` / `class` は、クラスが確定していれば
コンパイル時に答えを畳み込み、集合ガードの背後ではメンバーごとの答えを使う。
どちらもできないとき（`None` で、集合もないか、集合に答えの決まらない
メンバーがある）は実行時に答えを求める。`is_a?` は `Klass === v` と同じ
`KindOfConst` を出す（`JitContext::kind_of_any_class`）。ヒープの値はクラスを
実行時に読み、即値のクラス（Integer、Float、Symbol、nil、true、false）の答えは
コンパイル時に求めて `assume_ancestry` に記録するので、class-version ガードの
背後に置く。`instance_of?` も同じ `KindOfConst` で、クラスの display の末尾が
引数のクラスそのものであることを確かめる（`exact`。引数がモジュールや特異クラス
ならヘルパーを呼ぶ）。答えを直後の分岐だけが読むなら、どちらも bool を作らず
条件フラグに残す。`class` はフレームなしでヘルパーを呼ぶ。`respond_to?` の生成器は、
実行時のメソッド探索が要り `respond_to_missing?` を呼びうるので `None` では辞退する
（多クラスのサイトは §3.1 が扱う）。

残余のインラインアーム（§10.1）は、この `None` の経路をクラスガードなしで
使う。そこに置いてよい生成器は登録時に `.any_receiver()` と宣言したものだけで
ある（§10.1）。

## 10. generic send の残余

PIC の最終アームで学習の余地がない（PMC 満杯・overflow）とき、および PMC が
既に多相を観測しているサイトの単相 / 集合ガードのミスは、deopt ではなく
**generic send** の残余に落ちる。多相サイトが永久に deopt し続けることはない。

- **形**: 残余は `dispatch.rs` の宣言型マージの 1 アーム
  （`RecvMissMode::Residual`、`pic.rs` の最終アーム /
  `method_call_with_residual`）。ガードのミス先が残余ラベルになる。
- **探索**: `GuardSendResolvable` がレシーバクラスをサイトのキャッシュ
  （`runtime::GenericSendCache`）と照合する。キャッシュは 32 エントリの
  ダイレクトマップ表で、クラス ID に表ごとの乗数を掛けた積の上位 5 ビット
  （`GenericSendCache::index`）で引く。エントリは
  (class, class version, fid, hits) の 16 バイト。ヒットすると `hits` を 1
  増やし、fid を表の先頭の語に置く（直後の `GenericSend` が読む）。ミスなら
  `jit_generic_send_check` で探索してエントリを書き戻す。解決できない
  （未定義・private・`method_missing` 経由）か、呼び先が `binding` / `eval`
  系の効果を持つときは 0 を返し、そのときだけ deopt する。
  - 表は **コールサイトごとに 1 個**（`Store::generic_send_cache`）で、
    再コンパイルした本体も別の呼び出し元にインライン展開された複製も同じ
    表を引く。解放はしない。
  - 例外は protected メソッドをレシーバ付きで呼んだことのあるサイト
    （`ProtectedTarget` を持つサイト）で、表を **呼び出し元の `self` の
    クラスごとに** 持つ（`Store::generic_send_key`、
    `GenericSendCache::caller`）。呼べるかどうかが `self` のクラスで決まる
    ためである。コードは `self` のクラスごとにコンパイルされるので、表を
    引くのはそのクラスのフレームだけになり、許可された protected の解決先も
    エントリに入れられる（#2886）。拒否された呼び出しは入れない。共有の表で
    コンパイルした後に初めて protected に解決したサイトは、再コンパイル
    されるまで毎回 `jit_generic_send_check` に来る。
  - 乗数は、有効なエントリを持つ別のクラスを追い出しそうになったときに
    16 個の候補から選び直す（`GenericSendCache::spread`）。有効なエントリの
    クラスと新しいクラスが全部別のエントリになるものを選び、エントリを
    `hits` ごと並べ替える。有効なクラスが 20 を超えるか、候補がすべて衝突
    するときは失敗で、4 回失敗した表はもう探さず、上書きだけになる。
    添字を ID の固定の関数にしないのは、どの関数にも苦手な並びがあるため
    である（#2997）。クラスは作られた直後にメタクラスも作られるので普通の
    クラスの ID は 2 おきだが、組み込みクラスは連番で、アプリケーションの
    クラスの間隔はロード順で決まる。下位 4 ビットで引いていた頃は、
    ruby-lsp の追い出しの大半が、ID が 64 離れた 2 クラスの組で起きていた。
  - 多クラスのサイトでは、クラスは違っても解決先は同じメソッドであることが
    多い（`is_a?`、`nil?`、`respond_to?` など。ruby-bench では 1 エントリ
    だった頃のミスの 96% が直前と同じ FuncId に解決していた）。admission は
    クラスごとなので、1 エントリではクラスが変わるたびに探索し直していた。
  - `jit_generic_send_check` のミス経路は、リファインメントが 1 つも有効で
    なく、レシーバが `true` / `false` でなく、解決先が public（または
    関数呼び出し形）なら、グローバルメソッドキャッシュを 1 回引いて PMC に
    記録するだけで済ませる（`generic_send_resolve`）。それ以外は
    `runtime::find_method` に任せる。
  - 表のキーは JIT の `get_class` が返すクラスである。`true` / `false` は
    `BOOL_CLASS`、Integer は fixnum もヒープも `Integer`。`find_method` が
    ヒープ Integer に付ける `BIGNUM_CLASS` のタグは `Integer` のエントリに
    入れる。`TrueClass` と `FalseClass` で解決先が違うメソッド（#713）と、
    フレーム依存の `super` はエントリを作らず、毎回 `jit_generic_send_check`
    に来る。
  - `hits` は JIT が持つ唯一の「呼び出し回数」で、集合ガードのメンバー選び
    （§3）が読む。32 ビットで、あふれたら 0 に戻る（割合の比較にしか使わない）。
- **呼び出し**: `GenericSend` はキャッシュの fid から FuncData を取り、
  wrapper 経由で呼ぶ（self 特化本体へは wrapper が dispatch する）。splat・kw・
  ブロックのない 8 引数以下の呼び出しは、呼び先が単純なシグネチャ
  （`META_KIND` の simple bit と `FUNCDATA_MIN == pos_num`）ならインラインで
  コピーし、それ以外は `vm_handle_arguments` で束縛する。
- **間接的な binding**: 呼び先が `send` や `Method#call` のように名前で
  呼び戻す builtin だと、admission の判定をすり抜けて `Kernel#binding` に
  届き、JIT フレームがヒープへ昇格する。残余アームでは `no_capture_guard` を
  落とし、send 後の capture ガードで deopt してヒープ側のローカルを読む。
- **`...` 転送サイト**: 実行時の束縛は VM と同じ `vm_handle_arguments` なので、
  転送された rest が実 `Array` でも遅延転送マーカーでもそのまま束縛できる。
  JIT 側では `settle_operands_for_runtime_binder` が elided のままの rest /
  `**kwrest` を実体化し、K1 の kw スキップに拒否権を出す
  （`arg_forwarding_jit.md`）。
- **メソッド本体に直接書かれた `super`** も対象になる
  （`generic_send_eligible`）。ブロック付きの呼び出しは対象外である。

### 10.1 残余のインラインアーム — 解決先が同じならクラスを問わず展開する

多クラスのサイトの残余に来るレシーバは、クラスは違っても同じ builtin に
解決することが多い（上記の 96%）。観測がすべてその builtin のサイトは §3.1 の
ガードが捌くので、ここに来るのは、一部のクラスがその名前を再定義している
サイトである。admission が終わった時点で、レシーバが
解決したメソッドの FuncId はレジスタにある（x86-64 は `eax`、aarch64 は
`w0`）。そこで残余を 2 つに分ける。

```text
残余:  GuardSendResolvable        ; 表を引く。解決した fid がレジスタに残る
       fid が T1（か T2）でない → generic へ
       <T1 のインライン生成器>     ; recv_class = None、クラスガードなし
       → 合流
generic:
       GenericSend                ; これまでどおりのフレーム付き呼び出し
       → 合流
```

- **証明は実行時の fid である。** 「このレシーバはこの名前を T1 に解決する」
  ことを、表のエントリ（クラス + クラスバージョン）か
  `jit_generic_send_check` の探索がその場で確かめている。したがって
  「どのメソッドを呼ぶか」に class-version ガードは要らず、あとから定義された
  メソッド・特異メソッド・リファインメント・`method_missing` は fid の
  不一致として generic 側へ行く。生成器が別の仮定を焼き込むとき（`is_a?` の
  即値クラスの答え、§9）は、生成器が自分でガードを出す。
- **生成器の条件。** アームのレシーバは「T1 に解決する任意の Value」で、
  クラスガードの背後と違い表現が絞られていない（`Integer` と証明されても
  ヒープの Integer がありうる）。そのため、ここに置く生成器は登録時に
  `BuiltinDef::any_receiver()` と宣言したものに限る（`InlineTable` の
  `any_receiver`）。現在は `nil?`（Kernel / NilClass）、`is_a?` / `kind_of?`、
  `instance_of?`、`class`、`frozen?`、`object_id` / `__id__`、`equal?` /
  `BasicObject#==`、`!`。
- **対象の選び方**（`residual_inline_targets`）。サイトの表のヒット数と PMC の
  観測数を FuncId ごとに足し、前段のアームが捌くクラスの分を除いて、多い順に
  見る。最初のコンパイルでは残余の観測がまだないので、前段のアームの
  解決先を候補にする。採るのは `.any_receiver()` の生成器を持ち、アリティが
  合う最初の 1 つ。これに加えて、同じ native 本体を別の FuncId で登録した
  メソッド（`Kernel#nil?` と `NilClass#nil?` など、
  `InlineTable::same_any_receiver_body`）を `RESIDUAL_INLINE_TARGETS`（2）個
  まで同じアームに入れる。生成器が辞退したら（引数が定数のクラスでない
  `is_a?` など）、アームは空になり、分岐の両側が同じ `GenericSend` に入る。
  辞退に備えて状態の複製を取っておくことはしない（状態はフレームの
  全スロットを持ち、残余は多相サイトごとにコンパイルされる）。
- **対象外。** ブロック・splat・キーワード付きの呼び出し、`super`、
  解決先が Ruby で書かれたメソッド（`to_liquid` など）、`respond_to?`（§3.1）。
- **状態。** インラインアームは Ruby のコードを呼ばないので、generic 側が
  落とす `no_capture_guard` を保ったまま合流へ行く（合流側は 2 つの
  アームの交わりを取る）。

集合ガード・PIC のどちらの残余も同じ `residual_arm` を通る。テストは
`tests/residual_inline_arm.rs`。

ミスの扱いは `RecvMissMode` が決める。PMC がまだ単相のサイトのミスは
再コンパイルを伴う exit（`Learn`）で、多相への切り替えの機会を与える。多相の
ゲートが既に辞退したサイトでは、再コンパイルしても同じ本体になるので通常の
deopt にとどめる。

テスト: `pic.rs` の `pic_*`、`pic_overflow_generic_residual`（アリティ差・kw・
splat+ブロック引数・`method_missing`・private・`alias tag binding`）、
`pic_residual_indirect_binding`、`mono_guard_generic_residual`。表キャッシュは
`tests/generic_send_cache.rs`（16 を超えるクラス、クラスごとの解決先、
`true` / `false`、Bignum、再定義、拒否される呼び先、特異クラス、
リファインメント、残余からの集合ガードへの昇格）。
