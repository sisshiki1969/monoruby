# Array の実装と最適化

Array は Ruby プログラムの「ただの並び」であると同時に、`each` / `map` /
`[]` / `<<` が最内ループに現れる型でもある。optcarrot では `Array#<<` と
`Array#[]=` のスライス形が最上位のホットスポットだった。

この文書は、Array がメモリ上でどう置かれ、VM と JIT が `[]` / `[]=` / `<<` /
リテラル生成 / 多重代入をどう処理し、どの組み込みメソッドが Ruby で書かれて
いてそれがなぜかをまとめ、最後に CRuby との実装差異を並べる。共通の前提
（RValue の 64 バイト、write barrier、インライン生成器の仕組み）は
[README.md](./) にある。

---

## 1. 表現

### 1.1 セルの中身

`RValue` は 64 バイトの `#[repr(C)]` で、8 バイトのヘッダ、8 バイトの
`var_table`（あふれた ivar）、48 バイトのペイロード共用体 `ObjKind` から
なる（`rvalue.rs`）。Array のペイロードは

```rust
pub const ARRAY_INLINE_CAPA: usize = 5;
#[repr(transparent)]
pub struct ArrayInner(ArrayContent);
union ArrayContent {
    owned: ManuallyDrop<ArrayBuf>,  // SmallVec<[Value; ARRAY_INLINE_CAPA]>
    shared: SharedArray,            // 共有ビュー（§1.4）
}
```

で、**5 要素までは 48 バイトの中に直接置かれ、それを超えるとヒープに
あふれる**（`value/rvalue/array.rs`）。`smallvec` は fork
（`sisshiki1969/rust-smallvec`、`const_generics` 有効）で、fork している理由は
JIT / VM のアセンブリがペイロードを直接アドレッシングできるように
`OFFSET_CAPA` / `OFFSET_INLINE` / `OFFSET_HEAP_PTR` / `OFFSET_HEAP_LEN` を
公開するためである。`rvalue.rs` はこれを `RVALUE_OFFSET_ARY_CAPA` などとして
セル先頭からのオフセットに焼き直す。

**すべての高速経路の前提になる規約**: inline のあいだは `capacity` が
**長さを兼ねる**。`capacity > 5` ならヒープ変種が生きていて、そのときは
`capacity` が確保サイズ、実際の長さはポインタの隣にある。したがって
`cmpq capa, 5` の 1 命令で「inline かヒープか」と「inline なら長さは capa」
の両方が決まる。Struct（`StructInner`）は同じレイアウトを共有していて、
スロットアクセスに同じ定数を使う。

### 1.2 フラグ

frozen はヘッダ `flag` のビット 1（`0b10`）。ビット 0 が live、ビット 2 が
chilled（String 専用）、ビット 3 / 4 / 6 が世代別 GC の OLD / WB_UNPROTECTED /
WB_ARMED、ビット 8..15 が GC の年齢。Array は Hash と違って型別メタデータ
バイト `ty_flags` を使わない。

`NEWBORN_FLAG_MASK` は JIT と共有していて、リテラル複製の機械語がテンプレート
のヘッダ語をこのマスクで落とすので、`dup` / `clone` / リテラル評価はすべて
若く・バリア未装填の状態で始まる。

### 1.3 GC との関係

- mark は要素を順に mark するだけ（`rvalue.rs` の `ObjTy::ARRAY` アーム）。
- **Array は OLD 世代へ昇格できる**（`is_promotable`）。条件は「要素の
  格納が全部バリアされていること」で、インタプリタ側は `Array` ラッパ、
  JIT 側は `array_index_assign` と emit されたバリアがそれを保証する。
- ラッパ `Array`（`#[monoruby_object(write_barrier)]`）の固有メソッドは
  `Deref` 先の `ArrayInner` の同名メソッドを**隠す**ので、`ary.push(v)` /
  `set_index` / `insert` / `fill` / `resize` / `extend` / `replace` /
  `set_index2` は必ず `write_barrier` / `write_barrier_bulk` を通る。削除系
  （`pop` / `remove` / `truncate` / `clear` / `drain`）にバリアは要らない。
- `as_array_mut(&Store)` は frozen 検査を**取得時に 1 回だけ**行い、返った
  ラッパの mutator は再検査しない。

詳細は [`../gc.md`](../gc.md)。

### 1.4 共有ビュー（長いスライス）

`a[10..]` / `a[i, n]` / `slice` が返す **16 要素以上**（`ARRAY_SHARE_MIN`）の
スライスは要素をコピーせず、String の `SharedContent` と同じ仕組みで
**共有ルートのバッファへのビュー**になる（`ArrayContent` 共用体、
`SharedArray { tag, ptr, len, root }`）。CRuby の `rb_ary_subseq` /
`ary_make_shared` に相当する。

- 親がヒープ変種なら、最初のスライス時にバッファを隠れた frozen なルート
  Array に移し、親自身をそのルート全体のビューにする（`ensure_shared_root`）。
  親が frozen ならルートは親そのもの。inline 変種（5 要素以下）はバッファが
  セルの中で動くので共有せずコピーする。短いスライスもコピー。
- `tag` は `capacity` スロットに置く `isize::MAX`（`ARRAY_SHARED_TAG`）で、
  `ptr` / `len` はあふれた `SmallVec` の `OFFSET_HEAP_PTR` / `OFFSET_HEAP_LEN`
  に重なる。したがって JIT の読み出し経路（`[]`、`length`、ブロック引数展開）は
  signed の `capa > 5` でそのままヒープ経路に入り、ビューを変更なしに読める。
- **書き込みは copy-on-write**: Rust 側は `owned_mut()` がビューを自前の
  バッファにコピーしてから返す（`DerefMut` も同じ）。JIT の書き込み高速経路
  （`array_index_assign`、`<<`、同長スライス代入）はヒープ経路の先頭で `tag` を
  検査し、ビューなら汎用経路に落とす。ルートのバッファは決して書かれない。
- GC: ビューの mark は要素ではなくルートを mark し、`young_child_exists` も
  ルートだけを見る（String の STRING アームと同じ理由）。親をビューに変えるとき
  古い親から若いルートへの辺が生えるので `write_barrier(root)` を打つ。
- 代償は CRuby と同じで、共有された親への次の破壊的操作が 1 回だけ全コピーに
  なること。hexapdf の行送り（`@items[@beginning_of_line_index..-1]` を
  行ごとに返す）はこれで `memmove` 11% が消える。

---

## 2. VM の経路

### 2.1 バイトコード

| 命令 | 用途 |
|---|---|
| `Array(dst, callsite)` | リテラル生成。splat 位置は call site が持つ |
| `ArrayConcat { dst, src }` | 長いリテラルの分割結合 |
| `ExpandArray(src, dst, len, rest_pos)` | 多重代入・ブロック引数の分解 |
| `ArrayTEq` / `ArrayAny` | `when *ary`（`===` あり / 真偽のみ） |
| `Index` / `IndexAssign` | 単一・非 splat の添字 |
| `Literal` / `FrozenLiteral` | 定数リテラル（Array は常に `Literal`、§3.6） |

リテラルは `LITERAL_CHUNK_LEN` まで 1 命令、それより長ければ**有界の
チャンク**に分けて `ArrayConcat` で繋ぐ（`bytecodegen/expression.rs::gen_array`）。
一時レジスタの数がリテラル長に比例せず、`ret` が作りかけの配列を持たない。
定数リテラルは `Value::from_const_ast` でテンプレートを 1 個作り
`emit_literal` に渡すが、`FrozenLiteral` になるのは `is_always_frozen` な
クラスだけなので Array は `Literal`、つまり**評価ごとに deep copy**（Ruby の
意味論どおり新しい可変オブジェクト）になる。

実行時の `Array` は `runtime::gen_array`: splat が無ければスタックスロットの
範囲を `Value::array_from_iter` で一気に取り込む。

### 2.2 `[]` / `[]=`

VM スタブ `vm_index` / `vm_index_assign` は二項演算と同じ簿記をしてから
`runtime::get_index` / `set_index` を呼ぶ:

1. `(base_class, idx_class)` をサイトのインラインキャッシュに記録し、多相
   ビットを立てる（`vm_save_binary_class`）。
2. `is_func_call = (base slot == 0)`、すなわちレシーバ無しの `self[i]` を
   区別する。CRuby と同じく **private な `#[]` に届く**ようにするため。

`runtime::get_index` はまず `basic_op_redefined_for(base_class, :[])` を見る。
ディスパッチテーブル型の演算子と違ってこのヘルパ自体が実装なので、
`_no_opt` 版と差し替えるのではなくフラグを直接読む。再定義されていれば
`invoke_method_at_site`。`ARRAY_CLASS` アームが直接 `read_at` を呼ぶのは
添字が Fixnum のときだけ。それ以外は呼び出し箇所の情報を保ったまま
通常のメソッド探索に進み、`builtins/array.rb` の `[]` に到達する。
組み込みの `Array` に単一の添字でアクセスした場合、CRuby の `opt_aref` は
メソッドフレームを作らない。これに合わせて `is_opt_aref_frame` が
`caller` や例外のバックトレースからこのフレームを除く。
`slice`、引数が 2 個の呼び出し、再定義された `[]` は対象外。
一方、[TracePoint の規則](../tracepoint.md#3-ruby-のフレームと-c-のフレーム) に従い、
`:call`、`:return`、`:line` の監視中は Fixnum でも Ruby 本体を実行する。
内部ヘルパーで発生した例外の `:raise` も呼び出し元の Ruby メソッドで通知する。
ほかに `HASH_CLASS` の専用経路があり、`Method#[]` は通常のメソッド探索に従う。

このヘルパの `is_func_call` が VM のフラグ語ではなく `bool` なのは、型を
`BinaryOpFn` に揃えて JIT が多相サイトの残余アームとして再利用できるように
するためである（§3.2）。

`runtime::set_index` は `Array` + Fixnum 添字 + `[]=` 未再定義なら明示的な
frozen 検査（`FrozenError`）の後 `Array::set_index` を呼び、メソッド探索を
しない。`Hash#[]=` の並行アームは #1245 で追加された
（[hash.md](hash.md) §2）。

### 2.3 添字計算

`[]` と `slice` は Ruby の同じ本体で引数形式を選ぶ。開始位置と長さを
両方指定した場合はこの順に整数へ変換する。長さの省略と明示的な `nil` は
区別する。内部処理は非公開の凍結済みモジュール `Array::IndexAccess` に
配列を明示的に渡すため、サブクラスに同名のメソッドがあっても影響しない。

`[]` と `slice` の単独の添字が等差数列なら、内部型を確認して
`arithmetic_sequence::slice_array` を呼ぶ。`===` や添字のメソッドは呼ばない。
ほかの形式は `slice!` や `[]=` と同じ `Value::index_args` を使う。
これは単独の Fixnum をそのまま受け取り、ほかの単独の添字については
`Value::range_beg_len` が範囲でないと判断した場合だけ整数変換に進む。
範囲の正規化には変換前の要素数を使い、読み取りと削除では
`IndexArgs::read_span` が変換後の要素数で範囲を再確認する。

`value/rvalue/array.rs` の操作は次のとおり。

- `get_array_index(i64) -> Option<usize>`: 負なら折り返し、それでも負なら
  `None`。
- `slice_value` は範囲指定と `ary[start, len]` の結果を作る。
  16 要素以上なら共有ビューを返し、短ければコピーする（§1.4）。
- `set_index`: 末尾より先の正の添字は nil で埋めて伸ばす、範囲外の負は
  `IndexError`。
- `set_index2` はスライス代入の右辺を受け取る。範囲指定でも開始位置と長さの
  指定でも、呼び出し側が先に `to_ary` を試す。自己代入はスナップショットを
  取ってから `splice` し、`[]=` は変換前の右辺を返す。

### 2.4 `ExpandArray` と `case/when`

`runtime::expand_array` はユーザーが上書きした `respond_to?` を尊重してから
`#to_ary` を探し（CRuby 準拠）、素の `BasicObject` はスカラのままにし、
エラーは `None` で返す。`array_teq` は splat 配列を `===` で回し、rescue 版は
「class or module required for rescue clause」を出す。`array_any` は CRuby の
`checkmatch(VM_CHECKMATCH_TYPE_WHEN | ARRAY)` と同じく**真偽だけ**で、`===` も
ユーザーから見える呼び出しも無い。

---

## 3. JIT の経路

### 3.1 登録されているインライン生成器

ネイティブ関数の生成器は `builtins/array.rs::init` で登録する。
`[]` と `slice` は Ruby の組み込みメソッドを読み込んでから
`init_recv_escape_ruby` で共通の `FuncId` に生成器を登録する。
`Method` などが返す引数情報とソース位置は Ruby の定義のもの
（`arity` は -2、`parameters` は `[[:req, :index], [:opt, :length]]`、
`source_location` は `<internal:array>`）で、CRuby の C メソッドの答え
（-1、`[[:rest]]`、nil）には合わせない。Ruby で書いた他の組み込み
メソッドと同じ扱いである。

| メソッド | 生成器 | 出るもの |
|---|---|---|
| `size` / `length` | `array_size` | 型付き LIR `ArrayLenFixnum`（アーキ固有クロージャ無し） |
| `clone` / `dup` | `array_clone` / `array_dup_inline` | `array_clone_extern` / `array_dup_extern` への直接 call。どちらも、レシーバのクラスのコピーフック（`initialize_copy` / `initialize_dup` / `initialize_clone`）が既定のもの（`Store::uses_default_copy_hooks`。`Array#initialize_copy` 自身は既定に数える）のときだけ発火し、その解決結果をコンパイル単位の依存として記録する（`JitContext::assume_default_copy_hooks`）。`clone` はさらに `freeze:` 付きの呼び出しと特異クラスを持つレシーバでは発火しない。発火しない場合はネイティブ側が `Kernel#clone` / `#dup`（`kernel::clone_generic` / `dup_generic`）に渡し、フックが呼ばれる |
| `empty?` | `array_empty` | `ArrayLenFixnum` と 0 の比較 |
| `<<` | `array_shl` | `guard_frozen` + `emit_array_shl` |
| `push` / `append` | `array_push` | 引数 1 個のときだけ。`<<` と同じ |
| `concat` | `array_concat` | 引数 1 個が Array と証明できるときだけ。`guard_frozen` + `ary_concat1` への直接 call（rest 引数の Array を作らない） |
| `[]` / `slice` | `array_index` | `AsmInst::ArrayIndex` |
| `[]=` | `array_index_assign` / `array_slice_assign` | `AsmInst::ArrayIndexAssign` / `emit_array_slice_assign` |
| `rotate!` | `array_rotate_` | `guard_frozen` + `ary_rotate_` への call |
| `__size` / `__aset`（private） | `size` / `[]=` と同じ関数・同じ生成器 | 同上（§4） |
| `__aref`（private） | `array_aref` | `AsmInst::ArrayIndex`。添字が証明されていなければ Fixnum ガード（外れたら deopt） |

生成器は `compile_method_call` から、class-version ガードとレシーバクラス
ガードを**出した後に**呼ばれる。`proven: Option<CachedClass>`（クラス集合ガードや
dispatch アームの陰では `None`）と `arg_class` を受け取り、`false` を返せば
状態と IR が巻き戻される（trial inlining、[`../inline.md`](../inline.md)）。

### 3.2 `[]` / `[]=` のコンパイル経路

`codegen/jitgen/compile/index.rs`。`index()` は次の順で決める:

1. 多相サイトでレシーバクラスが抽象状態に無い → `index_dispatch`。
2. レシーバクラスが証明できない → `Recompile(NotCached)`。
3. `fire_index_inline` — 前置きを省いたインライン。
4. それ以外は通常の `call_binary_method`。

**`fire_index_inline`** は数値演算の直接発火と違って**レシーバクラスガードを
残す**。理由は添字の生成器が自分でレシーバを守るとは限らないからで、
`array_index` の `load_array_ty` は**オブジェクト型**（`ObjTy::ARRAY`）を
証明するだけなので、独自の `#[]` を持つ `Array` サブクラスがすり抜ける。
省くのは **class-version ガード**と `compile_method_call` の残りの前置きで、
再定義は記録した BOP 依存で捕まえる（§3.7）。メソッドが無い・生成器が
無い・`basic_op_assumable` でない・可視性で弾かれる・ブロック無しで
キャプチャしうる・ブロックが渡される、のどれかなら断る。ガードと生成器は
巻き戻し可能な 1 単位として出る。

**`index_dispatch`** は多相サイトへの 2 腕の答え:

```
br_class_ne rdi, C -> slow
<C#[] をインライン>          ; BOP 依存を記録、class-version ガード無し
br merge
slow: <runtime::get_index>   ; どんなレシーバでも正しい。BOP の許可も自分で再確認
merge:
```

要点は **deopt という第 3 の選択肢が無い**こと。optcarrot の
`@fetch[addr][addr]` は Array と Method を交互に取り、ホットループ最大の
deopt 源だった。`index_inline_class` はインラインキャッシュが持つクラス
ではなく「観測されたうち生成器を持つ最頻クラス」を選ぶ — キャッシュには
たまたま `Method` が入っていて、それをインライン化すると RAM 読みの全部が
C 呼び出しに残ってしまうからである。両腕とも `dst` に素の `Value` を残す
ので join 機構は要らない。`index_assign` に dispatch 腕は無い。

### 3.3 `[]` / `[]=` の機械語（x86-64）

`codegen/arch/x86_64/compile/index.rs`。

- **`gen_array_index`**（読み）: inline とヒープの場合分けに**分岐を使わない**。
  `cmpq capa,5` のフラグで、長さ（`capa` か `HEAP_LEN`）と要素の先頭
  （セル内か `HEAP_PTR`）の両方を `cmov` で選ぶ。元になる値はどちらも RValue
  自身のフィールドなので、常に読んでよい。
- **添字は untag しない。** tagged の添字 `t = 2i + 1` を `2 * len` と符号なしで
  比べると、`0 <= i < len` と、負の `i`（巨大な符号なし値）の除外が 1 回の比較で
  済む。要素は `base + 4t - 4`。外れたらページ 1 で `t + 2 * len` を計算し、
  桁上がりすれば `-len <= i < 0` なので、折り返した添字でそのまま読む。
  しなければ範囲外で **`NIL_VALUE` を返す**（範囲外の `[]` は Ruby でも nil
  なので deopt しない）。
- **`ArrayIndexKind`**: `U16` は即値の添字、`NonNegFixnum` は抽象状態の範囲
  （[`../jit_int_range.md`](../jit_int_range.md)）が非負と証明した添字で
  折り返しのコードを省く。`Fixnum` はそれ以外。
- **`gen_array_index_assign`**（書き）: 先に frozen と共有ビューの `tag` を検査し、
  どちらかなら `generic` へ。添字の扱いは読みと同じで、`rdi` は write barrier の
  ために Array のまま残す。範囲外の添字も `generic` →
  `set_array_integer_index`（正なら伸長、負すぎれば `IndexError`）へ落ち、
  エラーは `handle_error` に戻る。

抽象状態側（`jitgen/state/index.rs`）: 添字がコンパイル時の `u16` リテラル
なら `ArrayIndexKind::U16`、そうでなければ `load_fixnum`（Fixnum ガードを
出す）して `NonNegFixnum` か `Fixnum`。`load_array_ty` は抽象状態がまだ配列型を証明していない
ときだけ `GuardArrayTy` を出す（`ClassInfo::is_array_ty_instance` なので
サブクラスも通る — これが §3.2 でクラスガードを残す理由）。

aarch64 は `cmov` を `csel` で置き換えた同型で、cold ブロックは同じページに
インライン配置する（`b` / `b.cond` が monoasm の第 2 ページに届かないため）。
`a[-100000]` / `a[100000]` / 添字 100000 への `[]=` 伸長 / `a[-3]=` のエラーは
同ファイルのテストが固定している。

### 3.4 `<<`

`array_shl` は `guard_frozen` を明示的に出す。`emit_array_shl` のインライン
格納は `Array::push` を迂回し、`push` 自体は frozen を見ないので、frozen な
レシーバは JIT を抜けてインタプリタに `FrozenError` を出させる必要がある —
インライン格納が frozen チェックを飛ばさないための措置である。

`emit_array_shl`（`x86_64/compile/builtin.rs`）: `capa <= 5` ⇔ 未あふれ
なので、どちらの常駐でも「2 ロード + 1 ストア」の高速経路になる。
`cmpq rax, 5` が**inline バッファ満杯の判定のフラグも同時に立てている**ので
`jeq grow` はただで付く。満杯のとき — `capacity` 回に 1 回、償却 — だけ
`ary_shl` を呼んで再確保させる（そこでバリアも走る）。最後に
`emit_write_barrier_rdi(Rsi)` と `rax = rdi`（`<<` は self を返す）。

### 3.5 `rotate!` / スライス代入 / `size` / `clone` / `dup`

- **`rotate!`**: `pos_num <= 1`、引数があるときは `arg_class == INTEGER_CLASS`
  のときだけ。`guard_frozen` → 回転数を untag → `ary_rotate_`。
- **`ary[start, len] = other`**（`array_slice_assign`）: 動機は optcarrot の
  `@bg_pixels[@scroll_xfine, 8] = ...` で、支配的な形は「配列の内側の
  run を同じ長さの run で置き換える」、つまりサイズが変わらない素のコピー。
  `a.[]=(...)` や `send(:[]=, ...)` の戻り値を使う場合は、結果を格納する
  必要があるので通常のメソッド呼び出しに任せる。
  ゲートは `may_be_fixnum(start)`（意図的に弱い — `ary[ivar, 8]` の start は
  抽象状態が絞っていない ivar から来るので、`load_fixnum` のガードに任せる。
  Float / Range と**証明された**スロットだけ断る）と、`len` が
  `0..=MAX_INLINE_SLICE`（8）の**コンパイル時 Fixnum リテラル**であること
  （コピーの展開回数になる）。`emit_array_slice_assign` は start の untag →
  `js slow`、自己代入（`cmpq rdi, rdx`）→ slow、`rdx` がちょうど `len`
  要素の Array で、レシーバの run がその内側に収まるときだけ `len` 個の
  `mov` 対を展開し、`emit_write_barrier_bulk_rdi`、`rax = rdx`。それ以外は
  `set_array_slice_pure` が、右辺が Array なら builtin と同じ規則（添字
  正規化）で処理する。右辺が Array でない（`#to_ary` を呼ぶ）場合と builtin
  が例外を出す場合は 0 を返して deopt し、インタプリタがフレーム付きで呼ぶ
  （JIT から呼ぶヘルパは Ruby を実行しない、#2156）。
- **`size` / `length`**: `ir.array_len_fixnum(Rax, Rdi)` の純 LIR。x86 は
  `cmov` + `salq/orq`、aarch64 は `csel`（[`../lir.md`](../lir.md) の
  「container length」族）。
- **`clone` / `dup`**: 証明済みレシーバのときだけ、`fpr_save` + 直接 call。
  `clone` は frozen を伝播し、`dup` は本来のクラスに付け替える意味論を保つ。

### 3.6 リテラルと生成

- **リテラル確保のインライン化**（`TraceIr::Array`）: splat 無しで長さが
  `ARRAY_INLINE_CAPA` 以下（`[]` を含む）なら GC free list からセルを直接
  取る（`new_array_inline` → `emit_alloc_cell`）。ヘッダは
  `class<<32 | ObjTy::ARRAY<<16 | 1` の即値、`var_table = 0`、`ARY_CAPA = len`、
  続けて `len` 個のスロット→フィールド移送。free list が空／ページ境界なら
  `runtime::gen_array` に落ちる。
- **リテラル複製のインライン化**（`DeepCopyLit`）: テンプレートが ivar
  無し・`len <= 5`・**全要素が immediate** なら
  `RValue::inline_copyable_array`。immediate の deep copy は恒等なので語
  コピーで済み、要素は GC ポインタでなくテンプレートも不変なので機械語に
  焼き込める。`emit_deep_copy_lit` は `CellHeader::NewbornOf(template)` で
  ヘッダを `NEWBORN_FLAG_MASK` で落として写す（`Header::newborn` と同じ
  マスクなので乖離しない）。それ以外は `value_deep_copy` 呼び出し。
- **レシーバとしてだけ使われるリテラルの確保省略**（CRuby の
  `opt_newarray_send` / `opt_duparray_send` に相当）: エスケープ解析
  （[`../escape_analysis.md`](../escape_analysis.md)）。一時スロットに落ちる
  `[a, b]` / 全要素 immediate の `literal[...]` は抽象状態上の「省略された
  オブジェクト」になり、レシーバとして消費されれば確保されない。何をして
  よいかは呼び出し先の `RecvEscape`（`init_recv_escape`）が決める:
  `min` / `max` は要素をスロット上で比較（`opt_array_minmax`、同点は先の
  要素、比較不能は raise と builtin と同じ）、`size` / `empty?` / `first` /
  `last` はコンパイル時に答え、`include?` などレシーバを漏らさないメソッドには
  テンプレートそのものを渡す。それ以外の使い方・要素スロットの上書き・
  基本ブロック末尾・呼び出しの手前では元のリテラルと同じコードで実体化し、
  side exit は write back（`WriteBack::virtual_obj`）で実体化する。
- **`ExpandArray` の高速経路**: `src` が既に `len` 要素以上の Array なら
  `len` 回の移送で済ませる（`respond_to?` / `#to_ary` の dispatch 無し、
  nil 埋め無し、raise 無し）。`rest_pos` あり・`len == 0`・
  `len > MAX_INLINE_EXPAND`（8）は断る。成功時 `rax = 1`
  （`expand_array` は null 返しでエラーを伝えるため）。呼び出し元が続けて
  出す実行時呼び出しがそのまま遅い経路になる。

### 3.7 BOP（基本演算）の再定義

`globals/store/basic_op.rs` の Array エントリは 3 つだけ:
`(ARRAY_CLASS, "[]")`, `(HASH_CLASS, "[]")`, `(ARRAY_CLASS, "[]=")`。
`runtime::get_index` / `set_index` は素の Rust ヘルパなので、差し替えられる
のではなく `BasicOpTable::redefined` を直接見る。

**`Array#size` / `#length` は BOP ではない**（CRuby には `BOP_SIZE` /
`BOP_LENGTH` がある）。そのインライン生成器は `compile_method_call` から
発火し、そこで既に class-version ガードが出ているので再定義はそちらで
捕まる。JIT 側の許可は `basic_op_assumable`（追跡対象の組・グローバルに
未再定義・コンパイル中スコープで refine されていない）で、`record_bop_dep`
が `(class, op)` を記録し、`set_bop_redefine` がそれを読んで依存本体だけを
evict する。**直接発火経路には class-version ガードが無く、健全性は記録した
依存だけに拠る**。`Hash#[]=` が意図的に表に無いのはこのためで、通常の
class-version ガード付き経路に残す（`index_hash_assign_redefinition` テスト）。
仕組みは [`../bop_redefinition.md`](../bop_redefinition.md) §4。

### 3.8 `Array.new` と `Class#new`

`Array.new` は native では定義されていない。Ruby の `Class#new` トランポリン
（`o = __builtin_allocate__; o.__builtin_initialize__(...)`）を継いで、Ruby
で書かれた `Array#initialize`（`builtins/array.rb`、位置引数 0〜2、rest /
キーワード無し）にインライン経路で届く。以前の `__send__` による override は
rest + kwrest 登録だったため JIT の転送高速経路を全部外し、汎用の引数再解析
と rest Array の即時実体化を毎回払っていた（約 8 倍遅い）。さらに public な
`allocate` を dispatch していたのでユーザーの上書きを尊重してしまい、CRuby の
`Array.new` とは違っていた。

`Array#initialize` の重い脚は native の `__init_fill` / `__init_from` /
`__size_to_int`。`#to_ary` の探索は引数が Integer でないときに限る（CRuby の
`!FIXNUM_P`）。ブロック形は要素を逐次 push して `break` 時の部分内容を
CRuby と一致させ、`yield` はユーザーの `Array.new { }` サイトのリテラル
ブロックに対して特殊化される（`resolve_given_block` が `Class#new` の転送
連鎖を辿る）。

アロケータは `array_alloc_func` で `default_alloc_func` ではないため、
`emit_class_allocate` の `InlineAlloc::Object` 列にはならず、`array_alloc_func`
への直接 call になる。クラス記録により後続の `__builtin_initialize__` は
単相になる。

rest 引数 `Array` の遅延実体化（D1）は
[`../arg_forwarding_jit.md`](../arg_forwarding_jit.md) §3.4 にある。
`WriteBack::virtual_obj` が `(dst, VirtualSrc::Slots { src, len, .. })` を持ち、
deopt 時に `runtime::create_array` で作る。リテラルの write back が
`virtual_obj` より先なのは、実体化が確保を伴い、その時点でフレームが GC 整合でなければならない
からである（[`../jit_invariants.md`](../jit_invariants.md)）。

---

## 4. Ruby で書かれているメソッド

`builtins/array.rb` に `initialize` / `each` / `reverse_each` /
`each_with_index` / `each_index` / `map` / `map!` / `select` (`filter` /
`find_all`) / `reject` / `partition` / `flat_map` (`collect_concat`) /
`bsearch` / `bsearch_index` / `dig` / `tally` / `filter_map` / `cycle` /
`combination` /
`permutation` / `repeated_*` / `at` / `to_ary` / `deconstruct` / `drop_while` /
`fetch_values` / `rindex` / `assoc` / `rassoc` / `values_at` / `__zip_pull` が
ある。ブロックを要素ごとに呼ぶものでは `any?` / `all?` / `find` (`detect`) /
`count` / `inject` (`reduce`)、`select!` (`filter!`) / `keep_if` / `reject!` /
`delete_if`、`rfind`、`find_index` (`index`)、`group_by`、`sum` のブロック形も
Ruby で、`first` / `last` / `fetch` / `to_a` は「よくある形が Ruby の中で
終わる」ために Ruby にある（引数つきの `first(n)` などは native の `__first`
へ行く）。

`max_by` / `min_by`、`sort_by` / `sort_by!` のブロック形も Ruby にある。
`sort_by` はブロックの値を集めるループだけが Ruby で、並べ替えは native の
`__sort_by_keys(keys, vals)` が行う（Integer のキーが 16 個以下なら組の
挿入ソートで、何も確保しない）。要素はブロックに渡した時点のものを取る。
キーが等しい要素の並びは CRuby のものにする（#2747）。CRuby の `sort_by` は
キーによってソートが二つあり、`sort_by_key_kind`（`executor/op/sort.rs`）が
同じ分け方をする: キーがすべて Fixnum か Float なら CRuby 自前の intro sort
（`rb_uniform_intro_sort_2`）で、`uniform_intro_sort` がそれを比較の一回ずつ
まで移植したもの（すでに昇順なら何もしない、3 点の中央値と Hoare の分割で
右側から、16 要素以下は挿入ソート、深さ `2 * log2(n)` を超えたらヒープ
ソート）。等しいキーが元の順で残るのは 16 要素までで、NaN のキーが出す
エラーの文面も最初に比べた組で決まるので、同じ順に比べる。キーは
`(i64, Value)` / `(f64, Value)` の組にして比べ、Fixnum と Float が混ざるか
NaN があるときだけ `NumKey` の比較（失敗しうる）を通す。キーが厳密に降順
なら等しいものが無く答えは一つなので、反転で済ませる。キーがすべて String
なら CRuby は glibc の `qsort_r`（マージソート、安定）で、安定ソートの
結果は一つなので標準ライブラリの `sort_by` を使う。それ以外のキーは Ruby の
`<=>` を呼ぶ `merge_sort`（#2014）。
`sort_by!` は CRuby と同じ `replace(sort_by { .. })` で、ブロックが全要素を
見終えるまでレシーバは元のまま、凍結は前後で確かめ、`each` を持つ
サブクラスではその `each` を通る。

**`max { }` / `min { }` はブロック形（block form）で動く**。`max` / `min` と
いう名前は native のままで、ブロック無しの形が持つもの（インライン生成、
`[a, b].max` の配列を作らない形）を失わない。リテラルのブロックを持ち引数の
無いサイトだけ、bytecodegen が `__max_block` / `__min_block`（`array.rb` の
ループ）を指す双子の call site を用意し（`CallSiteInfo::block_form`）、その
サイトが native の `Array#max` に解決したときに VM は双子の指す Ruby 版を
実行し（`runtime::find_method`）、JIT は双子をコンパイルしてブロックを
ループの中へ展開する（`JitContext::compile_method_call`。8 要素で
1,764 → 514 命令）。名前が別のもの（再定義、refinement、サブクラスの
`max`）に解決すれば双子は使われない。Ruby 版のフレームは `Array#max` と
表示される（`Store::record_block_forms`）。`sort { }` はこの形にしていない:
Ruby のマージソートは 1,000 要素では native より速いが、8 要素以下では
作業用配列の確保のぶん遅い。

理由はファイル自身が書いている: ホットな `Array.new` サイトが JIT の
特殊化された引数束縛を得られ、ブロック形では要素ごとの `yield` がインライン
展開される（native 版は要素ごとに native→Ruby のブロック呼び出しを払って
いた）。`each` / `map` の Rust 版は `builtins/array.rs` に残っているが**登録が
コメントアウト**されていて、`while i < __size` / `__aref(i)` をインラインで
回す Ruby 版が勝つ。

**レシーバの読み書きは private な primitive で行う**（issue #2178）:
`__size`（`RARRAY_LEN`）、`__aref(i)`（`rb_ary_entry`。引数は `NUM2LONG` 相当の
変換で、Range は `TypeError`）、`__aref(start, len)`（`rb_ary_subseq`。結果は
常に素の `Array`）、`__aset(i, v)`。`self.size` / `self[i]` と書くと通常の
メソッド呼び出しになり、`size` / `[]` を上書きした Array のサブクラス（や
`Array` 自体の再定義）が `each` / `map` の歩く範囲を変えてしまう。CRuby の C は
メソッドを呼ばない。`__size` と `__aset` は `size` / `[]=` と同じ `FuncId` の
別名なので生成コードも同じ。`__aref` は専用の関数と生成器（`array_aref`）を
持つ: `[]` のサイトと違って添字クラスのインラインキャッシュが無いので、
状態が Integer と証明していない添字には Fixnum ガードを出し、外れたら
インタプリタに降りて変換または例外を任せる。作業用の複製も `self.dup`
（サブクラスのまま）ではなく `__aref(0, __size)`（素の `Array`）で取る。

インタプリタではこの 2 つが汎用のメソッド呼び出しになる（`self[i]` は
`Index` 命令の高速経路だった）ので、`--no-jit` の `each` は要素あたり約
330 命令ぶん遅い。JIT では要素あたりの命令数は変わらない。

長さは CRuby と同じ箇所で読み直す: `each` / `map` / `select` などは毎周、
`reverse_each` は `yield` の後（縮んだら残りの末尾へ移る）、`cycle` は
周回ごとと要素ごと。`map` は `yield` した数だけの結果を返す（途中で縮んでも
nil で埋めない）。

`select!` / `keep_if` / `reject!` / `delete_if` は CRuby の `select_bang_i` +
`select_bang_ensure` と同じ形: 残す要素を歩きながら前へ詰め（`__aset`）、
抜け方が何であれ（最後まで歩いた、`break`、例外）`ensure` の
`__close_gap(kept, seen)`（native）が隙間を閉じる。例外のときはブロックが
例外を出した要素とそれ以降が残る。ブロックが途中でレシーバを凍結すれば
`__aset` / `__close_gap` が `FrozenError` を出す。

**`Array#sum` はブロックの有無で分かれる**。ブロック無しは native の `__sum`
（Fixnum だけの配列なら要素あたり数命令の走査）へ渡し、ブロック形は同じ
3 段を Ruby で回す（§5）。Ruby のメソッドから native を呼ぶ分、ブロック無しの
`sum` は呼び出しあたり約 70 命令増えた（8 要素で 208 → 276）。`index(x)` も
同じ理由で約 30 命令増えている。
`sample` / `shuffle` / `shuffle!` は `random:` の解決と `RAND_UPTO` を共有する
ため Rust のまま。

組み込みを Ruby で書くと、CRuby では C なので届かない再定義が届きうる。
演算子の再定義は内部ビルトインのフレームに届かない
（[`../bop_redefinition.md`](../bop_redefinition.md) §6）が、`size` / `[]` の
ような通常のメソッドはそうではない。上の primitive が塞ぐのは `builtins/array.rb` がレシーバ自身を読む
箇所で、`enumerable.rb` などが作業用の素の `Array` に対して呼ぶ `size` /
`[]` は `Array` 自体の再定義を受けたままである。

---

## 5. 個別メソッドの注記

- **`Array#sum`**: ブロック無し（native の `__sum`）は、整数の初期値・全要素
  Fixnum なら `checked_add` の高速経路（約 30 倍）。それ以外と、ブロック形
  （`builtins/array.rb`）は CRuby の `rb_ary_sum` と同じ 3 段を踏む。
  (1) 初期値と要素が Integer / Rational のあいだは**正確な和**（Integer と
  Rational を別々に溜める）。(2) 最初の Float からは double 上の
  **Kahan–Babuska 補償加算**で、以後の Integer / Rational も double に変換して
  加える。補償項は最後に 1 回だけ足し、±Infinity / NaN は補償を通さずに
  伝える。(3) 数でない要素が来たら補償項を捨てて（CRuby と同じ）、残りは
  要素への `+`。初期値が数でなければ最初から (3)。Float の初期値は (2) の
  最初の項になる。CRuby 4.0 はこのとき (1) を止めた要素のブロックを 2 回
  呼ぶが、monoruby は 1 回（ruby master と同じ）。配列は毎回添字で読み直す
  ので、ブロックがレシーバを伸ばしても CRuby と同じく耐える。
- **`sort` / `sort!` / `min` / `max` / `minmax`**（`executor/op/sort.rs`）:
  20 要素以下は挿入ソート（マージバッファ無し）。マージ中のバッファは
  一方の run の**唯一の参照**を持ち、比較子は任意の Ruby を走らせるので、
  Rust の `Vec<Value>` では GC に見えない — 実際にあったバグで、呼び出し側
  は nil 埋めの `Array` を temp スタックに置いてバッファにする。全 Fixnum /
  全 String / 全（非 NaN）Float のスライスは `homogeneous_ord` で
  **Rust の中だけで**ソートし、クラスごとに別の呼び出しにする（キー抽出が
  単相化して inline される）。CRuby の `sort` は glibc のマージソートで
  等しい要素を元の順に残し、それは String（等しくても別のオブジェクト）と
  Float（`0.0` と `-0.0`）で見えるので、この二つは安定な `sort_by`、等しい
  二つが同じ値である Fixnum だけ `sort_unstable_by_key`（#2983）。許可は
  `BASIC_OP_DEFS` + `cmp_redefined`。`cmpint` は
  `rb_cmpint` に従い、Bignum は符号を直接読み、非 Integer は `<=> 0` でなく
  `> 0` と `< 0` を尋ねる。`min(n)` / `max(n)` は部分選択ではなく rooted な
  コピーの 1 回ソートを使う。`sort!` は、Ruby を走らせる場合（ブロック、
  ユーザー定義の `<=>`）には CRuby と同じく rooted なコピーを並べ替え、
  終わってからレシーバの中身にする（#2705）: 比較の途中でレシーバを
  伸ばしても並べ替え中のバッファには届かず、`break` や例外で抜ければ
  レシーバは元のまま、途中で凍結されていれば最後に `FrozenError`。
- **`hash` / `eql?`**: 外側再帰は `exec_recursive_outer` で
  畳み、循環構造はすべて同じ番兵にハッシュする（`rec.hash == [{x: rec}].hash`
  が `eql?` と整合する）。`Store::has_builtin_container_hash` が「この
  Array / Hash はまだ builtin の `:hash` に解決するか」を class version で
  キャッシュしていて、真なら `Value::hash_value`（`array_hash_value`）が
  構造ハッシュを**native で**計算する。singleton / mock / monkey-patch が
  あれば dispatch。要素が葉（immediate / Bignum / Float / String）だけの
  Array は再帰ガードも通らない。要素の `#hash` / `eql?` / `==` は Ruby で、
  歩いている Array 自身を縮めうるので、`hash`・`eql?`（`Value::array_elements_eql`、
  Hash の probe が Array キーを比べるのもこれ）・`==` は呼び出しのたびに長さと
  要素を読み直す（`rb_ary_hash` / `recursive_eql` / `recursive_equal` と同じ）。
  `<=>` も同じで、比べるのは**入った時点の**短い方の長さまでの対、要素は
  毎回読み直し、途中で消えた要素は `nil`（`rb_ary_elt`）。`0` でない対が
  1 つも無ければ、**その時点の**長さが決める（`recursive_cmp`）。
  1 本の `&ArrayInner` を呼び出しをまたいで持つと、コンパイラが長さを 1 回しか
  読まず、pop 済みの要素を歩くことがある。呼び出しの要らない先頭部分
  （immediate、同一オブジェクト）だけはスライスのまま比べる。
- **`include?` / `index` / `count` / `delete`**（`EqSearch`、`executor/op.rs`）:
  needle を 1 回準備してから走査する。Integer / Symbol / nil / true / false
  の needle なら同クラスでビットが違う要素は `==` 無しで不一致、String は
  内容で決まる。`basic_op_redefined_for(class, :==)` でゲート。dispatch に
  達する要素には `(ClassId, class_version)` キーの**単相キャッシュ**
  `cached_eq` があり、独自 `==` を持たないクラスは `Identity` アームで
  呼び出し自体を省く。以前は**引数**に `==` を尋ねて hoist していて、
  レシーバが違うバグだった。
- **`-` / `&` / `intersection` / `uniq` / `|`**: `RubySet` を作る。`insert` が
  Ruby を走らせうるので、格納ポインタを temp スタックで root する。
  `uniq` / `uniq!` / `|`（ハッシュ経路）は `ary_add_new`
  （CRuby の `ary_add_hash`）で、要素の `#hash` / `eql?` やブロックが
  レシーバを縮めうるので長さと要素を毎回読み直す（#2213。要素が
  `#hash` で pop したものはもう見ない）。要素数が 1 以下の `uniq` は
  `#hash` もブロックも呼ばない（`rb_ary_uniq`）。`uniq!` が返すのは
  「今の」レシーバと比べた結果で、freeze 検査も最後にもう一度行う。
  先頭の、キーが何も尋ねない要素（`is_observed_key` が偽：immediate、
  素の String、Bignum、非ゼロ Float、identity キーのオブジェクト）が
  続く間は Ruby が走らないので、残す要素を Rust の `Vec` に集めて
  1 回で追記する（root も読み直しも要らない）。
- **`flatten`**: object id の `seen` で循環検出。要素の変換探索
  `try_convert_to_array` は `rb_check_funcall` の 4 段（ユーザーの
  `respond_to?` → `to_ary` → `respond_to_missing?` → `method_missing`）を
  ruby/spec どおりに踏む。
- **`select` / `reject` / `partition` / `flat_map`**: Ruby 実装（§4）。
  集めた要素はフレームのローカル（Ruby の Array）にあるので、ブロック呼び出しを
  またぐ root を手で書く必要がない（Rust 版は temp スタックに積んでいた。
  `flat_map` が素の `Vec` に貯めて gc-stress の optcarrot を落とした事例が
  [`../gc.md`](../gc.md) にある）。`flat_map` はブロックの返した Array が
  1〜2 要素ならその場で `<<` し、3 要素以上は private な
  `Array#__concat_to(dst, src)` を 1 回呼ぶ（JIT コードからの native 呼び出しは
  約 200 命令かかり、`Array#concat` は rest 引数と変換でさらに重い）。
- **`pack`**: `string/pack.rs` の CRuby `pack.c` 忠実移植で、実行時の
  高速経路は特に無い。
- **`shuffle` / `sample`**: CRuby の `RAND_UPTO`（`rb_random_ulong_limited`）
  をそのまま使うので、`srand(n)` 後の列が**1 回の draw 単位で CRuby と
  一致**する。

---

## 6. CRuby との実装差異

| 項目 | CRuby | monoruby |
|---|---|---|
| 埋め込み／共有 | `RARRAY_EMBED`（埋め込み）と `ary_make_shared` による共有配列 + copy-on-write の 2 段 | 5 要素まで 48 バイトのペイロードに直置き、超えたらヒープ（`SmallVec<[Value; 5]>`）。16 要素以上のスライスは、String と同じく隠れた frozen root への共有ビュー + copy-on-write（§1.4）。短いスライスと inline の親からのスライスはコピー |
| 基本演算の追跡 | `BOP_SIZE` / `BOP_LENGTH` / `BOP_AREF` / `BOP_ASET` … | `Array#[]` / `Array#[]=` / `Hash#[]` のみ。`size` は class-version ガードで守る。`Hash#[]=` は意図的に外す |
| 組み込みの実装言語 | C（`Integer#<` を再定義しても `Array#map` は無傷） | `each` / `map` / `initialize` などが Ruby。`Integer#<` の再定義は組み込みの内部に及ぶ（意図したトレードオフ、§4）。レシーバの長さと要素は private な `__size` / `__aref` / `__aset` で読むので、サブクラスの `size` / `[]` / `[]=` は及ばない |
| `Array.new` と `allocate` | ユーザー定義の `self.allocate` を迂回 | 同じ。private な `__builtin_allocate__` 経由で実現 |
| 範囲外の `[]` | nil | JIT コード内で nil（deopt 無し）。負添字も生成コードで折り返す。範囲外の**書き込み**は必ず高速経路を抜ける（伸長・`IndexError` のため） |
| `ArithmeticSequence` 添字 | `rb_ary_aref1` 内で処理 | `aseq.[](self)` に委譲（3 箇所とも）。特異クラス付きの AS（`Range#%` 由来）も `ObjTy` で判定するので届く |
| `[]=` の Range 開始 | 折り返しても負なら `RangeError` | 同じ。素の負 Integer 添字は `IndexError` |
| `Array#<=>` | 最初に `0` でなかった要素比較の結果をそのまま返す | 同じ（nil / ±1 / String もそのまま）。`#to_ary` が Array でも nil でもない値を返せば TypeError、自分自身との比較は `0` も同じ |
| リテラル | `duparray` / `newarray`、`opt_newarray_send` | `Literal`（テンプレート deep copy）。要素が全部 immediate で 5 以下なら複製を機械語に焼く。レシーバとしてだけ使われるリテラルは確保を省略（エスケープ解析） |
| `Array.new` の `#to_ary` 探索 | `!FIXNUM_P` で判定。Bignum は探索する | Integer クラスが 1 つなので Bignum も探索を飛ばし、`__init_fill` のサイズ検査が CRuby の `NUM2LONG` + 「array size too big」の順で拒む。`MAX_ARRAY_SIZE = 1 << 30` |
| `zip` の引き出し | `take_items`（`each` + `break`） | 同じ。`Enumerator#next` の fiber は使わないので、引数の `each` からの `StopIteration` は呼び出し元に届く |
| 要素格納のバリア | `RARRAY_ASET` が `RB_OBJ_WRITE` | `Array` ラッパが `ArrayInner` の mutator を隠して全経路をバリア。JIT は `emit_write_barrier_rdi` / `_bulk` |

---

## 7. テストと関連文書

| 場所 | 内容 |
|---|---|
| `codegen/arch/x86_64/compile/index.rs` のテスト | 添字境界（±100000、伸長、`a[-3]=` のエラー） |
| `codegen/jitgen/compile/index.rs` のテスト | `index_redefinition_evicts` / `index_polymorphic_array_and_method` / `index_array_subclass_override` / `index_private_receiver` / `index_hash_assign_redefinition` |
| `builtins/array/tests.rs` の `array_literal_minmax_fusion` | `[a, b].min` 融合 |
| [`../bop_redefinition.md`](../bop_redefinition.md) | 演算子の再定義の検知と無効化、Ruby で書いたビルトインと再定義 |
| [`../lir.md`](../lir.md) | `GuardArrayTy` / `GuardFrozen` / `ArrayLenFixnum` の LIR |
| [`../arg_forwarding_jit.md`](../arg_forwarding_jit.md) | rest Array の遅延実体化（D1） |
| [`../gc.md`](../gc.md) | バリア、temp スタックの root、`flat_map` の事例 |
