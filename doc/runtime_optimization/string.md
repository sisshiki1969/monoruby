# String の実装と最適化

String はテンプレートエンジンとパーサの最内ループに出てくる型で、erubi の
バッファ `<<`、Hash の String キー、`"lit".freeze` がそれぞれ計測で
ボトルネックになった
（2026-09 の yjit-bench 調査による）。

この文書は、String のセル内レイアウト、部分文字列の共有と copy-on-write、
エンコーディングと code range のキャッシュ、リテラルの扱い、VM と JIT の
高速経路をまとめ、最後に CRuby との実装差異を並べる。共通の前提は
[README.md](./)、Hash の String キーについては [hash.md](hash.md) を参照。

---

## 1. 表現

### 1.1 セルと 32 バイトの inline 閾値

```rust
#[repr(C)]
pub struct RStringInner {
    content: StringContent,   // 先頭固定: JIT が直接アドレッシングする
    ty: Encoding,             // repr(u8)
    cr: Cell<CodeRange>,      // repr(u8)、遅延で埋まる
}
```

バッファは fork した `SmallVec<[u8; 32]>`（`STRING_INLINE_CAP = 32`、
`lib.rs`）で、Array と同じく `OFFSET_CAPA` / `OFFSET_INLINE` /
`OFFSET_HEAP_PTR` / `OFFSET_HEAP_LEN` を JIT に公開するために fork している。
**32 バイトまでは 64 バイトの RValue セルの中**（malloc 無し）、超えると
ヒープにあふれる。inline のあいだは `capa` スロットが長さを兼ね、あふれると
`capa` は容量で長さはポインタの隣に置かれる。JIT の全 emitter は
`cmp capa, STRING_INLINE_CAP` でこの二重の意味を分岐する。`Encoding` が
`u8` ペイロードに収まるサイズに抑えられているのは RValue を 64 バイトに
保つためである。

### 1.2 共有文字列と copy-on-write

CRuby の `STR_SHARED` に相当する仕組みがあり、**あふれた SmallVec の
フィールドに重ねる**形で置かれている:

| offset | SmallVec（あふれ時） | `SharedContent` |
|---|---|---|
| 0 | capacity | `tag`（= `STRING_SHARED_TAG` = `isize::MAX`） |
| 8 | heap ptr | `ptr`（root のバッファ内を指す） |
| 16 | heap len | `len` |
| 24 | （inline の残り） | `root: Value` |

タグが `usize::MAX` でなく `isize::MAX` なのは、JIT のインライン `bytesize` /
`getbyte` が `capa > INLINE_CAP` を**符号付き**で比較するため（`cmovgt` /
`csel gt`）で、正の値にしておけば共有文字列が自動的にヒープ経路に乗る。
その帰結として **読み取り専用のインライン命令は共有検査を一切必要としない**。
検査が要るのは書き込み側だけである。

- `union StringContent { owned, shared }` の判別は先頭の `usize` を読むだけ。
- `Clone`: **sharer の複製は O(1)**（4 語のコピーで同じ root のもう 1 つの
  sharer）。所有バッファの複製はバイトコピー。
- `owned_mut()` が**唯一の変更の入口**で、書き込みはまず `uniquify()`
  （見ているバイト列を新しい所有バッファに写す）を通る。これが CoW の
  「write」側。JIT 向けには同じものが `detach()` / `runtime::str_detach` と
  して出ている。
  追記の直前は `owned_mut_for_append` / `detach_for_append`
  （`runtime::str_detach_for_append`）を使い、伸びる余地のある容量で写して
  直後の再確保を省く。
- `string_substring(parent, start, end)` が共有するのは **`len > 32` かつ
  親が既に共有かヒープあふれのとき**だけ（`shares_buffer`）。inline に収まる
  複製は最大 32 バイトで、root の確保 + GC エッジより安い。
- 文字列**全体**の複製（`dup` / `clone` / `String.new(src)` / `replace` など）は
  `string_copy_inner` が決める。frozen な元は 32 バイト超、可変な元は
  `STRING_SHARE_COPY_MIN`（1,024 バイト）以上で共有し、それより短ければ
  バイト列を写す。可変な元を共有すると隠れ root と後の detach の費用が
  かかり、短い複製ではその分が勝るためである（#2710）。
- `ensure_shared_root(parent, grow)` の 3 ケース: (1) 親が既に sharer → その
  root を返す（**root の連鎖は決して作らない**）、(2) 親が frozen → 親自身が
  root（chilled は該当しない。バッファに C へ渡すときの NUL を置く 1 バイトの
  空きが無いものは (3) に回る、#2410）、(3) 可変でヒープあふれ → バッファを
  `mem::take` して**隠れた frozen root String** を新設し、親を最初の sharer に
  する。確保をまたぐ瞬間だけ親は空文字列として妥当な状態にあり、
  `parent.write_barrier(root)` が String が持ちうる唯一の外向き参照を記録する。
- `string_snapshot(receiver)`: 正規表現系メソッドが使う frozen で安定な
  スナップショット。ブロックがレシーバを書き換えても match のビューは
  有効なまま。frozen ならそれ自身、共有／あふれなら frozen root（レシーバが
  窓なら frozen なサブビュー）、短い inline なら frozen な複製。
- `StrSnapshot`（CRuby の `str_mod_check`）は、ブロックや Ruby のコールバックの
  前後でレシーバが変わっていないかを、長さ、バッファのアドレス、
  エンコーディングの順に比べる。バッファを共有していない写しを取ったときは
  バイト列も比べるので、アドレスの動かない同じ長さの編集も
  `RuntimeError: string modified` になる（ruby/ruby#20626 の規則）。写しは
  64 バイトまでは inline に、それより長ければ `string_snapshot` で持つ。
  `encode` の `fallback:` だけは長さのみを見る `check_string_not_modified` を
  使う。

共有ビューを作る側: `String#[]` / `slice` / `chomp` / `strip` 系 / `scan` /
`byteslice` / `lines` / `each_line`、`MatchData#[]` / `pre_match` /
`post_match` / `$~` の haystack、`Regexp` 側の各種（[regexp.md](regexp.md)）。

GC: sharer は root を mark し（`rvalue.rs` の STRING アーム）、
`young_child_exists` は「若い root を持つ sharer」を報告する — 報告しないと
minor GC が root を足元から解放する。String は OLD へ昇格可能。

`shared_string_tests`（`string.rs`）が overlay のオフセットを `smallvec::OFFSET_*`
と突き合わせ、短いスライスが所有のままであること、sharer のサブ文字列が
同じ root を使うこと、frozen 親が自分自身を root にすること、sharer の
clone が安価で独立していることを固定する。

### 1.3 順序・等価・ハッシュ・C 連携

- `PartialEq` は `as_bytes()` の比較（memcmp）に加えて、エンコーディングが
  比較可能かを見る（`rb_str_eql`、#1569）。`Hash` はバイト内容のハッシュで、
  ASCII のみでない内容にはエンコーディングも混ぜる。
  **String にダイジェストはキャッシュされない**（§7）。
- `Ord` は手書きの prefix 比較で、ループ内の長さ差分岐を避ける。
- `nul_terminated_buf_ptr`: CoW を先に detach し（C 側が書くかもしれない）、
  必要なら `reserve(1)` して**予備容量に** NUL を書く。`as_bytes` / `len` /
  `hash` / 等価は変わらない。Fiddle / FFI ブリッジが使う。
- 容量成長は SmallVec の倍々で、CRuby の `rb_str_capa` のような調整は無い。
  事前サイズ指定は `concatenate_string_inner`（§4.2）と
  `with_encoding_capacity` の 2 箇所。

---

### 1.4 一時ロック（CRuby の `STR_TMPLOCK`）

`IO::Buffer.for(string) { |buf| ... }` は、ブロックのあいだ `buf` が String の
バッファを直接指すので、その String を一時ロックする（CRuby の
`rb_str_locktmp`）。ロック中の破壊的メソッドは `RuntimeError`
"can't modify string; temporarily locked" になる。frozen ではない
（`frozen?` は false、`freeze` も拒否される）し、`dup` / `clone` はロックを
引き継がない。

印は String の `ty_flags` の `STR_TMPLOCK`（`value/rvalue.rs`）。加えて、
ロック中は**ヘッダの chilled ビットも立てる**。String に書き込む高速経路
（JIT のインライン `<<` / `setbyte`、§5.4・§5.5）は chilled なレシーバを
既に組み込み関数へ回しているので、ロックの検査はその先の
`Value::ensure_string_mutable` に置くだけで済み、高速経路には 1 命令も
足していない。Rust 側の `is_chilled()` は「ロックのためだけに立っている
ビット」を除いて答える。ロックする側は先に `rb_str_modify` 相当
（`ensure_string_mutable`）を済ませるので、chilled な String は警告を出して
chilled でなくなってからロックされる。ロック中の String が本当に chilled で
あることはない。

検査の順は CRuby の `str_modifiable` と同じ: chilled の警告、ロック、frozen。
`ensure_string_mutable` は frozen も chilled も立っていない String をヘッダの
1 回の検査で通す。引数の Ruby コードが走ったあとに書き込むメソッド
（`sub!` / `gsub!` / `setbyte` など）は、後半だけの
`ensure_str_unlocked_and_unfrozen` を書き込みの直前に呼ぶ。

C API の `rb_str_locktmp` / `rb_str_unlocktmp` は今のところロックを掛けない
（frozen の検査だけ）。`rb_str_modify` / `rb_str_resize` は Ruby 側で掛かった
ロックを見る。

## 2. エンコーディングと code range

- `CodeRange { Unknown=0, SevenBit=1, Valid=2, Broken=3 }` は `repr(u8)` で
  判別値を固定している（JIT が直接書く）。
- `Encoding` は `repr(u8)` で、判別値は宣言順に `Ascii8`(0)、`Utf8(u8)`(1)、
  `UsAscii`(2)、`Utf16Le`(3)、`Utf16Be`(4)、`Utf32Le`(5)、`Utf32Be`(6)、
  `Iso8859(u8)`、`EucJp(u8)`、`Sjis(u8)`、`Iso2022Jp`、`Other(u8)`、
  `NamedByte(u8)`。JIT の `<<` 高速経路の `<= 6` 判定は先頭 7 つに対応する。
  そのうち `Utf8` だけがペイロードを持ち（UTF-8 と UTF8-MAC / 携帯 3 社の
  UTF8-* を区別する）、`<<` はそこも比べる。`Other` は UTF-7 /
  CP50220/1 / BOM 付き UTF-16/32（ASCII 非互換、名前を保持）、`NamedByte` は
  Big5 / GBK / GB18030 / EUC-KR / Windows-125x / IBM* / KOI8 / TIS-620 /
  Emacs-Mule など約 60 の ASCII 互換エンコーディング（`NAMED_BYTE_ENCODINGS`）。
  単バイトのものは格納と反復が ASCII-8BIT と同じで、CJK の 2 バイト系と
  Emacs-Mule、CESU-8 は `mbc_walker` の文字境界で反復と検証を行う（#1473）。
- `cr` は**遅延**: `code_range()` が最初の問い合わせで分類して `Cell` に
  入れ、別のエンコーディングへの `set_encoding` が無効化する（同じ
  エンコーディングなら保つ）。`Encoding::classify` は空なら SevenBit、
  ASCII 互換で全バイト < 0x80 なら SevenBit（短絡）、あとはエンコーディング
  ごと（UTF-8 は `str::from_utf8`、UTF-16/32 はバイト数の偶奇、EUC-JP / SJIS
  は `*_char_width`、ISO-2022-JP は `encoding_rs`）。
- コンストラクタは「走査する／しない」の対で用意されている:
  `from_str` / `from_str_scanned`、`from_string` / `_scanned`、
  `from_encoding` / `_scanned`、`from_vec_scanned`（UTF-8 か binary かを同じ
  一巡で自動判定）、`from_ascii_bytes`（呼び出し側が SevenBit を保証）、
  `from_vec_cr` / `from_buf_cr`（`StringBuf` に直接組んだバッファをそのまま
  採用）、`with_encoding_capacity`（SevenBit で開始）。方針は「長生きする
  テンプレートは先に走査（複製が `cr` をただで継ぐ）、使い捨ては後回し」。
- **追記時の O(1) 畳み込み**（`extend`）が最大の性能修正である。素朴に `cr`
  を Unknown に戻すと、10 万回の `s << "abcde"` ループが **CRuby 5.6 ms に
  対して約 5.7 s**（O(N²)）になった。`(SevenBit, SevenBit) → SevenBit`、
  `({SevenBit, Valid}, {SevenBit, Valid}) → Valid`、それ以外 Unknown、の
  畳み込みで O(N) に戻る。`extend_from_slice_checked` /
  `extend_from_slice_merge_cr`（`pack` の `buffer:`）も同じで、
  `extend_from_slice_no_validate`（`append_as_bytes`）は意図的に畳まない。
- 部分文字列への伝播 `propagated_cr`: 親が SevenBit なら無条件に SevenBit。
  Valid は、単バイト系では常に、UTF-8 では両端が文字境界のとき、切り出した
  範囲に高位バイトがあるかを見て SevenBit か Valid に決める。UTF-16/32 は 2/4
  バイト整合のとき Valid。BINARY は、分類がその場の走査と同じ仕事なので
  Unknown のまま残し、聞かれたときに分類する。UsAscii / EucJp / Sjis / Iso2022Jp と Broken / Unknown の
  親は Unknown に落とす。
- `set_byte` は ASCII バイトを置くときだけ SevenBit キャッシュを保つ
  （JIT の `setbyte` が同じ規則を再現する）。
- `char_length` はバイト指向のエンコーディングと、SevenBit がキャッシュ
  された UTF-8 / EUC-JP / SJIS で O(1)。UTF-8 の Valid は非継続バイトを数え、
  Broken は `iter_char_bytes` を歩く。
- `regex_view` / `from_mapped_utf8` / `needs_byte_mapping`: `&str` を前提に
  書かれた処理（`tr`、`succ` など）と、正規表現エンジンにコーデックの無い
  エンコーディングのための、バイト ↔ `U+00XX` 代理写像
  （[regexp.md](regexp.md)）。
- `compatible_encoding` / `Encoding::compatible` は `rb_enc_compatible` の
  移植で、キャッシュ済みの `cr` を消費して再走査しない。

多バイトエンコーディングの文字境界は、EUC-JP / Shift_JIS / Emacs-Mule と CJK の
2 バイト系（EUC-KR、Big5、GBK、GB18030 など）が `precise_mbclen` を持ち
（`mbc_walker`）、`CharByteIter` はそれを通る。

---

## 3. リテラル

### 3.1 fstring テーブル

CRuby の `rb_fstring` と同じく、frozen リテラル、`-str`、Hash の String キーの
コピー、`JSON.parse` のキー、`Marshal.load(freeze: true)` の String は、**内容
（バイト列とエンコーディング）ごとに 1 個**の String（fstring）になる。pragma 下で
`"abc".equal?("abc")` が true になるのもこれによる。「内容 → fstring」の対応は
`value/rvalue/fstring.rs` の `FstringTable`（`vm::FSTRINGS`）が持つ。入口は 3 つ:
内容から作る `fstring::fstr`、frozen なレシーバをそのまま登録する
`fstring::register`、作り方を渡す `fstring::intern`。

テーブルは**弱い**。mark されず、エントリはセルが解放されるとき
（`RValue::release_owned` の STRING 腕が `FSTR_BIT` を見て `fstring::forget`）に
外す。全ての死んだセルは `free` を通るので、テーブルが解放済みのセルを指すことは
無い。残したい側が普通のオブジェクトと同じように握る。リテラルは、それを名指す
バイトコードが `Store::push_literal` で握る（`emit_fstring`。定数の Array / Hash
リテラルの要素はテンプレートが握る）。実行時に作られたものは、プログラムが手放せば
回収される。以前はリテラルと `-str`、JSON のキーを GC root のプール
（`Store::frozen_str_pool`）でも握っていて、ID をキーにした JSON を読み続ける
プロセスは際限なく太った（#3063）。

fstring はヘッダフラグのビット 5 `FSTR_BIT`（`Header::is_fstr`）を
持つ。これが CRuby の `RSTRING_FSTR` にあたり、「frozen かつ特異クラスを
作れない」（`singleton_class` / `extend` / `def s.x` は `TypeError: can't
define singleton`）を意味する。`Symbol#name` と `Module#name` もテーブルの
fstring を答え、`Globals::symbol_names` とクラスがそれぞれ握る（#3064。例外は
`set_temporary_name` で付けた名前で、CRuby と同じく渡した String そのものか、その frozen な
コピーになる、#3070）。ビットは `NEWBORN_FLAG_MASK` の外にあるので、`dup` / `clone`
したものは普通の String になる。`Store::is_fstring` はこのビットを読むだけで、テーブルは引かない。

エントリは内容の 64 ビット Fx ハッシュを一緒に持ち、ハッシュは 1 回の操作で 1 度
だけ計算する。ハッシュが同じ 2 つの内容は、内容の比較で見分ける別々のエントリに
なる。

Hash のキー（特異クラスもインスタンス変数も無い素の unfrozen String）のコピーを
作る `Value::frozen_hash_key`（CRuby の `rb_hash_key_str`）は `fstring::intern` でテーブルを引き、
当たればそのまま返し（**格納ごとの複製が無くなる**）、外れたときだけ複製して
登録する。そもそもこの検索が走るのは **Hash にとって新しいキーのときだけ**
である: `rb_hash_aset` に当たる `HashRefMut::aset` は CRuby の `hash_aset_str`
と同じ順序で、先に Hash 自身を（キーのバイト列で）探し、既にあるキーなら値だけ
を書き換えて格納済みのキーを残す。既存キーへの格納（集計の `h[word] += 1`
など）は fstring テーブルに触れない。

計測（cachegrind Ir）: 既存キーへの `h["k#{i % 64}"] = v` は複製が消えて
−9.9%、`freq[seq.byteslice(i, n)] += 1`（k-nucleotide の形）は −3.5%。新しい
キーを作り続ける `h["key#{i}"] = i` は登録の分 +7.0%（キーあたり約 200 Ir）、
Hash ごと捨てる場合は解放時の削除も加わって +10.7%。

### 3.2 `# frozen_string_literal: true`

`emit_string` / `emit_bytes` は pragma 下で `emit_frozen_interned` →
`BytecodeInst::FrozenLiteral`（**そのままロード、複製しない**）。pragma が
無ければテンプレート値 + `BytecodeInst::Literal` で、評価ごとに `deep_copy`。
`emit_literal` は `is_always_frozen` なクラスのリテラルも `FrozenLiteral` に
回す。`source_encoding()` は `# encoding:` マジックコメントを解決し既定は
UTF-8。

### 3.3 chilled リテラル（CRuby 3.4 の移行経路）

pragma の無いファイルのテンプレートは chilled と印を付ける
（`chill_literal_template`）。ただし monoruby 自身の `install_root()` 配下の
ランタイム Ruby は除く（`Warning[:deprecated]` がインタプリタ内部を指さない
ように）。フラグは `CHILLED_LITERAL_BIT = 0b1000_0000`（意図的に下位バイトの
中 — 以前は GC 年齢フィールドと衝突していた、issue #975）。`Symbol#to_s` も
chilled な String を返す。`--debug-frozen-string-literal` はリテラルの出自を
`record_string_origin` / `string_origin` で記録し、エラー表示が参照する。

### 3.4 非 frozen リテラルの評価: テンプレート + O(1) CoW 複製

`Value::value_deep_copy` は最初に `share_string_buffer(&mut val)` を呼ぶ。
**テンプレート自身が（1 回だけ）隠れ frozen root の sharer に変わり**、以後
の評価ごとの `deep_copy` は O(len) のバイトコピーではなく O(1) のビュー複製
になり、キャッシュ済みの `cr` も継ぐ。ERB / heredoc サイズのテンプレートが
動機。chilled（デバッグ時は出自も）は各複製に伝播する。

VM の `vm_literal` は `Value::value_deep_copy` への call。JIT の
`TraceIr::Literal` → `DeepCopyLit` → `emit_deep_copy_lit` は、即値だけの短い
Array リテラルと、**32 バイトに収まる String リテラル**
（`emit_inline_string_lit`）をインラインで確保する。String はセルを 1 つ取り、
ヘッダをテンプレートから読んで GC 用のビットを落とし、長さ、バイト列
（8 バイトずつの即値）、エンコーディング、`cr` を直接書く。それより長い
リテラルと、`--debug-frozen-string-literal` のときは `deepcopy_literal` の
call になる。`FrozenLiteral` は純粋なレジスタロード。

### 3.5 `"lit".freeze` の畳み込み（CRuby の `opt_str_freeze`）

`bytecodegen/method_call.rs` は `NodeKind::String` に対する引数・ブロックなしの
`.freeze` に `BytecodeInst::StringFreeze(reg, interned)` を出す。
safe navigation は対象外で、`frozen_string_literal` の指定は問わない。
VM と JIT は BOP 表の `(STRING_CLASS, "freeze")` を参照し、未再定義なら
インターン済みリテラルをそのまま返す。JIT はこの依存を記録して定数ロードにし、
再定義時にコンパイル済みの本体を破棄する。

refinement を含む再定義が一度でもあれば、JIT は VM に戻り、
`string_freeze_literal` が CRuby の `rb_str_resurrect` と同様に変更可能な
複製を作る。これにより refinement が有効なスコープの外でも毎回別の
オブジェクトになる。複製に対する `freeze` の呼び出しには、呼び出し元の
refinement と可視性の規則が適用される。

計測: `'abc'.freeze` **67.6 → 9.8 ns**（YJIT 26）、`buf << 'lit'.freeze`
**73 → 15.9 ns**（YJIT 21）。

**`-"lit"`（`opt_str_uminus`）の畳み込みは無い。** `String#-@` は Rust の
`string_uminus` で、素の String は fstring テーブル（§3.1）を通して重複排除
される。

---

## 4. VM の経路

### 4.1 `+` / `<<`

- `+`（`add`）はサブクラスのレシーバでも**素の String** を返す（`dup` せず
  新規に組む）。`#to_str` が Ruby に再入するので引数を先に変換する。
- `<<`（`shl` / `shl_inner`）は `s << s` のエイリアスを inner のスナップ
  ショットで処理し（sharer なら O(1)）、Integer をコードポイントとして
  受ける CRuby の `rb_str_concat` の ASCII 特例（US-ASCII は高位バイトで
  ASCII-8BIT に自動拡張）、`codepoint_bytes` によるエンコーディングごとの
  符号化（`rb_enc_codelen` / `rb_enc_mbcput` 相当、`Invalid` と `OutOfRange` で
  onigmo の 2 つのメッセージを再現）、`#to_str` 変換中のレシーバの
  `vm.temp_push` による root を行う。`extern "C" fn string_shl` が JIT の
  呼ぶフレームレスの入口。

### 4.2 補間 — `ConcatStr`

バイトコード側（`bytecodegen/expression.rs`）: 補間がリテラル断片で
始まらないときは空の `seed` リテラルを押し、実行時の結合が常にソース
エンコーディングから交渉するようにする（pragma 下でも結果が新規の可変
String になる）。**リテラル断片はインターン済み frozen テンプレートとして
出す**（評価ごとの deep copy ではない）。CRuby も dstr の断片を frozen で
埋め込んでおり、テンプレートのキャッシュ済み `cr` が結合の逐次交渉に
流れ込むので、大きな断片の分類は一生に 1 回で済む。

実行時（`runtime::concatenate_string_inner`）の設計:

- 一貫して生バイト（Rust の `String` を経由すると不正列が U+FFFD に書き
  換わる）。
- エンコーディングは最初の String オペランドから seed し、以降は
  `Encoding::compatible` で交渉。
- **エンコーディングと `cr` を逐次で追跡する。** 以前は交渉のたびに
  成長中のバッファを一時 String で包んでオペランドごとにコピーしていて
  O(N·total) だったのが O(total) になった。
- 結果は String オペランドから事前サイズを決めた `StringBuf` に**直接**
  組む。短い結果はヒープに触れず、長い結果は確保 1 回で、
  `RStringInner::from_buf_cr` がそのまま採用する。
- **Fixnum オペランドはバッファに直接整形する**（`format_i64` +
  `append_piece`）。`to_s` でヒープ String を作らない。
- **`to_s` を呼ばない近道は、その `to_s` が組み込みのままの間だけ。**
  Fixnum の直接整形と、nil / true / false / Symbol / Float / Bignum /
  Complex / Rational を dispatch なしで文字列にする近道
  （`Executor::tos_direct`）は、CRuby の `vm_objtostring` と同じく
  「そのクラスの `to_s` が組み込みのものに解決される」ことを条件にする
  （`class Integer; def to_s = ...; end`、`prepend`、`undef_method` で
  外れる）。判定は `Executor::to_s_shortcut_all` が式展開 1 回につき 1 度
  行う: 起動完了時に記録した 8 クラスの `to_s` の FuncId
  （`Store::record_builtin_to_s`）と現在の解決結果を比べ、結果を
  class_version と 1 語にまとめてメモする（`Store::to_s_builtin_at`）ので、
  通常は class_version の読み出しと比較 1 回。`to_s` の refinement が
  スコープにあるとき（`vm.to_s_is_refined`）も近道を取らない。全オペランド
  が String ならこの判定自体を飛ばす。
- 呼び出しが必要なオペランドに当たったら、残りは `append_dispatched`
  （アウトライン）が引き継ぐ。呼んだ `to_s` が別の `to_s` を定義し得る
  ので、こちらは呼び出しのたびに判定し直す。主ループ側の判定結果を不変に
  保つための分割で、可変にするとループのレジスタ割り当てが崩れて
  オペランドあたり 8 命令増えた。
- ユーザーの `to_s` が非 String を返せば `#<Class:0xADDR>` に落とす。

JIT の `TraceIr::ConcatStr` → `AsmInst::ConcatStr` → `LInst::CallRuntime`
(`emit_concat_str`)は同じヘルパへの call。

### 4.3 `==` / `eql?` / `!=` / `<=>` / `hash`

- `==`（`===` / `eql?` は同じ builtin と同じインライン生成器）:
  `string_eq_bool` はバイト比較**に加えて**エンコーディング互換検査を行う
  （CRuby 準拠: 交渉できないエンコーディングの同一バイト列は不一致）。右辺
  が String でなく `to_str` に**応答する**なら（`store.no_to_str` で判定、
  `to_str` 自体は呼ばない）`rhs == self` を dispatch する。
- `!=` は基本演算（`BuiltinDef::basic_op`）で、CRuby に `String#!=` は無いので
  上記の逆 dispatch を含む厳密な否定になっている（右辺が `to_str` と独自
  `==` の両方を持つ場合に素のバイト比較だと乖離する）。
- `<=>` はバイト比較に**エンコーディング序数のタイブレーク**（CRuby の
  `rb_enc_index` 順）。非 ASCII 内容でだけ効く。
- `hash` は `RStringInner::hash_value`: プロセスごとのシードを持つミキサー
  （`RubyHasher`、CVE-2011-4815 対策）にバイト列を流して Fixnum 範囲に畳む。
  Hash が String キーを置くダイジェストはこの値の fold なので、`#hash` が
  String のハッシュ値を返すオブジェクトは同じバケットに入る（hash.md §1.5）。
  **String ごとのハッシュキャッシュは無い**。

### 4.4 `[]`、`to_sym`、`%`、その他

- `[]` / `slice` / `slice!` / `[]=` の添字は `index_string` が解釈する。
  正規表現の照合に成功してからキャプチャ名や番号を解決する。
  添字が 1 個のときは文字列による検索と範囲指定も受け付ける。
  範囲の端点は Array と共通の `Value::range_beg_len` で解決し、
  長い部分文字列には共有ビューを使う（§1.2）。
- 開始位置と長さを指定したとき、`IndexOrder` が暗黙の整数変換の順序を表す。
  `[]` / `slice` / `[]=` は CRuby 4.0.9 の GCC ビルドに合わせて長さを先に変換する。
  CRuby でのこの順序は C コンパイラに依存する。`slice!` / `byteslice` /
  `bytesplice` は開始位置から変換する。いずれも Ruby の引数式の評価順は変わらない。
- `bytesplice` は置換先と置換元の両方で `SpliceArg` を使う。
  置換先の指定、置換文字列、置換元の指定の順に変換し、変換後の両文字列で
  バイト位置が文字境界にあることを確認する。文字コードの互換性は置換元全体で判定する。
- `to_sym` / `intern` は CRuby のシンボルエンコーディング正規化を実装する:
  ASCII 互換エンコーディングの ASCII のみ内容は US-ASCII に畳む
  （`"a".force_encoding("KOI8-R").to_sym == :a`）、US-ASCII / UTF-8 名は
  文字列で、他は `(bytes, encoding)` でインターン。`IdentifierTable`
  （`id_table.rs`）は UTF-8 名の `rev_table`、バイナリ名の
  `rev_table_bytes`、前方の `table: Vec<IdentName>`、バイトインターンした
  シンボルの出自エンコーディングを持つ `enc_map` からなり、
  `LazyLock<RwLock<_>>` のグローバル。`IdentId::compare` は id の一致で
  read lock を取る前に短絡する。
- `%`（`rem`）は Hash 1 個なら名前参照の源として `format_by_args` へ
  （`%{name}` と `%<name>spec` の両方）、Array は splat、それ以外は
  `to_ary` を試してから包む。`Kernel#format` と共有。JIT 特殊化は無い。
- `*` は overflow ガード後 `RStringInner::repeat` で、`cr` を再走査せず
  解析的に保つ。
- `split` は `$~` の haystack を設定してコピー無しのスナップショットを使い、
  非 UTF-8 で空セパレータなら `iter_char_bytes` の経路。ASCII の String
  セパレータで、レシーバが ASCII 互換かつ 1 バイト文字か UTF-8 のときは、
  生バイトを `memmem` で探し、フィールドはレシーバの共有ビュー
  （`string_substring`）で返す（`split_ascii_str_ranges`）。テキスト view も
  フィールドごとのコピーも作らない。
- `each_line`（とブロック付きの `lines`）は、行の範囲を先に求めたあと、
  レシーバの frozen スナップショット（`string_snapshot`、CRuby の
  `rb_str_new_frozen` に相当）から **yield の直前に 1 行ずつ**切り出す
  （`each_line_yield`）。ブロックがレシーバを変えても、行は元のバイト列の
  ビューになる。全行を先に実体化すると大きなレシーバで全行が同時に生き、
  セルを再利用できない（#2579）。バッファを共有できない短い inline の
  レシーバだけは先に全行をコピーする。ブロック無しの `lines` は
  `build_lines` で全行のビューを作る。
- 既定の改行区切りと段落モードは、ASCII 互換エンコーディングなら生バイトを
  `memchr` で走査する。8 ビット文字を含む BINARY でもテキスト view は作らない。
- `scan` / `gsub` / `sub` は先に `string_snapshot` を取り、各 match 結果は
  スナップショットの共有ビュー、`$~` も同じバッファを共有する。
- `Array#pack` の `buffer:` は `extend_from_slice_merge_cr`、`Array#join` は
  `from_vec_cr` を使う。
- `encode` / `encode!` は、変換が要らない場合に変換器を開かずコピーを返す
  （CRuby の `str_transcode0` と同じ条件: オプション無しで、変換元と変換先が
  同じか、両方 ASCII 互換でレシーバが 7 ビット）。`converts_nothing` が判定し、
  `RStringInner::retag_under` がバイト列を新しいエンコーディングのもとへ複製
  する（`cr` は同じエンコーディングならそのまま、ASCII 互換同士の SevenBit も
  引き継ぐ）。そこへ着くまでの解決も名前を経由しない: `Encoding` オブジェクトは
  `Globals::encoding_of_object` で、レシーバのエンコーディングは値そのもので、
  名前の String は解決済みの綴りを覚えた表（`Globals::encoding_name_memo`、
  与えられたバイト列がキー、256 件まで、`rb_enc_alias` / ダミーエンコーディングの
  定義で空にする。`"locale"` / `"external"` / `"filesystem"` / `"internal"` は
  設定に従うので載せない）で引く。以前は `Encoding` オブジェクトもレシーバ自身の
  エンコーディングも名前に戻して正規化し直しており、`"abc".encode(Encoding::UTF_8)`
  が約 4,060 命令だった（今は約 620、CRuby 4.0.9 は 934）。オプションの Hash は
  `EconvKeys::read` が 1 回だけ歩いて 10 個の欄に読み、フラグ・置換文字列・
  `xml:`・`fallback:` はすべてそこから答える（以前は問い合わせごとに Hash を歩き、
  `encode(enc, invalid: :replace)` 1 回で 23 回）。実際の変換では
  `encoding_to_rs` が `encoding_rs` のコーデックを名前の検索なしで返す。結果は
  どの経路でもレシーバのクラスになる（`of_receivers_class`、CRuby の
  `encoded_dup`）。
- `string_alloc_func` は空の **ASCII-8BIT** 文字列を作り、`String.new` は
  汎用の `Class#new` を通るのでサブクラスの `initialize` 上書きが効く。

---

## 5. JIT の経路

### 5.1 登録されているインライン生成器

| メソッド | 生成器 | 出るもの |
|---|---|---|
| `==` / `===` / `eql?` | `string_eq_gen` | 定数畳み込み、またはフレーム無しの葉 `string_eq_leaf` |
| `!=`（基本演算） | `string_ne_gen` | 同上（`string_ne_leaf`）。`BasicObject#!=` の生成器から呼ばれる |
| `<=>` | `string_cmp3_gen` | `string_cmp_values` の call（レシーバがちょうど `String` のとき） |
| `<<` | `string_shl_gen` | `emit_string_shl` |
| `bytesize` | `string_bytesize` | 純 LIR `StringLenFixnum` |
| `getbyte` | `string_getbyte` | `emit_string_getbyte` |
| `setbyte` | `string_setbyte` | `emit_string_setbyte` |
| `length` / `size` / `empty?` / `to_sym` / `intern` | `string_length_gen` / `string_empty_gen` / `string_to_sym_gen` | レシーバがコンパイル時に分かる（frozen リテラルや畳み込まれた定数）ときだけ定数。それ以外は普通の builtin 呼び出し |
| `ord` / `hash` / `encoding` / `ascii_only?` / `valid_encoding?` | `string_*_gen` | フレーム無しの葉関数の call |
| `casecmp` / `start_with?` / `end_with?`（引数 1 個） | `string_*_gen` | 同上 |

葉関数は `string_leaf_gen` が出す `f(vm, globals, recv, arg)` の直接 call で、
Ruby のコードを実行せず例外も出さない。答えられない場合（空文字列の `ord`、
String でない引数など）は 0 を返し、生成コードが deopt してインタプリタが
普通に呼び出す。断り続けるサイトには `RecompileReason::ImpureHelper` で印が付き、
再コンパイル後は普通の呼び出しになる。`encoding` は、その `Encoding`
オブジェクトを一度も引いていない間だけ断る。

これ以外の String メソッドはインライン化されていない。`==` のバイト比較を
その場に展開する emitter も無い。

### 5.2 `==` / `!=`: 定数畳み込みと葉呼び出し

片側がコンパイル時に分かる素の String（frozen リテラル、畳み込まれた定数、
`when "lit"`）なら `string_eq_baked_gen` が先に扱う。両側とも分かれば結果は
定数、片側だけなら、もう一方が String であることをガードして `string_eq_leaf` を
フレーム無しで呼ぶ。両側とも変数の String なら普通の builtin 呼び出しになる。

右辺のクラスがコンパイル時に分かっていて、それが `String` でも `to_str` を
持つクラスでもなければ（`store.no_to_str(rhs_class, class_version)`）、比較
全体をコンパイル時定数の `false` / `true` に畳む — 至る所にある `str == nil`
がこれ。クラスは二項演算のインラインキャッシュ由来の推測なので
`guard_class` を出し、後からの（再）定義はインライン dispatch が既に出して
いる class-version ガードが捕まえる。結果は `state.def_C` で登録するので、
値としての利用は抽象状態から読み、分岐での利用は静的に解決される（素の
`CondBr` が `emit_cond_branch` で dst の既知の真偽を読む）。`no_to_str`
はクラス × class_version でメモ化され、JIT コンパイル中に global method
cache の `RefCell` が借用中でも呼べるよう、キャッシュしない祖先走査で
解決する。

### 5.3 `bytesize`: 型付き LIR マクロ命令

```
movq d, [b + RVALUE_OFFSET_ARY_CAPA]
cmpq d, STRING_INLINE_CAP
cmovgtq d, [b + RVALUE_OFFSET_HEAP_LEN]
salq d,1 ; orq d,1
```

共有文字列の `capa` は `isize::MAX` と読めるのでヒープ長のロードに回り、
それは `SharedContent::len` である — 「共有タグは正でなければならない」
要件の出所。aarch64 は `csel gt`。

### 5.4 `getbyte` / `setbyte`

`emit_string_getbyte`: 添字の untag、`cmp capa, 32` + `cmovgt` の対で
`(len, ptr)` の inline / heap 選択、`cmovs` で負添字の補正、符号無し境界
検査（まだ負の添字も同時に捕まえる）、`movzxb` + Fixnum タグ。**範囲外は
インラインで nil** を返すので `while b = s.getbyte(i)` の終端で deopt しない。
共有検査は overlay により不要。

`emit_string_setbyte`: frozen（`0b010`）／chilled（`0b100`）のレシーバと
範囲外添字で deopt。**共有レシーバは deopt せず detach して再試行する。**
`s = lit.dup; s.setbyte(..)` では共有ミスが慢性化し（dup した文字列ごとに
1 回）、side-exit のエスカレーションが無条件になった今、deopt のたびに
呼び出し元の連鎖全体を歩いて変換してしまう（ruby-xor の退行）。out-of-line
経路は `runtime::str_detach`（素の malloc + memcpy、Value 確保無し、GC 無し）
を呼んで `reload` に戻る。**cr キャッシュはインラインで整合を保つ**:
SevenBit + バイト < 0x80 は SevenBit のまま、それ以外は `STRING_CR_OFFSET` に
`Unknown` を書く（`RStringInner::set_byte` と同じ規則）。

### 5.5 `<<` — 最大のもの

`string_shl_gen` は証明済みのレシーバクラスを要求し、引数クラスから
`StringShlHint`（`Integer → Fixnum`、`String → Str`、それ以外 `Both`）を
導いて使わない経路を出さない。レシーバクラスの制限は要らない（String
サブクラスも同じ builtin に解決する）。`emit_string_shl` の doc コメントが
正式な説明で、要点は:

**Fixnum バイト経路**: 引数が Fixnum、レシーバが frozen / chilled でない、
バイトが 0..=255、エンコーディングタグが `STRING_TY_MAX_INLINE_SHL`
（= `UsAscii` = 2）以下 — Ascii8 / UTF-8 / US-ASCII では 7 ビットの
コードポイントがそのままバイトで、UTF-16/32 は 2/4 バイト、US-ASCII より
先は高速経路で組めない多バイト列がある — 高位バイトはさらに Ascii8
（タグ 0）に絞る。共有レシーバは fallback（この経路は detach しない）。
inline / heap の格納と容量検査（満杯は fallback — 成長で deopt しては
**いけない**）。cr の畳み込み: ASCII バイトはキャッシュを保ち、高位バイトは
Unknown を書く。

**String 引数経路**: 引数が `ObjTy::STRING` のヒープオブジェクト、レシーバが
frozen / chilled でない。タグが等しいときは両方**ペイロード無し**
（`<= 6`、`Utf8` はペイロードバイトも一致）、**不一致**のときは両方 ASCII 互換（`<= 2`）で断片が SevenBit
キャッシュ済み — これは `Encoding.compatible?` がレシーバの中身によらず
レシーバのエンコーディングに解決するケース（コメントは「erubi のバッファの
形」と呼ぶ）。レシーバ自身の `cr` は問わない: CRuby の `rb_str_buf_append`
と同じく 7 ビットの断片のためにレシーバを走査しない
（`RStringInner::compatible_encoding` も同じ順序で、断片の `cr` を先に見る。
C 拡張の `rb_str_modify` はレシーバの `cr` を捨てるので、StringIO#write が
毎回それを呼ぶ US-ASCII バッファへの UTF-8 リテラルの追記は、レシーバを
分類し直すと 1 回ごとに O(バッファ長) になる — #2622）。断片の `cr` が単に未キャッシュ
なら fallback するが、ヘルパが分類してキャッシュするので、同じ断片は
**2 回目の追記から**インラインになる。**共有レシーバは out-of-line の
`str_detach_for_append` + 再試行**で fallback ではない（「共有は `dup` ごとの出来事で、
高速経路を永久に離れる理由ではない」）。**引数**は共有でも overlay 経由で
正しく読める。両側の inline / heap 選択、容量検査、コピー
（`s << s` は重ならない: 元 `[0,len)`、先 `[len,2len)`）、生きているスロット
（inline なら `capa`、あふれなら `heap_len`）への長さ書き戻し。
**cr の畳み込みはレジスタ内で** `RStringInner::extend` と同じ: `sub 1` で
SevenBit→0、Valid→1、Unknown はラップ、Broken→2 とし、`ja` 1 つで「整形
でない」を捕まえ、2 つの `or` で SevenBit か Valid を決める。

**コピーは断片の長さで方法を選ぶ**: 8 バイト未満は 1 バイトずつ、8〜15 は
中央で重なる 8 バイト転送 2 回、16〜64 は 16 バイトずつ（x86-64 は
`vmovups`、aarch64 は `ldp` / `stp`）で最後のブロックを直前と重ねて端数を
埋める。どのアクセスも断片の `[0,len)` を出ない。
`STRING_SHL_INLINE_COPY_MAX`（64）を超えたら `memcpy` を呼ぶ。以前は長さに
よらず 1 バイトずつで、100 バイト以上の追記は `concat` より遅かった。

fallback は生成コードの中で `string_shl(vm, globals, recv, arg)` を
**deopt 無しで**末尾呼び出しし、builtin の完全な意味論を運ぶ。

レイアウト定数 `STRING_CR_OFFSET` / `STRING_TY_OFFSET` /
`STRING_TY_MAX_INLINE_SHL` / `Encoding::tag()` は
`inline_shl_encoding_tags_are_pinned` テストが固定する。振る舞いは
`tests/string_bytes.rs` が全ケースでバイト列・エンコーディング・**キャッシュ
された code range**（`valid_encoding?` / `ascii_only?` 越しに観測）を CRuby
オラクルと突き合わせる。トップレベルの main スクリプトは JIT されないので、
各ホットな追記ループは 20 回の呼び出し閾値を越える `def` の中に置く必要が
ある、とファイル先頭が注意している。

### 5.6 Hash の String キー

`Hash#[]` のインライン probe は、キークラスが `String` ちょうどなら
`string_digest_c`（バイト列の wyhash、挿入時と同じ）と `string_key_eq_c`
（同一性 → STRING×STRING バイト比較）を葉ヘルパにして機械語で探索する。
再定義された `String#hash` はバケッティングに一切使われない。frozen String は
inline（≤ 3 ペア）Hash のキーとして許され、リテラルキーも `h["k"] = v` の
格納キー（`Value::frozen_hash_key` が複製して freeze）も frozen なので
`{"content-type" => "text/plain"}` は boxed map を作らない（134 → 57 ns）。
詳細は [hash.md](hash.md) §1.1、§1.3、§3。

---

## 6. Ruby で書かれているメソッド

`builtins/string.rb`:

- `include Comparable` は `between?` / `clamp` を得るため**だけ**。順序演算子
  は native のままで、クラス自身のメソッドがモジュールより勝つので
  `<` / `<=` / `>` / `>=` は遅い `<=>` 経由に落ちない。
- `String.new`（`Class#new` と同じ本体で、`String.method(:new)` が `String` の
  メソッドになる）、`to_s` / `to_str`、`insert`、`clear`（`bytesplice` 経由）、
  `upto`、`each_byte`、`bytes`。Rust の builtin には `concat`、`prepend`、`chop`、
  `delete_suffix`、`partition` / `rpartition`、`codepoints` なども
  `builtins/string.rs` にある。
- `each_byte` は**明示的に性能上の選択**で、`bytes.each(&block)` でなく素の
  `while` ループ。前者は bytesize 個の Array と Proc を呼び出しごとに作って
  いた。ここでは JIT が `bytesize` / `getbyte` / `yield` をインライン化し、
  「バイトあたり約 3 倍速い」。
- ブロック付きの `bytes` も直接 `yield` し、各回で長さと次のバイトを読み直す。
  ブロック内の文字列の変更が次の反復に反映される。ブロック無しでは
  Rust の `__byte_array` で一括して配列を作る。
- `upto` は CRuby の 2 つの特例（全桁数字の端点は整数として、1 文字 ASCII の
  端点はバイトで反復）を再現する。

`-@` / `dedup` は Rust の `string_uminus` で、素の String は fstring テーブルを
通して重複排除する（§3.1、§3.5）。unfrozen なレシーバのインスタンス変数と特異
クラスは無視し、内容だけで引く。それらを持つ frozen な String はそれ自身を返す。
サブクラスのインスタンスは対象外で、frozen ならそれ自身、そうでなければ frozen な
複製を返す。

---

## 7. CRuby との実装差異

| 項目 | CRuby | monoruby |
|---|---|---|
| 埋め込み文字列 | `RSTRING_EMBED`、64 ビットで約 24 バイト | **32 バイト**。fork した `SmallVec<[u8; 32]>` が 64 バイトの RValue セル内 |
| 共有文字列 | `STR_SHARED` + RString の `shared` フィールド | あふれた SmallVec のフィールドに重ねた `SharedContent`、`capacity == isize::MAX` でタグ。**読み取り専用の JIT 命令が共有検査を要らないよう**に設計 |
| 共有の方針 | 積極的（`rb_str_new_shared`、`RSTRING_EMBED_LEN_MAX` 超の `rb_str_substr`） | 部分文字列は `len > 32` **かつ**親が既に共有かヒープあふれのときだけ。全体の複製は、可変な元なら 1,024 バイト以上（§1.2） |
| root | 共有の親自身が共有でありうる（連鎖、`rb_str_shared_root` で解決） | 隠れた **frozen** root。sharer は連鎖しない。frozen な親は自分自身が root |
| CoW | `rb_str_modify` → `str_make_independent` | `owned_mut()` / `uniquify()` の単一入口 |
| `rb_fstring` の重複排除 | pragma のリテラル**と**実行時の `-"str"` / `String#-@` / Hash キーに適用 | 同じ範囲。1 つの弱いテーブル `rvalue::fstring`（§3.1）で、互いに同一オブジェクトになる |
| 一時ロック | `STR_TMPLOCK`（RBasic のフラグ）。`str_modifiable` が検査 | `ty_flags` の `STR_TMPLOCK` + ロック中は chilled ビットも立てる（§1.4）。高速経路の検査は増えない。C API の `rb_str_locktmp` は未対応 |
| chilled リテラル | CRuby 3.4 の `STR_CHILLED` | ヘッダフラグのビット 7 `CHILLED_LITERAL_BIT`、`Symbol#to_s` 用の別の `is_chilled` ビット、`--debug-frozen-string-literal` の出自テーブル |
| coderange | `ENC_CODERANGE_*` を RBasic のフラグにキャッシュ | JIT 既知オフセットの `Cell<CodeRange>`（`repr(u8)`）。**遅延**計算で、追記・部分文字列・repeat では再計算でなく O(1) で畳む |
| `String#hash` | seeded SipHash。fstring 側でキャッシュ | seeded な multiply-fold ミキサー（`RubyHasher`、Hash のバケッティングと同じ関数）。**String ごとのキャッシュ無し**（2026-09 の yjit-bench 調査が未解決コストとして挙げる） |
| Hash キーのバケッティング | `any_hash` はサブクラスでも内容をハッシュ、`rb_any_cmp` は `String` ちょうどのときだけバイト比較 | 同じ分割: `string_digest` は無条件に内容、`string_key_eq` / `is_plain_rstring_inner` がバイト比較をクラス一致でゲート |
| `opt_str_freeze` | あり | あり — `StringFreeze` 命令（§3.5） |
| `opt_str_uminus` | あり | **無し** |
| エンコーディング | 約 100 種の本物のコーデック | 変換は `encoding_rs` のコーデックと、CRuby から生成した表（`value/rvalue/string/transcode/`）による補正。文字境界は UTF-8 / UTF-16 / UTF-32 / EUC-JP / Shift_JIS 系と CJK の 2 バイト系・Emacs-Mule・CESU-8 が自前で持つ（`mbc_walker`）。残りの `NamedByte`（単バイトのコードページ）と `Other`（ASCII 非互換のダミー）は、格納と文字反復が ASCII-8BIT と同じ |
| EUC-JP / Shift_JIS の文字反復 | 完全な `mbclen` | `classify` / `char_length` / `CharByteIter` / `#scrub` が同じ三値 `precise_mbclen`（`eucjp_precise_len` / `sjis_precise_len`、Emacs-Mule も同形）を通る。継続バイトまで見るので、先頭バイトだけで幅を決めて次のバイトを飲み込むことはない。`#scrub` の不正部分は CRuby の `enc_str_scrub` と同じ**連**単位（`8F A1` は 1 個の置換） |
| 非 UTF-8 上の正規表現 | onigmo の多エンコーディング | コーデックのあるエンコーディングは、元のバイト列をそのコーデックで再コンパイルしたパターンに掛ける。無いものだけバイト → `U+00XX` 代理写像（`regex_view` / `from_mapped_utf8`）を使う（[regexp.md](regexp.md)） |
| 宣言エンコーディング下の不正バイト | 許容、coderange BROKEN | 同じ（`content` は不透明なバイトバッファ、`ty` は情報のみ） |
| `str_mod_check` | ポインタ + 長さ（4.0.9） | ポインタ + 長さ + エンコーディング、必要ならバイト列（`StrSnapshot`、§1.2）。アドレスの動かない同じ長さの編集も検出する |
| `#tr` の否定集合 + 多バイト置換 | 受信側の coderange が 7BIT と**キャッシュ済み**なら置換文字の下位 1 バイトだけを書く（`"abc".tr("^x", "う")` → `"FFF"`。`#length` を先に呼んだかどうかで答えが変わる） | 常に文字全体を書く（`"ううう"`）。CRuby の coderange キャッシュを観測可能な状態として模倣しないという判断（#1492、`tests/tr_wide_replacement.rs`） |

---

## 8. テストと関連文書

| 場所 | 内容 |
|---|---|
| `tests/string_bytes.rs` | `<<` / `setbyte` のバイト・エンコーディング・code range を CRuby と突き合わせ |
| `tests/hash_string_keys.rs` | String キーの Hash 経路 |
| `tests/encode_same_encoding.rs` | 変換の要らない `encode` のコピー、結果のクラス、名前の記憶、オプションの読み取り |
| `tests/literal.rs` | リテラルの評価 |
| `string.rs` の `shared_string_tests` / `inline_shl_encoding_tags_are_pinned` | overlay のレイアウト、CoW の分離、タグの固定 |
| [hash.md](hash.md) | String キーの probe、`frozen_hash_key` |
| [`../inline.md`](../inline.md) | インライン生成器の契約（trial inlining、`is_simple()`） |
| [`../lir.md`](../lir.md) | `StringLenFixnum` の LIR |
| [`../gc.md`](../gc.md) | 共有 root の write barrier、`young_child_exists` |
| [`../bop_redefinition.md`](../bop_redefinition.md) | `(STRING_CLASS, "freeze")` / `"!="` の BOP |
| [`../chain_deopt.md`](../chain_deopt.md) / [`../deopt_log.md`](../deopt_log.md) | `setbyte` / `<<` が deopt でなく detach + 再試行を選ぶ背景 |
| [`../c_api.md`](../c_api.md) | C 拡張に渡す文字列（`RSTRING_PTR` / `StringValueCStr`）の扱い |
