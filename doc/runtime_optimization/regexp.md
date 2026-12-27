# Regexp の実装と最適化

Regexp は graphql の実行時間の 3 分の 1 を占め（`perf` で 33.9 %）、
StringScanner を介して activerecord / rack のパーサ群にも効いてくる
（2026-09 の yjit-bench 調査による）。

この文書は、正規表現エンジンとコンパイル済みパターンのキャッシュ、`$~` と
`MatchData` の置き方、正規表現を使う `String` メソッドがどこで高速経路を
取り、どこで取らないかをまとめ、最後に CRuby との実装差異を並べる。
String 側の表現（共有部分文字列、code range、`regex_view`）は
[string.md](string.md) が前提になる。共通の前提は [README.md](./)。

---

## 1. エンジンとコンパイル済みパターン

### 1.1 `naraku_regex` クレート

エンジンは naraku（makenowjust/naraku、CRuby の正規表現と互換を目指す
エンジン）で、ワークスペースの `naraku_regex` クレートが naraku の
ネイティブ API を束ねている。naraku の C ソースはサブモジュール
`naraku_regex/naraku` で、API の変更に備えて **1 つのコミットに固定**して
いる。`build.rs` が `cc` でビルドし、bindgen でバインディングを作る。

**フォーク。** サブモジュールは本家ではなく、monoruby 用のフォーク
[sisshiki1969/naraku](https://github.com/sisshiki1969/naraku/tree/monoruby) の
ブランチ `monoruby` を指す。本家の `main`（ec39aee2）に次の性能パッチを足した
もので、公開ヘッダも照合の結果も変わらない。エンジンの性能の問題はこの
ブランチで直し、naraku のテストを付ける。フォークの `main` は本家に合わせる。

| パッチ | 遅かった形 | 直し方 | naraku 単体の時間（x86-64、GCC 11.4） |
|---|---|---|---|
| Look for the needle before the tries of the lines | `.*` で始まるパターン（`.*ERROR.*`）。DFA が 1 行ずつ行末まで読んで、ようやくリテラルが無いと分かる | 先にリテラルを探し、それがある行から試す。リテラルのある行が続く間は探す回数を減らす | 64 バイト × 300 行: 該当なし 22.3 → 0.46 µs、10 行に 1 行 24.8 → 4.7 µs |
| Try a one-pass program first where its needle is near | グループの後ろにリテラルがある検索（`(\w+)\[(\d+)\]`）。最初の単語を試して失敗し、DFA で探し直す | 最初の試行を、直後にリテラルがあるところで行う | 2,000 バイトの全一致を `nk_match` で順に: 6.6 → 1.8 µs |
| Try the first position again after a failure in a series of matches | `nk_match_iter` の走査。最初の位置の試行が 1 度失敗すると、残りの一致をすべて前後 2 回の DFA で探す | 失敗の後も試し直す。失敗が続けば 2、4、8、16 回に 1 回と間を空ける | 250 バイト: 2.4 → 1.1 µs |
| Copy the span of the previous match by its fields | `nk_match_iter` の走査すべて。8 バイトずつ書いた直後の値を 16 バイトで読み、書き込みの完了を待つ | 8 バイトずつ読む | `\d+` `\w+` `\s+` の走査が 11〜18 % 短い |

x86-64 で JIT が受け持つ呼び出しは naraku の照合を通らない。そのため効くのは、
JIT が naraku に任せる `.*` + リテラル（計測した 26 ケースの幾何平均で 3.8 倍）と、
JIT がコンパイルする前の呼び出し、JIT の無い aarch64 になる。逆に、長い 1 行の
後ろの方にリテラルがあると行を 2 度読むので遅い（10 KB の行末の `foo` に
`.*foo` で 391 → 566 ns）。どの単語の直後にもリテラルがある形（`(\w+)=(\w+)`）も、
それを確かめる分だけ命令が 5〜6 % 増える。

`Regex` はパターンのバイト列、オプション語、`OnigmoEncoding`、コンパイル時の
診断 `Vec<String>`（CRuby の文言に直したもの、`messages.rs`）、グループ名、
naraku の `nk_program_t` を包む `Matcher` を持つ。`nk_pattern_new` で解析し、
プログラムを作ったらパターンは捨てる。

照合の状態は naraku が呼び出しごとに管理する。プログラムにはキャッシュの
構築や fast compile から full compile への切り替えで書き込みが発生するため、
`Matcher` のスピンロックで保護する。開始位置の範囲 `starts` は両端を含む。
後方検索でも `{下限, 上限}` の順で渡す。一致結果の範囲は終端を含まない。

照合の入口:

| 入口 | naraku | Region |
|---|---|---|
| `captures_from_pos` | `nk_match` | 呼び出しごとに新規 |
| `match_at_with_region` | `nk_match`（開始位置は `{at, at}`） | 呼び出し側が持つ再利用 `Region` |
| `search_with_region` | `nk_match` | 同上 |
| `search_backward_with_region` / `rcaptures_*` | `nk_match_backward` | `String#rindex` / `#byterindex`（§3）|
| `is_match_from` | `nk_match`（`match = NULL`） | 持たない |

`Region` は naraku のレイアウト（`[beg0, end0, beg1, end1, ...]`、未設定は
`usize::MAX`）の `SmallVec<[usize; 8]>`（グループ 3 つまではヒープを使わない）。
MatchData は `Region::raw()` から一度に組み立てる。

**エンジンを通さない照合（`ByteRun`）。** naraku の 1 回の探索は subject を
読む前にプリフィルタ・DFA・捕獲用 VM の準備で数百命令かかり、`gsub(/\s+/, " ")`、
`split(/,/)`、`scan(/\w+/)` のように短い一致が多いとそれが大半を占める。
パターンが ASCII 1 バイトのクラス 1 つ（選択 `a|b`、ブラケット、`\d` `\w`
`\s` `\h` とその否定、`i` は ASCII の大小を畳む。否定ブラケットでは畳んで
から否定する）か、その後ろに `+` が 1 つだけのものなら、コンパイル時に
`naraku_regex::ByteRun` に分類し、`run` / `is_match_from` /
`run_without_region` は読んだバイトが ASCII の間は表引きで照合する。
一致の前、または `+` の連続の直後に非 ASCII バイトが来たら、探索開始位置から
エンジンに任せる（`\w` は全文字体系の文字、否定クラスは非 ASCII 文字すべて、
`/k/i` はケルビン記号にも一致するので、ASCII 外の判断は常にエンジン）。
ASCII 互換エンコーディングに限る。クラスが 1 バイトだけで、エンコーディングが
ASCII バイトを他の文字の一部に使わない（UTF-8、EUC 系、CESU-8、1 バイト系）
なら `memchr` で探し、非 ASCII でもエンジンに戻らない（Shift_JIS・Big5・GBK
などは後続バイトが ASCII 域に入るので対象外）。`gsub` + Hash の 1 バイト
クラス表引き（§3）も同じ分類を使う。

**JIT（x86-64、`naraku_regex/src/jit.rs`）。** よく使われるパターンは、
naraku のバックトラック VM の命令列をそのまま機械語にする（monoasm で生成）。
VM と同じ意味で 1 命令ずつ訳す。次の場合は *bail* して、その呼び出しを
最初から naraku でやり直す。
- 0x80 以上のバイトを文字として読む必要があるのに、ここでは読めないとき
  （下の「0x80 以上のバイト」）
- ステップ予算（失敗・後ろ向きジャンプ・`LOOP_SET` の 1 文字ごと）が尽きたとき
- バックトラックスタック（256 エントリ）があふれたとき

naraku の命令は `csrc/jit_view.c` が JIT 用の番号に付け直して平らにし、表も
写して渡すので、Rust 側は naraku の内部ヘッダを読まない。

- **対象。** 次の三つをすべて満たす呼び出しだけを JIT に回す。
  - 命令: 43 命令に限る（`MATCH` `JUMP` `PUSH` `LOOP_SET`
    `SPLIT_PEEK` `LOOP_PEEK` `STR` `STR_FOLD` `SET` `ANY` 系、行と文字列の
    境界、`\G` `\b` `\B`、捕獲、先読み・後読み（肯定・否定）、アトミック
    グループと所有的量指定子、回数付き繰り返し（`REPEAT_*` `LOOP_ENTER`）、
    後方参照（`BACK_REF`）、条件分岐 `(?(1)…)`（`JUMP_IF_SET`）。部分式
    呼び出し・再帰、`\K`、`/i` の後方参照、後読みの中の後方参照、
    書記素（`\X`）は naraku に残す）。先読み・後読み・アトミックグループ・
    回数付き繰り返しは、1 パターンにつきそれぞれ 8 個まで（状態を `Ctx` の
    固定スロットに置くため）。
    後読みの中身は naraku が後ろ向きの命令（`STR_BACK` `SET_BACK`
    `ANY_BACK` 系）にしているので、`pos - 1` のバイトを読んで位置を戻す。
    0x80 以上のバイトの扱いは前向きと同じ（文字クラスの表が「不一致」と
    言えなければ bail）で、非 ASCII を含む `STR_BACK` は 1 バイト系の
    エンコーディングでだけ訳す。`STR_FOLD` は `/i` のリテラルで、畳み込み後の
    コード 1 個ごとに、そのコードに畳み込まれる 0x80 未満のバイト（`y` なら
    `y` と `Y`）と比べる。コードが来るはずの位置に 0x80 以上のバイトがあれば
    bail する（`K` U+212A は `k` に、`ß` は `ss` に畳み込まれるので、不一致とは
    言えない）。`/i` の文字クラスと先読み表は naraku がコンパイル時に両方の
    ケースを入れているので、もとから訳せている。後読みの中の `/i`
    （`STR_FOLD_BACK`）は同じ比較を後ろ向きにする。naraku は `/i` の
    リテラルを大小のない文字で分けるので、コードは必ず英字の大小の組に
    なる（そうでないリテラルは訳さない）。
  - 回数付き繰り返し: 回数と「この回が始まった位置」を `Ctx` に置き、
    変えるたびに元の値をバックトラックスタックに積む（捕獲と同じ取り消し
    エントリ）。空の回で止まる検査（`(?:a*)*`）は、回の終わりの位置が
    始まりと同じなら出口へ進む。VM はこのとき「回の間に捕獲が変わって
    いないこと」も見るので、本体に捕獲がある繰り返し（`(a*)*`）は訳さない。
  - 後方参照・条件分岐: 捕獲を読むので、呼び出し側が捕獲を求めない
    とき（`match?`）も `Ctx` の中の領域に捕獲を取る。後方参照は、リストの
    グループを順に、設定済みでその文字列が現在位置にあるものを探す。
  - 0x80 以上のバイト。1 バイト系のエンコーディングでは 1 バイトが
    1 文字なので、文字クラスの表を 256 バイト分正確に作り、bail しない。
    UTF-8 では、前向きに文字を読む命令（`ANY` 系、`SET`、`LOOP_SET`）が
    0x80 以上のバイトに当たると、共有ルーチンで文字の長さを求める（先頭
    バイトの表と継続バイトの検査。サロゲート・冗長形・U+10FFFF 超は
    「不正」）。不正なら bail する。文字クラスは 0x80 以上の文字について
    三通りに分ける: 1 つも含まない（不一致）、すべて含む（`[^,]` `\S`
    `.`。長さだけ進む）、一部を含む（`\w` `[ぁ-ん]` `\p{Han}`。コードを
    組み立てて範囲表を二分探索する Rust の関数を呼ぶ）。`LOOP_SET` の
    ランは文字単位で進み、出口の位置は文字の先頭にだけ記録する。
    後ろ向きに読む命令（後読みの `SET_BACK` `ANY_BACK` 系）と `\b` `\B` の
    手前側は、継続バイトを最大 3 つ戻って文字の先頭を探し、そこからの
    長さがちょうど現在位置で終わることを確かめてから同じ判定をする。
    まだ bail するのは、`/i` のリテラルの位置に 0x80 以上のバイトがある
    ときだけ。
    開始位置が文字の途中にある呼び出しは naraku に任せる（naraku は
    継続バイトを 1 つずつ進むが、こちらの探索は文字の先頭だけを試す）。
    monoruby は不正なバイト列の文字列を照合の前に拒否する（CRuby と
    同じ ArgumentError）ので、不正な subject は来ない前提でよい。
  - エンコーディング: 0x80 未満のバイトが必ず 1 文字になるもの。1 バイト系と
    UTF-8 の仲間に限る。Shift_JIS・Big5・GBK・GB18030 は ASCII バイトを
    文字の 2 バイト目に使い、EUC は文字の頭を先頭からしか決められないので
    対象外。
  - 照合の形: アンカー付き照合（`match_at`、StringScanner の `scan`）と
    末尾までの前方探索。残り 32 バイト以下の探索は従来のロックなしの短い
    探索を使う。それより長い探索は次の順に進める。検索長の上限はない。
    `^` で始まるプログラムは長さによらず行頭だけを試す: 改行を 64 バイト
    ずつのビットマスク（SSE2）で拾い、`^` の次の命令に先頭バイトの表が
    あればそれでも絞る（全位置を試すと 40 バイトの `^\s*$` で naraku の
    2 倍かかっていた）。32 バイトを超える探索では、行頭を試す合間に、
    一致に必ず含まれる文字列も探して先へ飛ぶ（下の「`^` と needle」）。
    ロックは使わない。
    1. 先頭 16 バイトの ASCII 位置をロックなしで試す（先頭バイトの表が
       ないプログラムでも試す。先頭付近で一致する呼び出しは C を呼ばない）。
       プリフィルタが複数リテラル（Teddy）でないプログラムは、プリフィルタが
       安くて正確なので、この試行に 16 ステップしか与えない。先頭 3 命令に
       ラン（`LOOP_SET`）があるプログラム（`\w+@example\.com`。失敗する
       試行が単語の終わりまで、最悪は文字列の終わりまで走る）は試さずに
       2. へ進む。
    2. naraku のプリフィルタに最初の候補位置を尋ねる（一致しえない長い
       区間を 1 回で飛ばす）。ただしプリフィルタが複数リテラルで、1. で
       表の候補が 2 つ以上あったときは尋ねない（候補が近くに並んでいる）。
       プリフィルタを外から回せないプログラム（`.*foo`）は、ここで 1. を
       予算いっぱいでやり直して終わる。
    3. そこから 256 バイト（5. の弱い Teddy では 1,024 バイト）の窓は、
       短い探索と同じ先頭バイトの表で候補を選ぶ。表の走査はプリフィルタ
       より遅いので、候補が近いという見込みが外れたときの損を小さくする。
       表での試行が 64 回を超えたら、3 バイトに 1 回より密に試して
       いるときだけ bail する（疎なら 1 回の失敗が安く naraku より速い。
       ほぼ全位置を試す `[a-z]+[0-9]` のような形は naraku の DFA が速い）。
       窓の中の候補位置は 64 バイトずつビットマスクにして取り出す
       （`jit_mask.rs`）。候補ごとにバイトループを抜けると、その分岐が候補
       1 つにつき 1 回外れ、候補が 4 バイトおきに並ぶ入力では試行そのもの
       より高くついた。マスクは SSSE3 があれば `pshufb` 2 回で 16 バイト分を
       作る（表を上位ニブル 16 行と見て、同じ行を 8 個までのバケットに
       まとめる。9 種類以上の行がある表はスカラで作る）。
    4. 窓の先は、プリフィルタと表を交互に使う。プリフィルタに候補を
       選ばせて照合コードを呼び、直前の試行から 32 バイト未満の候補が
       出たら表に戻る（プリフィルタは候補 1 つに 20〜50 ns かかり、表は
       その距離をそれより安く走査する）。戻った窓は 64 バイトから始め、
       窓の終わりで尋ねた候補がまた近ければ 4,096 バイトまで倍にする。
    5. プリフィルタが弱い Teddy（リテラルがバケット数 8 を超え、指紋が
       1 バイト。更新前の naraku の `\s+\d` がこの形だった）のときは、
       先頭バイトが頻出する区間で照合が 1 バイト 12 ns まで落ちる。この
       形では、最初の候補を尋ねる前の 16 バイトに表の候補があるときと、
       表の候補が 64 バイトに 1 つ以上あった窓の後は、プリフィルタを呼ばず表で続ける（5,000 バイトの
       テキストで 61 µs → 5 µs）。指紋が 3 バイトある Teddy
       （`(?:abc|def)[0-9]+`）は選択的なので対象にしない。
    6. 照合コードが 0x80 以上のバイトで試行を諦めたときは、その 1 回だけ
       naraku に試させて探索を続ける（`\G` を読むプログラムと、64 バイトに
       1 回を超えるときは bail）。ASCII だけの文字クラス（`\s` `\d`）は
       0x80 以上のバイトを「不一致」と読むので、そもそも諦めない。
    失敗した試行のステップ数が 64 を超え、かつ探索した 3 バイトにつき
    2 ステップを超えた呼び出しは、結果はそのまま返すが bail として数える
    （`\d+\z` をログに、`[a-z]+@` を単語列に当てると、各文字から同じ
    ランを走り直す。naraku の DFA は 1 バイト 1.6〜2 ns で、こちらの
    1 ステップは試行の入口込みで約 2.5 ns）。一致した試行と、弱い Teddy の
    プログラム（naraku 側が遅い）は数えない。
    共有ステップ予算と bail 率でも naraku へ戻す。プリフィルタを外から
    回せない探索モード（行単位の飛ばし、リテラルだけ・書記素だけの探索）は
    body で決まるので、最初の 1 回でこの経路を止める。timeout のある長い
    探索は naraku に任せる。
- **`^` と needle（`jit_lines.rs`）。** 行頭を順に試すだけでは、一致に必ず
  含まれる文字列（*needle*。naraku のプリフィルタが探すもので、
  `^\s*module\s+(\w+)` なら `module`、`^.*ERROR.*$` なら `ERROR`）が
  ない長い文字列で、naraku よりずっと遅かった。naraku は needle がない
  ことを SIMD の走査 1 回で知る。そこで、行頭を試す合間に次の needle を
  探し（*look*）、一致がありうる最初の行まで飛ぶ。needle が残っていなければ
  探索は終わる。
  - 飛ぶ先。プログラムの先頭から needle の `STR` か `MATCH` までの経路が
    読むバイトの集合を、コンパイル時に求めておく（`^\s*module` なら空白と
    改行、`^.*ERROR` なら改行以外）。一致の始まりから needle までは
    この集合のバイトだけなので、needle から後ろ向きに集合のバイトが続く
    範囲より前では一致は始まらない。先読みなど経路をこう読めない命令が
    あれば、needle の有無と、naraku の求めた最大距離だけを使う。
  - いつ探すか。look は 1 回 10〜20 ns かかり、ほとんどの行に needle が
    ある文字列（INI ファイルに `^(\w+) = `）では無駄になる。そこで
    行頭の試行の仕事量（ステップ数と、読んだ 16 バイトにつき 1。約 1 ns）を
    数え、飛んだ区間を試す仕事が look の 24 より多かったときだけ「元が
    取れた」とする。取れれば次の look までの仕事量を半分に（0 まで。
    そのときは 64 バイト試すたびに探す）、取れなければ 2 倍 + 16 にする
    （最大 1,024）。この記録はプログラムごとに持ち、次の探索が続きから
    使う。結果には影響しない。
  - 対象。fast compile の body は昇格で入れ替わるので、needle を使うのは
    full compile から作ったコードだけ（full の body はプログラムが生きて
    いる間変わらず、ロックなしで読める）。複数のリテラルや文字集合の
    needle が行頭にある形（`(?i)^content-length:`）は、先頭バイトの表と
    同じことしか分からないので使わない。
  - 効果（`match?` か `=~` 1 回の ns、2026-12-27。4,000 バイトの文字列）:

    | パターン | 文字列 | 行頭だけ | look あり | JIT なし |
    |---|---|---|---|---|
    | `^#` | `#` がない | 293 | 63 | 106 |
    | `^null$` | `null` がない | 1,250 | 85 | 129 |
    | `^\s*module\s+(\w+)` | `module` がない | 1,303 | 240 | 269 |
    | 同じ | 最後の行で一致 | 1,742 | 685 | 791 |
    | `^.*ERROR.*$` | `ERROR` がない | 3,811 | 85 | 132 |
    | `^(.*?),(.*)$` | `,` がない | 7,237 | 111 | 124 |
    | `^(\w+) = \d\d\d$` | ` = ` がほとんどの行にあり、一致はない | 3,993 | 4,022 | 10,324 |
    | `^\d+ ` | 空白が全行にあり、一致はない | 288 | 319 | 9,568 |

    needle が多くの行にある形では look は役に立たず、記録と判定の分だけ
    遅くなることがある（測った 27 種類 × 5 長さでは 1 割が最大）。
- **選び方。** `Matcher` が、JIT に回せたはずの呼び出しを数える。1,000 回で
  コンパイルする（1 回約 13 万 Ir、約 40 µs で、1 呼び出しあたり数百 Ir の
  節約で十分に元が取れる）。naraku がまだ fast compile（DFA なし）で動いて
  いる間は、peek 表のある full compile への昇格を待つ（3,000 回まで）。
  コンパイルできないパターンは二度と試さない。bail が 8 回に 1 回を超えた
  コードは使うのをやめる（bail した呼び出しは 2 回走るため）。
  プリフィルタ付きの探索については別に bail 率を数え、長い探索の bail で
  アンカー付き照合・短い探索の JIT を止めない。
  `MONORUBY_REGEXP_JIT=<回数>` でしきい値を変えられ、0 で JIT を止める。
  `MONORUBY_REGEXP_JIT_VERIFY` を付けると、コードの結果を毎回 naraku と
  照合し、違えば panic する（テスト用）。
- **コード。** 開始位置 1 つを試す関数として作る（1 = 一致、0 = なし、
  -1 = bail）。短い探索は、最初の命令から求めた「一致を始められる先頭バイト」
  の表で候補位置だけを呼び、UTF-8 の継続バイトを飛ばす。長い探索は C ブリッジの
  `naraku_regex_jit_prefilter_first`（最初の候補）と
  `naraku_regex_jit_prefilter_search`（窓の先。`ink_prefilter_next_try` で
  cursor を共有する）を使う。プリフィルタの表は body のもので、body は昇格で
  入れ替わるので、C ブリッジは Matcher のロック内で呼ぶ。候補位置ごとに
  `gstart` を変更しない。ステップ予算は探索全体で共有する。
  バックトラックスタックは 4 語のエントリで、
  次の三種類がある。
  - 選択肢: 再開する命令とその位置
  - 捕獲の取り消し: スタブが元の値を書き戻す。積まれた選択肢がなければ
    取り消しは要らないので、積まない
  - `LOOP_SET` の出口の範囲: 最初と最後の出口位置を 1 エントリにまとめる。
    VM は 1 文字ごとに積む

  先読み・後読み・アトミックグループは、入口でスタックの高さ（先読みは
  位置も）をスロットに保存し、出口で共有ルーチン *cut* を呼んでその高さまで
  スタックを切り詰める（中で積んだ選択肢を捨てる）。否定の先読みは入口で
  「続き」への選択肢を積み、中身が一致したら cut してから失敗する（その
  選択肢ごと捨てるので、外側へバックトラックする）。中身が失敗すれば、
  その選択肢から続きへ進む。捨てる区間に捕獲の取り消しエントリがあると、
  単に高さを戻すだけでは、後で外側がバックトラックしたときに捕獲が元に
  戻らない。cut は取り消しエントリ（再開アドレスが取り消しスタブの範囲に
  あるもの）だけを順序を保って下へ詰め、選択肢だけを捨てる。捕獲のない
  パターンと、捕獲を求めない呼び出し（`match?`）では高さを戻すだけ。
  
  キーワードの `Regexp.union` のように `SPLIT_PEEK` が連なる部分は、先頭
  バイトから「最初に止まる選択肢」を引く表と間接ジャンプ 1 回にする（tinygql
  の `KW_RE` で順にたどると 1 回 350 Ir だった）。コードは状態を持たないので
  `Matcher` のロックの外で走り、プロセスに 1 つのコード領域に置く（テストの
  ハーネスはコンパイル済みの `Regex` をインタプリタ間で共有する）。解放は
  せず、領域が 64 MB に達したらコンパイルをやめる。
- **効果**（cachegrind、定常状態の Ir、2026-12-20）:

  | ベンチマーク | Ir | wall |
  |---|---|---|
  | tinygql | −22.5 % | −31 % |
  | graphql | −20.7 % | −25 % |
  | liquid-compile | −23.6 % | −21 % |
  | addressable parse | −21.2 % | −16 % |
  | addressable normalize | −6.6 % | — |
  | rack | −6.7 % | — |
  | mail | −1.1 % | — |

  mail は未対応の命令と非 ASCII が多く、効きが小さい。erubi と liquid-render は
  誤差の範囲（±0.6 %）。aarch64 にはまだない。

`Regexp.timeout` は naraku の割り込み点
（`interrupt_check`）でスレッドローカルの締め切りを見る。

Onigmo 時代は 7-bit の subject に US-ASCII で 2 本目のコンパイルを使って
いた（Onigmo の UTF-8 コーデックが 7-bit データで遅かったため）。naraku の
UTF-8 エンジンはそうではなく、2 本目のコンパイルと照合状態の方が高く
ついたので廃止した（動的に作る Regexp で Ir −35 %）。

### 1.2 `RegexpInner`

```
regex: Arc<CachedRegex>      // 共有されるコンパイル済みパターン
source: Arc<[u8]>            // CRuby から見える #source の生バイト列（\u{} 展開前）
encoding: OnigmoEncoding     // `regex` のエンコーディング（UTF8 / ASCII のみ）
declared_encoding: Encoding  // Regexp#encoding
fixed_encoding: bool         // Regexp#fixed_encoding?
initialized: bool            // Regexp.allocate の placeholder だけ false
noencoding: bool             // `/…/n`・`Regexp::NOENCODING` で書かれた
native: OnceCell<Arc<Regex>> // 最初に出会った native コーデックでのコンパイル結果（§1.4）
native_enc                   // ↑ のコーデック
ascii_state                  // 遅延で決める「ソースが他のエンコーディングで別の読みになるか」
timeout: u64                 // Regexp.new(timeout:)。0 ならグローバルに従う
```

重いフィールドは両方 `Arc` なので `clone` は参照カウント 2 回。`PartialEq` は
`Arc::ptr_eq` で短絡する。**`Value` を 1 つも持たない**ことが `ObjTy::REGEXP`
を GC で昇格可能にしている（§2.6）。

### 1.3 プロセス全体の正規表現キャッシュ `REGEX_CACHE`

`static REGEX_CACHE: ForkableRwLock<CompileCache<(String, u32, OnigmoEncoding),
CachedRegex>>`。キーは **`\u{}` 展開後のエンジン向けパターン文字列、Onigmo
だけのオプションビット、エンジンエンコーディング**。Ruby だけのビット
（`NOENCODING` / `FIXEDENCODING` / `KCODE_*`）はキーを作る前に落とすので
`/x/` と `/x/n` はコンパイル済み `Regex` を共有する
（`ruby_only_option_bits_dont_split_cache` テスト）。

探索は `RegexpInner::with_option_kcode_source` の 1 本に集まっていて、
インタプリタのあらゆる構築経路（`with_option` / `with_option_and_encoding` /
`with_option_kcode` / `from_escaped`）がここを通る。ヒットなら `Arc` を
複製して**コンパイル警告を再キューする**（CRuby は同じパターンを
コンパイルするたびに警告し直す）。ミスならコンパイルして挿入し、Onigmo の
エラーを CRuby の `"<msg>: /<source>/"` に整形する。

**キャッシュはコンパイル済みパターンを所有しない**（`CompileCache`）。表が
持つのは `Weak` で、パターンはそれを持つ最後の `RegexpInner` と一緒に解放
される（CRuby が Regexp と一緒に `onig_free` するのと同じ）。表が `Arc` を
持っていた頃は、プロセスがコンパイルした全パターンが残り、入力から regexp を
作るプログラム（`Regexp.new(line)`、`/#{word}/`、`str.match?(word)`）は
際限なく育った（#2578: 異なるパターン 20 万個で +537 MB、CRuby は +1 MB）。

- **直近 64 件（`CompileCache::RECENT`）のコンパイルは強参照でも持つ**（リング）。
  String パターンから 1 回の呼び出しのために作られ、オブジェクトにならずに
  捨てられる regexp（`String#scan(str)` の `from_escaped` など）が、次の
  呼び出しで再コンパイルにならないようにするため。CRuby が同じ目的で持つのは
  1 件（`rb_reg_regcomp` の `reg_cache`）。
- 死んだエントリは、表が前回の掃除後の 2 倍（最低 1,024 件）になったときに
  まとめて除く。表は生きているパターンの 2 倍以内に収まる。
- 探索は**読み取りロック**で、コンパイルはロックの外で行う。ミスしたときだけ
  書き込みロックで登録する。

naraku は libc の `malloc` を直接呼ぶので、コンパイル済みパターン（1 つ数 KB）は
グローバルアロケータの `MALLOC_AMOUNT` に入らず、GC の malloc トリガーから
見えなかった。naraku を `-DNARAKU_XALLOCATOR` でビルドし
（`naraku_regex/csrc/naraku_xallocator.h`）、確保と解放のバイト数をフックで
`MALLOC_AMOUNT` に計上している（`alloc::count_regexp_heap`）。naraku は解放と
再確保のたびにブロックのサイズを渡すので、アロケータへの問い合わせは要らない。

### 1.4 第 2 のキャッシュ（native エンコーディング）

`RegexpInner::native_regex` は `NATIVE_CACHE`（生ソースバイト列 + オプション
+ コーデックがキー）を持ち、被照合文字列が 8 ビット内容を持つバイト指向
エンコーディング（BINARY、EUC-JP、Shift_JIS / Windows-31J、ISO-8859-*、KOI8、
Windows-125x など）か UTF-16 / UTF-32 のとき、そのコーデックでパターンを
再コンパイルする（判定は `native_codec_for`）。直前の結果は Regexp 自身の
`native` にも 1 件持つので、同じエンコーディングを続けて照合する間は表を
引かない。コーデック対応表 `onigmo_encoding_for` には多バイトの `NamedByte`
（EUC-KR / EUC-TW / Big5 系 / GB18030 / GBK / CP949 / Emacs-Mule / CESU-8）も
ある。文字の境界は `mbc_walker` がエンジンと同じように切る。
CRuby が固有のコーデックを持たず `ENC_REPLICATE` で定義しているコードページ
（IBM437 などの DOS / Mac 系は ASCII-8BIT、TIS-620 / Windows-874 は
ISO-8859-11、Windows-1255 / 1256 は ISO-8859-8 / -6 の複製）は、複製元の
コーデックに対応づける（#1959）。
これが CRuby の `rb_reg_prepare_re` のエンコーディング別再コンパイル
キャッシュに相当する（§5）。

### 1.5 Onigmo に渡す前のソース前処理

- `check_regexp_source_valid`（`builtins/regexp.rs`、`with_option_kcode_source`
  より手前）: ソースのバイト列がそれ自身の encoding で文字を成さないとき、
  Onigmo に渡す前に `RegexpError: invalid multibyte character: /…/` を出す。
  CRuby の `rb_reg_preprocess` と同じ位置で、フラグ文字（`/\x81/mix`、
  `rb_reg_desc` の m-i-x 順）まで含めて描画する。1 バイト 1 文字の BINARY と、
  バイト列として読む `/…/n`（`NOENCODING`）は対象外。`Marshal.load` の `/`
  ペイロードと `Regexp.union` の結合後ソースも
  `check_regexp_source_bytes_valid` で同じ検査を通る（union が描画するのは
  メンバ単体ではなく結合後 — `Regexp.union("x", eucbad)` は `/x|a\xA4/`）。
  なお生バイトではなく `\xHH` エスケープで書かれた切り詰め
  （`Regexp.new("\\xa4".force_encoding("EUC-JP"))`）は前処理を通り抜けて
  Onigmo が見つけるので、その `too short multibyte code string` は CRuby に
  ならって `too short escaped multibyte character` に言い換える
  （`normalize_onigmo_message`）。
- `pre_validate_regex`: Onigmo が黙って受けてしまう入力に CRuby の文言で
  `RegexpError` を出す（末尾の `\`、桁ゼロの `\x`、閉じていない `\p{`）。
- `reg_preprocess`: CRuby の `rb_reg_preprocess` にあたる走査。`\u` を展開し、
  非 ASCII 文字を綴るバイトエスケープを 1 文字の生バイトにし、コメントを
  落とし、エンコーディングを固定する要素を見つける。UTF-8 のエンジンには
  この結果を渡す。
- `expand_unicode_braces`: `reg_preprocess` が受け付けなかったソースの代替。
  `\u{XXXX}` / `\u{XX YY}` を `\uHHHH`（BMP）か生 UTF-8（補助面）に書き換え、
  `\uXYZ` 形のエラーは CRuby の文言で出す。`\u` を含まなければ即座に抜ける。
- `resolve_declared_encoding` 系: CRuby のエンコーディング解決の梯子
  （n → u/e/s → FIXEDENCODING → 非 ASCII 内容 → US-ASCII 非固定）。

### 1.6 `Executor` 無しでのコンパイル時警告

bytecodegen はリテラルを `Executor` の届かないところでコンパイルするので、
`thread_local! PENDING_REGEXP_WARNINGS` に溜めて `queue_regexp_warnings` /
`drain_pending_warnings` で受け渡す。`Executor::flush_compile_warnings` が
`Regexp.new` / `Regexp#initialize` / `eval` / `Binding` / スクリプトコンパイル
後に流す。

### 1.7 `Regexp.new` / `.escape` / `.union` / その他

- `regexp_new`: レシーバが `REGEXP_CLASS` ちょうどなら直接構築（allocate +
  initialize の往復無し）。サブクラスは allocate してから `#initialize` を
  dispatch し、インスタンスを `vm.temp_push` で root する。
- `Regexp.allocate` は空パターンをコンパイルし（必ずキャッシュヒット）、
  `initialized = false` を立てる。`#match` / `#=~` / `#options` は
  `TypeError`、`#==` / `#hash` は動く。
- `Regexp.escape` / `.quote` はバイト単位の一巡 `escape_bytes`
  （`rb_reg_quote` 相当、`Vec::with_capacity(len)`）。「壊れた」文字列も
  raise せずバイト単位でエスケープする。
- `Regexp.union`: 空 → `/(?!)/`、`Regexp` 1 個 → **再コンパイル無しで
  そのまま返す**、`to_regexp` に応える 1 個 → その regexp。それ以外は
  `parts.join("|")` して 1 回コンパイル（キャッシュが効きうる）。
  エンコーディング合成の状態機械 `UnionEnc` / `ArgEnc` がある。
- `Regexp.linear_time?` は**エンジンに訊く**（`nk_program_linear_time`）。
  プログラム全体をコンパイルして、memoization が効かない構成（後方参照、
  再帰する部分式呼び出し、不在演算子など）があるかを見る。答えは CRuby より
  広く true になる（§5。例: `/.(?=(a))/` は CRuby で false、monoruby で true）。
- `Regexp.timeout` / `timeout=` は**強制される**。regexp 自身の timeout →
  グローバル → 無し の順（CRuby と同じ順）で deadline を引き、越えたら
  `Regexp::TimeoutError`。deadline は naraku の割り込み点
  （`interrupt_check`）が読むスレッドローカルで、ガードがスコープを抜けると元に戻る。

### 1.8 bytecodegen でのリテラル

- パーサ（`prism_backend.rs`）は `NodeKind::RegExp(parts, flags, is_const)` を
  作る。フラグ抽出 `regex_flags_from_closing` は `i m x n u e s` だけを残す。
  `o` は補間リテラルでだけ意味を持ち、`regex_once` が別に扱う（下）。
- **非補間リテラル**（`is_const`）: `const_regexp` が bytecode 生成時に
  **1 回だけ**コンパイルし、結果の `Value` を frozen にして `emit_literal` に
  渡す。`REGEXP_CLASS.is_always_frozen()` が真なので命令は
  **`FrozenLiteral`**（`Literal` ではない）: VM は共有オブジェクトを
  複製無しでロードし、JIT の `TraceIr::FrozenLiteral` は `def_lit2gp` で
  GP レジスタへの即値ロードになる。**`/re/` を回すループは 1 反復あたり
  確保ゼロ・エンジン仕事ゼロ**で、同じサイトの `/re/.equal?(/re/)` が成り
  立つ。リテラルのコンパイルエラーはロード時の**構文エラー**になる。
- **補間リテラル**: `gen_regexp` が `ConcatRegexp` 命令を出し、オプション語
  は `(?imx)` のソース接頭辞ではなく先頭の Fixnum オペランドで渡す
  （`(?n)` は Onigmo のグループオプションとして無効、かつ `Regexp#source` に
  フラグが見えてはいけない）。実行時の `runtime::concatenate_regexp` は
  まず通常の `"#{}"` 結合（`concatenate_string_inner`、[string.md](string.md)
  §4.2）で補間 **String** を組み、そのバイト列と lossy な UTF-8 ビューを
  `with_option_kcode_source` に渡す。つまり**補間 regexp は評価のたびに
  組み直されるが、補間結果が同じなら Onigmo のコンパイルは `REGEX_CACHE` が
  省く**。VM / JIT の lowering は素の実行時呼び出し。
- **`/…#{}…/o`**: `regex_once` がサイトごとの隠しグローバル
  （`/regexp_once_N`）を作り、`<cache> || (<cache> = /#{…}/)` に書き換える。
  2 回目以降は補間もせず、最初に作った同じ Regexp を返す。
- 条件式の裸のリテラル（`if /pat/`）はパーサが `regex =~ $_` に脱糖する。
  `/(?<name>…)/ =~ str` の名前付きキャプチャのローカル束縛は、パーサが
  `Regexp.last_match(:name)` の代入列に書き換える。

---

## 2. `$~` と `MatchData`

### 2.1 `LFP_SVAR` コンテナ

フレームスロット `LFP_SVAR`（= 16）の `0` は「未確保」の番兵で、非ゼロなら
**2 要素の `Array` `[$~, $_]`**（`SVAR_BACKREF = 0` / `SVAR_LASTLINE = 1`）。
所有するのはメソッドを導入するフレームだけで、ブロックと **lambda** は
`outer` を辿って LEP に至り、`def` / クラス本体 / トップレベル /
`define_method` 本体で止まる（`Lfp::mfp`、
[`../stack_frame.md`](../stack_frame.md)）。

native な builtin フレームは svar スコープを作らない。`Executor::current_mfp`
は**動的な** CFP 連鎖を `is_native()` と `is_internal_builtin()` のフレーム
越しに歩く。`is_internal_builtin` は monoruby 自身の `builtins/*.rb` から
コンパイルされた全 iseq に立つので、`"wawa".to_enum(:scan, /./).map { $& }`
は monoruby の `Enumerable#map` が Ruby フレームでも `scan` の match を見る。

**遅延確保**: `svar_container_of` はスロットがゼロなら `None` を返し、
`svar_container_of_create` だけが `Value::array2(nil, nil)` を確保する。
`clear_capture_special_variables` は nil を格納するためだけにコンテナを
作ったりしない。すべてのフレーム設定コード（VM / JIT / invoker、両アーキ）
がゼロの番兵を書く。

GC: `Lfp::mark_contents` は非ゼロのときだけ mark。`c.as_array()[SVAR_BACKREF]
= val` の格納は `Array` の `DerefMut` が `write_barrier_bulk()` を走らせる
のでバリア済み。

実行コンテキストごとの上書き `root_lep` / `root_svar`: スレッド／ファイバー
本体は spawner の LEP を持つブロックなので、そこを通して解決すると `$~` が
双方向に漏れる。CRuby の `ec->root_lep` を鏡写しにしていて、
`FiberInner::svar_isolated` で opt-out できる（Enumerator の内部は意図的に
**共有**のまま）。

### 2.2 フックされたグローバル

`$~`（get / set、nil か MatchData のみ）、`$&`、`$'`、`` $` ``、`$+`、
`$1..$N`（`IdentId` から桁を読む）、`$_` は全部、格納された 1 つの
`MatchData` から**導出する読み手**で、別の格納は無い。`$~` が設定される
までは `None`（`defined?` が nil）を返し、`$~` 自身は常に `Some`。
C 拡張（`StringIO#gets` など）は C API 層の `rb_lastline_get` /
`rb_lastline_set` で `$_` を読み書きする。

### 2.3 `MatchDataInner` — RValue のセルに収める

```
regex:    Option<Regexp>        // 8
heystack: Value                 // 8   (String のスナップショット)
matches:  SmallVec<[Span; 2]>   // 24
substring / char_cached / walk_owned: bool   // 1 × 3
                                 ≤ RValue の 48 バイト
```

`substring` は String パターンの検索結果（Regexp は要求時に作る）、`char_cached`
は文字単位の span を `matches` の後ろに計算済みか、`walk_owned` は `gsub` の
走査が作った MatchData をまだ誰もオブジェクトとして取り出していないこと
（次の一致に使い回せる）を表す。

`Span = (u32, u32)` で `NO_MATCH = (u32::MAX, u32::MAX)` が不参加グループ。
`usize` 対の半分の幅で、inline 容量 2 は「全体一致のみ」と「キャプチャ 1 つ」
を位置の確保無しで賄う。被照合文字列は 4 GiB 未満に制限（構築時に assert）。

**コピー無しの haystack スナップショット**: `MatchDataInner::snapshot` は
照合側が被照合 `Value` を知っていれば、それの**共有 copy-on-write 部分文字列**
（`string_substring`）として保持し、知らなければ所有コピーにする。
`from_captures_snap` が `$~` のホットな構築子で、`Captures::iter` から
中間の位置 `Vec` 無しで span を組む。アクセサ `at_value` / `pre_match_value` /
`post_match_value` / `captures_values` も CoW 部分文字列を返し、
`string_value` は**毎回同じ** frozen スナップショットを返す
（`md.string.equal?(md.string)`）。`at` は `&[u8]` を返す — `/n` のバイト
クラス一致で文字境界のスライスをすると `extern "C"` 境界で abort するため。

### 2.4 一時の stash と保存経路

- `MatchOrigin`: マッチの出どころ。`Regexp(Value)`（照合した Regexp。
  `$~.regexp`・グループ名・`$~[:name]` が読む）か `Substring`（String
  パターンの部分文字列検索。CRuby の `rb_backref_set_string` と同じく
  Regexp を持たず、`#regexp` / `#==` / `#hash` が要求した時にマッチ文字列
  から組む）。保存関数（`save_capture_*` / `save_spans` /
  `RegexpInner::captures_*`）の**必須引数**なので、渡し忘れた経路は
  コンパイルが通らない（以前は任意の stash で、`sub` / `scan` / `index` /
  `[]` / `partition` などが付け忘れていた — #1946）。
- `sp_match_regex`: 保存中のマッチの `MatchOrigin`。`MatchData` を確保する
  間だけの GC root（`"a".match("b")` がその場で組んだ Regexp は他に root
  が無い）。
- `sp_match_haystack`: 被照合 String の `Value`。`resolve_haystack` は照合側
  の `&str` が本当にそのバッファを借りているかを**ポインタの包含**で
  検証し、`(subject, byte offset)` を返す。古い stash は単に `None` に
  解決してコピーに落ちるだけで、誤帰属はしない。
- 両方とも `Executor::mark` の GC root（`MatchData` 確保が GC を起こす）。
- `save_capture_special_variables` / `_bytes` が `MatchData` を組み、
  `MatchOrigin` を付け、`SVAR_BACKREF` に格納する（`Executor::store_match`）。
  呼び出し側は `String#match` / `=~` /
  `[]` 系 / `split` / `sub` / `gsub` / `scan`、`Regexp#=~` / `===` / `match`。

### 2.5 `MatchData` を**確保しない**場合

- `RegexpInner::match_pred`: 真偽だけの照合で、**`$~` に触れず `MatchData`
  も作らない**。`Regexp#match?`、`String#match?`、`Array#grep` /
  `Enumerable#grep`（grep は `$~` を乱してはいけない、CRuby 準拠）。
- `strscan_match`: `match_at_with_region` / `search_with_region` を再利用 region に、`$~`
  無し（§3.6）。
- `String#match` / `Regexp#match` は**保存したばかりの `$~` を返り値として
  再利用**し、別の haystack ビュー上に 2 個目の `MatchData` を作らない
  （`match_one` / `rmatch`）。`str.match(re).equal?($~)` が CRuby と同じく
  成り立つ。

**避けられていないもの**: `str =~ /x/`（どちらのレシーバ順でも）は必ず
確保する。`Regexp#=~` → `find_one` → `captures` → `captures_from_pos` →
無条件の `save_capture_special_variables`。bytecodegen にも JIT にも
**`$~` の死活解析は無い**ので、JIT されたループ内の `if str =~ /x/` は
1 反復あたり `MatchData` 1 個を確保する。
`Regexp#===`（`teq`）も `find_one` を通るので `case s when /x/` はテストごと
に `MatchData` を確保する — CRuby も同じだが、CRuby は busy でない
`MatchData` オブジェクトを再利用する（§5）。

### 2.6 GC での昇格

`RValue::is_promotable` で `ObjTy::REGEXP` は `TIME` / `UMETHOD` とともに
昇格可能（「この 3 つは `Value` を一切持たない」）。remember-on-promote
（`young_child_exists`）からも参照無しの腕で除外される。効果は 2026-09 の yjit-bench 調査で確認済み（minor GC ごとの REGEXP の
mark が erubi で 291 → 5）。
`ObjTy::MATCHDATA` は昇格**しない**（regexp と haystack の `Value` を持ち、
`_ => false` の腕に落ちる）。

---

## 3. VM / JIT の経路と正規表現を使う String メソッド

### 3.0 Ruby JIT からの `Regexp#match?` 呼び出し（x86-64）

`builtins/regexp.rs` の `regexp_match_p_gen` は、凍結済みの具体的な
`Regexp` が判明しているとき、位置引数を省いた `re.match?(s)` を
インライン化する。メソッド再定義と定数の変更には通常のガードを使う。
引数を `String` にガードし、変換が必要なら呼び出しの直前に deopt する。
不一致を繰り返す場合は `ImpureHelper` で再コンパイルして特殊化をやめる。

- `emit_regexp_match_p` は毎回、文字列のエンコーディングと SevenBit、
  VM の `Regexp.timeout`、コンパイル済みコードの有無と無効化フラグを
  調べる。未コンパイル時も通常の `reg_match_p` を経て実行回数を数える。
  `/n`、個別 timeout、独自のバイト探索を持つ `ByteRun` は対象外。
- 呼び出し先は `naraku_regex/src/jit_predicate.rs` で生成する。引数は
  `Matcher`、バイト列の先頭、長さの順で、開始位置は 0。
  `Matcher` は正規表現が保有する `Arc` で寿命を保証し、差し替わり得る
  naraku のプログラム本体へのポインタは埋め込まない。
- `\A` なら先頭だけ、32 バイト以下なら終端を含む候補を直接試す。
  長い非固定位置の探索には既存の `search_hybrid` を利用する。その中で
  naraku に差し戻す 1 回の試行（`naraku_at`）では naraku が群を書き込む
  ので、`Matcher::predicate_long` はスタック上の群バッファを渡す。
  DFA より高くついた答え（`costly`）は `run_jit` と同じく bail として数える。
  後方参照などを含むパターンは JIT の対象外なので、キャプチャ領域に
  null を渡し、初期化・保存・復元の記録を省ける。`$~` は更新しない。
- 1 と 0 はその場で Ruby の真偽値に変換する。−1 は照合の bail を表し、
  Ruby JIT を抜けずに元の先頭から `nk_match`（`match = NULL`） で一度だけ再試行する。
  −2 は長い探索が無効の場合で、通常経路へ戻す。例外には既存のエラー出口を使う。
- 先頭からの `match?` は 256 バイト以上で、ASCII 文字クラスの
  `SET` と同じ集合の `LOOP_SET` で始まる形を判定する。先頭固定なら
  先頭 128 バイトがすべて集合に入る場合（先頭 8 バイトで早期棄却し、
  既存の 64 バイトのマスクを 2 回使う）、非固定なら後続が
  `SET` 1 個で強い複数リテラルのプリフィルタがあり、先頭が集合の外に
  ある場合に、通常の naraku に渡す。これは経路を選ぶヒントで、
  一致の判定そのものは必ず全体に対して行う。直接呼び出しの −3 は
  この選択を表し、bail の統計には含めない。キャプチャを得る照合、
  開始位置の指定（0 以外）、短い入力の選択は変えない。
  ec39aee2 では `\s+\d` のプリフィルタは 2 バイトの組で候補を絞る。
- `MONORUBY_REGEXP_JIT_VERIFY=trace` で答えを naraku と照合し、
  直接呼び出しの一致・不一致・bail の初回を標準エラーに出す。
  計測例は `monoruby benchmark/regexp_predicate.rb anchored`。
  前方探索は `benchmark/regexp_prefilter.rb` と `benchmark/regexp_ws.rb`
  （偽候補の多い `/\s+\d/`）、Ruby を通さないエンジン単体は
  `cargo run --release -p naraku_regex --example regexp_pfbench`
  （`benchmark/regexp_pfbench.rs`）で測る。

`match?` 以外（`=~`、`match`、`String#match?` など）にはインライン生成器は無い。

- `Regexp#===` は基本演算表に**無い**（`===` は Integer / Float / Symbol /
  nil / true / false だけ）。`case/when` に regexp が来ると `Cmp(TEq)` →
  `cmp_teq_case_values` → `cmp_teq_values_impl` に Regexp の腕が無く、汎用の
  `invoke_method(_TEQ)` でフルの dispatch になる。`OptCase`（ジャンプ表）は
  小さな Integer の `when` が 8 個以上のときだけで、regexp には効かない。

### 3.1 `regex_view` の継ぎ目

エンジンに渡す被照合は `Subject`（`value/rvalue/regexp.rs`）で、2 通りある。
8 ビット内容を持つバイト指向エンコーディング（と UTF-16 / UTF-32）の文字列を
Regexp で照合するときは、**自身の生バイト**を native コーデックで照合する
（`native_subject`、§1.4、#1377）。それ以外は `&str` で、次の `regex_view` を
通す。String パターン（エスケープして作った regexp）は代理像の側で組むので、
こちらを通る。

`RStringInner::regex_view` はエンジン向けに UTF-8 として妥当な `Cow<str>` を
返す: UTF-8 / US-ASCII / ASCII のみの内容なら `check_utf8` 経由の**借用**
ビュー、8 ビット内容を持つバイト指向エンコーディングなら各バイト `b` を
`U+00bb` にした**所有の代理像**（元の 1 バイト ↔ ビューの 1 文字）。述語
`needs_byte_mapping` は**宣言された**エンコーディングで決め、バイト列が
たまたま UTF-8 として妥当かどうかは見ない。逆写像は `from_mapped_utf8`。
代理像を使う経路は `mapped` フラグを持ち回って結果を戻す。
`check_utf8` はキャッシュ済み `CodeRange` が `SevenBit` か `Utf8 + Valid`
なら O(n) の再検証を飛ばす。

### 3.2 `CodeRange` — O(1) の分類キャッシュ

[string.md](string.md) §2 の `cr` が regexp 経路を安くしている当のもの:
`is_ascii_only()` が「文字添字 == バイト添字」の全ショートカットをゲートし、
`char_length()` は SevenBit で O(1)、`Regexp#match` / `#=~` / `#===` は
`code_range() != SevenBit` で native コーデック経路が要るかを決め、
`String#match` / `#match?` は ASCII のみのレシーバで `chars().count()` を
飛ばす。

### 3.3 バイト ↔ 文字オフセット変換

**文字添字 → バイト添字のキャッシュは無い。** 変換は毎回線形走査
（`byte_to_char_index` は `char_indices().enumerate()`、`Regexp#match` の native 経路は
`iter_char_bytes().take(cp).map(len).sum()`）。ASCII のみのショートカットが
緩和のすべてである。

### 3.4 部分文字列の共有と一巡の splice

- `string_substring`: `len > 32` で親がヒープ／共有ならコピー無しの CoW
  共有ビュー。全キャプチャ / pre / post 文字列と `scan` の結果に使う。
- `string_snapshot`: ユーザーコードが生きたレシーバを書き換えても
  `invoke_block` をまたいで `&str` を借りられる **frozen** スナップショット。
  `scan`、`gsub` + ブロック、`gsub` + Hash。
- `check_string_not_modified`: CRuby の `str_mod_check`（長さ基準、
  `RuntimeError: string modified`）。
- `EncBuf`（`rvalue/string.rs`）: CRuby の `rb_enc_cr_str_buf_cat` そのもの。
  `gsub` の結果（`str_gsub`）と置換テンプレートの展開（`rb_reg_regsub`）は
  この追記バッファに**前方一巡**で片（マッチまでの区間、置換）を追記して
  組み立て、結果のエンコーディングは片が来るたびに確定する — 7 bit の片は
  何も変えず、バッファが 7 bit しか持たないうちは非 ASCII の片がその
  エンコーディングを与え、非 ASCII 同士の別エンコーディングは
  `Encoding::CompatibilityError`（バッファ側を先に名指し）。UTF-16 / UTF-32
  の片は空のバッファだけが受け入れる（`"-".gsub(/-/, "a".encode("UTF-16LE"))`
  は UTF-16LE、`"-b".gsub(...)` は `b` の追記で拒否、#1634）。ブロック /
  Hash 形式はループ内で追記するので、受け入れられない片はそれを生んだ
  yield の直後に拒否される。N 回の末尾シフト `bytesplice_with` の
  `O(haystack · matches)` は `O(haystack + Σ replacements)`（回帰テスト
  `gsub_many_matches_linear`）。`splice_all` は集めた置換をこの上に流す
  ラッパ（Hash の plain 経路）。
- `RStringInner::sub_splice`: 単一一致の `sub` 用（`rb_str_sub_bang`）。
  受信者と置換を `rb_enc_compatible` で一度に判定し、判定できなければ
  マッチの前後が 7 bit のときだけ置換のエンコーディングで生バイトを splice
  する（`"x-".sub(/-/, "a".encode("UTF-16LE"))` は UTF-16LE の 3 バイト）。
- `bytesplice_with`: `[]=` などの単一 splice 用。両側が SevenBit / Valid で
  splice 端点が UTF-8 境界なら変更後の code range 分類を O(1) に短縮。

### 3.5 メソッドごとの注記

| メソッド | 最適化の要点 |
|---|---|
| `Regexp#=~` | nil 引数は `$~` を消して nil（エンジン呼び出し無し）。1 回の `from_utf8` 検証後 `from_utf8_unchecked` でバイト列を借り、CoW スナップショットのために被照合を stash。**バイト**オフセットを返す |
| `Regexp#===` | nil / Regexp / 非文字列様の引数は照合せず false。Symbol → String、他は `to_str` |
| `Regexp#match?` | `match_pred`。`MatchData` 無し、`$~` 無し |
| `Regexp#match` | まずエンコーディング検証。非 SevenBit でコーデックのある被照合は **native コーデックのバイト経路**（`.` が宣言エンコーディングに従う）、それ以外は借用 UTF-8 経路で、保存したばかりの `$~` を返す。`#=~` / `#===` / `#match?` も同じ分岐を持つ |
| `String#=~` | Regexp 右辺が高速経路で**文字**添字を返す。String 右辺は `TypeError`、他は `to_str` の前に `rhs =~ self` を逆 dispatch |
| `String#match` | 両引数を借用の前に変換（ユーザーの `to_str` がレシーバを変えうる）。文字 → バイト位置は ASCII のみで O(1)、末尾超えは CRuby どおり clamp |
| `String#match?` | `match_pred`。範囲外の位置は clamp せず拒否 |
| `String#[]` / `slice`（Regexp） | 名前付きは `get_group_members` でグループ番号を解決し、最右の参加グループ。`$~` を設定 |
| `String#index` | **String の needle はエンジンに入らない** — バイト／文字境界の部分文字列探索で `$~` を触らず（issue #721）、壊れた UTF-8 も許容。Regexp 経路はミス時に `$~` を消し、末尾のゼロ幅一致を専用に扱う |
| `String#rindex` | 前方走査ループ。最終的な `$~` は返す位置での追加 1 プローブで再確立 |
| `String#sub` / `sub!` | Hash / 置換 String / ブロックの 3 腕が `with_coerced_regexp`（Regexp・String（エスケープ）・`to_str`）に集まる。結果はレシーバのエンコーディングに再タグ |
| `String#gsub` / `gsub!` | ブロック形は `replace_all_block` が **frozen スナップショットを取る前に生きたレシーバで最初の一致を先行探索**する: 「一致無し」の一般的なケースがスナップショット + splice でなくコピー 1 回で済み、本走査は 0 でなく最初の一致位置から始まる（`gsub_block_without_a_match_probes_first` テスト）。ブロック結果のエンコーディング互換は文字列化前に検査。**`$~` の MatchData は走査全体で 1 個**（`WalkBackref`）: ブロックがオブジェクトとして取り出さない限り（`$~` / `Regexp.last_match` / `rb_backref_get` / `ObjectSpace.each_object` が `walk_owned` を落とす。`$1` / `$&` / `Regexp.last_match(1)` は取り出しに当たらない）次の一致のスパンを同じ MatchData に書き込む。CRuby の `MATCH_BUSY` と同じ規則で、一致ごとの MatchData と haystack ビューの確保が消える。走査後の `$~` は最後の一致（取り出されていれば複製）。ブロックの結果が String ならコピーせず `EncBuf` に追記。**String パターンはブロック形でも Hash 形でも、`sub` でも `gsub` でもエンジンに入らない**（`string_pattern_replace_all_by` / `string_pattern_replace_one_by`、CRuby の `rb_pat_search0`、#2729）: `memmem`、文字境界を歩くエンコーディングと壊れたレシーバは `char_aligned_search_from`（直前の一致の終端から歩くので線形）。ブロックに渡るのは一致部分のコピーでなく**パターンのオブジェクトそのもの**で（`match0 = pat`、#2731）、ブロックがそれを書き換えたら次の探索から新しい内容で探す（答えのたびに探索用のコピーと比べ、違えば取り直す）。空パターンの後は `rb_enc_fast_mbclen` 分だけ進む（`enc_fast_mbclen`、#2736）。Hash 形で Ruby が走らない場合（default proc なし・`default` 未再定義・値が String か nil。CRuby の `FAST_MAP`）は、一致が常にパターンのバイト列なので引くのは 1 回で、String 置換形と同じ `string_pattern_splice` に載る。次の探索位置は `Subject::after_match`（空一致の後だけ 1 文字進む。非空一致の直後の空一致は一致、#2728）。`tests/gsub_block_walk.rs`（#2680） |
| `String#scan` | 先に frozen スナップショット。yield する各断片は CoW `string_substring`。ブロックなしは条件に応じて `nk_match_iter` を使用し、空一致の後は手動走査。ループ後 `$~` を**最後の**一致に戻す（終端の不一致で消えるため） |
| `String#split` | 区切り `SepKind::{Awk, Chars, Str, Re}`: **空ソースの Regexp は文字分割、単一スペースのソースはリテラル文字列分割に降格し、どちらもエンジンに入らない**。非 UTF-8 + 空区切りの専用文字経路、`limit == 1` の短絡、CRuby の `split_string` を写した空フィールドの遅延カウンタ |
| `String#start_with?` | Regexp はエンジン（`m.start() == 0` でアンカー）。**String は生の `starts_with` バイト検査** + `enc_char_boundary` で、エンジンも確保も無し |
| `String#end_with?` | Regexp は `TypeError`（CRuby どおり）。String は `ends_with` + 境界検査 |
| `String#include?` | 2 つの `regex_view` に `str::contains` |
| `String#tr` / `tr_s` / `delete` / `count` / `squeeze` | 3 段: (1) ASCII のみのレシーバ **かつ** ASCII のみの指定なら `[u64; 2]` の 128 ビットマップ（削除／否定）か平坦な `[u8; 128]` 変換表で全部バイト単位、(2) 文字が自身のバイトであるレシーバは文字単位・コードポイント比較の走査（`tr_translate_cp`）、(3) 汎用の `chars()` 走査。`Charset` は `ascii_bitmap: [u64; 2]` + `non_ascii: BTreeSet<char>` + `negated` で、`contains_ascii_byte` はシフト / AND / XOR 各 1 回 |

### 3.6 StringScanner — 唯一の手調整されたエンジン経路

Ruby 側は `stdlib/strscan.rb`。`_anchored` が `\A(?:…)` で包んだ regexp を
作るのは**fallback 経路だけ**で、サイズ上限 512 の 3 つの Hash
（`ANCHORED_RE`（identity キー）/ `ANCHORED_STR` / `PLAIN_STR`）にキャッシュ
する。

Rust 側の `String#__strscan_match`:

- `thread_local! STRSCAN_REGION: RefCell<naraku_regex::Region>` — **スレッド
  全体で 1 つの再利用 region** なので、グループ無しのヒットは確保ゼロ。
- String パターンはリテラルバイト列: アンカー時 `starts_with`、それ以外は
  `windows().position()` — エンジンに入らない。
- Regexp パターンはエンジンビューがバッファそのもの（`is_ascii_only() ||
  (Utf8 && valid)`）か、エンコーディングに native コーデックがある
  （`strscan_match_bytes`）ときにバイトバッファ上で**その場**照合し、それ以外は
  `false` を返して Ruby 側がコピーに対する `String#match` に落ちる。
- アンカーは suffix の先頭での照合（`match_at_with_region`）で、高速経路では
  **`\A(?:…)` の包み regexp を決して作らない**。
- 返り値は確保を意識している: 走査位置から始まるグループ無しの全体一致は
  素の Fixnum、それ以外は平坦な `[b0, e0, b1, e1, …]` Array。
- `$~` は触らない（CRuby の C 実装 strscan もレジスタを自分で持つ）。

計測と経緯は 2026-09 の yjit-bench 調査による。

### 3.7 反復検索での照合状態の寿命

ブロックなしの `scan`、テンプレートを使う `gsub`、正規表現による
`split` のフィールド収集に `nk_match_iter` を利用する。
`MatchStorage` は呼び出し側のスタックに置き、初期化してから
`MatchIter::drop` が破棄するまで、排他的に借用して移動を防ぐ。
プログラムのロックは破棄の後に解放する。別の照合が使っている場合は
通常経路に戻る。ブロックを呼ぶ前に走査を終了し、同じ正規表現の
再入を妨げない。各照合の deadline は呼び出しごとに設定する。

対象はテキストとして扱える 128 バイト以上の入力。
`ByteRun`、バイト列専用のエンジン、短い入力は従来の経路を使う。
x86-64 では JIT のウォームアップを妨げないよう、JIT またはその長い
探索が無効になった場合に絞る。JIT のコードは一致の位置とグループを
1 回で求めるので、キャプチャ付きのパターンも無効になるまでは
コードで検索する。

開始位置は従来どおり Ruby 側のループが管理する。空一致、または
`\K` で試行位置と報告された開始位置が異なる一致を得たら、以後の
検索はイテレータを破棄してから従来の位置指定で行う。
`split` が末尾の空一致を使い切ったときは `$~` を消し、limit により
打ち切ったときは最後のマッチを残す。

---

## 4. エンジンとエンコーディングの相互作用

- UTF-8 / US-ASCII / ASCII だけの内容の被照合は、UTF-8（か ASCII）で
  コンパイルした `regex` で照合する。宣言エンコーディングは
  `declared_encoding` に残り、`#encoding` / `#fixed_encoding?` /
  `Regexp.union` の互換判定に使われる。
- それ以外でコーデックのある被照合は、生バイトを native コーデックで照合する
  （`native_regex`）。`Regexp#match` / `#=~` / `#===`、`String#match` /
  `#match?` は `captures_bytes_from_pos` / `match_pred_bytes`、`scan` / `split` /
  `sub` / `gsub` / `[]` / `slice!` / `index` などは `Subject::bytes` を通る
  （`native_subject`、#1377）。
- 互換ゲートは CRuby の `rb_reg_prepare_enc` を写す: `check_match_encoding`
  の 3 規則、`regexp_encoding_mismatch`、`check_subject_match_encoding`、
  `warn_binary_regexp_match`（「historical binary regexp match /.../n
  against X string」）、`Regexp#match` の `ArgumentError: invalid byte
  sequence`、String 側の `check_pattern_encoding_compat` 等。
- コーデックの無い場合と String パターンの場合に残る代理写像は、多バイトの
  エンコーディングに対する CRuby の文字走査の**バイト単位の近似**である。
- 結果のエンコーディング: `sub` / `gsub` の出力はレシーバのエンコーディングに
  再タグされ（置換機構は既定で UTF-8 を組む）、
  `Regexp#source` は `fixed_encoding?` に従い、補間 regexp は修飾子で固定
  されない限り補間内容から取る。

---

## 5. CRuby との実装差異

| 項目 | CRuby | monoruby |
|---|---|---|
| `/o`（once） | 補間リテラルを 1 回だけコンパイルして再利用 | 同じ。サイトごとの隠しグローバルに最初の Regexp を置く（`regex_once`、§1.8） |
| 非補間リテラル | 1 回コンパイル、frozen、共有 | 同じだがさらに早く、*bytecodegen* 時にコンパイルして `FrozenLiteral` で出す。コンパイルエラーは実行時 `RegexpError` でなく**ロード時の構文エラー** |
| エンコーディング別の再コンパイル | `rb_reg_prepare_re` が regexp オブジェクト上にキャッシュ | **プロセス全体**の 2 つのキャッシュ（`REGEX_CACHE` / `NATIVE_CACHE`）。どちらも弱参照の表で、パターンは最後の Regexp と一緒に解放される（§1.3）。`Arc<Regex>` でスレッド間共有 |
| エンジンが見るエンコーディング | 被照合の実エンコーディングで Onigmo が動く | ASCII だけか UTF-8 の内容なら UTF-8 / ASCII。それ以外は被照合のコーデックで生バイトを照合する（§4）。コーデックが無いときと String パターンはバイト ↔ `U+00XX` の代理空間 |
| `$~` の格納 | MFP の `vm_svar` | 同じ設計を意図的に写す: LEP の `LFP_SVAR`、遅延確保の `[$~, $_]`、ブロック / lambda が `outer` を辿る。追加で `is_internal_builtin`（monoruby の Ruby 実装コアメソッド用。CRuby はそれらを C で書くので相当物が無い） |
| `Regexp#match?` の `MatchData` 回避 | あり（`rb_reg_match_p`） | あり（`match_pred`）。CRuby より広く `Array#grep` / `Enumerable#grep` も使う |
| `MatchData` オブジェクトの再利用 | `rb_reg_search0` が backref スロットの busy でない `MatchData` を再利用 | `gsub` + ブロックの走査だけは、取り出されていない `MatchData` を次の一致に使い回す（`walk_owned`）。ほかは**常に新規確保**。`SmallVec<[Span; 2]>` の inline 容量、コピー無しの CoW haystack スナップショットで緩和 |
| `onig_region` の再利用 | 照合ごとに再利用 | `scan` / `split` / `sub` / `gsub` / `slice!` などはスレッドごとのプールから借りる（`ScratchRegion`）。StringScanner のプリミティブも専用のスレッドローカル `Region` を使い回す。`captures_from_pos`（`Regexp#match` など）は照合ごとに `Region`（`SmallVec`、グループ 3 つまではスタック上）を作る。naraku は呼び出しごとに照合状態を管理する |
| リテラル接頭辞の最適探索 / `ONIG_OPTION_FIND_NOT_EMPTY` | 使う | 使わない。ブロックの呼び出しをまたぐ走査は手動。ブロックなしの走査は §3.7 の条件で `nk_match_iter` に照合状態を保持させる |
| `Regexp.timeout` | 強制（ReDoS 中断） | 同じ。naraku の割り込み点（`interrupt_check`）がスレッドローカルの deadline を見て、`Regexp::TimeoutError` を上げる |
| 照合の線形時間保証（match cache） | あり（3.2 以降）。`onig_check_linear_time` が分類 | naraku の memoization。CRuby より広く線形になる（再帰しない部分式呼び出し、先読み内の捕獲、入れ子の大きい有界反復も `Regexp.linear_time?` が true） |
| `Regexp#==` / `#hash` | `hash` はエンコーディングフラグを無視、`==` は無視しない | 同じ非対称を写す: `==` は `REGEXP_EQ_OPTION_MASK`（m / i / x）+ `declared_encoding`、`hash` はソース + マスクのみ |
| エラーメッセージ | Onigmo の文言 + `: /<source>/` | `pre_validate_regex` / `expand_unicode_braces` が CRuby の文言を手で再現し、naraku のエラー・警告コードは `naraku_regex/src/messages.rs` が Onigmo の文言に写す |
| Onigmo のバグ | そのまま | naraku の修正に従う（`naraku_regex/naraku/docs/en/spec/onigmo_bugs/`）。例: 後読みの制限が無い、`\K` を look-around 内で拒否、Windows-1252 などの 0x80–0x9F の印字可能文字（`String#inspect` も変わる）、`(?<a+>)` のような名前を受ける |
| Unicode の版 | 17.0 | naraku の 18.0（`Encoding::UNICODE_VERSION`、RbConfig も 18.0.0）。`String#upcase` などの大文字小文字表は従来どおり 17.0 |
| `String#index`（String needle） | `$~` を設定しない | 同じ（issue #721）。さらにエンジンにも入らない |
| `\k<name>` の重複名 | 最後に参加したグループ | 同じ（`get_group_members` 上で実装） |
| `Regexp#initialize` | private、再初期化は raise | private で常に raise: frozen リテラルは `FrozenError`、それ以外は `TypeError: already initialized regexp`。埋めるのは `allocate` の placeholder 経路だけ |

---

## 6. 現在の限界

1. C 拡張に渡す `regex_t` のキャッシュ（`ext.rs` の `CAPI_REGEX_CACHE`）は
   解放しない（拡張がポインタを保持し続けるため）。正規表現 JIT のコード領域
   （64 MB まで）も、パターンが解放されても回収しない。
2. `captures_from_pos` は照合ごとに `Region` を作る（グループが 4 つ以上なら
   ヒープを確保する）。
3. `$~` の死活解析が無いので `str =~ /x/` と `case … when /x/` は結果を
   使わなくても評価ごとに `MatchData` を確保する。
4. naraku の memoization が効かないパターン（後方参照、再帰する部分式
   呼び出し、不在演算子など）は `Regexp.linear_time?` が false を返す。
   それを縛るには `Regexp.timeout` を使う。

---

## 7. テストと関連文書

| 場所 | 内容 |
|---|---|
| `value/rvalue/regexp.rs` の `regex_cache_tests` | キャッシュの契約（Ruby だけのビットがキャッシュを分割しない、等） |
| `builtins/regexp/tests.rs` | `regexp_match_pred_does_not_set_special_vars`、`gsub_block_without_a_match_probes_first`、`regexp_hash_ignores_encoding`、`initialize` の raise |
| `builtins/string/tests.rs` の `gsub_many_matches_linear` | `splice_all` の線形性 |
| `tests/regexp_literal_first.rs`、`naraku_regex/src/tests.rs` の `searches_and_walks_agree_with_anchored_matches` | フォークのパッチが変えた経路（§1.1）の結果。CRuby と、また位置を 1 つずつ試した結果と比べる |
| `builtins/fiber.rs` / `builtins/thread.rs` の svar テスト | `root_svar` の分離 |
| [`../stack_frame.md`](../stack_frame.md) | `LFP_SVAR` スロットと LEP の所有規則 |
| [`../gc.md`](../gc.md) | `sp_match_regex` / `sp_match_haystack` の root |
| [`../bop_redefinition.md`](../bop_redefinition.md) | `Regexp#===` が表に無い理由の背景 |
| [`../lir.md`](../lir.md) / [`../arch_difference.md`](../arch_difference.md) | `ConcatRegexp` マクロ命令 |
| [`../threads.md`](../threads.md) / [`../refinements.md`](../refinements.md) | 実行コンテキストごとの `$~` / `$_`、LEP 走査の再利用 |
