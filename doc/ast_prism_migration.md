# ruruby 由来の AST を prism の形へ寄せる段階計画

**Kind: plan.** まだ終わっていない作業の提案。現在のコードの説明ではない。

## 背景

パーサはすでに prism（`ruby-prism`）だが、`parser/prism_backend.rs`(と `prism_backend/`)は prism の木を
ruruby-parse 時代の AST（`ast/node.rs` の `NodeKind`）へ組み直している。bytecodegen は
この AST だけを読む。組み直しの多くは「ruruby がこう作っていたから」という理由だけで残っており、

- prism がすでに区別している情報を一度つぶし、bytecodegen が文字列や形から推測し直す
  （例: `alias :$a :$b` をグローバル変数の alias と取り違えていた）
- prism_backend が 8,000 行を超え、変換規則が散らばっている

という二つの負担になっている。

最終目標は **bytecodegen が prism のノードを直接読む** こと。`ast/deferred.rs` が
prism の木を生かしたまま持つ仕組みはすでにあるので、それを広げていく。ただし一度に
置き換えると挙動の差を追えないため、ノードの種類ごとに段階を切る。

## 進め方の約束

- 1 段 = 1 PR。各段で `cargo test -p monoruby` の失敗集合が段の前後で変わらないことを確かめる。
- 段ごとに、その形を固定する回帰テストを `bytecodegen` 側に足す。
- AST の形を変える段では、prism_backend の「ruruby に合わせる」コメントを同時に消す。
  コメントが残っている箇所 = 未移行の箇所、として数えられるようにする。

## 段階

### 第 1 段（実施済み）: alias / undef

- `InterporatedString` を `InterpolatedString` に改名。
- `alias $new $old` を `NodeKind::AliasGlobalVar(String, String)` として独立させた。
  `AliasMethod` は常にメソッド alias になり、`$` で始まるシンボルによる誤判定がなくなった。
- `undef a, b, c` を `NodeKind::UndefMethod(Vec<Node>)` 一つにまとめた（以前は
  1 名ずつの `CompStmt`、空なら `Nil`）。

### 第 2 段（実施済み）: 番号付き参照と後方参照

- prism の `NumberedReferenceReadNode` / `BackReferenceReadNode` に合わせて
  `NodeKind::NthRef(Option<u32>)`（`$1`, `$2`, ...）と `NodeKind::BackRef(char)`
  （`$&`, `` $` ``, `$'`, `$+`）を作った。以前はどちらも `GlobalVar("$1")` の文字列だった。
  `None` は捕獲グループの番号として大きすぎる参照で、常に `nil` を読む。
- `$~` は prism でも通常のグローバル変数（`GlobalVariableReadNode`）なので `GlobalVar` のまま。
- bytecodegen は今のところ、これらを従来と同じ名前の `LoadGvar` / `DefinedGvar` に落とす。
  実行時は `$1`〜`$9` などをフック付きのグローバル変数として名前で引いている。
  専用命令にして実行時の名前引きをなくすのは、x86_64 と aarch64 の両方の
  VM と JIT に手を入れる別の作業として残す。

### 第 3 段: 文字列・シンボル系

- prism の `InterpolatedSymbolNode` に対応するノードを作る（今は文字列化して `to_sym` 相当）。
- `` `cmd` `` / `%x{}` の `Command(String)` 包みを、prism の `XStringNode` に合わせた形にする。
- 正規表現フラグ `o` の扱いを prism のフラグから直接読む。

### 第 4 段: 定数パスとクラス本体

- `Const { toplevel, parent, prefix, name }` の平坦化をやめ、prism の
  `ConstantPathNode` の入れ子に合わせる。
- クラス／モジュール本体を `Begin` で包む約束（ruruby の envelope）をやめる。
- `StatementsNode` を「1 文なら中身そのもの」に縮める compact-body 規則を、
  bytecodegen 側の都合が本当にあるところだけに残す。

### 第 5 段: 呼び出しと引数

- 末尾のキーワード引数を `Hash` に割る処理をやめ、prism の `KeywordHashNode` を
  そのまま持つ。
- `a[i]` の `Index` ノード、`&blk` / `...` の扱いを prism の `CallNode` の形に合わせる。
- この段は JIT の引数処理（`doc/arg_forwarding_jit.md`）と関わるので、
  命令数ベンチで差がないことも確かめる。

### 第 6 段: 多重代入と制御構造

- 左辺の平坦化（`MultiTargetNode` を `Splat` 列にする処理）をやめ、入れ子のまま持つ。
- `unless` を `If` に反転して表す処理、`for` 本体の `BlockInfo` 化を見直す。

### 第 7 段: メソッド定義・ブロック・ローカル変数表

- `def` / lambda / ブロックの形を prism の `DefNode` / `BlockNode` に合わせる。
- `LvarCollector` が ruruby と同じ順にローカル変数を並べる規則を、prism の
  `locals` の順に置き換える（フレーム配置に影響するので最後に回す）。

### 第 8 段: bytecodegen が prism を直接読む

ここまでで `NodeKind` はほぼ prism のノードと一対一になる。残る変換層を外し、
`deferred.rs` の仕組みをメソッド本体以外にも広げて、bytecodegen が prism の木を直接走る。
`ast/node.rs` と prism_backend の大部分はこの段で消える。

## 段の順序の理由

外から見える形が小さく、bytecodegen の参照箇所が少ないものから始める。
ローカル変数の並び順はフレームの配置と JIT の前提に直結するため、
他の段で回帰テストが十分に揃ってから触る。
