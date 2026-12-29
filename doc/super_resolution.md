# super のメソッド名解決と呼び出し元 PC を用いた実装

`super` は「いま実行中のメソッドと**同じ名前**のメソッドを、祖先チェーンの
**現在位置より先**から探して呼ぶ」命令である。単純に見えるが、「同じ名前とは
どの名前か」「現在位置とはどこか」の 2 点が自明でなく、CRuby は両方をメソッド
エントリ(callable method entry)に持たせて解決している。monoruby はフレームに
メソッドエントリを持たない(FuncId しか持たない)ため、同じ情報を
**呼び出し元 PC(cont-frame スロット)から復元**する。本書はその機構を説明する。

対象ソース:

- `monoruby/src/codegen/runtime.rs` — `entered_by` / `entered_by_operator` /
  `method_position` / `super_target` / `find_super` / `defined_super` /
  `find_method`
- `monoruby/src/executor/invoke.rs` — `invoke_func` / `invoke_func_named` /
  `invoke_method_object_func`(`Executor::invoked_func`)
- `monoruby/src/value/rvalue/method.rs` — `MethodPlace`
- `monoruby/src/builtins/method.rs` — `resolve_super_entry`(`super_method`)
- `monoruby/src/globals/store/class.rs` — `SuperPosition` / `body_entry` /
  `find_method_position` / `method_position_at` / `first_method_position` /
  `super_method_from` / `super_method_entry` /
  `walk_super_positions` / `super_occurrences` / `check_super` /
  `check_super_from_any` / `definition_class` /
  `change_method_visibility_for_class`
- `monoruby/src/globals/store.rs` — `MethodTableEntry`
- `monoruby/src/codegen/jitgen/compile/method_call.rs` — JIT 側の
  ambiguous-super ガード

---

## 1. CRuby の意味論

CRuby では、メソッド呼び出しのたびに **callable method entry (cme)** が
フレームに紐付く。cme は以下を保持する:

| フィールド | 意味 | super での役割 |
|---|---|---|
| `called_id` | 呼び出しに使われた名前 | (直接は使わない) |
| `def->original_id` | 定義時の名前 | **super はこの名前で検索する** |
| `defined_class` | メソッドが見つかった ICLASS(チェーン上の位置) | **この位置の直後から検索を始める** |

この 2 つの情報がどう効くかを、問題になるケースごとに見る。

### 1.1 一つの本体が複数の名前を持つ場合(define_method)

```ruby
sub = Class.new(sup) do
  [:a, :b].each do |name|
    define_method(name) { super() }
  end
end
```

`define_method` は呼び出しごとに**独立したメソッドエントリ**を作る
(`original_id` はそれぞれ `:a` / `:b`)。ブロック本体は共有されていても、
`sub.new.a` の super は `:a` を、`sub.new.b` の super は `:b` を検索する。
つまり super の検索名は「本体に焼き付いた名前」ではなく
「**その呼び出しでディスパッチされたエントリの original_id**」である。

### 1.2 alias の場合

```ruby
class Alias3 < Alias2
  alias_method :name3, :name   # Alias2#name を :name3 として登録
end
Alias3.new.name3   # 中の super は :name で検索される
```

alias が作るエントリは `original_id = :name` を保持する。`name3` で呼ばれても
super は **元の定義名 `:name`** で検索する。さらに `defined_class` は
**元の定義位置(Alias2)** を指すため、super は Alias2 の直後
(= Alias1)から探し始める。alias を登録した Alias3 は位置として数えない。

alias の名前が元の名前と同じでも変わらない(#2593):

```ruby
class Alias3 < Alias2
  alias_method :name, :name    # Alias3 に :name のエントリができる
end
Alias3.new.name   # 中の super は Alias2 の上から。Alias2#name をもう一度は走らない
```

ffi gem の Ruby 側が `initialize` をこの形で alias しており、以前は
Alias3 のエントリを定義位置と数えて本体を 2 回走らせていた。alias が作る
エントリは「どのクラスの定義から作ったか」を持ち
(`MethodTableEntry::alias_of`、alias を作るときに
`Store::definition_class` で求める。alias の alias は元の定義のクラス)、
位置はそのクラスになる。そのクラスがあとで同じ名前を定義し直していても、
alias は古い本体を走らせ続け、super はそのクラスの上から始まる。

### 1.3 同じ本体がチェーンに複数回現れる場合

```ruby
class Base
  def self.whatever
    mod = Module.new do
      def a(ary); ary << "anon"; super; end
    end
    include mod
  end
  def a(ary); ary << "non-anon"; end
end
class Twice < Base
  whatever   # 匿名モジュール 1 個目
  whatever   # 2 個目(同じ `def a` バイトコードの再実行)
end
Twice.new.a([])  #=> ["anon", "anon", "non-anon"]
```

チェーンは `Twice → mod2 → mod1 → Base`。mod2#a の super は mod1#a
(**同じ本体!**)を呼び、mod1#a の super が Base#a を呼ぶ。CRuby では各
フレームの cme が異なる `defined_class`(mod2 の ICLASS / mod1 の ICLASS)を
持つため、同じ本体でも「チェーン上のどの出現か」を区別できる。

### 1.4 可視性の再宣言は「位置」ではない

```ruby
class C
  include A   # private def derp(msg)
  include B   # private def derp; super('...'); end
  public :derp
end
```

`public :derp` は C に **ZSUPER メソッドエントリ**(可視性だけを上書きする
委譲エントリ)を作る。これは定義ではないので、B#derp の super の起点は
あくまで B の位置であり、C を位置として数えて B 自身へ再入してはならない。

---

## 2. monoruby の表現とギャップ

monoruby のフレーム(LFP/CFP)が持つメソッド識別情報は **FuncId のみ**である。
`FuncInfo` には名前が 1 つ焼き付く(`FuncInfo::name()`)が、これは
「最初に登録されたときの名前」であり、上記 1.1〜1.3 の情報をすべて失う:

- define_method で複数名に登録された本体 → 名前は最初の 1 つだけ
- 同じ `def` バイトコードの再実行 → 同一 FuncId がチェーンの複数位置に登録
  され、フレームからはどの出現か分からない
- alias → FuncId は共有(エントリ側に `original_name` は残る)

一方、メソッドテーブル側(`MethodTableEntry`)には必要な情報が揃っている:

```rust
pub(crate) struct MethodTableEntry {
    owner: ClassId,
    func_id: Option<FuncId>,
    visibility: Visibility,
    is_basic_op: bool,
    original_name: IdentId,     // alias / define_method(Method) 経由の元定義名
    visibility_shadow: bool,    // `public :inherited` 型の可視性シャドウ
}
```

欠けているのは「**このフレームはどのエントリでディスパッチされたか**」という
動的情報だけである。これを呼び出し元 PC から復元する。

---

## 3. 呼び出し元 PC(cont-frame スロット)

### 3.1 スロットの位置と書き込み

すべての呼び出しで、callee フレームの **CFP+24**(`Cfp::caller_pc_slot`,
`executor/frame.rs`)に「呼び出し元の**コールサイト**のバイトコード PC」が
入る。書き込み経路は 3 つ:

1. **VM tier** — `push_cont_frame`(`arch/x86_64/vmgen/method_call.rs`):
   `subq rsp, 8; pushq r13; subq [rsp], 16`。ディスパッチ時の r13 は
   コールサイト + 16(send は 2 バイトコード単位 = 32 バイト)なので
   16 を引いてコールサイト先頭を保存する。aarch64 は最初からコールサイト PC を
   保存する。
2. **JIT tier**(#889) — cont-frame 16 バイト領域は cont モードの
   `FprSave` が予約済み(xmm 退避はその上に置かれる)なので、
   `AsmInst::ContFramePc` が `movq [rsp], pc`(a64: `str x10, [sp]`)を
   send / specialized send / yield / specialized yield の 4 箇所すべてで発行する。
3. **invoker / native 経路** — 書かれない(ゴミが残る)。読む側が必ず検証する。
   例外は二項演算子の汎用ヘルパー(`cmp_eq_values`, `add_values`, …)が演算子の
   ためにメソッドを呼ぶ場合で、`Executor::at_site` 経由の呼び出しは
   `Invokers::method_at_site` が**演算子の** PC(VM / JIT がヘルパー呼び出し前に
   `Executor::site_pc` へ書いたもの)を cont-frame として積む。send 系の
   オペコードではないので `entered_by` は `None` のままだが、`Kernel#caller` と
   バックトレースは演算子の行を読める(#1982)。`super` の解決は、この PC から
   `entered_by_operator` で演算子のコールサイト(名前は `-` や `-@`)を読む
   (#3094)。

### 3.2 読み出しと検証

読み手(`Kernel#caller` と本機構)は共通のパターンで検証する
(`runtime.rs::entered_by`):

```
slot != 0 かつ slot % 8 == 0
→ BytecodePtr として解釈
→ 呼び出し元フレーム(cfp.prev())の iseq の範囲内か(contains_pc)
→ その位置のオペコードが send 系か
```

send 系オペコード(`bytecodegen/encode.rs`):

| opcode | 命令 |
|---|---|
| 30 / 31 | メソッド呼び出し(simple / generic) |
| 32 / 33 | **super** |
| 34 / 35 | yield |

30〜33 の第 1 ワード下位 32 ビットが **CallSiteId** であり、
`CallSiteInfo::name` から「**呼び出しに使われた名前**」が得られる。
検証に失敗した場合(invoker 境界など)は `None` を返し、後述の
フォールバックに落ちる。

---

## 4. 解決アルゴリズム(`super_target`)

ほとんどのメソッドでは、本体の FuncId とレシーバのクラスだけで super の行き先が
決まる(`check_super`、結果はキャッシュできる)。決まらないのは次の 3 種類で、
このときだけ「**フレームがどのエントリからディスパッチされたか**」を求める
(`runtime.rs::method_position`):

- `define_method` の本体(1.1。どの名前で呼ばれたかで変わる)
- チェーンに 2 回以上現れる本体(1.3。どの出現かで変わる)
- `define_method(name, unbound_method)` などで別の名前でも登録された `def`
  (#3098)。登録先のクラスも位置になるので、1.3 と同じく出現が 2 つある。
  本体の別名は `FuncExt::other_names` にあり、`super_occurrences` はそれらの
  名前での出現も数える

`method_position` の答えは CRuby の cme の 2 つのフィールドにあたる:

```rust
struct MethodPosition {
    name: IdentId,          // エントリの original_name = super の検索名
    module: Option<Module>, // エントリのチェーン上の位置 = 検索の起点
}
```

位置まで分かれば、super の行き先は「`module` の直後から `name` を引く」
(`super_method_from`)だけである。同じ本体が見つかっても(1.3)それが正解なので、
特別扱いは要らない。

### 4.1 エントリの求め方

1. メソッドフレームを特定する。ブロック内の super は外側メソッドに属するため、
   `lfp.outermost()`(proc-method 境界で停止する外側連鎖)でメソッド LFP を
   求め、その LFP を実行している CFP まで下る。ブロックが Fiber で動いていて
   そこに無ければ、resume した側の Fiber へ辿る(#3113)。メソッドがもう
   return したか別スレッドで動いているときはフレームが無いので、フレームに
   記録しておいたエントリ(4.4)を使う。`super` の先がフレームによらない本体
   (`super_is_static`)では記録せず、最初の出現とする。
2. そのフレームが何によって入られたかを `entered_by` で復号する:
   - **通常 send(opcode 30/31)**: CallSiteId → `CallSiteInfo::name` =
     **呼ばれた名前**。レシーバクラスのチェーンを先頭から引き、最初に当たった
     エントリ(`find_method_position`)。JIT は `send(:name, ..)` を対象への
     直接の呼び出しに変えるので、`send` のコールサイトからは送られた名前を読む
     (`called_name`)。`Method#call` / `===` / `[]` も同様で、レシーバの
     Method オブジェクトから名前と位置を読む(`called_method_object`)。
     `send` や `Method#call` かどうかはコールサイトの名前の綴りではなく、その名前を
     レシーバで引いた FuncId で決める(`Store::is_object_send`、
     `is_method_object_call`)。別名で呼ばれることも、クラスが自分の `send` を
     持つこともあるからである(#3183)。
   - **super(32/33)**: 呼び出し元フレームの `MethodPosition` を再帰的に求め、
     その位置の直後から同じ名前を引いて当たったエントリ。1.3 の連鎖も、別の本体を
     挟む連鎖(`X(mod3) → Y(mod2) → X(mod1)`)も、これで正しい位置になる。
   - **それ以外**: `Executor::invoked_func` がこのフレームのものなら(次項)、
     記録された位置、名前、FuncId のうち分かるもので引く。そうでなく PC が
     演算子の命令なら(`entered_by_operator`)、演算子の名前で send と同じに
     引く。どちらでもなければ invoker が `def` を呼んだと見て、その FuncId の
     最初の出現(`first_method_position`)とする。
3. 見つけたエントリが**本当にこのフレームの本体へディスパッチするか**を
   `body_entry` で検証する:
   - `entry.func_id == 実行中 FuncId`、または
   - エントリが proc-method ラッパー(`FuncKind::Proc`)で
     `proc.func_id() == 実行中 FuncId`
     (define_method はラッパー FuncId を登録するが、実行フレームには
     ブロック本体の FuncId が乗るため)。

   `visibility_shadow` エントリは読み飛ばす(1.4)。owner 登録の有無では判定
   できない(同じクラスへの `alias_method` が owner を汚染するため)。
   alias のエントリなら、位置は alias を書いたクラスではなく作り元のクラス
   (`alias_of`、1.2)である。

### 4.2 `Executor::invoked_func`

invoker(`send` / `Method#call` / Rust 側の `invoke_method_*`)で入ったフレームは
コールサイト PC を持たない。そこで invoker 側が「いまどの FuncId を、どの CFP から
ディスパッチしているか」を退避・復元付きで記録する(`InvokedFunc`)。経路ごとに
分かることが違う:

- 名前による一般の呼び出し(`invoke_func_named`。`send`、`invoke_method_*`)は
  **呼んだ名前**も記録する。
- `define_method` のラッパーは、`invoke_func` が(まだ記録がなければ)FuncId だけを
  記録する。1 つの define_method に 1 つあるので、エントリがそのまま決まる。
  `"#{obj}"` の `to_s`、`coerce`、`&:sym`、ネイティブメソッドからのコールバック
  など、すべての経路が `invoke_func` を通る。
- Method オブジェクトの呼び出し(`invoke_method_object_func`)は、名前に加えて
  **見つかった位置**(`MethodPlace`)を記録する。その名前でレシーバのクラスから
  引いたものとは限らない(`super_method`、`bind_call`)。

`MethodPlace` は「レシーバのクラスの祖先チェーンで、クラスまたはモジュール
`owner` の `nth` 番目の出現」である。同じモジュールはチェーンに 2 回入り得る
(クラスに `prepend`、スーパークラスに `include`)ので `owner` だけでは足りない。
Method / UnboundMethod が持ち、`super_method` はそこから 1 つ先のエントリと
位置を求める(`super_method_entry`)。`bind` / `bind_call` は、CRuby と同じく
最初の出現とする。

メソッドの中からさらに invoker を通ると(`Thread.new` の `initialize` など)、
記録は上書きされる。退避した記録へは `InvokedFunc::outer` で辿れるので、
`Executor::invoked_func` は内側から順に見ていく。

記録した CFP が、フレームの 1 つ下の CFP と一致すれば、そのディスパッチがこの
フレームに入ったものである。ラッパーの `proc.func_id()` が実行中の本体と一致する
ことも確かめるので、古い記録が残っていても誤用されない。

### 4.3 エントリが分からない場合(`check_super_from_any`)

チェーンを歩き(`walk_super_positions`)、名前が実行中本体へディスパッチする
モジュールを `body_entry` で探し、その直後から引く。見つかったものが同じ FuncId
なら次の出現まで歩き続ける(前進を保証するが、正しいホップを飛ばすことがある)。

名前ベースの位置が 1 つも見つからない場合(stale な可視性シャドウが
差し替え済みの旧本体をディスパッチした場合など)は、#890 以前の
**owner 登録ベースの走査**にフォールバックし、それも失敗したら
レシーバクラスからの直接検索(UnboundMethod#bind 対応)を試す。

### 4.4 メソッドより長く生きるブロック(#3120)

返された Proc、`Thread.new { super() }`、メソッドの外で再開される Fiber や
Enumerator、`Binding#eval` では、`super` の時点でメソッドのフレームが
マシンスタックに無く、4.1 の復元ができない。CRuby は cme を環境(ep)に
置くので困らない。

そこで、Proc / lambda / Binding を作ってフレームをヒープへ移すとき
(`generate_proc_inner` / `generate_lambda` / `generate_binding`)に、まだ
スタックにあるうちにエントリを求め、メソッドのフレームに記録する
(`runtime::record_super_position`)。記録先は `LFP_SVAR` のコンテナの 4 番目
(`[$~, $_, ScopeWord, [名前, モジュール, refinement], 呼ばれた名前]`、
`Lfp::super_entry`)で、フレームの配置は変わらない。`method_position` は記録が
あればそれを答える。

記録するのは、本体とレシーバからエントリが一つに決まらないときだけである
(`runtime::entry_is_certain` でないとき)。`__method__` も同じエントリの元の
名前を答えるので、同じ記録を使う。

- ほとんどの本体は、一つのクラス(モジュールではない)だけのメソッドで、名前も
  一つである。クラスは祖先チェーンに一度しか現れないので、レシーバを見なくても
  決まる。メソッド表に登録するときに FuncId ごとに付ける印
  (`ISeqInfo::entries`、`Store::note_method_entry`)で判定する。
- モジュールのメソッドや、複数のクラスに入った `def` は、レシーバのチェーンでの
  出現を数える。答えは (クラスバージョン, クラス) ごとに iseq に覚えておく
  (`ISeqInfo::certain_entry`)。
- 一つの Proc が複数の名前のメソッドになっているとき
  (`FuncInfo::has_several_proc_methods`)は、必ず記録する。

`__callee__` が答えるのはエントリの名前ではなく**呼ばれた名前**なので、別に記録する
(#3218)。呼ばれた名前がメソッド自身の名前と違うときだけ、コンテナの 5 番目に置く
(`runtime::record_callee_name`、`Lfp::callee_name`)。調べるのは、自分の名前と違う名前で
メソッド表に登録されたことのある本体だけである(`ISeqInfo::has_other_name`)。

ブロックに `super` や `__method__` が書かれているかどうかは見ない。`Proc#binding`、
`instance_eval`、別名の `eval` や `binding` で、後から持ち込めるからである
(#3184)。呼び出しの名前からは判定できない。

---

## 5. キャッシュとの整合

super の解決結果はコールサイトのインラインキャッシュに
(レシーバクラス, FuncId) で刻まれるが、上記のとおり super の正解は
**フレーム依存**になり得る(同一コールサイト・同一レシーバクラスでも、
呼び名や出現位置で行き先が変わる)。そのため:

- **VM**: `find_super` が cacheable フラグを返す。
  `!is_block_style && !is_proc_method_body && super_occurrences(...) <= 1` の
  ときだけキャッシュ可。`is_proc_method_body` を見るのが必須である:
  `define_method` は本体を(厳密 arity のために)method-style にするので
  `is_block_style` では捕まらず、これを落とすと最初の呼び名の解決結果が
  サイトに焼き付き、以降どの名前で呼んでも同じ親が呼ばれる(#1346)。
  JIT 側の ambiguous-super ガードは元から同じ条件を見ており、VM が
  キャッシュしないことを前提にしている。
  不可なら `find_method` はキャッシュタグに **ClassId 0** を返す
  (`ClassId` は `NonZeroU32` なので実クラスと一致せず、そのサイトは
  毎回スローパスで再解決される)。
- **JIT**(`jitgen/compile/method_call.rs`): コンパイル時に同じ条件
  (mother FuncId が block-style、または出現数 > 1)を検出したら、その
  super サイトは **plain-deopt**(VM 実行)にする。`Recompile` にすると
  VM がキャッシュを温めない(タグ 0)ため再コンパイルが収束しない。
- コンパイル時/キャッシュ更新用の `check_super`(3 引数版)は、出現数 > 1
  なら `None` を返して辞退する。

同じ Proc は、メソッドにした後も Proc として直接呼べる(#3154)。その
フレームはブロックのフレームで、`super` は書かれた場所のメソッドのもの、
メソッドの外なら `super called outside of method` になる。区別は次のように付く:

- **フレーム**: `LFP_META` の `is_proc_method` ビット。関数の `Meta` には無く、
  メソッドとして入る側(`FuncKind::Proc` のラッパーと、ラッパーを通らない JIT の
  直接呼び出し。`Meta::as_proc_method`)が付ける。
- **関数**: `FuncInfo::is_proc_method_body`。「メソッドのフレームで走ることが
  ある」という静的な印で、キャッシュとコンパイルの可否にだけ使う。本体か、
  それを囲むブロックにこの印があれば(`Store::in_proc_method_body`)、一つの
  `super` サイトが両方の答えを持ち得るので、VM はキャッシュせず、JIT は
  plain-deopt にする。
- 印が付く前にブロックとしてコンパイルされていた本体は、外側のメソッドの
  `super` を焼き付けている。`Store::set_proc_method_body` が印を付けるときに
  その本体と内側のブロックのコードを捨てる。

`defined?(super)` (`defined_super`) も同じ `super_target` を使い、実行時
セマンティクスと一致させている(refinement なしで引くところだけが違う)。
祖先をたどるのは最初の 1 回で、本体が `super_is_static` なら答えは
`ISeqInfo::certain_entry` に残る(#3219)。

JIT は、上の ambiguous-super ガードと同じ条件
(`JitContext::super_is_ambiguous`)に当たらなければ、答えを定数に畳む
(`fold_defined_super`)。クラスバージョンのガードの下に置き、`super` サイトと
同じ形の `InlineCacheEntry` を記録する。違いは「`super` がない」も記録する
(`func_id: None`)ことで、`check_super` は出現数が 2 以上のときも `None` を
返すから、再確認(`Store::resolution_holds`)では出現数も見る。

### 5.1 refinement(#3111)

`super` もメソッド呼び出しと同じく、**`super` が書かれたスコープ**で有効な
refinement を見る。検索は `search_method_from` に refinement の集合を渡すだけで、
各位置の直前でその位置のクラスの refinement を調べる。集合は VM では
`Executor::site_refinements`、JIT では `JitStackFrame::refinements` で、
JIT のものは `InlineCacheEntry::refinements` に記録され、クラスバージョンの
修復時に同じ集合で再確認される。集合はサイトごとに決まるので、インライン
キャッシュの条件(§5 の `cacheable`)は変わらない。

refinement のメソッドの中の `super` は「その refinement が隠したメソッド」を
指す。チェーン上の位置は `SuperPosition`(モジュールと、そこを refine する
refinement)で表し、検索は次のモジュールではなく**同じモジュール**から始める
(`SuperPosition::search_start`)。その位置の refinement のうち、自分とそれより
先に調べられるものは飛ばす。

- クラス本体が prepend を持つ場合、チェーンにはそのクラスが 2 回現れる
  (先頭と origin)。refinement は先頭の直前だけにある
  (`takes_refinements`)。prepend されたモジュールの `super` が refinement に
  戻ることはない。
- 本体が refinement にあるかどうかは、FuncId の owner に refinement が
  含まれるかで分かる(`is_in_refinement`)。refinement を使わないプログラムでは
  `RefinementTable::is_active` の 1 回の検査で終わる。
- `defined?(super)` は、refinement だけが定義するメソッドを数えない(CRuby と
  同じ)。
- C 拡張の `rb_call_super` は refinement を見ない。

CRuby と意図的に変えた点が 2 つある。どちらも CRuby が位置を失う場合である。

- **モジュールの refinement**: refine されたモジュールのメソッドを refinement の
  `super` から呼ぶと、CRuby ではその中の `super` が「スーパーメソッドなし」に
  なる。monoruby はレシーバのチェーンの続きを検索する。
- **`super_method`**: refinement のメソッドの `super_method` は、CRuby では
  自分自身を返し続ける。monoruby は隠されたメソッドを返す。

---

## 6. 既知の限界

- **可視性シャドウの staleness**: `public :derp` はシャドウエントリに
  継承先の FuncId をコピーするため、その後に継承元が再定義されると
  シャドウが旧本体をディスパッチする(CRuby の ZSUPER エントリは委譲なので
  この問題がない)。可視性を再宣言すればスーパークラス解決で再同期される。
  super 解決側は owner-walk フォールバックで旧本体からでも前進できる。

## 7. 関連 PR

- #887 — VM tier がコールサイト PC を cont-frame スロットに保存、
  `Kernel#caller` の行番号解決
- #888 — specialized JIT 呼び出しの lazy 解決(#889 で置換)
- #889 — JIT/specialized 呼び出しも eager にコールサイト PC を保存
  (`AsmInst::ContFramePc`)
- #890 — 本書の super 解決機構
