# CRuby 互換 C API（`monoruby_capi/`）

CRuby 向けに書かれた C 拡張を、**ソースのまま** monoruby 用にビルドして
`require` できるようにする層。`doc/native_extension_loading.md` §4 の段階 5
（「必要なら A を `mr_*` の上に積む」）にあたる。

---

## 1. 使い方

```sh
root=~/.monoruby/v<version>      # globals::install_root()
cc -shared -fPIC -I "$root/include" -o foo.so foo.c "$root/capi/capi.c"
monoruby -I . -e 'require "foo"; ...'
```

- `include/` に `ruby.h`、`ruby/{ruby,intern,encoding,thread,version,…}.h`
  と、その土台の `monoruby_ext.h` が入る（`build.rs` が
  `monoruby_capi/include` と `monoruby_ext_sys/include` から置く）。
- `capi/capi.c` が `rb_*` の実装。**拡張ごとに静的にリンクする**（§3.1）。
- できた `.so` は `$LOAD_PATH` 上の普通の `require "foo"` / `require "x/foo"`
  で読める。初期化関数は CRuby と同じ `void Init_foo(void)`。
- CRuby 用にビルド済みの `.so` は読めない（§2）。読もうとすると
  `LoadError`（「monoruby's C API headers でビルドせよ」）になる。

`extconf.rb` のある拡張は CRuby と同じ手順でビルドできる（§3.10）:

```sh
monoruby extconf.rb && make          # RbConfig が $root/include と
                                     # $root/capi/libmonoruby_capi.a を指す
monoruby "$root/bin/gem" install foo # C 拡張付き gem も同じ経路でビルド
```

`gem install` したものは monoruby 専用の gem home
（`~/.monoruby/gems/<api version>`、`Gem.default_dir`）に入る。

## 2. 互換の範囲: API 互換、ABI 非互換

拡張の中の `VALUE` は **CRuby のビット列**（64-bit、flonum あり）で、
monoruby の `Value`（`value.rs`）とは層（`capi.c`）が境界で相互変換する
（段階 8、§3.15）。

| | CRuby = 拡張内の `VALUE` | monoruby の `Value` | 変換 |
|---|---|---|---|
| `Qfalse` / `Qnil` / `Qtrue` / `Qundef` | 0x00 / 0x04 / 0x14 / 0x24 | 0x14 / 0x04 / 0x1c / 0x00 | 表引き（nil は同じビット、CRuby の true が monoruby の false） |
| Fixnum | `(i << 1) \| 1` | 同じ | なし |
| Flonum | `rotl(bits, 3) & ~1 \| 2`、下位 2 bit = `10` | 同じ（回転も同じ） | なし |
| Static Symbol | `(id << 8) \| 0x0c` | `(id << 32) \| 0x0c` | シフト |
| ヒープ | 8 バイト境界のポインタ | 同じ | なし |
| `ID` | `uintptr_t` | `uintptr_t`（中身は `IdentId`） | なし |

即値はヘッダのマクロに焼き込まれるので、CRuby のヘッダでビルドした
`.so` はそれでも動かない（`rb_*` の実体が libruby ではなく層だから）。
必ず再コンパイルする。

拡張から見える CRuby との差:

- オブジェクトレイアウトのマクロ（`RSTRING_PTR`、`RARRAY_LEN`、`RBASIC`
  …）は関数。`RBasic` / `RString` 構造体は無い。`RARRAY_PTR` /
  `RARRAY_CONST_PTR` は要素を変換した**コピー**を指し（§3.15）、読み取り
  専用（書くときは `rb_ary_store` / `RARRAY_ASET`）。
- write barrier（`RB_OBJ_WRITE` 等）は代入だけ。C の構造体に `VALUE` を
  持てるのは TypedData（`ObjTy::NATIVE`）だけで、NATIVE は old 世代に
  昇格しない（`RValue::is_promotable`）ので、minor GC でも毎回 `dmark`
  が走る。

## 3. 設計

### 3.1 シムは拡張に静的リンクする

`rb_*` の実体は C で書いた `capi.c` で、各拡張の `.so` に一緒にリンク
される。monoruby 本体は `rb_*` を一切 export しない。

- `rb_raise` は longjmp、`rb_funcall(recv, mid, n, ...)` は可変長引数で、
  どちらも Rust では素直に書けない（`setjmp` は Rust から呼べず、可変長の
  定義は nightly 機能）。C で書くのが自然。
- 本体から `--export-dynamic` で出す案は、テストバイナリを含む全バイナリの
  シンボル表を膨らませ、`rb_*` の ABI をコアに固定する。静的リンクなら
  `.so` は自己完結し、`monoruby_ext.h` の表（`MrApi`）だけが境界になる
  （`native_extension_loading.md` §4.3 の「拡張は monoruby をリンクしない」
  をそのまま守る）。
- 判別: ローダは `dlsym(handle, "monoruby_capi_init")` があれば C API 拡張
  とみなし、`monoruby_capi_init(ctx, Init_foo)` を呼ぶ（`ext.rs`
  `load_capi_extension`）。`$LOAD_PATH` 上で見つかった `.so` は
  `ext::is_capi_extension` がファイルのシンボル表（ELF の `.dynsym`、
  Mach-O の `LC_SYMTAB`）に `monoruby_capi_init` があるかで判定し、開かない
  （§3.18。`dlopen` で試すと、`libruby.so` をリンクした CRuby 用の `.so` は
  開けてしまい、その依存ライブラリがプロセスに残る）。

### 3.2 フレームと例外

`capi.c` はスレッドごとに「現在のフレーム」`capi_cur` を持つ:
`MrContext*`、渡されたブロック、`jmp_buf`、外側のフレーム。

- Ruby → C の入口（`capi_dispatch`、`monoruby_capi_init`）と `rb_protect`
  がフレームを積み、`setjmp` する。
- API 呼び出しが失敗すると（`MR_UNDEF` が返る / `-1` が返る）、エラーは
  インタプリタ側に保留されたまま `capi_unwind` が一番内側のフレームへ
  `longjmp` する。越えるのは**拡張自身の C フレームだけ**で、Rust / JIT の
  フレームは一切越えない（`native_extension_loading.md` §4.3 規則 2）。
  `capi_dispatch` は `MR_UNDEF` を返し、保留中のエラーがそのまま Ruby の
  例外になる。
- `rb_protect` はエラーを `error_take` で例外オブジェクトとして取り出し
  `rb_errinfo` に置く（置き場所はインタプリタ、§3.37）。`rb_jump_tag` /
  `rb_ensure` / `rb_rescue2` はこの上。
  `error_take` は `rescue` 節と同じキャッチ地点で、`Executor::take_ex_obj`
  で取り出す: `raise x` なら `x` そのもの（ivar もそのまま）、インタプリタ
  が上げた例外なら `NameError#name` / `KeyError#key` / `LoadError#path`
  などを持つオブジェクト。backtrace はその前に拡張のメソッドのフレームと
  呼び出し元を足して完全にする（オブジェクトの backtrace は一度付くと
  再送出で変わらないので、ここが最後の機会）。
  block からの `return` / `break` / `throw` などクラスを持たない大域脱出は、
  `error_take` が種類ごと `Exception` のオブジェクトに包んで返し、
  `raise_exception`（`rb_jump_tag`）がそれを元の脱出に戻す
  （psych の `Psych.parse` が block 内の `return` で抜ける）。
- `@` で始まらない名前の ivar（`rb_iv_set(obj, "-aggregators", ...)`、
  CRuby の隠し ivar）は `/` を前に付けたコア側の隠し ivar になり、
  `#instance_variables` や inspect には出ない。
- Ruby を呼ぶ API（`rb_funcall`、`rb_yield`、`rb_proc_call`、
  `rb_thread_call_without_gvl`）は戻ったあと `capi_cur` を呼ぶ前の値に戻す。
  入れ子の呼び出しが外側のフレームを壊さないための保存・復元。

### 3.3 GC: 呼び出し中は全部生かす

CRuby は C スタックを保守的に走査するので、拡張はローカル変数の `VALUE`
を気にせず `rb_funcall` を挟める。monoruby の GC は precise なので、層が
C に渡す**ヒープ上の `VALUE` はすべて temp stack に積む**（`root()`）。
temp stack はメソッド呼び出し（と `Init_`）が戻ったときにインタプリタが
切り詰める。TruffleRuby の `ExtensionCallStack` と同じ考え方である。

新しく作った値だけでなく、**ほかのオブジェクトから読み出した値も積む**:
`rb_ary_entry`（`RARRAY_AREF`）、`RARRAY_CONST_PTR` のコピーの要素、
`rb_gv_get`、`rb_backref_get`、`rb_lastline_get`。読んだあと元の場所から
外れても（`rb_ary_clear`、`rb_gv_set`、次のマッチ）C が持っている間は
生きていなければならない（CRuby では C スタックの走査が守る。#2085）。
`RARRAY_CONST_PTR` は前回のコピーと同じ位置に同じ値がある要素は積み直さ
ない（その呼び出しの temp stack に既にある）ので、変わらない Array の
ポインタをループで取り直しても temp stack は伸びない。
`rb_errinfo` は呼び出しをまたいで残るので、temp stack ではなく
インタプリタが持つ（ABI の `errinfo_set`、§3.37）。

呼び出しを越えて C のグローバル変数に持つ値は CRuby と同じく
`rb_gc_register_address` / `rb_global_variable`（アドレスを毎回読む新しい
ABI 項目 `gc_register_address`）か `rb_gc_register_mark_object`（pin）。

代償: 1 回の呼び出しの中で大量に値を作るループは、戻るまで全部生かす。

### 3.4 メソッド

`rb_define_method(klass, name, func, argc)` は `capi_method { func, arity }`
を確保し、新しい ABI 項目 `define_method_data` で「`capi_dispatch` +
そのポインタ」として登録する。`capi_dispatch` が arity（-2、-1、0〜15）に
応じて CRuby の呼び出し規約で `func` を呼ぶ。引数個数のチェックは固定
arity ならコア側の builtin と同じ。

`rb_define_attr` は Ruby の `attr_reader` / `attr_writer` を呼んだあと
`public` にする（C から呼ぶと require された場所の既定の可視性、
トップレベルなら private を拾うため）。

### 3.5 文字列

`RSTRING_PTR` は新しい ABI 項目 `str_cptr` を呼ぶ: 共有中なら切り離し、
長さの直後（予備容量）に NUL を置き、code range のキャッシュを捨てて、
String 自身のバッファを返す。書き込み可能で、`rb_str_new(NULL, n)` して
`RSTRING_PTR` に書く CRuby の定石がそのまま動く。String は動かない
（non-moving）ので、リサイズされるか回収されるまで有効。
`rb_str_resize` / `rb_str_set_len` は `str_resize`、`rb_str_cat` は `str_cat`。

### 3.6 そのほか

- `ID` は `IdentId`。`rb_id2name` は ID ごとに一度だけ複製した C 文字列を
  返す（プロセスの寿命の間有効）。
- `rb_cObject` などのグローバル変数は `monoruby_capi_init` が定数参照で
  埋める。拡張の `static` は 1 プロセスに 1 つなので、テストハーネスの
  ように 1 プロセスで複数のインタプリタを作ると後のものが勝つ（`Init_`
  はインタプリタごとに走る）。ネイティブ拡張全般の既知の制約
  （`native_extension_loading.md` §6.2）。
- `rb_encoding` は名前ごとの小さな記録。添字は CRuby と同じく
  `Encoding.list` での位置（0/1/2 が ASCII-8BIT / UTF-8 / US-ASCII、
  以下 `RUBY_ENCINDEX_*` の順）。`Encoding.list` 自体を CRuby 4.0 の
  順序で返す（`builtins/encoding.rs` の `CRUBY_ENCODING_ORDER`）ので、
  拡張が見る番号は CRuby と一致する。層は最初に出会ったときに
  `Encoding.list.index` で添字を求めて記録する。
- `rb_define_dummy_encoding` / `rb_enc_alias` は ABI の
  `enc_define_dummy` / `enc_alias`。ダミーは CRuby と同じく ASCII-8BIT の
  複製に dummy 印を付けたもので、`Encoding::Other` の静的な表の後ろの
  ペイロード（プロセス共通の名前表、`string.rs` の
  `DYNAMIC_DUMMY_NAMES`）を割り当て、`Encoding.list` の末尾に足して
  定数も作る。257 個目は `EncodingError`（"too many encoding (> 256)"）。
  別名は `Encoding.find` / `aliases` / `name_list` / `#names` に現れる。
- `rb_enc_associate` 系は Regexp にも効く（Ruby 4.0 の挙動。凍結した
  Regexp は FrozenError）: `Regexp#encoding` の答えだけが変わり、
  パターンはコンパイルし直さない（CRuby の `ENCODING_SET` と同じ）。
- `rb_thread_call_without_gvl` は `call_blocking_ubf`（GVL を外して、呼んだ
  カーネルスレッド上で実行）。
  ubf は呼び出しの間 `ThreadInner::blocking_ubf` に記録され、そのスレッドへの
  `Thread#wakeup` / `#raise` / `#kill`（`interrupt_blocking`）と、main が
  ブロック中のシグナル（ポーリング点でそれを見たスレッドが呼ぶ）で 1 回だけ
  GVL を持ったまま呼ばれる（CRuby の `rb_threadptr_interrupt` と同じ）。
  `RUBY_UBF_IO` は関数なしで、割り込みの `SIGVTALRM` がシステムコールを
  `EINTR` で切る。
  fixture は `tests/capi/capi_nogvl.c`。
- 多くの関数は組み込みメソッドを起動するだけの薄い実装。CRuby が
  メソッド呼び出しなしで処理するものは ABI の `call_builtin` で組み込みを
  直接起動し（§4）、CRuby もメソッドを呼ぶものだけ `rb_funcall` を使う。
  ホットなものは専用の ABI 項目を持つ。

### 3.7 Data / TypedData と alloc 関数（段階 2）

`Data` / `TypedData` のオブジェクトは本体のネイティブオブジェクト
（`native_new`、種別 `data_ops`）で、ペイロードは層の記録
`capi_data { data, dmark, dfree, type }`。`ruby.h` の `struct RData` /
`struct RTypedData` はこの記録のビューなので、`RDATA(obj)->data` /
`DATA_PTR(obj)` は lvalue として書ける。`data_ops` の mark は
`type->function.dmark`（型無しなら `dmark`）を、free は `dfree`
（`RUBY_DEFAULT_FREE` なら `xfree`）を呼んで記録を解放する。
`dsize` / `dcompact` は読まない（non-moving）。

alloc 関数はコアの `alloc_func`（`fn(ClassId, &mut Globals) -> Value`、
`Executor` 無し、エラー不可）から直接は呼べないので遅延する:

1. `rb_define_alloc_func(klass, f)` は新しい ABI 項目 `class_set_alloc` で
   `klass` のインスタンスをネイティブオブジェクトにし（既定の alloc は
   「ペイロード無しで作る」`ext_alloc_func`）、`f` を層の表に記録する。
   そのあと定義したサブクラスはコアの継承でそのまま同じになる。既にある
   サブクラスへの渡し方は §3.33。
2. `new` / `allocate` / `dup` が作った空のインスタンスを、`DATA_PTR` /
   `TypedData_Get_Struct` / `rb_check_typeddata` / `RTYPEDDATA_P` が最初に
   見たとき、クラス（と祖先）の alloc 関数を呼び、できたオブジェクトから
   記録を `native_take`（解放せずに外す）で取り、`native_set` で本物に
   付ける。CRuby で `allocate` が alloc 関数を呼ぶのと同じ結果になる。
   `initialize_copy` の中の `TypedData_Get_Struct(copy)` もこれで埋まる。
3. alloc 関数を登録していないクラスに `Data_Wrap_Struct` したときも
   その場で `class_set_alloc` する（`klass == 0` の隠しオブジェクトは層の
   匿名クラス）。インスタンスが既にあるクラスでやると JIT の ivar 配置の
   前提が崩れるので、拡張の `Init_` で済ませること。このときは
   `MR_ALLOC_DATA` を付け、CRuby の `rb_data_object_check` と同じく、
   `Object` 以外で既定の alloc（`default_alloc_func`）のままのクラスは
   alloc を外して「undefining the allocator of T_DATA class X」と警告する
   （`new` がデータの無いインスタンスを作らないように）。
4. `rb_undef_alloc_func` は `MR_ALLOC_UNDEF`（`new` が
   「allocator undefined for X」）。外した alloc は `MR_ALLOC_NATIVE` では
   戻らない（その後の `Data_Wrap_Struct` でも外れたまま）。戻すのは
   `rb_define_alloc_func` だけで、これは毎回 `MR_ALLOC_NATIVE |
   MR_ALLOC_DEFINE` で呼ぶ。

`rb_check_typeddata` のエラー文（「wrong argument type X (expected Y)」、
nil / true / false / 型無し Data / 別の型名）と `parent` による型の継承は
CRuby と同じ。

### 3.8 C 関数をブロックにする

`rb_block_call` / `rb_proc_new` / `rb_iterate` は、層の隠しクラス
（`Class.new(Object)`、ネイティブ）のインスタンスに `{func, arg, block}` を
持たせ、その `call(*args)` を `Method#to_proc` で Proc にして渡す。
`call` の入口 `block_dispatch` は `capi_dispatch` と同じフレームを積み、
そのフレームのブロックを「作った時点のメソッドのブロック」（Proc に
しておく）にするので、コールバック内の `rb_yield` は CRuby と同じく
`rb_block_call` を呼んだメソッドのブロックに届く。`rb_block_call` の
callback が NULL なら自分のブロックをそのまま渡す。

`rb_iter_break` / `rb_iter_break_value` は層の隠し例外クラス
（`Exception` 直下なので Ruby 側の `rescue` に捕まらず、`ensure` は走る）を
投げ、`rb_block_call` / `rb_iterate` が受け止めて値を返す。

### 3.9 `rb_call_super` と Struct

`rb_call_super` は新しい ABI 項目 `call_super`（いまは `call_super_kw`、
§3.37）: コンテキストのフレーム
（この C メソッド自身の lfp）の `FuncId` と名前、`self` のクラスから
`Store::check_super` で次の定義を引き、`invoke_func_inner` で呼ぶ。
ブロックは呼び出し元のものを渡す（CRuby の `rb_call_super` と同じ）。
上に定義がなければ `method_missing` へ。メソッドの外（`Init_`）では
RuntimeError。

`rb_struct_define` / `rb_struct_define_under` は `Struct.new` に、
`rb_struct_new` / `aref` / `aset` / `getmember` / `members` / `size` は
それぞれの Ruby メソッドに委ねる。`rb_obj_call_init` は private の
`initialize` をブロック付きで、`rb_class_new` / `rb_module_new` は
`Class.new` / `Module.new`。

### 3.10 mkmf / `gem install`（段階 3）

CRuby の `extconf.rb` は `mkmf` が `RbConfig` から得る値だけでビルドを
組み立てる: ヘッダの場所（`rubyhdrdir` / `rubyarchhdrdir`）、コンパイラと
フラグ、そして拡張がリンクする「`libruby`」（`LIBRUBYARG`）。vendored の
`rbconfig.rb` はスナップショット元の CRuby の値を答えるので、そのままでは
CRuby のヘッダでビルドした（monoruby では読めない）`.so` ができる。
`builtins/capi_config.rb` がこれらを monoruby のものに差し替える。`RbConfig`
は autoload で（`builtins/startup.rb`、#2637）、最初に参照されたときに
vendored の `rbconfig.rb` → `stub/monoruby_hooks/rbconfig_rebase.rb`
（インストール先への付け替え）→ `capi_config.rb` の順に読まれる。
`capi_config.rb` はキーを集めてから一度に適用する: `MAKEFILE_CONFIG` に
入れ、それらを参照するキー（`sitehdrdir` など）を
`__rbconfig_dependents` で一度だけたどって展開し直す。キーごとに
`RbConfig.fire_update!` を呼ぶのと同じ結果になるが、`fire_update!` は
呼ぶたびに全キーを正規表現で調べるので、21 回で起動の 1 割を占めていた:

| キー | 値 |
|---|---|
| `rubyhdrdir` / `rubyarchhdrdir` / `topdir` | `<install root>/include` |
| `LIBRUBYARG` / `LIBRUBYARG_SHARED` / `LIBRUBYARG_STATIC` | `-L<install root>/capi -lmonoruby_capi` |
| `LIBRUBY` / `LIBRUBY_A` / `LIBRUBY_SO` | `libmonoruby_capi.a` |
| macOS のみ: `CC` / `LDSHARED` / `DLDFLAGS` / `warnflags` … | clang と `-bundle` リンク（CRuby の macOS 版 rbconfig 相当）。`DLEXT` は rbconfig_rebase.rb が `bundle` にしている |

- **`libmonoruby_capi.a`** は `build.rs`（`build_capi_archive`）が `cc`
  crate で `capi.c` をコンパイルして `<install root>/capi/` に置く
  アーカイブ。§3.1 の「拡張ごとに静的リンク」を、mkmf の `$(LIBS)` に
  `-lmonoruby_capi` が入ることで実現する。mkmf の `have_func("rb_...")`
  は conftest をこのアーカイブとリンクして判定するので、層に無い関数は
  正しく「no」になる。monoruby 本体にはリンクしない。
- `ruby/config.h`（ruby.h の設定部を分離）、`ruby/backward.h` /
  `subst.h`（中身は無い; `st.h` は段階 5 で本物になった、§3.12）を足した。mkmf は生成する Makefile で
  これらを全オブジェクトの前提に並べるので、存在しないと `make` が
  止まる。
- `Kernel#system` が `system(env, *cmd)` と spawn オプションを受けるように
  なった（mkmf の `xsystem` が環境ハッシュ付きで呼ぶ）。env ハッシュか
  オプションがあるときは `builtins::spawn` で `spawn` + `waitpid`。
- **`gem install`**: rubygems の `ExtConfBuilder` は `Gem.ruby`（= 今の
  monoruby）で `extconf.rb` を走らせ `make` するだけなので、上の RbConfig
  でそのまま通る。`.gem` の作成（`gem build`）に必要だった
  `Digest::Instance#new` を足した。
- **gem home は monoruby 専用**（`stdlib/rubygems/defaults/operating_system.rb`、
  rubygems が `$LOAD_PATH` から読む packager 向けフック）。`Gem.default_dir`
  は `~/.monoruby/gems/<api version>`、`Gem.user_dir` は
  `~/.local/share/gem/monoruby/<api version>`。rubygems はビルド済み拡張を
  `extensions/<platform>/<api version>/<gem>` だけで区別するので、ホスト
  CRuby の gem home に入れると同じ gem の CRuby ビルドと上書きし合う。
  ホストの gem ディレクトリは従来どおり `GEM_PATH`（`Gem.path`）に残り、
  default gem の spec（`Gem.default_specifications_dir`）もホストのまま。
- **CRuby 向けのビルド済み gem よりソース版を取る**（#2584）。C 拡張を持つ
  gem は 1 つの版をソース（platform `ruby`）とプラットフォーム別のビルド
  済み（`google-protobuf-4.37.1-x86_64-linux-gnu`）の両方で配ることが多く、
  rubygems も Bundler もローカルのプラットフォームに合うビルド済みのほうを
  選ぶ。中の `.so` は CRuby の ABI 向けで monoruby は読めず、ソースが
  入っていないので §3.24 の建て直しもできない。そこで monoruby では、同じ
  版にソース版があればそちらを選び、層でビルドする。`Gem.platforms` を
  `["ruby"]` にする（TruffleRuby の方式）のではなく「両方あるときの優先
  順位」にしてあるのは、ホストが入れたプラットフォーム別の gem を読める
  ままにするため。
  - **譲るのは Ruby の版に上限があるビルド済みだけ**
    （`Gem::Platform.monoruby_bound_to_cruby_abi?`）。拡張は CRuby の ABI
    ごとにコンパイルするので、rake-compiler / rb-sys はビルド済み gem に
    `required_ruby_version: >= 3.2, < 4.1.dev` のような範囲を付ける。
    実行ファイルやライブラリを包むだけの gem（thruster、tailwindcss-ruby、
    sass-embedded、libv8-node、litestream）は上限を付けておらず、その
    ソース版は中身が空か一からのビルドなので、従来どおりプラットフォーム版
    を取る。ffi / nokogiri / prism / sqlite3 は monoruby が拡張の代役を
    持つので、上限があってもビルド済みのまま
    （`Gem::Platform::REUSE_AS_BINARY_ON_MONORUBY`。環境変数
    `MONORUBY_BINARY_GEMS` に名前を並べると足せる）。
  - **`gem install`**: `Gem::Resolver::InstallerSet#find_all` と
    `Gem::Resolver#select_local_platforms` の結果から、同じ名前・同じ版の
    ソース版がある「譲る」候補を外す
    （`stdlib/monoruby_hooks/rubygems_resolver.rb`）。前者がコマンドラインで
    名指しした gem、後者が依存 gem の選択に効く。
  - **インストール済みの gem の順序**: `Gem::Specification._resort!` は
    同じ版ならプラットフォーム別を先に並べる。monoruby の gem home に
    ソース版、ホストにビルド済みがあるとビルド済みが activate されて
    しまうので、ここでもソース版を前に出す。
  - **Bundler**: リゾルバには手を入れない。lockfile は CRuby が作るものと
    同じで、`ruby` プラットフォームを含んでいれば全ての変種が載る。その
    中からの選択（`MatchPlatform.select_best_local_platform_match`、先頭の
    「missing でないもの」がインストール / activate される）でソース版を
    前に出す（`monoruby_hooks/bundler_match_platform.rb`）。ホストの
    `bundle install` が入れた束はビルド済みだけが入っているので
    `Bundler.setup` は従来どおりそれを使う。一方 monoruby の
    `bundle install` は、ビルド済みがソース版の代わりに入っている束を
    「未完了」とみなし（`Definition#missing_specs?`、
    `monoruby_hooks/bundler_definition.rb`）、ソース版を monoruby の gem
    home に入れてビルドする。lockfile は書き換わらない。
  - lockfile の `PLATFORMS` に `ruby` が無く、ビルド済みの変種しか載って
    いない場合は選びようがないので従来どおり（`bundle lock
    --add-platform ruby` で載る）。
  - `tests/gem_source_variant.rs`（リモートは代役、gem は fixture で
    オフライン）。
- **`require` の gem フォールバック**: monoruby の `require` はホストの
  gem の `lib/` をプローブ結果から知っているが、monoruby 自身の gem home
  に入った gem は知らない。`$LOAD_PATH` にもそこにも無いときに
  `Gem.try_activate(feature)`（rubygems の `Kernel#require` が LoadError
  で行うこと）を呼び、activate されたら探し直す
  （`Executor::activate_gem_for`）。rubygems の起動中・相対 / 絶対パス・
  `--disable-gems` では呼ばない。
- `<install root>/bin/gem`（`bin/dist` では `bin/gem`）は CRuby の
  `bin/gem` そのもの。`monoruby "$root/bin/gem" install foo` で使う。
- `tests/mkmf.rs`: `tests/capi/capi_gem/`（`extconf.rb` 付きの gem）を
  `extconf.rb` + `make` でビルドする。`gem build` + `gem install` で monoruby と
  ホスト CRuby の双方にインストールし同じスクリプトの出力が一致することを
  見る検査（と §3.24 のホスト gem の再ビルド検査）は `bin/test-gems`
  （`bin/test` が呼ぶシェルスクリプト。cargo test ではない）に移した：
  ホストの `gem` と gem cache、cc、make に依存し、開発機では処理系の外の
  理由でよく落ちたため。

### 3.11 実 gem で面積を詰める（段階 4）

`gem install` でビルドした実 gem を CRuby と比較して足りない API を埋めた。
`bin/test-gems`（もと `tests/capi_gems.rs`。`bin/test` が呼ぶシェルスクリプトで、
cargo test からは外した）がホスト CRuby の gem cache にある `.gem` を monoruby
の `bin/gem` で専用 home に入れ、`tests/capi/gems/<gem>.rb` を双方で走らせて
出力を比べる（1 行目は読み込んだ拡張の名前なので、stand-in でなく C 拡張が
動いたことも見る）。cache に `.gem` が無い gem はスキップとして報告する。

| gem | 状態 | 使う面 |
|---|---|---|
| bcrypt 3.1.22 | 一致 | `rb_str_new` / `StringValuePtr` / `NUM2INT`、特異メソッド定義 |
| msgpack 1.8.5 | 一致（Buffer / Packer / Unpacker / Factory / ext 型 / Timestamp / IO 相手 / pool） | TypedData + alloc、`rb_num2ll` / `rb_num2ull` と Bignum、`rb_hash_foreach`、`rb_io_write`、`rb_enc_*`、`rb_ext_ractor_safe`、`-fvisibility=hidden` |
| json 2.18.0 / 3.1.0 | 一致（§3.15。段階 7 までは `Qfalse != 0` のため生成器が動かなかった。3.x は `rb_scan_args_kw` / `rb_catch_obj` / `rb_throw_obj` / `rb_check_funcall` / `rb_str_tmp_new` も使う） | `RUBY_INTEGER_UNIFICATION`、`SIZEOF_UINT64_T`、`ALLOCV`、`rb_enc_interned_str` の `have_func` 判定、`rb_str_buf_new` + `RSTRING_PTR` 直書き、`rb_global_variable`、`rb_hash_lookup2` の `Qundef` |
| strscan 3.1.8 | 一致（§3.13） | `ruby/re.h`: `rb_reg_onig_match` / `rb_reg_prepare_re` + `onig_search` / `onig_match`、`struct re_registers` をスタックに置く、`onig_foreach_name`、`rb_memsearch`、`rb_enc_precise_mbclen`（EUC-JP）、`rb_get_kwargs`、`_((args))` |

macOS の CI で msgpack の `extconf.rb` が monoruby ごと落ちた（スタック
オーバーフロー）のは層ではなく JIT の問題だった。mkmf が呼ぶ FileUtils の
`Entry_#postorder_traverse`（`children.each { |c| c.traverse { |e| yield e } };
yield self` の形）で、ブロック literal 付きの再帰呼び出しが特殊化の深さ
制限を素通りして無限に特殊化していた（再帰防止を入れた）。その上で同じ形
が、特殊化フレームから外に出たブロック（yield する literal / `&b` / `super`
を汎用呼び出しに渡す）の書き込みを呼び出し元の定数化ローカルが見ない既存
バグを露わにした。どちらも `tests/given_block_escape.rs` が回帰テストで、
層とは独立の修正（`codegen/jitgen/compile/method_call.rs` の
`note_given_block_escape`）。

層に足したもの:

- **可視性**: `RUBY_FUNC_EXPORTED` を `__attribute__((visibility("default")))`
  に、`RUBY_SYMBOL_EXPORT_BEGIN` / `END` を pragma に。msgpack は
  `-fvisibility=hidden` でビルドし `Init_msgpack` だけこれで出すので、
  空マクロだと `Init_` が隠れて「not a Ruby extension」になる。
- **config.h**: `RUBY_INTEGER_UNIFICATION`（無いと json が `Fixnum` /
  `Bignum` のジェネレータモジュールを作る）、`SIZEOF_INT64_T` /
  `SIZEOF_UINT64_T` / `HAVE_(U)INT64_T`。
- **Bignum 系**: `rb_big2ll` / `rb_big2ull` / `rb_big2long` / `rb_big2ulong`
  / `rb_big2dbl` / `rb_big2str` / `rb_dbl2big`、`rb_big_cmp` / `eq` / 四則 /
  ビット演算 / シフト（当時はすべて `rb_funcall` 経由。今は §4 の
  `call_builtin`）、`RBIGNUM_SIGN` /
  `RBIGNUM_POSITIVE_P`、`rb_absint_size`（`abs.bit_length` から）、
  `rb_absint_singlebit_p`。`rb_num2ll` は Fixnum が 63 bit なので
  `long long` の端 1/64 が T_BIGNUM になることを踏まえて範囲を判定し、
  範囲外は CRuby と同じ `'long long'` / `'unsigned long long'` の文言で
  RangeError にする（`'long'` ではなく）。
- **ALLOCV**: `rb_alloc_tmp_buffer(_with_count)` / `rb_free_tmp_buffer`、
  `RB_ALLOCV` / `RB_ALLOCV_N` / `RB_ALLOCV_END`。CRuby は大きいものを
  String に載せて GC に解放させるが、ここでは `ruby_xmalloc` の
  ポインタを VALUE スロットに入れて `ALLOCV_END` で `free` する。
- **encoding.h**: `ENCODING_GET` / `SET`（`_INLINED` 含む）、coderange
  定数と `ENC_CODERANGE(obj)`（当時は `valid_encoding?` / `ascii_only?` から
  毎回計算、今は ABI の `str_coderange`。`SET` / `CLEAR` は no-op）、`rb_enc_check` / `rb_enc_compatible` /
  `rb_enc_strlen` / `rb_enc_mbclen` / `rb_enc_precise_mbclen` /
  `rb_enc_codelen` / `rb_enc_codepoint_len` / `rb_enc_mbminlen` /
  `mbmaxlen` / `unicode_p` / `dummy_p`、`rb_enc_raise`、`rb_intern3`、
  `MBCLEN_*` マクロ。
- **ruby/util.h**（新設）: `ruby_strdup` / `ruby_strtoul` / `ruby_strtod` /
  `ruby_scan_oct` / `ruby_scan_hex` / `ruby_scan_digits` / `ruby_qsort`
  （比較関数に `void *d` を渡す CRuby 形。マージソートで実装）/
  `ruby_getcwd`。
- **ほか**: `rb_ext_ractor_safe`、`rb_proc_arity` / `rb_proc_lambda_p`、
  `rb_io_write` / `flush` / `puts` / `print` / `gets` / `getbyte` / `close` /
  `eof` / `binmode` / `addstr` / `printf` / `get_io` / `check_io`、
  `rb_str_replace`、`rb_str_to_interned_str`、`RB_OBJ_FROZEN_RAW`、
  `rb_isxxx` / `ISXXX` / `TOLOWER` / `TOUPPER`。`ruby.h` が `<stdio.h>` と
  `<inttypes.h>` を include する（mkmf の conftest は宣言なしに `printf`
  を呼ぶ）。
- **require の優先順**: stand-in（`stub/`）が当たった feature でも、
  `$LOAD_PATH` 上に monoruby 向けにビルドされた同名の `.so`
  （`ext::is_capi_extension`）があればそれを読む
  （`Store::built_extension_on_load_path`、`require.rs`）。monoruby の
  gem home から activate した gem の `lib/` はそこに入るので、
  `gem "msgpack"; require "msgpack"` は gem 自身の `msgpack.so` に届く。
  CRuby でビルドされた `.so` はシンボル表に `monoruby_capi_init` が無いので
  数えない（§3.18）。
- 未捕捉例外の報告（`x (MessagePack::UnknownExtTypeError)`）が
  クラスの完全な名前を出すようになった（以前は `UnknownExtTypeError`
  のみ。`MonorubyErr::class_name` の `Other` 腕）。

### 3.12 `st_table`（段階 5）

`ruby/st.h` の中身を入れた。実装は CRuby の `st.c`（public domain、
`ruby_4_0` ブランチ）をそのまま `monoruby_capi/src/st.c` に持ち込んだもので、
Ruby 内部ヘッダへの依存（`internal/bits.h` の `nlz_intptr`、`RUBY_ASSERT`、
`NO_SANITIZE`）を冒頭の数行で置き換え、`RHASH` に入り込む
`rb_hash_bulk_insert_into_st_table` とその裏の rehash 補助、内部用の
`set_table` を落としただけ。`st.h` も CRuby の宣言と `struct st_table` の
レイアウトをそのまま持ち、CRuby と同じく全関数は `rb_st_*` で、`st_insert`
などは `#define` で届く。`ruby.h` が末尾で `ruby/st.h` を include する
（CRuby と同じく、`<ruby/st.h>` を自分で include しない拡張のため。
`enum st_retval` はそちらへ移した）。メモリは `ruby_xmalloc` 系
（GC 圧力に数える）、テーブルが `st_index_t` を越えると RuntimeError
（オリジナルの `RUBY` 構成どおり）。

同じコードなので、挿入順の走査、`st_hash` / `st_hash_uint` / `st_numhash`
の値、`st_memsize` まで CRuby と一致する。`tests/capi/capi_st.c` が
numtable（1000 件の挿入・再挿入・`delete` / `shift` / `foreach` の
`ST_DELETE` / `ST_STOP`、`update` の 3 経路、`insert2`、`add_direct`、
`copy` / `clear`、bins の無い小テーブル）、strtable / strcasetable
（別ポインタ同内容の検索、`st_strcasecmp`）、独自 `st_hash_type`
（衝突だらけの hash で `foreach_check` / `foreach_with_replace` /
`keys_check` / `delete_safe` + `cleanup_safe`）、hash 関数群、
VALUE を鍵と値に持つ TypedData（mark で `st_foreach`）を CRuby と比べる。
`rb_memhash` は `st_hash(ptr, len, 0)`（CRuby はプロセスごとの seed を
混ぜるが、同一プロセス内で等しいことだけが契約）。

ホストの gem cache にある C 拡張で `st_table` を使うのは nokogiri だけ
（monoruby では `ext/nokogiri` が肩代わり）なので、実 gem での検証は無い。
oj / ruby-prof / stackprof のような `st_table` を使う gem がこれで
ビルドできる。

### 3.13 `ruby/re.h`（段階 6）

strscan のように Onigmo を自分で回す拡張のための面。エンジンは naraku
（`naraku_regex/naraku`、固定コミットのサブモジュール）で、`ruby/onigmo.h`
は naraku の Onigmo 互換ヘッダ `include/naraku_onigmo.h`（Onigmo 6.2 の API）
をほぼそのまま写したもの。`OnigRegion` / `struct re_registers` は本物の
構造体なので `regs->beg[i]` の読み書きは CRuby と同じ。naraku には capture
history が無く `OnigRegion` は `history_root` を持たない（24 バイト、CRuby と
同じ）。`OnigEncodingType` は末尾に naraku の `naraku_encoding` ポインタを
持ち、層は encoding のレコードをコピーする（`enc_register`）ので、
ヘッダの構造体はライブラリのものと同じでなければならない。naraku の版を
動かしたらこのヘッダも作り直す。

拡張の `.so` は monoruby のバイナリのシンボルを解決できないので、
`onig_search` / `onig_match` / `onig_region_*` / `onig_free` /
`onig_name_to_backref_number` / `onig_foreach_name` /
`onig_number_of_*` / `onig_error_code_to_str` は capi.c の薄い関数で、
`MrApi::onig_api()` が返す `MrOnigApi` テーブル（`void *` で型を消した
関数ポインタ）経由で monoruby 内の Onigmo を呼ぶ。`onig_new` と
エンコーディング / 構文のテーブル（データシンボル）は出さない。
パターンは Regexp を作って得る（`rb_reg_regcomp`）。

`regex_t` は monoruby のもの。`rb_reg_prepare_re(re, str)` は
`Regexp#match` が `str` を相手に使う codec（`RegexpInner::capi_compile_key`:
`check_match_encoding` で互換性を検査し、ネイティブ codec なら素のパターン
バイト列とその encoding、さもなくば engine が持つ変換済みパターン）で
`onig_new` したバッファを `(pattern, option, encoding)` 鍵のキャッシュから
返す（`ext::capi_regex`、プロセスの寿命まで解放しない）。`RREGEXP_PTR(re)`
（`rb_reg_ptr`）は Regexp 自身の codec のもので、`onig_foreach_name` などの
パターン側の問い合わせ用。CRuby の `struct RRegexp` は無いので
`RREGEXP(re)->ptr` は書けず、`RREGEXP_PTR` / `RREGEXP_SRC` は呼び出し。
どちらの `regex_t` も `onig_free` してはいけない。

`rb_reg_onig_match(re, str, match_fn, args, regs)` は CRuby 3.3 の形
（`ONIG_MISMATCH` を返す、`ONIGERR_TIMEOUT` は `Regexp::TimeoutError`、
ほかの負値は `RegexpError`）、`rb_reg_region_copy` は `onig_region_copy`
に失敗時の `rb_memerror`、`onig_region_memsize` は CRuby の計算。
`rb_memsearch` はバイト検索（`enc` は使わない。ASCII 互換 encoding では
CRuby も同じ）。`rb_long2int`、`rb_deprecate_constant`、`_((args))` /
`__((args))`（`ruby/backward/2/stdarg.h` の K&R 移行マクロ、strscan が
まだ使う）も足した。

`rb_enc_precise_mbclen` は monoruby 自身の走査（`value::precise_mbclen`:
UTF-8、EUC-JP / Shift_JIS 系、UTF-16 / 32、それ以外は 1 バイト）を
`MrApi::enc_precise_mbclen` で呼び、答えは CRuby と同じ Onigmo の符号化
（見つかれば長さ、`-1` が不正、`-1-n` が n バイト不足）。`ruby/encoding.h`
の `MBCLEN_*` は CRuby どおり `ONIGENC_MBCLEN_*` の別名で、後者は
`onigmo.h` とトークン単位で同じ定義を `#ifndef` で持つ（両方をどの順で
include してもよい）。`rb_enc_mbclen` / `rb_enc_strlen` / `rb_enc_codepoint_len`
はその上に乗る（strscan の `charpos` が EUC-JP で合うのはこれ）。

`require` の解決も二つ変えた。(1) stand-in（`stub/strscan.rb`）が当たり、
`$LOAD_PATH` 上に monoruby でビルドした `.so` があるとき、同じディレクトリ
に gem 自身の `.rb`（strscan の `lib/strscan.rb`: `require "strscan.so"`
の後に Ruby 側のメソッドを足す）があればそちらを返す。(2) `.so` /
`.bundle` 候補の `$LOAD_PATH` 走査で、monoruby が読めないもの（プローブ
結果に入るホスト CRuby の `x86_64-linux/strscan.so`）は飛ばして先を見る。
読めるものが無ければ最初のそれを返して従来の LoadError を出す。

検証: `tests/capi/capi_re.c`（`tests/capi.rs` の 4 本目）が `onig_search` /
`onig_match`（UTF-8 / バイナリ / Shift_JIS / EUC-JP の対象、
`Encoding::CompatibilityError`、不正バイト列の `ArgumentError`）、
名前付き捕獲、`rb_reg_region_copy`、`rb_memsearch`、`rb_reg_regcomp` /
`rb_reg_quote` / `rb_reg_options` / `rb_reg_nth_match`、`rb_long2int` の
RangeError、`rb_enc_precise_mbclen` の `MBCLEN_*` 判定を CRuby と比較。
`bin/test-gems` の `strscan`（3.1.8、CI は `gem install strscan`）が
`StringScanner` のほぼ全メソッド（`scan_integer` の Ruby 側含む）を
CRuby と比較する。残る差は `$LOADED_FEATURES` の順（monoruby は読む前に、
CRuby は読んだ後に登録する）だけ。

### 3.14 Time API、`rb_keyword_given_p`、UTF-8 以外の `rb_enc_codepoint_len`（段階 7）

strptime（`rb_time_timespec_new` / `rb_time_timespec` /
`rb_time_utc_offset` / `rb_timespec_now`）と yajl-ruby のための面。

Time の関数は全部 `Time` 自身のメソッド呼び出しで、拡張が作る値は
`Time.at` が作るものそのもの: `rb_time_nano_new(sec, nsec)` は
`Time.at(sec, nsec, :nanosecond)`、`rb_time_new(sec, usec)` は
`:microsecond`、`rb_time_timespec_new(ts, offset)` は CRuby の読み方
（`INT_MAX` がローカル、`INT_MAX-1` が UTC（`.utc`）、一日未満なら固定
オフセット（`.localtime(offset)`）、それ以外は `ArgumentError`
"utc_offset out of range"）、`rb_time_num_new(timev, off)` は
`Time.at(timev)` に `off` が nil でなければ `.localtime(off)`（秒数、
"+09:00"、"UTC"）。`rb_time_timespec(v)` / `rb_time_timeval(v)` は Time か
Numeric（Integer / Float / Rational、`Time.at` を通すので負値は切り下げ）
を `to_i` / `nsec` で分解し、`rb_time_timespec_interval` /
`rb_time_interval` はそれに負値の `ArgumentError` と Time の `TypeError`
を足したもの。`rb_time_utc_offset` は Time でなければ `TypeError`。
`rb_timespec_now` は `clock_gettime(CLOCK_REALTIME)` で、**weak** 定義:
strptime の `ruby_time.c` は `HAVE_RB_TIMESPEC_NOW` に関わらず自分でも
定義するので、libmonoruby_capi.a 側が強いと `.so` のリンクで二重定義に
なる（CRuby では libruby.so の symbol interposition で済んでいる）。
`NUM2TIMET` / `TIMET2NUM`、`OBJ_INIT_COPY` + `rb_obj_init_copy`
（frozen と同クラスの検査）、`UNREACHABLE` / `UNREACHABLE_RETURN`、
`RUBY_INTEGER_UNIFICATION`、ruby/config.h の `HAVE_SYS_TIME_H` /
`HAVE_CLOCK_GETTIME` / `HAVE_GMTIME_R` / `HAVE_TIMEGM` / `HAVE_MKTIME` /
`HAVE_STRUCT_TM_TM_GMTOFF` ほかの時刻系の答え、最上位 `ruby.h` の
`HAVE_RUBY_ENCODING_H` などヘッダ告知（yajl-ruby は
`HAVE_RUBY_ENCODING_H` のときだけ `ruby/encoding.h` を include する）も
足した。

`rb_keyword_given_p` は `MrApi::keyword_given`: 走っている拡張メソッドの
フレームに入った呼び出し命令（`runtime::entered_by` が caller の pc から
復元する call site）が `kw_may_exists` で、かつメソッドが末尾の位置引数
として Hash を受け取っているとき 1。`send` / `public_send` / `Method#call`
のように引数をそのまま渡す組み込み越しの呼び出しは、その組み込みを呼んだ
call site まで遡って見るので同じ答え（CRuby でもキーワードフラグは引数と
一緒に運ばれる）。`super(a: 1)` も call site を持つので同じ。
`ruby2_keywords` のメソッドが splat で渡すキーワード（`Enumerable#to_a(chomp:
true)` から `each(*args)`）は call site に現れないので、引数を束縛する側が
`ExtState::note_kw_entry` で知らせる。C からの
`rb_funcall` や `Init_` の中は 0。`f({a: 1})` と `f(a: 1)` はこれで区別
できる（§6 の制約は消えた）。残る曖昧さは `f(h, **empty)` だけ: call site
に `**` があり末尾に Hash が来ているので 1 になる（CRuby は空の `**` を
渡さないので 0）。`rb_scan_args` の `:` は従来どおり末尾 Hash で判定する。

`rb_enc_codepoint_len` は `MrApi::enc_codepoint`（`value::precise_mbclen`
+ `value::enc_codepoint`）で、UTF-8 だけだった復号が EUC-JP / Shift_JIS /
Windows-31J / UTF-16 / UTF-32 / ISO-8859-x など monoruby が持つ全部に
なった。空なら "empty string"、文字が始まらなければ "invalid byte sequence
in `<enc>`" の `ArgumentError`（CRuby と同文）。

検証: `tests/capi/capi_time.c`（`tests/capi.rs` の 5 本目）が上の全部を
CRuby と比較する。`bin/test-gems` に `strptime`（0.2.5）と
`yajl_ruby`（1.4.3）を足した。どちらも CI の `gem install` 対象に既に
入っている（stand-in の比較テスト用）。

### 3.15 拡張内の `VALUE` を CRuby のビット列に（段階 8）

段階 7 までは `VALUE` が monoruby の `Value` そのものだった。`Qfalse` が 0
でないので、`if (fb->io)` のように C の真偽で `VALUE` を見る json 2.18 の
拡張（`fbuffer.h`、generator.c の `if (!data->vstate)`）が動かず、
`RTEST` を使っていない拡張は同じ目に遭う。そこで拡張の中では CRuby の
ビット列を使い（§2 の表）、層が境界で変換することにした。

**変換は 2 関数** `M(VALUE) -> MrValue` と `R(MrValue) -> VALUE`
（`capi.c` 冒頭）。nil / true / false / undef は表引き、Symbol は
シフト幅の付け替え、それ以外は恒等。Fixnum と flonum（回転も同じ）と
ヒープポインタは両者でビットが同じなので、変換は分岐 4 つと `& 0xff`
だけで済む。どちら側のヒープポインタも相手側の Symbol に見えることは
ない（下位バイト 0x0c は 8 の倍数でない）。

**境界**（どれも `capi.c` の中で閉じていて、ABI は変わらない）:

- `api->` 呼び出し全部: 引数は `M()`、戻りは `check()` / `R()`。
  `argv` 配列は `mr_args()` で変換したものを渡す（16 個までスタック、
  それ以上は呼び出し単位のバッファ）。
- Ruby → C の入口 `capi_dispatch` / `block_dispatch`: `self` と `argv`
  を `R()` し、結果を `M()` して返す。
- `rb_gc_register_address` / `rb_global_variable`: C グローバルには
  CRuby の値が入っているのでコアには読ませない。層が番地リストを持ち、
  pin した隠しネイティブオブジェクト 1 個の `mark` から変換して報告する
  （json は `rb_global_variable` を 5 箇所で使う）。
- `RARRAY_CONST_PTR` / `RARRAY_PTR`: 要素を変換したコピーを返す。
  コピーは現在の Ruby 呼び出し（`capi_frame` の owner）が持ち、呼び出し
  が戻るとき解放する。1 呼び出しにつき 8 スロット（Array ごとに 1 つ、
  同じ Array はスロットを再利用して要素を取り直す）なので、CRuby と同じ
  ように複数の Array のポインタを同時に持てる。要素は temp stack に
  積む（§3.3）。`RARRAY_AREF` は
  `rb_ary_entry`（変換あり）。
- TypedData の `dmark` / ブロックの `mark`: `rb_gc_mark(VALUE)` が
  `M()` してコアに渡す。
- `rb_protect` の `rb_errinfo`、`rb_hash_foreach` のコールバック、
  `rb_iter_break` の値、など VALUE を保持する層内の構造体はすべて
  CRuby 側の値で持ち、コアに渡す瞬間だけ変換する。

ヘッダ（`ruby/ruby.h`）は CRuby の定義そのもの: `RTEST(v)` は
`(v & ~Qnil) != 0`、`IMMEDIATE_P` は `v & 7`、`SPECIAL_CONST_P` は
`IMMEDIATE_P || !RTEST`、`ID2SYM` / `SYM2ID` は 8 ビットシフト。

CRuby と違う点で残るのは「C に渡したポインタ先の要素が生のオブジェクト
メモリではない」ことだけ: `RARRAY_CONST_PTR` に書き込んでも Array は
変わらない（`RARRAY_PTR` は前から読み取り専用）。

検証: `tests/capi/capi_value.c`（`tests/capi.rs` の 6 本目）が定数の
数値、`RTEST` 等のビット判定、Symbol の往復、flonum / heap float、
`rb_global_variable` した C グローバル（nil / false / String を入れて
`GC.start`）、`RARRAY_CONST_PTR` を 2 本同時、`rb_ary_new_from_values`、
`Qundef` を返す API、`rb_scan_args` の省略引数、`rb_yield` / `rb_block_call`
/ `rb_protect` / `rb_ensure` / `rb_hash_foreach` / `rb_funcall` を通る
nil / false、`dmark` で mark される VALUE を CRuby と比較する。
`bin/test-gems` に json 2.18.0 が加わり、gem の parser.so /
generator.so（stand-in `gem/json/ext/*.rb` より `.so` が勝つ）で
`JSON.generate` / `parse` / `pretty_generate` / `State` / `Coder` /
エラーメッセージが CRuby と一致する。既存の 5 フィクスチャと bcrypt /
msgpack / strscan / strptime / yajl-ruby も変わらず一致。

**json 3.1.0（最新系）も一致する。** 3.x の parser.c / generator.c が新たに
使う 5 つ — `rb_scan_args_kw`（`RB_SCAN_ARGS_LAST_HASH_KEYWORDS` など 4 つ
のフラグ。`rb_scan_args` は `PASS_CALLED_KEYWORDS` の特殊形として同じ
`scan_args_v` に乗せた）、`rb_check_funcall`（応答しなければ `Qundef`、
private も数える）、`rb_str_tmp_new`（CRuby では hidden な作業用 String、
ここでは普通の String）、再開可能パーサ（`ResumableParser`）が使う
`rb_catch_obj` / `rb_throw_obj`（`Kernel#catch` / `#throw` そのもの。
`throw` は interpreter の throw 例外として C フレームを巻き戻し、タグの
合う `catch` が値を返す。C ↔ Ruby のどちらで catch / throw しても対応する）
— を層に足した。`tests/capi/capi_value.c` の `scan_kw` / `check_call` /
`tmp_fill` / `catch_` / `throw_` が CRuby と比較する。

json はコアの default gem なので、Ruby 側の半分（`json.rb`、`json/common.rb`
…）が stand-in ツリーに 2.18.0 で入っている。`gem "json", "3.1.0"` で
活性化した gem の `.so` が stand-in の `json/ext/generator.rb` に勝っても、
`json.rb` 自体は stand-in（2.18.0 の Ruby）に解決されていて
`JSON::Ext::Generator::GeneratorMethods` の `NameError` になっていた。
`require.rs` の `built_gem_file_on_load_path`: stand-in に当たった候補が、
**monoruby がビルドした拡張を持つ gem**（`<home>/gems/<name-ver>/lib` と、
C API 層の拡張を含む `<home>/extensions/<platform>/<api>/<name-ver>` が
ともに `$LOAD_PATH` にある）の lib にもあれば、そちらを返す。stand-in に
勝つのは活性化後だけで、素の `require "json"` は従来どおり stand-in。
`bin/test-gems` は `json`（キャッシュ中の最新、CI では 3.1.0）と
`json_2_18`（2.18.0 固定）の両方を比較する。ついでに rubygems の
`generate_plugins` が踏む `Hash#flat_map(&:last)`（ペアを分割しないブロック
にはペアを丸ごと渡す）を `builtins/hash.rb` で直した。

### 3.16 未実装 API はロードを通し、呼ばれたら NotImplementedError

CRuby の公開 C API（`monoruby_capi/src/cruby_api.txt`、CRuby 4.0 の
`include/ruby/**` の宣言と libruby の export から採った関数名）のうち層が
定義していないものについて、`build.rs` が `capi_unimplemented(name)` を呼ぶ
weak なスタブを生成し `capi/libmonoruby_capi_stubs.a` に入れる。
`RbConfig` の `EXTDLDFLAGS`（拡張の `.so` のリンク行にだけ入る）が
`-lmonoruby_capi_stubs` を足すので、拡張にはスタブもリンクされる。

- 未実装の `rb_*` を**参照するだけ**の拡張もロードでき、その関数を**呼んだ
  とき**に `NotImplementedError`（`rb_foo() is not implemented in
  monoruby's C API`）になる。以前は `dlopen`（`RTLD_NOW`）が未解決シンボルで
  失敗し、拡張全体が `LoadError` だった（ruby/spec の `optional/capi` では
  47 ファイル中 22 ファイルがこれで丸ごと落ちていた）。
- `have_func` は従来どおり「無い」と答える。mkmf の conftest は
  `EXTDLDFLAGS` を使わず `LIBRUBYARG`（層のアーカイブだけ）でリンクするので、
  拡張の `#ifdef HAVE_RB_FOO` は層に無いものについてフォールバック側を選び
  続ける。
- スタブを出すのは、ビルドした層のアーカイブに（`nm` で見て）無いシンボル
  だけ（`st_hash_end` のようにヘッダのリネームで別名になるものも正しく除外
  される）。スタブは weak でもあるので、層が定義する関数は常に層のものが勝つ。
- ヘッダに宣言の無い関数は C としては暗黙宣言になる（GCC 14 以降は
  エラー）。宣言はこれまでどおり実装したときに足す。

### 3.17 標準ライブラリの C 拡張を層でビルドして同梱する: date（段階 9）

`require "date"` は長らく `stdlib/date_core.rb`（最小限の Ruby 実装）で
しのいでいたが、`date.rb` が無く `require "date"` 自体が LoadError で、
`time`（`Time.parse`）と `psych`（YAML）と rubygems の `gem build` が
道連れだった。CRuby の `ext/date`（date gem 3.5.1）をそのまま層でビルドして
同梱する。

- **ソース**: `monoruby_capi/ext/date/`（`date_core.c` / `date_parse.c` /
  `date_strftime.c` / `date_strptime.c` / `date_tmx.h` / `zonetab.h`、
  CRuby 4.0.6 のまま。ライセンスは同ディレクトリの `BSDL` / `COPYING`）。
  Ruby 側の `date.rb`（CRuby の `ext/date/lib/date.rb`）は
  `monoruby/stdlib/date.rb`。`stdlib/date_core.rb` は削除した。
- **ビルド**: `build.rs` の `build_capi_extensions` が `cc` crate で
  オブジェクトをコンパイルし（`extconf.rb` のプローブの代わりに
  `HAVE_STRUCT_TM_TM_GMTOFF` を define）、同じコンパイラで
  `-shared`（macOS は `-dynamiclib`）に層のアーカイブ 2 本をリンクして
  `OUT_DIR/capi_ext/date_core.so` を作る。`install_extensions` が Rust 製
  拡張（`CARGO_CDYLIB_FILE_*`）と一緒に `<install root>/ext/` へ置くので、
  `require "date_core"` は `ext::find_extension` で見つかる。失敗しても
  警告だけで、その場合 `date` が無いだけの monoruby になる。
  クロスビルドでは他の拡張と同じく install しない。
- **mkmf `depend` ファイルのための CRuby ヘッダ名**: CRuby の `ext/` 由来の
  gem はみな `depend` を持ち、mkmf はそこに並ぶ
  `$(hdrdir)/ruby/internal/...` を各オブジェクトの前提に書く。存在しない
  前提で `make` は止まるので、monoruby に無い CRuby 4.0 の公開ヘッダ名
  177 個（`monoruby_capi/include/cruby_headers.txt`）を、`ruby/ruby.h` を
  include するだけの 1 行ヘッダとして `include/` に生成する
  （`install_cruby_header_names`）。直接 include されても API 全体に
  解決する。
- **date が要求して層に足したもの**: `rb_rational_raw` / `rb_rational_num` /
  `rb_rational_den`、`rb_num_coerce_bin` / `_cmp` / `_relop`（coerce
  プロトコル）、`rb_cstr_to_inum`、`rb_int_positive_pow`、
  `rb_marshal_dump` / `rb_marshal_load`、`rb_copy_generic_ivar`、
  `rb_enumeratorize` / `_with_size` / `_with_size_kw`（`to_enum`; size 関数は
  受けるだけ）、`rb_frame_this_func` / `rb_frame_callee`（`capi_frame` が
  実行中の `capi_method` を持つ。C 関数のブロックの中では、`capi_block` が
  覚えている「ブロックを作ったメソッド」とその呼ばれた名前。#3213）、`RETURN_ENUMERATOR` 系マクロ、
  `rb_backref_get` / `rb_backref_set`（§4 の ABI 追加 `backref_get` /
  `backref_set`）、`LONG_LONG`、`PRI_SIZE_PREFIX` / `PRIdSIZE` 系、
  `DECIMAL_SIZE_OF_BITS` / `DECIMAL_SIZE_OF`、`rb_strlen_lit`、
  `RB_EXT_RACTOR_SAFE`、`STRCASECMP` / `STRNCASECMP` / `STRTOUL`、
  `rb_enc_str_asciicompat_p`。
- **1 文字演算子の ID**: CRuby では `rb_intern("+") == '+'` で、C 拡張は
  `rb_funcall(x, '+', 1, y)` と書く（date_core.c の `f_add` ほか）。
  monoruby の `IdentId` は 1 から順に振っていて 43（`'+'`）は
  `millisecond` だったので、これが `x.millisecond(y)` になっていた。
  `IdentId` の予約番号を変え、1 文字演算子（`+ - * / % < > & | ^ ~ ! \``）
  は ASCII コードを id に、他の予約名は 128 以降にした
  （`id_table.rs`; ASCII 範囲の残りは名前の無いスロットで、
  `Symbol.all_symbols` は飛ばす）。層は ID を `IdentId` のまま渡すので
  それだけで一致する。
- **同じ C 関数を 2 つの名前で定義したら 1 つのメソッド**: CRuby の
  `Method#==` は cfunc の同一性で見るので `Date#mday == Date#day`。層の
  `define_cfunc` は名前ごとに別のメソッドを作り、C 関数のアドレスを
  メソッドに覚えさせる（ABI `define_method_func`）。`Method#==` と `#hash`
  はそのアドレスと arity で決まる。以前は 2 度目を `alias_method` にして
  いたので、あとから 1 つ目を定義し直した・消したときに 2 つ目の super や
  名前が 1 つ目のものになっていた（#3200）。
- **`$~`**: C メソッドが `rb_funcall(re, "match", str)` した結果は呼び出し元
  Ruby フレームの `$~` に入る（CRuby と同じ、ネイティブ呼び出しは自分の
  フレームを持たない）。date のパーサは `rb_backref_get` で退避して
  `rb_backref_set` で戻すので、ABI に `backref_get` / `backref_set` を
  足した（`Executor::get_last_matchdata` / `set_backref`）。
- **`Float#<=>`**: 無限大の self は coerce より先に相手の `infinite?` を
  聞く（CRuby の `flo_cmp`）。`Date::JULIAN <=> Date::Infinity.new` が
  `coerce` 経由で -1 になっていた。
- **結果** (ruby/spec `mspec ci`): `library/date` 297 例 0 失敗、
  `library/datetime` 177 例 0 失敗、`library/time` 7 例 0 失敗（以前は
  3 つとも `require "date"` の LoadError で全滅）。`optional/capi` は
  演算子 ID の修正で 825 → 906 例が走るようになった。
  `tests/date.rs` が Date / DateTime / Time / YAML / JSON の挙動を
  CRuby と比較し、`tests/capi/capi_ids.c` が演算子 ID・`RETURN_ENUMERATOR`・
  エイリアス・coerce・`$~` の退避復元を CRuby と比較する。
  `bin/test-gems` の `gem install` 検査は rubygems が `date` を要求する
  ので、これで通るようになった。

### 3.18 C で裏打ちされたグローバル変数、C++ の ANYARGS、alloc 関数の副作用（段階 10）

gosu 1.4.6（SWIG が生成した C++ ラッパー `RubyGosu.cxx` + C++ 本体）を
`monoruby bin/gem install` でそのままビルドして動かすために足した面。
dewasm の DOOM（gosu のウィンドウに描く）が動作確認の相手。

- **`rb_define_variable` / `rb_define_readonly_variable` /
  `rb_define_virtual_variable` / `rb_define_hooked_variable`**（`rb_gvar_*`
  の getter / setter / marker を含む）: 新しい ABI 項目 `gvar_hook` が、コア
  の gvar テーブルに `GvarEntry::Native`（data ポインタ付きの C の getter /
  setter）を置く。層は名前ごとの記録 `capi_gvar`（ID、`var`、getter、
  setter、marker）を持ち、`gvar_get_dispatch` / `gvar_set_dispatch` が
  `capi_dispatch` と同じフレームを積んで拡張の関数を CRuby の引数で呼ぶ。
  setter が `rb_gvar_readonly_setter` なら setter 無しで登録し、コアが
  CRuby と同文の NameError（`$x is a read-only variable`）を出す。`var` の
  先の値は記録の marker（`rb_gvar_var_marker` は `*var`、
  `rb_gvar_val_marker` は `(VALUE)var`）が、pin した 1 つのネイティブ
  オブジェクトの mark から辿る。`defined?($x)` は getter を呼ばずに
  `"global-variable"`（CRuby と同じ）。alias / `trace_var` / `rb_gv_get`
  はコアの既存の経路がそのまま効く。
- **getter の例外**: gvar の読み出しは VM / JIT に例外経路が無い
  （`get_global_var` は素の `Value` を返す）ので、getter が raise すると
  警告を出して nil を読む（§6）。setter の例外は普通に伝播する。
- **`ruby/backward/cxxanyargs.hpp`**: C++ としてコンパイルされるとき
  `ruby.h` が末尾で include する。CRuby の同名ヘッダと同じく、
  `VALUE (*)(...)` / `void (*)(...)` / `int (*)(...)` にキャストした関数
  ポインタを受ける overload（`rb_define_virtual_variable` /
  `rb_define_hooked_variable`（nullptr 版含む）、`rb_rescue` /
  `rb_rescue2` / `rb_ensure`、`rb_iterate` / `rb_block_call` / `rb_catch` /
  `rb_catch_obj` / `rb_proc_new`、`st_foreach` / `st_foreach_check` /
  `rb_ivar_foreach`）を提供する。SWIG は `VALUEFUNC(f)` 等でこの形に揃えて
  渡す。`rb_define_method` 系はマクロのキャストで足りるので CRuby の
  template dispatcher は持たない。`rb_rescue2` の overload のために
  `rb_vrescue2` を足した。
- **`HAVE_RB_DEFINE_ALLOC_FUNC`**: CRuby の `ruby/internal/intern/vm.h` が
  定義する告知。無いと SWIG は Ruby 1.6 向けの `new`（特異メソッド +
  `rb_obj_call_init`）を生成し、キーワード引数が `initialize` に届かない
  （`Gosu::Window.new(w, h, fullscreen: ...)` が ArgumentError）。
- **alloc 関数が置いた ivar**: 遅延 alloc（§3.7）でペイロードを本物の
  インスタンスへ移すとき、一時オブジェクトの ivar も `rb_ivar_foreach` で
  写す（SWIG の alloc は `@__swigtype__` を置き、全メソッドの型検査が
  それを読む）。さらに `capi_dispatch` は C メソッドのレシーバがペイロード
  無しのネイティブオブジェクトなら先に alloc を走らせる
  （`materialize_payload`）ので、C の `initialize` は CRuby の `allocate`
  直後と同じ状態を見る。
- **`rb_obj_instance_eval` / `rb_obj_instance_exec` / `rb_mod_module_eval`
  / `rb_mod_module_exec`**: 対応する Ruby メソッドの呼び出し。argc == 0 の
  eval と exec は走っている C メソッドのブロックを渡す。`rb_ivar_foreach`
  も足した（`#instance_variables` に出るものだけ）。
- **`strlcpy` / `strlcat`**: CRuby の libruby が glibc 2.38 より前の C
  ライブラリのために持っているもの。`date_strftime.c` が呼ぶので、glibc
  2.35（Ubuntu 22.04）では `require "date"` が `undefined symbol: strlcpy`
  で落ち、psych 経由で `gem install` も落ちていた。層が weak で定義し
  （持つ libc ではそちらが勝つ）、`config.h` が `HAVE_STRLCPY` /
  `HAVE_STRLCAT` を答える。Apple の libc は fortify のマクロとして持って
  いて関数宣言が書き換えられてしまうので、そこでは宣言も定義もしない。
- **`is_capi_extension` は dlopen しない**: 従来は `RTLD_NOW` で試し開きし
  「CRuby 用の `.so` は `rb_*` が未解決で失敗する」としていたが、ホストの
  CRuby が `--enable-shared` なら拡張は `libruby.so` をリンクしていて普通に
  開ける。gosu の `.so`（C++）は `dlclose` で降りず、`libruby` とそれが使う
  SDL 2.33 がプロセスに残り、stand-in（`stub/gosu`）が FFI で開いた SDL
  2.0.18 と同居して segfault した（`bundle exec monoruby` では vendor/bundle
  の CRuby 用 `.so` が `$LOAD_PATH` にある）。いまは `ext/dynsym.rs` が
  ファイルから ELF の `.dynsym` / Mach-O の `LC_SYMTAB` を読んで
  `monoruby_capi_init` の有無を答え、読めない形式のときだけ従来の dlopen に
  落ちる。

検証: `tests/capi/capi_vars.c`（`tests/capi.rs` の 10 本目）が 4 種の定義
関数、alias / `trace_var` / `rb_gv_get`、`instance_eval` 系、alloc 関数の
ivar を CRuby と比較する。`tests/capi/capi_cxx.cpp` は SWIG の形の C++ 拡張
（`VALUEFUNC` キャスト、`rb_define_alloc_func` 経由の `new` とキーワード、
`$SWIG_TRACKINGS_COUNT` 相当の virtual 変数、readonly 変数）で、C++
コンパイラがあれば双方でビルドして比較する。`capi_cruby_build_is_not_opened`
は `libruby` をリンクし `-z nodelete` で降りないようにした CRuby 用 `.so`
を `$LOAD_PATH` に置き、LoadError の後に `/proc/self/maps` に `libruby` が
無いことを見る（以前の実装では残った）。

### 3.19 strscan / stringio / zlib も CRuby の C 拡張に（段階 11）

> strscan は段階 13（§3.21）で Ruby 実装に戻した。以下は段階 11 時点の記録。

この 3 つは monoruby 専用の Ruby 実装（`stdlib/strscan.rb` /
`stdlib/stringio.rb` と、`ext/zlib` の上の `stdlib/zlib.rb`）だったが、
ruby/spec の `library/stringscanner` / `stringio` / `zlib` で計 300 件余り
落ちていた。§3.17 の date と同じく、CRuby 4.0.6 の `ext/strscan` /
`ext/stringio` / `ext/zlib` をそのまま層でビルドして同梱する。

- **ソース**: `monoruby_capi/ext/{strscan,stringio,zlib}/`（CRuby 4.0.6 の
  `.c` のまま、`BSDL` / `COPYING` 同梱）。strscan の Ruby 半分
  `lib/strscan/strscan.rb` は `monoruby/stdlib/strscan/strscan.rb`。
- **ローダ**: `stdlib/{strscan,stringio,zlib}.rb` は `require "x.so"`
  （strscan はさらに `require_relative "strscan/strscan"`）だけ。stub 木に
  あるので `$LOAD_PATH` 上のホスト gem（strscan 3.1.8 など）より先に当たり、
  rubygems も起動しない（ホスト gem に行くと `Gem` の起動で ~6 億 Ir）。
  `ext/zlib`（`zlib_native`）と `String#__strscan_match` /
  `Kernel#__set_lastline_in_caller` は削除した。
- **ビルド**: `build.rs` の `EXTENSIONS` 表に 3 つを足した。extconf.rb の
  プローブの代わりに strscan は `HAVE_ONIG_REGION_MEMSIZE` /
  `HAVE_RB_REG_ONIG_MATCH` / `HAVE_RB_DEPRECATE_CONSTANT`、zlib は
  `OS_CODE=OS_UNIX` / `HAVE_CRC32_COMBINE` / `HAVE_ADLER32_COMBINE` /
  `HAVE_TYPE_Z_CRC_T` / `HAVE_ZLIB_SIZE_T_FUNCS` を define。libz は
  `monoruby` の `libz-sys` 依存（`bundled-zlib` 既定、`static`）が出す
  `DEP_Z_ROOT/lib/libz.a` をオブジェクトの後ろに静的リンクする
  （`system-zlib` では `-lz`）。x86-64 Linux では層のアーカイブを
  `-mtls-dialect=gnu2` でコンパイルする（`.so` 内の TLS 参照が
  `__tls_get_addr` を呼ばない）。
- **層に足したもの**: IO まわり（`rb_io_puts` / `print` / `printf`、
  `rb_io_extract_modeenc` / `rb_io_extract_encoding_option` /
  `rb_io_modestr_fmode` / `oflags`、`FMODE_*`、`rb_eof_error`、
  `rb_file_open(_str)`、`$/` `$,` `$;` と `rb_default_rs`、`rb_lastline_get` /
  `set`）、encoding（`rb_enc_compatible` / `check`、`rb_enc_mbclen` /
  `strlen` / `codelen` / `uint_chr` / `left_char_head` ほか、
  `rb_enc_interned_str`、`rb_intern3`、`rb_find_encoding`、`rb_enc_warn`）、
  変換器（`rb_econv_t` を `Encoding::Converter` で包む `rb_econv_open(_opts)` /
  `convert` / `close` / `check_error`、`rb_econv_prepare_opts`、
  `rb_str_conv_enc_opts`）、`rb_mutex_*`（`Thread::Mutex`）、
  `rb_str_capacity` / `locktmp` / `replace` / `to_interned_str`、
  `rb_funcallv_kw` 系と `rb_class_new_instance_kw`、`rb_f_sprintf`、
  `rb_f_notimplement`、`FL_TEST` / `FL_SET`。`rb_rescue` の rescue 関数の
  中では `rb_errinfo` がその例外を返す（zlib の `GzipReader` が読む）。
  `rb_f_notimplement` を本体にして定義したメソッドは CRuby の
  `VM_METHOD_TYPE_NOTIMPLEMENTED` に当たる: メソッドは存在し、呼ぶと
  NotImplementedError になるが、`respond_to?` と `method_defined?` は false
  を返し、arity は 0（`define_cfunc` が `MR_METHOD_NOTIMPLEMENTED` を立て、
  コア側は `BuiltinDef::not_implemented` / `FuncInfo::is_not_implemented`）。
  コア自身では Linux の `Process::Sys.setruid` / `setrgid` / `issetugid`
  がそうなっている（#2929）。
- **速度**: 最初に動いた版は strscan のループで 44 秒（stub 0.22 秒）、
  `StringIO#read` で 150 秒かかった。効いた順に:
  1. **GVL 再取得の `cpuid`**: `Gvl::on_acquired` は取得のたびに
     命令ストリームを直列化していたが、仮想化環境では `cpuid` が VM exit
     になり 1 回数十 µs かかる。C 拡張が `rb_thread_call_without_gvl` /
     `rb_mutex_*` で GVL を頻繁に出入りすると支配的になる（valgrind は
     `cpuid` のコストをモデル化しないので Ir では見えず、gdb のサンプリングで
     見つけた）。直前の持ち主が同じスレッドなら直列化は不要なので省く
     （`State::last`）。zlib の小さい入力の繰り返しで 1.56 → 0.27 秒。
  2. **ABI 追加で `funcall` を避ける**: `str_coderange` / `str_dup` /
     `str_capacity` / `str_subseq` / `str_enc_name` / `str_set_enc` /
     `str_rptr` / `obj_frozen` / `gvar_get` / `gvar_set`（§4）。`rb_enc_get`
     は名前ポインタをキーにキャッシュ、`rb_type` は RValue ヘッダの `ty`
     バイトを直接読む（`RB_MONORUBY_CELL_TYPE_OFFSET`、`rvalue.rs` の
     const assert で固定）。`rb_intern("...")` は GNU C の文ブロックで
     呼び出し箇所ごとに ID をキャッシュする。
  3. **`rb_reg_prepare_re` のキャッシュ**: スレッドローカルな
     (ソースポインタ, オプション, encoding) → `regex_t` の表を Mutex の
     共有表の前に置いた。
  4. `capi_frame` の配列スロットを使った分だけ初期化（memset をやめる）、
     `data_of` がメソッドの self の記録をフレームに持つ、`ExtState` の表を
     FxHashMap に。
- **1 プロセスに複数インタプリタ**: CRuby の拡張は状態を C の static に
  持つ（クラス、キャッシュした ID / VALUE、層自身の `api` や遅延キャッシュ）。
  テストハーネスはテストスレッドごとにインタプリタを立てるので、同じ
  マッピングで `Init_` が 2 度走ると前のインタプリタの static を
  上書きし、`Init_` が書き直さない遅延キャッシュは死んだヒープを指す。
  `ext::CAPI_INSTANCES` がパスごとにマッピングと持ち主を覚え、2 つ目以降の
  インタプリタには `.so` を一時ディレクトリにコピーしてから `dlopen` する
  （別 inode なので動的ローダが別にマップする。コピーはマップ後に消す）。
  マッピングは再利用も解放もしない。ふつうの monoruby プロセスは
  インタプリタ 1 つなので常に元ファイルを開くだけ。
- **結果** (ruby/spec、release ビルド): `library/zlib` 148 例、
  `library/stringio` 703 例、`library/stringscanner` 240 例、すべて
  0 失敗 0 エラー（以前は zlib 35F+6E、stringio 122F+77E、strscan 7F+58E）。
  速度は stub 比で zlib はほぼ同等〜速い、`StringIO#gets` / `read(n)` は
  同等、strscan のループと `StringIO#write` は約 2〜3 倍遅い（CRuby 比でも
  遅い。`rb_io_addstr` → `write` の funcall → 可変長引数の配列 →
  トランポリンという分散したディスパッチ費用）。詳細は
  `/mnt/project-files/reports/stdlib_cext_2026-11-04.md` を参照。

### 3.20 bigdecimal も gem の C 拡張に（段階 12）

`gem/bigdecimal.rb` は monoruby 専用の Ruby 実装（整数の係数と指数）で、
ruby/spec の `library/bigdecimal` で 73F+42E 落ちていた。CRuby 4.0.6 が同梱する
bigdecimal gem 4.0.1 の `ext/bigdecimal` をそのまま層でビルドして同梱する。

- **ソース**: `monoruby_capi/ext/bigdecimal/`（gem の `bigdecimal.c` /
  `missing.c` / `missing/dtoa.c` とヘッダ、`LICENSE`）。gem の `lib/` は
  `monoruby/gem/bigdecimal.rb` と `gem/bigdecimal/`（`require 'bigdecimal.so'`）。
- **ビルド**: `EXTENSIONS` 表に追加。extconf.rb のプローブの代わりに
  `HAVE_BUILTIN___BUILTIN_CLZ(L|LL)` と `HAVE_{FLOAT,MATH,STDBOOL,STDLIB}_H`。
- **層に足したもの**: `PUREFUNC` / `CONSTFUNC`、`rb_special_const_p`、
  `rb_thread_local_aref` / `aset`、`ruby/subst.h` の
  `snprintf` → `ruby_snprintf` 置き換え（C のみ。`%d` `%u` `%s` `%c` と
  l / ll / z だけの書式は stdio を通さずに整形し、それ以外は `rb_sprintf` と
  同じ `capi_vformat` へ。`%p` は NULL でも 16 桁、無限大と NaN は `Inf` / `NaN`、
  `%05s` は 0 埋めと、libc と違うところは CRuby の BSD vfprintf に合わせる（#3037））。
- **速度**: bigdecimal は演算のたびにスレッドローカルの例外モード / 精度上限 /
  丸めモードを `rb_thread_local_aref(rb_thread_current(), ...)` で読み、結果を
  `rb_obj_freeze` する。どれも `funcall` だった（`aref` 1 回 ≈ 1,900 Ir、
  `freeze` は `bind_call` 経由で ≈ 2,500 Ir）ので、ABI に `thread_current` /
  `thread_local_aref`（`builtins/thread.rb` のファイバーローカル表をディスパッチ
  なしで読む）/ `obj_freeze` を足した。`to_s` / `to_f` は数字 1 桁ごとに
  `snprintf("%lu")` を呼ぶ（glibc で ≈ 1,000 Ir）ので上の置き換えで半分以下に。
  `rb_usascii_str_new` も `str_set_enc` で `force_encoding` の funcall を避ける。
  旧 Ruby 実装比で、文字列からの生成は約 5 倍、多倍長の除算 / 平方根は数十倍
  速い。小さい値の `+ 1` / `to_s` は旧実装（JIT がまとめてインライン化する）より
  遅く、CRuby 比で `+ 1` が約 1.5 倍。
- **結果**: ruby/spec `library/bigdecimal` 370 例すべて通過。

### 3.21 strscan を Ruby 実装に戻し、層の入口を速く（段階 13）

段階 11 の後、ruby-bench の StringScanner を回すベンチが大きく遅くなった
（#1800 前 → 後: ruby-json 175 → 1535 ms、tinygql 172 → 353、
liquid-compile 26 → 38、graphql 18 → 38）。原因は二つ。

1. **二乗のエンコーディング検査**: strscan は String パターンの照合ごとに
   `rb_enc_check(p->str, pattern)` を呼ぶ。層はこれを
   `Encoding.compatible?` の funcall で済ませていて、core の
   `encoded_operand` が subject 全体をコピーして走査し直していた。トークン
   ごとに入力全体の長さだけ働くので ruby-json は二乗になる。
2. **呼び出しごとの固定費**: JIT → ネイティブラッパー →
   `ext_method_trampoline` → `capi_dispatch`（`_setjmp`）→ cfunc で 1 回
   約 470 Ir。JIT がインライン化する Ruby のメソッドならほぼ 0 で、
   tinygql は 1 回の実行で StringScanner を約 980 万回呼ぶ。

1 は直し（下記）、2 は層では消せないので **strscan だけ Ruby 実装に戻した**。
stringio / zlib は C 拡張のまま。

同じ理由で **racc のパーサランタイムも Ruby 側を使う**。racc gem の
`racc/parser.rb` は C 拡張 `racc/cparse` を `require` し、LoadError なら
同じ表駆動ループの Ruby 版（`_racc_do_parse_rb`）に落ちる。拡張はトークン
ごとに `next_token`、還元ごとにアクションメソッドを Ruby へ呼び返すので、
時間の大半が層の往復になる。`stdlib/racc/cparse.rb` がその LoadError を
上げる（`require "racc/cparse"` で gem の `cparse.so` より先に見つかる。
monoruby が `gem install racc` でビルドした `cparse.so` があっても
こちらが勝つ: `Globals::built_override_of_stand_in`）。parser gem
（`Parser::Ruby33`）で 2,463 行のファイルを解析する時間は、拡張で
最小 90〜93 ms、Ruby ランタイムで 38〜43 ms（CRuby 4.0.9 + YJIT + 拡張は
55〜66 ms）。プログラムが racc を読む前に自分で
`Racc_No_Extensions = false` と置いた場合だけ拡張を読む
（`tests/racc_runtime.rs`、`bin/test-gems` の 4）。

- **strscan**: `stdlib/strscan.rb` は #1800 前の実装（照合はバイト位置の
  suffix に対する `String#__strscan_match` 1 回、MatchData を作らず `$~`
  にも触れない）。`monoruby_capi/ext/strscan/` と
  `stdlib/strscan/strscan.rb` は削除し、`String#__strscan_match` /
  `RegexpInner::strscan_match(_bytes)` を戻した。ruby/spec
  `library/stringscanner` の 7F+58E は Ruby 側で直した: `fixed_anchor:`
  （と `fixed_anchor?`）、`scan_full` / `search_full`、`scan_byte` /
  `peek_byte`、`scan_integer(base: 10 | 16)`（strscan 3.1.3 以降の
  `0x` の扱い）、`named_captures`（失敗した照合のパターンも覚える）、
  `must_C_version`、`StringValue`（`to_str`）での `initialize` /
  `string=` / `concat`、負の `pos=`、負の `peek` の ArgumentError、
  CRuby と同じ `inspect`（前後 5 バイトをバイナリとして `dump`）。
  `fixed_anchor: true` のスキャナだけが特異モジュールから全体照合版の
  マッチャを受け取るので、ふつうのスキャナは照合ごとのフラグ判定も
  7 つ目の ivar（inline 枠は 6）も持たない。`initialize(str, options = nil)`
  は CRuby の `rb_scan_args("11")` の形で、`fixed_anchor:` は Hash の位置
  引数として届く（キーワードを受けるより安い）。
- **層の高速化**（stringio / zlib と、ほかの C 拡張にも効く）:
  - `rb_enc_compatible` / `rb_enc_check` は両方が String なら C で
    `enc_compatible_latter` を辿る。コードレンジは String のキャッシュを
    読む。core の `EncodedOperand` も String をコピーせずに持ち、キャッシュ
    済みのコードレンジを使う（`Encoding.compatible?` 自体も速くなった）。
  - `RSTRING_PTR` / `RSTRING_LEN` はヘッダの static inline で String セルを
    直接読む（inline / heap / 共有の 3 形、それ以外は関数に落ちる）。
    レイアウトは `string.rs` の const assert で固定。`RSTRING_PTR` は
    CRuby と同じく常に NUL 終端を返す（#2398）: 共有の根は予備バイトが
    あればそこに NUL を置き（`terminate_root`。文字列リテラルのテンプレート
    だけは予備バイトを足す）、根の末尾で終わる共有ビューはその場で返す。
    根の途中で終わるビュー（CRuby は中間の部分文字列を共有しない）と、
    予備バイトのない根のビューは関数側で一度だけ自前のバッファにコピー
    する。根のバッファは再確保しない（ビューと Rust 側の `&str` が指して
    いる）。凍結文字列は自身が根になるが、予備バイトのない（容量ぴったりの）
    ものは自身を根にせず、可変の文字列と同じくバッファを同じアドレスのまま
    隠し根に移して自身もビューになる。自身が根だと `RSTRING_PTR` が NUL の
    ためにバッファを広げ、切り出したビューが解放済みメモリを読むため
    （#2410）。`rb_enc_get` は
    String のエンコーディングタグ（+ ペイロード）をキーにした 64 要素の
    表を引く。
  - `rb_reg_prepare_re`: 7 ビットの subject には core の `engine_for` /
    CRuby の `rb_reg_prepare_enc` と同じく US-ASCII のエンジンを渡す
    （`RegexpInner::ascii_eligible`）。
  - `ext.rs`: メソッド表を `Vec<Option<ExtMethod>>` に、トランポリンは
    引数を 16 要素のスタック配列にコピーし、可変長引数のメソッドは
    固定 8 スロット + あふれた分の Array（`set_native_variadic`）で受ける
    （引数ごとの Array 確保をやめた）。
- **結果**（release、ruby-bench の反復の中央値）: #1800 前 → この段階で
  ruby-json 172 → 170 ms、tinygql 172 → 172、liquid-compile 25 → 26、
  graphql 18 → 18。liquid-compile の残り（+0.7% Ir）は
  `initialize` の省略可能引数で `StringScanner.new` が JIT の inline
  構築（frameless の `initialize`）から外れる分。C 拡張のままの層の
  効果は段階 11 比で `StringIO#write` のループ −13% Ir、`gets` −8%。
  ruby/spec `library/stringscanner` 240 / `stringio` 703 / `zlib` 148 例
  すべて通過。
### 3.22 socket も CRuby の C 拡張に（段階 14）

`src/builtins/socket.rs`（2,900 行のネイティブ実装）と `stdlib/socket.rb` の
上乗せは、ruby/spec の `library/socket` で 1169 例中 139F+557E 落ちていた
（CRuby は 1463 例）。CRuby 4.0.9 の `ext/socket` をそのまま層でビルドし、
`stdlib/socket.rb` は CRuby の `ext/socket/lib/socket.rb`（`require 'socket.so'`）
にした。

- **ソース**: `monoruby_capi/ext/socket/`（`.c` / `.h`、生成済みの
  `constdefs.c` / `constdefs.h`）。CRuby の内部ヘッダ（`internal.h`、
  `internal/*.h`）は使う数関数だけを宣言する代役を同じ場所に置いた。
  `extconf.h` は extconf.rb の検査結果: Linux（glibc、x86-64 / aarch64）は
  実行した記録、macOS は同じ検査からの導出（BSD の `sa_len` 類、
  `getpeereid`、`struct tcp_info` なし）。Linux は `_GNU_SOURCE`、macOS は
  `__APPLE_USE_RFC_3542` を足す（Ext の `linux` / `macos` 欄）。
- **`rb_io_t`**: monoruby の IO に `struct rb_io` は無い。`GetOpenFile` /
  `MakeOpenFile` / `RFILE(io)->fptr` は層が持つ `struct rb_io` を、それを求めた
  Ruby 呼び出し（owner フレーム）の間だけ渡す。中身は ABI `io_state` で
  オブジェクトから埋め（fd、FMODE ビット、読み込み済みバッファ）、
  `io_update` で書き戻す: 新しいオブジェクトの `fd` に入れた記述子はその IO が
  引き取り、`close_read` が落とした `FMODE_READABLE` はその向きを閉じ、
  インタプリタが使わない FMODE ビット（`FMODE_NOREVLOOKUP`、`FMODE_UNIX` …）は
  `IoInner` の欄に残り、消費した `rbuf` は捨てる。書き戻しは Ruby を呼ぶ前
  （`funcall` の入口）とフレームの終わり、呼んだ後は読み直すので、Ruby 側の
  `close` は CRuby と同じく `fd == -1` に見える。確保されただけで初期化
  されていない IO（`IO.allocate`、`IO#initialize` に届かない `initialize` を
  持つサブクラス）は CRuby では `fptr` が NULL。ここでは `io_state` の `mode`
  に層内部のビット `MR_IO_UNINIT` が立ち、`rb_io_check_initialized`（と
  それを通る `rb_io_check_closed` / `GetOpenFile`）が "uninitialized stream"
  を上げる。拡張に見える `fptr->mode` からは落としてあり、`MakeOpenFile`
  で消える。
- **待ち**: `rb_io_wait` はファイバースケジューラがあればその `io_wait` の答えを
  そのまま（`IO.__scheduler_wait` 経由で、待ちが `IO#close` から見える。
  `doc/threads.md`）、無ければ `IO#wait`（`IO#timeout` を既定に。`IO#timeout` /
  `timeout=` は今回足した。インタプリタ自身の read / write は見ない）、
  時間切れは `false`。`rb_io_maybe_wait*`、`rb_wait_for_single_fd`、
  `rb_thread_fd_select`（`rb_fdset_t`）は GVL を外した `poll` / `select`。
  `rb_io_blocking_region` は記述子が非ブロッキングなら GVL を持ったまま呼ぶ
  （拡張のソケットは全部 `SOCK_NONBLOCK` で、EAGAIN は `rb_io_wait` へ行くので
  すぐ返る。recv ごとの GVL の手放しと取り直しが無くなり、関数内の
  `RSTRING_PTR` も安全）。ブロッキングなら GVL を外す。
- **他に層に足したもの**: `rb_thread_check_ints`（GVL を一度手放して保留の
  割り込みを受ける）、`rb_thread_prevent_fork`、`rb_thread_register_exiting`
  （CRuby 4.0.9 の `raddrinfo.c` は getaddrinfo を joinable な pthread で
  走らせ、終了時にこれを呼んで VM に fork 前の join を頼む。層の
  `prevent_fork` はただの呼び出しで、そのスレッドを追跡しないので空実装）、
  `rb_readwrite_syserr_fail`
  （`IO::EAGAINWaitReadable` など）、`rb_fiber_scheduler_*`、
  `rb_eIOTimeoutError` / `rb_mWaitReadable` / `rb_mWaitWritable`、`RB_INT2NUM` 類、
  `UIDT2NUM` / `GIDT2NUM`、`rb_nogvl` での `errno` の持ち越し（CRuby と同じく
  呼び出し側が失敗した syscall の `errno` を読む）。
- **`rb_str_modify` がバッファを潰していた**: `str_cptr` は長さの位置に NUL を
  書くので、`rb_str_modify_expand` した容量に recv してから `rb_str_modify` +
  `rb_str_set_len` する形（`read_nonblock` / `recv` の出力バッファ）で先頭バイトが
  0 になった。ABI `str_modify` は共有の切り離しとコードレンジの破棄だけをする。
- **IO のサブクラスの `new`**: `IO.new` はネイティブで `initialize` を通らずに
  ストリームを作っていた。`initialize` を自前で持つサブクラス（ソケットの
  クラス）は Class#new と同じ allocate + initialize に回す（`builtins/io.rb`）。
- **結果**: ruby/spec `library/socket` 1463 例で 1F（IO#close が待っている
  ファイバーをスケジューラの `fiber_interrupt` で起こす、コア側の 4.0 の機能。
  #3199 で 0F）、
  `library/net-ftp` 461 例で 4E（すべて OpenSSL::SSL の定数。§3.23 で 0E）。
  両スレッドモデルで同じ。

### 3.23 openssl も CRuby の C 拡張に（段階 15）

`stdlib/openssl.rb` は Digest / HMAC / PBKDF2 / KDF を `ext/digest` の上に、
Cipher の AES-GCM / CBC を `ext/openssl`（RustCrypto）の上に Ruby で書き、
PKey / X509 / SSL は読み込めるだけの空の殻だった（ruby/spec `library/openssl`
171 例中 21F+66E、`library/net-ftp` は `OpenSSL::SSL` の定数で落ちる）。
CRuby 4.0.9 の `ext/openssl` をそのまま層でビルドし、システムの OpenSSL
（Linux は libssl-dev、macOS は Homebrew の openssl@3）に動的リンクする。
`stdlib/openssl.rb` と `stdlib/openssl/*.rb` は CRuby の `ext/openssl/lib/`
（`require 'openssl.so'`）。`ext/openssl` crate は削除した。

- **OpenSSL の見つけ方**（`build.rs` `openssl_link`）: openssl-sys と同じ順で
  `OPENSSL_DIR`（`<dir>/include`、`<dir>/lib`）、`pkg-config openssl`、
  Homebrew の keg-only な `openssl@3`（pkg-config の既定の探索路に無い）、
  コンパイラ自身の探索路。`openssl/ssl.h` が見つからなければ拡張は作らず
  警告だけ出す（`require "openssl"` が LoadError になる。monoruby 自体は動く）。
  `extconf.h` は OpenSSL 3.x に対する extconf.rb の検査結果。
- **層に足したもの**: `rb_attr`（`rb_define_attr` と同じく常に public。
  C から `attr_reader` を呼ぶと拡張を require した場所の可視性、トップレベルの
  private になる）、`rb_str_drop_bytes`、`ruby_verbose` / `ruby_debug`
  （`rb_ruby_verbose_ptr`: 呼ぶたびにグローバルから読み直すポインタ）、
  `rb_thread_call_with_gvl`（鍵生成の割り込み確認が使う。§3.33）、`RHASH_SET_IFNONE`、
  `ruby/assert.h`（`RUBY_DEBUG` なしの CRuby と同じく検査しない）。
- **`rb_obj_class`**: `rb_class_of` を返していたので、クラスオブジェクトには
  そのメタクラスが返り、`StringValue(klass)` の TypeError が
  `#<Class:OpenSSL::Digest::SHA1>` になった。ABI `obj_class` で特異クラスを
  飛ばした本当のクラスを返す。
- **`Digest::Class`**（monoruby の Ruby 実装 `stdlib/digest.rb`）: CRuby の
  digest.c と同じく `hexdigest(*args)` は `digest(*args)` を通る
  （`OpenSSL::Digest.digest(name, data)` が引数の順を入れ替えて再定義する）。
  引数なしの `Instance#digest` は複製の `finish`（OpenSSL::Digest の `finish`
  は読んだ状態を消費する）。
- **結果**: ruby/spec `library/openssl` 173 例 / `library/net-ftp` 461 例とも
  0F 0E。

### 3.24 ホストの CRuby が入れた gem の C 拡張を monoruby 向けに建て直す（段階 16）

ruby-bench のハーネスはホストの CRuby で `bundle install` し、monoruby は
そのバンドルを `Bundler.setup` で使う。gem の `.so` は CRuby のヘッダで
ビルドされているので読めない（§2）。graphql-native（graphql-c_parser）と
liquid-c はこれで止まっていた。

- **再ビルド**: `require` が CRuby 向けの `.so` に当たると
  （`RequireLoad::Foreign`、判別はこれまでどおりシンボル表）、
  `Executor::build_host_extension` が `stdlib/monoruby_hooks/host_extension.rb`
  の `Gem::MonorubyHostExtension.build` を呼ぶ。`.so` を含む gem を
  `Gem.loaded_specs` から（なければ全 spec から）探し、拡張がすべて
  `extconf.rb` のときだけ、gem のツリーを一時ディレクトリに写して
  （ホストのツリーは読むだけ）ホストのビルド残り（`*.o` / `*.so`）を消し、
  `Gem::Ext::ExtConfBuilder` で層に対してビルドする。置き場所は monoruby の
  gem home の `host_extensions/<platform>/<gem>-<version>/`（gem の
  `extension_dir` と同じ並び）で、`$LOAD_PATH` の先頭に足すので、同じ gem の
  ほかの拡張ファイルはそのまま見つかる。`gem.build_complete` に gem のパスと
  `libmonoruby_capi.a` の大きさ・mtime を書き、層が変われば建て直す。
  並行実行は flock で 1 回に絞る。失敗はログ（`<gem>.gem_make.out`）を残して
  1 度だけ警告し、元の LoadError を返す。extconf と make は
  `Bundler.with_unbundled_env` の中で走る（子の monoruby が
  `-rbundler/setup` でベンチのバンドルを立ち上げないように）。
  `bin/test-gems` の「the host-installed extension is rebuilt for monoruby」（もと `tests/mkmf.rs` の `host_installed_gem_extension_is_rebuilt`）。
  `--disable-gems` でも、プログラムが自分で `require "rubygems"` した後
  （`Gem` が定義されている）なら建て直す。テストハーネス
  （`Globals::new_test` は `no_gems`）がこれに当たる。ただしハーネスの中では
  `Gem.ruby` がテストの実行ファイルなので extconf を走らせられず、
  `gem_tests` の msgpack / yajl-ruby / strptime のテストは本物のバイナリで先に
  建てておく（`prebuild_host_extension`）。この 3 gem は stand-in
  （`gem/msgpack/msgpack.rb` などの Ruby 実装）を消し、この経路で本物の
  C 拡張を使うようにした: 生成側（`pack` / `encode` / `Strftime#exec`）は
  C 拡張が 3〜4 倍速く、遅くなったのは msgpack の `unpack`（1.2 倍）だけ
  だった（`reports/cext_stub_inventory_2026-11-29.md`）。
- **alloc 関数が self を覚える**（liquid-c の `body->self`）: 遅延 alloc
  （§3.7）は一時オブジェクトに alloc 関数を走らせて記録を本物に移すので、
  記録の中に保存された `self` が一時オブジェクトを指していた。alloc 関数の
  実行中は「いま埋めている本物」（`pending_alloc`）を覚え、同じクラスの
  `Data_Wrap_Struct` / `TypedData_Wrap_Struct` はその本物を返す。
- **`rb_str_capacity`**: 空の String や共有バッファの String に 0 を返して
  いたので、「容量が足りなければ倍にする」ループ（liquid-c の
  `c_buffer`）が止まらなかった。CRuby の埋め込み容量 23 を下限に、共有なら
  長さを答える（`RStringInner::c_capacity`）。
- **`ruby_vsnprintf` の無限ループ**: `SUBST_PUT(ch)` がバッファに空きがある
  ときしか引数を評価せず、`digits[--nd]` の副作用が飛んで `%lld` の桁が
  尽きなかった（`snprintf(NULL, 0, ...)` で必ず起きる）。引数は 1 度だけ
  評価する。
- **足した API**: `rb_check_symbol` / `rb_check_symbol_cstr` /
  `rb_check_id_cstr`（ABI `intern_check`: 既に intern されていれば返し、
  なければ intern しない）、`rb_obj_encoding`、`rb_str_dup_frozen`、
  `rb_utf8_str_new_literal`、`RB_NUM2LL` 系マクロ、`<alloca.h>`、
  `ruby/vm.h` の `ruby_vm_at_exit`（プロセス終了時に逆順で呼ぶ）。
  `tests/capi/capi_gaps.c`。

### 3.25 etc も CRuby の C 拡張に（段階 17）

`Etc` は `stdlib/etc.rb`（`Process.__getpwnam` などの隠し builtin の上の
Ruby 実装）で、`getpwuid` / `getpwnam` / `getgrgid` / `getgrnam` 以外は
スタブだった（`nprocessors` は常に 1、`uname` は固定値、`sysconf` は nil、
`passwd` / `group` は nil、`getlogin` / `confstr` / `IO#pathconf` / `SC_*`
などの定数は無し）。CRuby の `ext/etc`（etc gem 1.4.6）をそのまま層で
ビルドして同梱する（issue #1806）。

- **ソース**: `monoruby_capi/ext/etc/`。`etc.c` は CRuby 4.0.9 のまま、
  `constdefs.h` は同じディレクトリの `mkconstants.rb` の出力（プラット
  フォームに依らない `#ifdef` の列）。`extconf.h` が Linux（glibc）と
  macOS で `extconf.rb` が見つけるもの（`getpwent` / `getgrent`、
  `struct passwd` のメンバ、`uname`、`sysconf` / `confstr` / `fpathconf`、
  Linux の `sched_getaffinity`）を define する。`SYSCONFDIR` は `/etc`
  （CRuby では `RbConfig::CONFIG["sysconfdir"]`、つまり prefix の下。
  monoruby には prefix の `etc` が無い）。
- **スタブを置かない**: `stdlib/etc.rb` は削除し、`require "etc"` は
  `<install root>/ext/etc.so` に直接解決する（`date_core` と同じ
  `ext::find_extension`）。`$LOAD_PATH.resolve_feature_path("etc")` が
  CRuby と同じ `[:so, …]` になり、ruby/spec `language/predefined_spec.rb`
  に残っていた唯一のタグ（`spec/tags/language/predefined_tags.txt`）が
  消えた。
- **etc が要求して層に足したもの**:
  - `ruby/ruby.h` が先頭で `RUBY_EXTCONF_H` を include する（CRuby の
    `ruby.h` / `ruby/defines.h` と同じ）。mkmf の `create_header` は
    `-DRUBY_EXTCONF_H="extconf.h"` を渡すだけなので、自分では include
    しない拡張（etc.c がそう）は `HAVE_*` を一つも見ていなかった。
    `gem install` でビルドする gem にも効く。
  - `rb_uid_t` / `rb_gid_t`、`rb_filesystem_str_new` / `_cstr`。
  - `rb_locale_encoding` / `rb_filesystem_encoding` を
    `Encoding.find("locale")` / `("filesystem")` に（これまで常に UTF-8。
    C ロケールでは CRuby と同じ US-ASCII になる）。`rb_external_str_new` /
    `rb_locale_str_new` / `rb_filesystem_str_new` は CRuby の string.c と
    同じく `rb_external_str_new_with_enc` 経由にし、US-ASCII に収まらない
    バイトを含むときは BINARY にする（`default_internal` への変換は
    していない）。
  - `NUM2UINT` / `NUM2ULONG` / `NUM2ULL` に nil を渡したときの文言を
    CRuby の `rb_num2ulong_internal` に合わせた（`no implicit conversion
    of nil into Integer`。`rb_num2long` は `from nil to integer`）。
- **core から消えたもの**: `Process.__getpwnam` / `__getpwuid` /
  `__getgrnam` / `__getgrgid`（スタブ専用だった）。`Process.euid = "name"`
  などが使う名前引きだけ `uid_by_name` / `gid_by_name` として残る。
- **`require` の繰り返し**: スタブを置かないと、読み込み済みの判定が
  どの近道にも乗らない（`<root>/ext/` は `$LOAD_PATH` にもスタブ pin にも
  無い）。そのままだと 2 回目以降の `require "etc"` が毎回 `etc.rb` を
  `$LOAD_PATH` とホストの全 gem の `lib/` から探し直していた（1 回
  ~100 µs。mail の `Socket.gethostname` はメッセージごとに `require "etc"`
  する）。`Globals::shipped_extension_features` が「素の `.so` 候補 →
  同梱拡張として読み込んだパス」を覚え、`require_lib` は探索の前に
  そのパスが `$LOADED_FEATURES` にあるかだけを見る（~0.5 µs、スタブ
  だった頃の 1/10 以下。`$LOADED_FEATURES` から消されていれば普通に
  読み直す）。
- **挙動が変わる点**: `Etc.nprocessors` が実際の CPU 数を返す（以前は 1）。
  concurrent-ruby や parallel はこれでスレッドプールの大きさを決める。
- **結果**: ruby/spec `library/etc` 50 例 0 失敗、`tests/etc.rs` が Etc の
  全 API（探索・列挙・`uname` / `sysconf` / `confstr` / `pathconf`・
  エラー）を同じマシンの CRuby と比較する。

### 3.26 アーキテクチャを変えずに足せる API（段階 18）

CRuby 4.0.9 のヘッダと ruby/spec `optional/capi` を突き合わせ、層に無い
関数のうち、既存の Ruby メソッドと ABI の組み合わせだけで CRuby と同じ
振る舞いになるものを足した。どれも `MrApi` に手を入れていない。

- **リフレクション**: `rb_define_class_id(_under)` / `rb_define_module_id(_under)`、
  `rb_class_get_superclass`（モジュールと最上位は `Qfalse`）、
  `rb_class_attached_object`、`rb_class_subclasses`、`rb_class_path_cached`、
  `rb_class_{,public_,protected_,private_}instance_methods`、
  `rb_obj_singleton_methods`、`rb_mod_ancestors` / `include_p` /
  `included_modules` / `constants` / `class_variables`、
  `rb_mod_remove_const` / `rb_const_remove` / `rb_mod_remove_cvar`、
  `rb_obj_remove_instance_variable`、`rb_free_generic_ivar`、`rb_ivar_count`、
  `rb_method_boundp`（`ex` の 2 のビットで protected も外す）、`rb_obj_method`、
  `rb_obj_method_arity` / `rb_mod_method_arity`、`rb_cvar_defined`、
  `rb_define_class_variable`、`rb_f_global_variables`。対応する Ruby メソッドを
  呼ぶだけ。`rb_const_get_from` / `rb_const_defined_from` は CRuby の
  `exclude = FALSE, recurse = TRUE, visibility = FALSE` を祖先の
  `const_defined?(name, false)` で再現する（`Object` は `space` が `Object`
  のときだけ探し、見つからなければ `const_missing`）。`rb_ivar_foreach` は
  クラス / モジュールではクラス変数も回す（CRuby の `class_ivar_each` と同じ順）。
  `rb_class_real` は特異クラスの連なりを上る。`rb_class_inherited_p` は
  クラス / モジュール以外に TypeError。
- **`rb_path_to_class` / `rb_path2class`**: CRuby の variable.c の写し
  （`::` ごとに `const_defined?(id, false)`、無名クラスの `#<` は
  ArgumentError、クラス / モジュール以外は TypeError、文言も同じ）。
- **再帰検出**: `rb_exec_recursive(_paired)(_outer)`。CRuby と同じく
  ファイバーローカル（`Thread.current[:__recursive_key__]`）の Hash に、
  呼び出したメソッドの ID ごとの identity Hash を置く。メソッドは
  `capi_cur` を上って最初の C メソッドのフレームから取る（C 関数の
  ブロックなら、ブロックを作ったメソッド）。
  `_outer` は `rb_catch_obj` / `rb_throw_obj` で最外の呼び出しまで戻る。
- **警告**: `rb_warning_category_t`、`rb_category_warn` / `rb_category_warning`
  （`Warning[cat]` を見て `Warning.warn(msg, category:)`。`NONE` は出さない）、
  `rb_compile_warn` / `rb_compile_warning`（`file:line: warning: ...`）、
  `rb_sys_warning`、`rb_make_backtrace` / `rb_backtrace`、
  `rb_set_end_proc`（`at_exit` に C 関数のブロックを渡す）。
- **ArithmeticSequence と Range**: `rb_arithmetic_sequence_extract` /
  `rb_arithmetic_sequence_beg_len_step` は CRuby の enumerator.c / range.c の
  写し。`rb_range_beg_len` も CRuby と同じく「範囲外なら nil を返す」核を
  分け、`err` のときの RangeError の文言を `%+` の範囲表示にそろえた。
- **呼び出し**: `rb_funcallv_public` と `rb_funcall_with_block(_kw)` は
  private / protected を拒む（`public_send` 経由、CRuby の
  `CALL_PUBLIC`）。`rb_funcallv_kw` などの kw_splat は最後の引数が Hash で
  なければ `to_hash` で変換する。`rb_rescue2` のクラス以外は TypeError
  `class or module required`。
- **大域値**: `rb_stdin` / `rb_stdout` / `rb_stderr` / `rb_defout` /
  `rb_output_fs` / `rb_argv` を呼ぶたびに `$stdin` などを読むマクロに
  （CRuby では変数だが、`$stdout = io` の後で古い値を見ないため）。
  `rb_mFileTest`、`rb_cRefinement`、`rb_mGC`、`rb_cBinding`、
  `rb_mWaitReadable` / `rb_mWaitWritable` を宣言、`RB_TYPE_P` の別名
  `rb_type_p`。`rb_alloc_func_t` を CRuby と同じ関数ポインタ型にした
  （以前は関数型で、`rb_alloc_func_t allocator = rb_get_alloc_func(k);` が
  通らなかった）。`rb_get_alloc_func` は C の alloc 関数が無いクラスでは
  組み込みの allocate を呼ぶ関数を返す（ruby/spec の `speced_allocator` が
  親の allocator を呼ぶ形）。`T_DATA` に Time を足した。
- **core 側で直したもの**: x86-64 の with-self ブロック invoker が self を
  ブロック欄に入れていた（`instance_exec(&method_proc)` で `&b` を取る
  メソッドに self がブロックとして渡る。#2102）。`Class.new(S)` が `S` の
  インスタンス型を継がず、Marshal の往復が失敗し、C API からは
  `Class.new(String)` に native インスタンスを作らせてしまっていた（#2103）。
  `Encoding.default_internal` が未設定の `$DEFAULT_INTERNAL` を読んで
  `$VERBOSE` で警告していた。
- **試験**: `tests/capi/capi_reflect.c` が上の関数を CRuby と比べる。
  ruby/spec `optional/capi` は 1037 例・822 通過から 1515 例・1255 通過に
  （以前は読み込みで落ちていた spec ファイルが動くようになり例数が増えた。
  既に動いていた例で新たに落ちたものは無い）。

### 3.27 データ型の残りの関数（段階 19）

§3.26 に続き、String / Array / Hash / Set / Struct / Data / 数値 /
Complex / ID のうち層に無かった関数を足した。これも `MrApi` には手を
入れず、Ruby のメソッドを呼ぶか CRuby の C を写している。

- **String**: `rb_str_subpos` / `rb_str_sublen` / `rb_str_offset`、
  `rb_str_update`（文言は CRuby の `index %ld out of string`）、
  `rb_str_export(_locale)` / `rb_str_encode_ospath`、`rb_str_free`、
  `rb_str_comparable`、`rb_str_hash_cmp`、`rb_str_ellipsize`、
  `rb_str_scrub`（壊れていなければ nil）、`rb_str_succ`、
  `rb_usascii_str_new_static`、`rb_interned_str(_cstr)`（`-@`）、
  `rb_invalid_str`、`rb_uv_to_utf8`、`rb_memcicmp`、`rb_mem_clear`。
  既存のものの直し: `rb_str_new_with_class` が元の String の
  encoding とクラスを継ぐ、`rb_external_str_new_with_enc` を CRuby の写しに
  （BINARY の扱いと `default_internal` への変換）、`rb_str_export_to_enc` は
  `rb_str_conv_enc`、`rb_str_encode` が `ECONV_*` のフラグを `encode` の
  オプションに直す（invalid / undef の置換、改行変換、XML の text /
  attr。`ECONV_UNDEF_HEX_CHARREF` は渡さない）、`rb_string_value_cstr` が
  UTF-16 / 32 で文字単位の NUL を見る、`rb_str_locktmp` が凍結を検査する、
  `rb_cstr_to_inum` の `base <= 0`（C 文字列では接頭辞を見ない CRuby の癖
  まで同じ）、`PRIsVALUE` の幅・精度・`-` フラグ。
- **Array / Hash / Set**: `rb_ary_modify`、`rb_ary_free`、
  `rb_ary_resurrect`、`rb_ary_rotate`（動かなければ nil）、`rb_ary_cmp`、
  `rb_ary_replace`、`rb_ary_rassoc`、`rb_ary_each`、`rb_hash_delete_if`、
  `rb_hash_bulk_insert`、`rb_hash_update_by`、Set の C API 一式
  （`rb_set_new(_capa)` / `lookup` / `add` / `clear` / `delete` / `size` /
  `foreach`。`foreach` は `to_a` の写しを回し、`ST_STOP` / `ST_DELETE` を
  受ける）。`rb_ary_new_capa` / `rb_hash_new_capa` の負の大きさを CRuby と
  同じ例外に、`rb_hash` が Bignum の `#hash` を CRuby と同じく丸める。
- **Struct / Data**: `rb_struct_alloc_noinit`、
  `rb_struct_define_without_accessor(_under)`（`Struct.new` してアクセサを
  undef する。親が Struct 以外なら NotImplementedError、alloc 関数は
  無視）、`rb_data_define`。`rb_struct_initialize` は Data では位置引数を
  キーワードに直して `initialize` を呼び、凍結する（多すぎれば
  `struct size differs`）。凍結済みなら FrozenError（core の
  `Struct#initialize` / `Data#initialize` は凍結を見ていない。#2105）。
- **数値**: `rb_num_zerodiv`、`rb_out_of_int`、`rb_cmperr`、
  `rb_num_coerce_bit`、`rb_num2fix`、`rb_fix2short` / `ushort`、
  `rb_fix2str`、`rb_dbl_cmp`、`rb_check_to_int` / `float`、`rb_big_sign` /
  `bigzero_p` / `clone` / `eql` / `idiv` / `divmod`、`rb_absint_numwords`、
  `rb_integer_unpack`、`rb_big_pack` / `unpack`、
  `rb_flt_rationalize(_with_prec)`、Complex の関数一式（`rb_complex_raw` /
  `new_polar` / `real` / `imag` / `abs` / `arg` / `plus` / `mul` / `pow` …）。
  `rb_num2long` / `rb_num2ulong` が Float の範囲外を CRuby と同じ文言
  （`float 1e+20 out of range of integer`）で拒み、`rb_num2dbl` は nil /
  true / false / String に `no implicit conversion to float from ...`。
  bigdecimal の `missing.h` が `rb_complex_real` / `imag` の static 版を
  持つので、`build.rs` で `HAVE_RB_COMPLEX_REAL` / `IMAG` を定義する。
- **ID**: `rb_is_{const,class,global,instance,attrset,local,junk}_id`、
  `rb_id_attrset`（演算子は NameError、`[]` は `[]=`）、`rb_name_error(_str)`、
  `rb_enc_symname_p` / `rb_enc_symname2_p` / `rb_symname_p`、
  `rb_sym_all_symbols`。ID の種類は CRuby の `rb_enc_symname_type` の写しで
  決める（`$1` は global、`[]=` は attrset）。
- **試験**: `tests/capi/capi_datatypes.c` が上の関数を CRuby と比べる。
  ruby/spec `optional/capi` は 1525 例・1359 通過（段階 18 の後は
  1525 例・1255 通過。既に通っていた例で新たに落ちたものは無い）。

### 3.28 Proc・Fiber・Thread・例外・IO・GC・プロセスの関数（段階 20）

§3.27 に続き、データ型以外で層に無かった関数を足した。どれも Ruby の
メソッドを呼ぶか CRuby の C を写しており、`MrApi` には手を入れていない。

- **Proc / Method**: `rb_proc_call_kw` / `rb_proc_call_with_block_kw`、
  `rb_method_call(_kw)` / `rb_method_call_with_block(_kw)`、
  `rb_yield_values_kw` / `rb_yield_splat_kw`（キーワード付きはブロックを
  Proc にして呼ぶ。ABI の yield は位置引数だけ）、`rb_yield_block`、
  `rb_funcallv_public_kw`、`rb_eval_cmd_kw`、
  `rb_method_basic_definition_p`（CRuby の「組み込みのまま」の印は見え
  ないので、ソース位置の無いメソッドを basic とみなす。Ruby で書いた
  定義と未定義は 0）。
- **Fiber**: `rb_fiber_new` / `rb_fiber_new_storage`（C 関数は §3.11 の
  ブロックの仕組みで Fiber の本体に）、`rb_fiber_resume` / `yield` /
  `transfer`（`_kw` も）、`rb_fiber_current`、`rb_fiber_alive_p`、
  `rb_fiber_raise`。
- **Thread**: `rb_thread_create`（関数ポインタと引数を Integer にして
  ブロックの data に載せる）、`rb_thread_main`、`rb_thread_alone`、
  `rb_thread_wakeup(_alive)`、`rb_thread_run` / `kill` / `stop`、
  `rb_thread_sleep(_forever / _deadly)`、`rb_thread_wait_for`、
  `rb_thread_interrupted`（`pending_interrupt?`）、`rb_thread_fd_close`
  （何もしない）、`ruby_thread_has_gvl_p`（`rb_nogvl` の関数の中だけ 0）。
- **例外**: `rb_make_exception`（eval.c の写し）、`rb_syserr_new_str`、
  `rb_syserr_new_path_in` / `rb_syserr_fail_path_in` /
  `rb_sys_fail_path_in`（CRuby と同じく公開ヘッダには宣言しない）、
  `rb_error_frozen`、`rb_error_frozen_object`（`rb_exec_recursive` で
  inspect し、再帰すれば " ..."）、`rb_frozen_error_raise`（`receiver`
  付き）、`rb_class_modify_check`、`rb_errno` / `_ptr` / `_set`、
  `rb_bug_errno`、`rb_interrupt`、`rb_exit`、`rb_f_exit` / `abort` /
  `exec` / `kill`。`rb_set_errinfo` は例外でも nil でもない値に
  TypeError（`assigning non-exception to $!`）。
- **IO**: `rb_io_closed_p`、`rb_io_path`、`rb_io_timeout` /
  `rb_io_set_timeout`、`rb_io_ungetc` / `ungetbyte`、`rb_io_bufwrite`、
  `rb_io_open_descriptor`（FMODE をモード文字列に、path・timeout・
  encoding を設定）、`rb_cloexec_open` / `dup` / `dup2` / `fcntl_dupfd` /
  `pipe`（ヘッダにだけあった）、`rb_pipe`、`rb_fdopen`。
  `rb_io_maybe_wait` は閉じた IO に IOError（CRuby と同じく最初に
  `rb_io_check_closed`）、`rb_io_mode` は記述子の `O_APPEND` から
  `FMODE_APPEND` を立てる。
- **GC**: `rb_gc_count`、`rb_gc_stat`、`rb_gc_latest_gc_info`（型の検査は
  層、値は `GC.latest_gc_info`。core に無い: #2107）、
  `rb_gc_adjust_memory_usage` / `rb_gc_force_recycle`（何もしない）、
  `rb_gc_disable_no_rest`、`rb_gc_mark_values`、`rb_define_finalizer` /
  `rb_undefine_finalizer`。
- **プロセスとファイル**: `rb_waitpid`（`Process.waitpid2` なので `$?`
  も立つ。失敗は例外でなく -1 と errno。core の Errno 例外は `errno` が
  nil なので、そのときはクラスの `Errno` を読む: #2110）、`rb_syswait`、
  `rb_detach_process`、`rb_spawn`、`rb_proc_times`、`rb_last_status_get`、
  `rb_file_expand_path` / `absolute_path`（`rb_file_s_*` も）、
  `rb_file_dirname`、`rb_file_directory_p`、`rb_file_size`。
- **その他**: `rb_ident_hash_new`、`rb_gcd(_normal)`、`ruby_setenv` /
  `ruby_unsetenv`（`ENV` 経由。逆向きに、拡張が `setenv(3)` した値を
  `ENV` が見ないのは core の問題: #2109）、`ruby_signal_name`、
  `rb_sourcefile` / `rb_sourceline`（呼び出した Ruby の
  `caller_locations`。`Init_` の中では拡張のパスと行 0）、`rb_frame_method_id_and_class`。
- **既存の関数の直し**: `rb_str_format` が引数を 1 つの Array にまとめて
  `format` に渡していた。`rb_enumeratorize_with_size` が size 関数を
  無視していた（`to_enum` の size ブロックから `size_fn(obj, args,
  enum)` を呼ぶ）。`rb_class_new` が `Class`・特異クラス・クラス以外を
  親に取れた（`rb_check_inheritable`）。`rb_define_class(_under)` が既存の
  クラスの superclass の食い違い、クラスでない定数、`super == 0` を
  見ていなかった（class.c と同じ文言で TypeError / ArgumentError）。
  `rb_undef_method` が未定義の名前で NameError を出していた（CRuby は
  何も言わない。凍結したクラスなら FrozenError）。`rb_define_const` /
  `rb_const_set` が既存の定数の上書きで `already initialized constant`
  を出さなかった（`const_set` を通す）。
- **core 側で見つけたもの**（Issue のみ）: `GC.latest_gc_info` が無い
  （#2107）、allocate しただけの IO が "uninitialized stream" でなく閉じた
  IO に見える（#2108）、拡張の `setenv(3)` が `ENV` に見えない（#2109）、
  組み込みが上げる `Errno` 例外の `errno` が nil（#2110）、
  `IO#readpartial` が空のバッファで頼んだ以上を読み込む（#2111）。
- **試験**: `tests/capi/capi_procio.c` が上の関数を CRuby と比べる。
  ruby/spec `optional/capi` は 1525 例・1359 通過から 1422 通過に
  （既に通っていた例で新たに落ちたものは無い）。

### 3.29 digest も CRuby の C 拡張に（段階 21）

`Digest` は `stdlib/digest.rb`（Ruby）と `ext/digest` crate（RustCrypto の
md-5 / sha1 / sha2 による一括ハッシュ `String.__digest`、C API 層より前に
書かれたもの）で、入力を全部バッファしてから最後にハッシュしていた。
`Digest.hexencode`、`digest/bubblebabble`、`digest/rmd160` が無く、
`#==` が `to_str` を持つ相手を見ず、`#size` が `#length` の別名でなく、
`update` を定義しないクラスの `#<<` が NoMethodError になっていた
（issue #2334、ruby/spec `library/digest` 13F 7E）。CRuby 4.0.9 の
`ext/digest`（digest gem 3.2.1）をそのまま層でビルドして同梱する。

- **ソース**: `monoruby_capi/ext/digest/`。`digest.c` と各アルゴリズムの
  `*init.c` と C 実装は CRuby のまま。CommonCrypto 版（`*cc.h`、CRuby の
  macOS 既定）は持たず、どのターゲットも同梱の C 実装をビルドする
  （出力は同じ）。Ruby 側（`stdlib/digest.rb`、`digest/{version,loader}.rb`、
  `digest/sha2.rb`、`digest/sha2/loader.rb`）も CRuby の `lib/` のまま。
  `stdlib/digest/{md5,sha1}.rb` は消した（CRuby にも無い）。`ext/digest`
  crate も削除し、使い手のいなかった `String.__hmac` / `__pbkdf2_hmac`
  （OpenSSL が C 拡張になってからはテストだけが呼んでいた）も消えた。
- **入れ子の拡張**: CRuby と同じく `digest.so` と
  `digest/{md5,sha1,sha2,rmd160,bubblebabble}.so` の 6 つに分かれる。
  `build.rs` は `Ext::name` の `/` をそのままサブディレクトリにし、
  インストールも 1 段下までたどる（`capi_extension_files`）。`require` は
  ディレクトリ 1 段の `.so` 候補（`digest/md5.so`）も、`<ext dir>/digest/md5.so`
  があれば同梱の拡張として `$LOAD_PATH` の探索より前に答える
  （`bare_native_stem` / `ext::find_extension`）。以前はここでホストの
  CRuby の `digest/bubblebabble.so` に当たって LoadError になっていた。
  `$LOAD_PATH.resolve_feature_path("digest/md5")` は CRuby と同じ `:so`、
  `$LOADED_FEATURES` の並びも CRuby と同じになる。
- **拡張をまたぐ Data**: `digest/md5.so` は自分のクラスの `metadata`
  （`Data_Wrap_Struct(0, …)`）を作り、`digest.so` がそれを
  `Data_Get_Struct` で読む。拡張はそれぞれ層の複製をリンクしているので、
  Data の `MrNativeOps` が拡張ごとに別のポインタになり、`mr_native_data`
  のポインタ比較では他の拡張の Data が読めなかった（`wrong argument
  type … (expected Data)`）。層の表に `"monoruby_capi Data 1"` という名前
  （数字は `struct capi_data` の版）を付け、`ext::same_payload_kind` は
  同じ表か、どちらもこの名前の表なら同じ種類とみなす。CRuby の T_DATA は
  拡張をまたいで一つなので、それに合わせたもの。Rust の拡張の表は
  名前が違うので今まで通りポインタで区別される。
- **層に足したもの**: `ruby/ruby.h` が `RUBY` を define する（CRuby の
  `ruby/defines.h` と同じ。`sha2.h` などがこれで記号名の付け替えと整数型を
  選ぶ）。`ruby/config.h` に `HAVE_PROTOTYPES`（CRuby の config.h と同じ。
  無いと `sha2.h` が K&R 形式の宣言 `int f();` を出し、C23 のコンパイラが
  `int f(void)` と読んで定義と食い違うとして拒む）。`rb_ivar_defined` の隠し名（`@` で始まらない ID）は
  `rb_ivar_get` のキャッシュ済みシンボルを通す（以前は毎回名前を作って
  intern していた。digest.c は呼ぶたびにクラスの `metadata` を探す）。
- **速さ**（release、`Digest::SHA256.hexdigest` に 33 バイト）: 1 回
  13.1k Ir → 24.0k Ir。クラスメソッドから `new`・`initialize`・
  `digest`・`reset`・`update`・`finish` と C 拡張どうしの `rb_funcall`
  が続き、1 回の行き来が 2〜3k Ir かかる。1 MB の SHA-256 は RustCrypto
  （SHA-NI）より 4〜5 倍遅く、CRuby とは同程度。逐次の `update` は
  バッファしてから一括でハッシュしなくなったので速い（64 MB の SHA-1 で
  約 2 倍）。Rails は既定で `OpenSSL::Digest` を使い、rubygems のハッシュも
  OpenSSL なので、`Digest::*` を小さな入力で大量に呼ぶ経路は少ない。
- **結果**: ruby/spec `library/digest` 129 例 0 失敗、`library/openssl`
  も変わらず 0 失敗。`tests/digest.rs` の
  `digest_library_matches_cruby` が #2334 の各項目と `$LOADED_FEATURES` を
  CRuby と比較する。
- **SHA-2 は libcrypto で**（2026-12）: `build.rs` が OpenSSL を見つけたら
  （`openssl_link`、`openssl.so` と同じもの）、`digest/sha2.so` を
  `-DSHA2_USE_OPENSSL` で libcrypto の `SHA256_*` / `SHA512_*` の上に
  ビルドする（`Ext::openssl_variant`）。`sha2/sha2ossl.h` は digest gem 3.0
  まで（CRuby 2.x）あったヘッダをそのまま戻したもので、`sha2init.c` に
  その `#if` 分岐を戻したのが CRuby のファイルへの唯一の変更。OpenSSL 3 では
  非推奨の低レベル API だが残っており、SHA-NI / AVX2 のアセンブリで走る。
  コンパイルかリンクに失敗したとき、OpenSSL が無いときは今まで通り同梱の
  `sha2.c`。Rails の ETag（`Rack::ETag`）は毎レスポンスの本体を
  `Digest::SHA256` にかけるので効く: 4 KB で 14.1 → 4.3 µs、83 KB で
  265 → 54 µs（CRuby の `Digest::SHA256` は同梱 C のままで 12.6 / 250 µs）。
  MD5 / SHA1 / RMD160 は同梱 C のまま。

### 3.30 `ruby/debug.h`: TracePoint と debug inspector（段階 22）

`rails new` の Gemfile に入る debug と bindex（web-console の依存）が
`ruby/debug.h` を使っており、ヘッダが無いためビルドできなかった（#2325）。
TracePoint 本体（`doc/tracepoint.md`）と一緒に入れた。設計の詳細は
そちらの §6。

- **ヘッダ**: `include/ruby/debug.h`。`RUBY_EVENT_*`・`rb_event_flag_t`・
  `rb_event_hook_func_t` は CRuby の `ruby/internal/event.h` と同じく
  `ruby.h` から見える（値も同じ）。
- **TracePoint**: `rb_tracepoint_new` は C 関数をブロックにした Proc を作って
  `TracePoint.__new(flags, proc)` を呼ぶ（関数ポインタと `data` は
  `rb_set_end_proc` と同じく Integer で運ぶ）。`rb_tracepoint_enable` /
  `_disable` / `_enabled_p` は TracePoint のメソッド。`rb_tracearg_*` は
  `Kernel.__tp_attr` を呼ぶ: イベントは実行コンテキストのものなので
  `rb_trace_arg_t *` は何も運ばない。monoruby が上げないイベント
  （`RUBY_EVENT_C_CALL` や `RUBY_INTERNAL_EVENT_NEWOBJ` など）を含む TracePoint は
  `rb_tracepoint_enable` で NotImplementedError。`RUBY_EVENT_LINE` / `CALL` /
  `RETURN` / `B_CALL` / `B_RETURN` は TracePoint の第 2 段（trace mode）で
  上がるようになった。
- **debug inspector**: `rb_debug_inspector_open` が `caller_locations(0)` と
  `Kernel.__debug_frames`（同じ並びのフレームごとの `[self, class, binding]`）
  を取って関数を呼ぶ。Binding は Ruby のフレームでその場でキャプチャできる
  ものだけ（コンパイル済みの呼び出し元は chain deopt で変換する）、
  `rb_debug_inspector_frame_iseq_get` は Ruby のフレームの命令列オブジェクト
  （`TracePoint::InstructionSequence`、`doc/tracepoint.md` §4.12）。debug gem が
  使う `rb_iseqw_to_iseq` / `rb_iseq_realpath` / `rb_iseq_path` もある
  （`rb_iseq_t *` はそのオブジェクト）。
- **テスト**: `tests/capi/capi_trace.{c,rb}`（C のフック、`rb_tracearg_*`、
  inspector、`:raise` のフックの中から inspector を開く bindex の形）を
  CRuby と比較。ruby/spec `optional/capi` の `debug_spec` と
  `tracepoint_spec` は全通過。
- **gem**: bindex 0.8.1、debug_inspector 1.2.0、debug 1.11.1 の拡張が
  monoruby の `gem install` でビルドでき、bindex と debug_inspector は CRuby と
  同じ出力になる。debug はデバッガとして動く（`doc/tracepoint.md` §6.3）。
- **未実装**: `rb_profile_frames` の系列、`rb_add_event_hook` /
  `rb_remove_event_hook` の系列、`rb_postponed_job_*`（§3.16 のスタブ）。

### 3.31 `ruby/config.h` を CRuby の答えに揃える（段階 23）

CRuby の `ruby/config.h` は configure がホストごとに書く約 490 個の
`#define` で、層の config.h には `DLEXT` / `SOEXT`（#2333）を含めて 70 個ほど
しかなかった（#2324）。拡張は `HAVE_*` や `NUM2MODET`・`rb_pid_t`・
`NOINLINE` などを自前で確かめずに使うので、無い名前はコンパイルエラーか、
CRuby と違うコードパスになる。

- **出どころ**: CRuby 4.0 の x86_64-linux（4.0.9 のソースから）、
  aarch64-linux と arm64-darwin（Homebrew の 4.0.10 の bottle）の config.h。
  一つのヘッダで全ホストに答える:
  - ヘッダの `HAVE_*_H` は `__has_include`（このホストの答え）。CRuby が
    Linux だけ / macOS だけで探すヘッダはそこでだけ探す
    （`execinfo.h` は glibc にもあるが CRuby の Linux 版は定義しない）。
  - 型・関数の `HAVE_*` は CRuby のその OS での答え。glibc 2.17 より新しい
    関数（`getrandom`、`copy_file_range`、`statx`、`arc4random_buf`、
    librt から移った `timer_create` など）は出た版で `__GLIBC_PREREQ` を見る。
    答えの無い libc（musl など）はヘッダと型だけ。
  - コンパイラの組み込み（`__builtin_*_overflow_p`、`__optimize__` 属性）は
    gcc だけ、関数の alias は Mach-O 以外だけ。無いときの `FUNC_MINIMIZED` /
    `RUBY_ALIAS_FUNCTION_TYPE` などは attributes.h の代替定義で、clang で
    ビルドされた macOS の CRuby と同じ展開になる。CRuby の答えは CRuby を
    ビルドしたコンパイラのものなので、Linux で clang を使って拡張を作ると
    ここだけ gcc 製の CRuby と違う（clang に無いものを約束しない）。
  - `HAVE_STDBOOL_H` は定義するがテストでは比べない。configure を作った
    autoconf の版で有無が変わる（リリース tarball からの 4.0.9 にはあり、
    ruby/setup-ruby の 4.0.9 には無い）。
  - 型の変換（`NUM2MODET`・`DEVT2NUM`・`RLIM2NUM`・`OFFT2NUM`・`CLOCKID2NUM`
    と `PRI_*_PREFIX`・`SIGNEDNESS_OF_*`）は OS ごと（macOS の `mode_t` は
    unsigned short、`dev_t` は int、`off_t` / `rlim_t` は long long）。
    ruby.h の重複していた定義（`PIDT2NUM`、`rb_pid_t` の typedef、
    `PRI_64_PREFIX` が常に `"l"` だったもの）はこちらに移した。
  - 属性マクロは拡張から見える CRuby の値、つまり
    `ruby/backward/2/attributes.h` が上書きした後の展開
    （`ALWAYS_INLINE(x)` は `inline` を含む、`DEPRECATED_BY` は `"by: "`）。
- **入れないもの**: libruby を表す名前。`HAVE_LIB*`（libruby がリンクする
  ライブラリ）、Linux の `crypt`（libcrypt にあり monoruby はリンクしない）、
  CRuby のソースを指す `THREAD_IMPL_H` / `COROUTINE_H` /
  `STACK_END_ADDRESS` / `SPT_TYPE` / `RB_DEFAULT_PARSER`。`USE_YJIT` /
  `USE_ZJIT` / `USE_MODULAR_GC` は 0。
- **順序**: CRuby と同じく ruby.h は config.h を最初に（`RUBY_EXTCONF_H` より
  前、システムヘッダより前に）読む。config.h の feature-test マクロ
  （`_GNU_SOURCE`、`_DARWIN_C_SOURCE` など。`#ifndef` で囲んである）が
  システムヘッダに効くので、`HAVE_PIPE2` / `HAVE_MEMRCHR` が約束する宣言が
  見える。`ruby/st.h` と `ruby/assert.h` も config.h から始める。
- **`RUBY_PLATFORM`**: build.rs がインストール先に
  `include/ruby/monoruby_platform.h` を書き、インタプリタの `RUBY_PLATFORM`
  （macOS の Darwin の版を含む）と同じ文字列にする。無いとき（ソース木を
  直接 `-I` したとき）は `globals::ruby_platform` の既定値。
- **テスト**: `tests/capi/capi_config.{c,rb}` が CRuby の config.h の名前
  （上の除外を除く約 480 個）の展開、型の大きさ・符号・変換、属性マクロの
  使い方、feature-test マクロで見える宣言（`memrchr`・`pipe2`・
  `getresuid`・`major`）を CRuby と比較する。gcc の x86_64-linux では
  完全に一致する。

### 3.32 psych も gem の C 拡張に（段階 24）

`Psych` の C 側は、Rust の拡張 `ext/psych`（crate `psych_native`）が
`gem/psych/psych.rb` という代役の下で libyaml-safer（libyaml 0.2.5 の Rust
への移植）を動かしていた。psych gem 5.3.1（CRuby 4.0.9 が同梱する版）の
`ext/psych` をそのまま層でビルドして同梱し、代役と Rust の拡張を消した。

- **ソース**: `monoruby_capi/ext/psych/`。`psych*.c` / `psych*.h` は gem の
  `ext/psych` のまま（MIT）。libyaml 0.2.5 の `yaml.h` と `src/*.c` を
  `yaml/` に置き、拡張にそのままコンパイルして入れる（MIT、`yaml/License`）。
  ホストの libyaml は要らない。libyaml 自身のビルドが `config.h` で足すのは
  版のマクロだけなので、`build.rs` が `-D` で渡す。Ruby 側の `gem/psych.rb`
  と `gem/psych/` は gem の `lib/` そのままになった（`require 'psych.so'`
  が `<install root>/ext/psych.so` に当たる）。
- **層に足したもの**: 例外の隠しインスタンス変数 `mesg`。CRuby は例外の
  メッセージを `mesg` に持ち、psych の `build_exception` は
  `rb_obj_alloc` した例外に `rb_iv_set(e, "mesg", m)` する。monoruby では
  メッセージは例外のフィールドなので、ABI の `ivar_get` / `ivar_set`
  （`_sym` も）は例外の `/mesg` をそこへつなぐ（`ext::ivar_get_value` /
  `ivar_set_value`。nil はクラス名に戻る）。以前はこれが通らず、
  `YAML.unsafe_load` した例外のメッセージがクラス名になっていた。
- **速さ**（release、psych-load の YAML 3 ファイルを 1 周 `Psych.load`、
  callgrind の定常値）: 113.4M Ir → 110.2M Ir（−2.8%）。libyaml-safer は
  同じ構文解析に C の libyaml の約 2 倍の Ir を使っていた。イベントごとの
  `rb_funcall` 2 回と文字列生成で層を越える分（約 5.7M）は残るが、それを
  差し引いても速い。同じ C の libyaml を Rust の拡張から呼ぶ形は 104.1M
  だったが、CRuby の C 拡張をそのまま使う方針を採った。
- **結果**: `tests/psych.rs`・`tests/yaml_scalars.rs` は変更なしで通る
  （出力は CRuby の oracle と一致）。`tests/capi/capi_value.rb` が例外の
  `mesg` の読み書きを CRuby と比べる。

### 3.33 ffi の C 拡張が手直しなしで動くところまで（段階 25）

ffi gem 1.17.4 の `ffi_c`（`gem install ffi --platform ruby`）は層で
ビルドできていたが、動かすには拡張側に 7 行の手直しが要り、gem 自身の
スペック（`spec/ffi`、5,033 例）は 5,008 例通過・1 例ハングだった。層の穴を
3 つ塞ぎ、手直しなしで 5,014 例通過・ハング 0 になった（残りは
`ObjectSpace.memsize_of` の 10 例、Fiddle のクロージャを拡張から呼ぶ 3 例
〔#2608〕など）。

- **あとから付いた alloc 関数を既存のサブクラスへ**（#2594）。CRuby は
  インスタンスを作るときにスーパークラスの鎖をたどって alloc 関数を探すので、
  `rb_define_class_under(..., "Number", Field)` のあとで
  `rb_define_alloc_func(Field, f)` しても `Number.new` は `f` を通る。
  monoruby はクラスごとに alloc 関数の写しを持つので、
  `class_set_alloc` が `MR_ALLOC_DEFINE` のときに既存のサブクラスへ配る
  （`ext::inherit_native_alloc`）。配る先は自前の alloc 関数を持たない
  クラスだけ（`ClassInfo::alloc_own`）。自前とみなすのは
  `rb_define_alloc_func` / `rb_undef_alloc_func` されたクラスと、
  **`class` 文で作ったクラス**。CRuby の `vm_declare_class` は
  `rb_define_alloc_func(c, rb_get_alloc_func(c))` で定義時の alloc 関数を
  クラスに写すので、`class S < B; end` のあとで `B` に alloc 関数を付けても
  `S.new` には届かない（`Class.new(B)` と `rb_define_class` のサブクラスには
  届く）。配るのを止めたクラスの下にも配らない。
- **Fiddle から呼ばれた拡張の関数が Ruby を呼べるように**（#2595）。ffi の
  コールバック（libffi のクロージャ）を Fiddle で呼ぶと、拡張の C 関数が
  層のどのフレームにも入らずに走る。以前は `ruby_native_thread_p()` が 0
  になり、ffi はそれを「Ruby のスレッドではない」と読んで非同期コールバック
  用のスレッドに仕事を回し、そのスレッドが GVL を取れずに止まっていた。
  Fiddle の呼び出しの間はその `Executor` / `Globals` が走っているファイバーの
  `Executor::callback_scope` に置かれている（Fiddle 自身のクロージャが使う）
  ので、ABI の `foreign_ctx` がそれを `MrContext` として渡す。`capi.c` の `frame()` は
  層のフレームが無いとき `ambient_frame()` に落ち、C への呼び出し 1 回
  （通し番号で見分ける）につき 1 つのフレームをこの文脈で使う。その
  呼び出しが戻るときに、ABI の `foreign_return` で頼んでおいた関数を
  インタプリタが呼び、フレームとそのバッファを捨てる（呼び出しは入れ子に
  なるので、内側が終わっても外側のバッファは残る）。temp スタックは
  `call_with_cif` が呼び出し前の高さに戻す。フレームは約 600
  バイトあるので、必要になったスレッドでだけヒープに確保し、層のスレッド
  ごとの状態（`struct capi_thread`、§3.34）からたどる。`capi_cur` には
  しない（`frame_restore`）: 関数がいつ終わったかは層には分からず、残すと
  次の呼び出しが、もう無いかもしれないファイバーの `Executor` を使う。`ruby_native_thread_p()` は層のフレームがあるか
  `foreign_ctx` が 0 以外なら 1。このフレームに `setjmp` は無く、例外の
  行き先は次の「例外の行き先」のとおり。
  monoruby の Fiddle は GVL を持ったまま呼ぶので、
  `ruby_thread_has_gvl_p()` はここで 1（CRuby の Fiddle は既定で GVL を
  放すので 0。`need_gvl: true` なら同じ）。
- **拡張のメソッドから呼ばれた `Fiddle::Closure`**（#2608）。クロージャの
  関数ポインタを拡張の C 関数が呼ぶと、Fiddle の呼び出しの中ではないので
  走らせるインタプリタが見つからず、警告を出して 0 を返していた。いまは
  拡張へ入る口（`ext::enter`: メソッド、`Init_`、グローバル変数のフック）も
  `callback_scope` に自分の `MrContext` を登録する。クロージャの中で上がった
  例外は C のフレームを巻き戻せないので `Executor::callback_notes` に置かれ、
  拡張の関数が戻ったところで上がる（CRuby は `longjmp` でその場から抜ける
  ので、C 関数の残りは走らない）。
- **別の拡張からポインタで呼ばれた拡張の関数**（#3086）。拡張はそれぞれ
  層の写しを持つので、拡張 A の C 関数を拡張 B のメソッドがポインタで
  呼ぶと、A の層にはフレームが無い。`foreign_ctx` は Fiddle の呼び出ししか
  見ておらず、「called outside a Ruby call」で abort していた。いまは
  いちばん内側の C への呼び出し（`callback_scope.target`）の文脈を渡す。
  通し番号は聞かれたときに初めて振る（`Executor::callback_notes`）ので、
  聞かれない呼び出しの費用は変わらない。
- **例外の行き先**（#3088）。ポインタで呼ばれた関数から例外が出るとき、
  行き先のフレームは別の拡張の層にある（呼んだ側のメソッド、その
  `rb_protect` など）。層はそれぞれ自分の鎖（`capi_cur`）しか知らず、以前は
  自分の鎖の先頭へ飛んだので、鎖が空なら abort し、外側に自分のメソッドが
  あれば途中の `rescue` / `ensure` / `rb_protect` を飛び越えた。いまは
  ロード時に各層が `MrLayer`（いまのフレームの番地、その付け替え、そこへの
  `longjmp`）を ABI の `layer_register` で届け、`capi_unwind` は
  `running_layer` に行き先を尋ねる。インタプリタは、いまのスタック位置と
  いちばん内側の C への呼び出しが登録した番地（`callback_scope.target`）の
  間にあるフレームのうち、いちばん内側のものを選ぶ。どちらも同じ
  マシンスタック上にあるので、別のファイバーのフレームや、もう無いフレームは
  この範囲に入らず、間にインタプリタ（Rust）のフレームも無い。
  フレームが無く、その呼び出しが Fiddle のもの（ffi gem の置き換え版の
  呼び出しも同じ、#3106）なら、libffi の `ffi_call` を包む短い
  アセンブリの関数（`ffi_call_landing`、builtins/fiddle.rs）へ飛び、
  `Fiddle::Function#call` がその例外を上げる。`setjmp` と違い、callee-saved
  レジスタを積んでスタックの位置を記録するだけで、読み戻すのは例外のとき
  だけなので、費用は小さな呼び出しで 2% 足らずで、GVL を持ったままの
  呼び出しすべてに付ける。行き先を尋ねるのは例外のときだけである。
- **Ruby が走る間は `capi_cur` を空にする**（#3097）。C 関数が Ruby を呼ぶ
  口（`rb_funcallv`、`rb_yield` など）は、呼ぶ前に `capi_cur` を NULL にし、
  戻ったら元に戻す（`frame_leave` / `frame_return`）。残しておくと、その下で
  ポインタから呼ばれた同じ拡張の関数が外側のメソッドのフレームを使い、
  別のファイバーの `Executor` や終わった呼び出しの文脈で動き、
  `rb_block_given_p` も外側のメソッドのブロックを答えた。ポインタで
  呼ばれた関数のブロックは、呼んだメソッドのもの（ABI の `foreign_block`）。
  ポインタで呼んだ側の拡張は、自分の C コードが別の拡張の関数を呼んだことを
  知らないので `capi_cur` を空にできない。そこで、呼ばれた側が Ruby を呼ぶ
  ときと `rb_protect` に入るときに `MrLayer` を通して空にし、戻ったら元に
  戻す（`hide_caller` / `show_caller`）。`rb_exec_recursive` が使う
  「いま走っているメソッド」は鎖をたどれなくなったので、C のブロックの
  フレームが、作ったメソッドを覚えておく（`last_func`）。
- **GVL を放した区間から Ruby へ戻る**（#3005）。`rb_thread_call_without_gvl`
  の関数（や `blocking: true` の ffi 関数）が呼んだクロージャは 0 を返し、
  `rb_thread_call_with_gvl` は関数を呼ばずに NULL を返していた。いまは
  どちらも GVL を取り直して走る（`scheduler::with_gvl_again`、
  `doc/threads.md` §12.7。ABI は `call_with_gvl`）。
  `rb_thread_call_with_gvl` の関数で上がった例外は、まずその場の
  フレームで受けて GVL を放し直し、区間が自分の `rb_nogvl` のものなら
  そこまで `longjmp` するので、CRuby と同じく区間の残りは走らない
  （`call_with_gvl` に自分の `nogvl_trampoline` を渡し、いまの区間が
  それで始まったものかをインタプリタに答えさせる）。クロージャと、よその
  区間（Fiddle や別の拡張）の場合は区間が戻ってから上がる。
  `ruby_thread_has_gvl_p` も区間を誰が始めたかによらずインタプリタに聞く。
- **`long` を超える `to_int` の答え**（#2596）。`NUM2ULL` / `NUM2ULONG` /
  `rb_to_int` に `to_int` を持つオブジェクトを渡すと、変換はコアの
  `int_get`（C の `long` まで）に任せていたので、`to_int` が 2**63 以上を
  返すと RangeError になっていた（ffi の `:uint64` フィールドに
  `FFI::Pointer` を入れると起きる）。層が先に `to_int` を 1 回呼び
  （`to_int_value`）、Integer が返ればそれを符号なしの変換に渡す。Integer
  以外が返れば CRuby の文言で TypeError。範囲外の Bignum の文言も CRuby に
  合わせた（「bignum too big to convert into 'unsigned long'」と
  「bignum out of range of unsigned long」）。

`tests/capi/capi_gaps.{c,rb}` が 3 つとも CRuby と比べる（Fiddle から呼ぶ
関数は `need_gvl: true` で作る）。

同じ PR で、拡張ではなく置き換え版 `gem/ffi_c.rb`（ホストの ffi gem の
Ruby 側の下で Fiddle の上に載る）にも、ffi_c.so が C で定義していて
置き換え版に無かった定義のうち安いものを足した: `Buffer` / `Struct` の
`alloc_in` ほか 6 つ、`:varargs` の関数（`VariadicInvoker#invoke`、C の
既定の引数昇格込み。型の並びごとに呼び出しを 1 つ用意して持つ）、
`FFI.errno`（外部呼び出し直後の errno を Fiddle が覚える。
`Fiddle.last_error` も同じ値）、`DynamicLibrary` の LoadError に dlerror の
文言（gem の Ruby 側がそこからリンカスクリプトの指す先を読むので
`ffi_lib "m"` が通る）、`AbstractMemory#get` / `#put` / `#total` /
`#clear`、`Pointer#order` / `#autorelease?`、`TYPE_*` 定数、`put_*` が
レシーバを返すこと、`:pointer` 引数に Integer を渡したときの
ArgumentError。同じスペックで 1,388 例通過・82 例でプロセスが落ちる状態
から 4,787 例通過・13 例になった（残りは構造体の配列フィールド、
`StructLayout#members`、long double、`:buffer_out` の戻り値など、#2587
と #2599）。その後、残りの大半も埋めた（#2952、#3046、#3036 で 5,013 例）。
構造体・共用体の値渡し（`Struct.by_value`）は Fiddle の型の並びに
`[サイズ, アラインメント, 要素の型...]` の配列を書けるようにして libffi の
構造体型を作り、`:long_double` は 10 進の数字列で Rust 側とやりとりして
Ruby 側で BigDecimal にする。Ruby が作っていないスレッドからのコールバックは
Ruby のスレッドに渡して走らせる（`doc/threads.md` §12.7、5,020 例）。通らない
のは `ObjectSpace.memsize_of`（10 例: 代替実装のオブジェクトは Ruby の
オブジェクトで、フィールドがセルの 64 バイトに収まるので、`Object.new` より
大きくならない。本物の `ffi_c` をビルドして使えば通る）。
`Fiddle::Function` には `to_i` / `name` / `abi` / `need_gvl?` / `to_proc` と
`name:` / `need_gvl:` キーワードを足した（#2598）。`gem_tests/tests/gems/ffi.rs` が CRuby の本物の ffi と比べる。

- **`rb_data_type_t` の `dsize` が呼ばれるようになった**（#1951）。
  `ObjectSpace.memsize_of` / `memsize_of_all` / `count_objects_size` は、
  層の `struct capi_data` の大きさに `dsize` の答えを足す。
  `MrNativeOps` に欄を足すと ABI が変わるので、`MrApi` の末尾の
  `native_set_size` で「この種類の payload の大きさを答える関数」を
  拡張の読み込み時に登録する（古い monoruby では登録しないだけ）。
  `dsize` のない型と untyped の Data はセルと `struct capi_data` だけ。
  本物の `ffi_c` のスペックの `memsize_of` の 10 例はこれで通る。

### 3.34 スレッドごとの状態は TLS のポインタ 1 個の先に（#2623）

層は拡張ごとに静的リンクされる（§3.1）ので、`capi.c` の `__thread` 変数は
拡張 1 つにつき 1 組ある。以前は現在のフレーム（`capi_cur`）、書き戻し待ちの
`struct rb_io`、`rb_errinfo`、GC のマーカーなど 12 個が別々の `__thread`
変数で、拡張 1 つの TLS ブロックは 144 バイトだった。

glibc が `dlopen` したモジュール全体に配る静的 TLS は 512 バイト
（`glibc.rtld.optional_static_tls`）で、そこに入らなかったモジュールの
`__thread` アクセスは毎回 `_dl_tlsdesc_dynamic`（18 命令）で解決される
（入れば `_dl_tlsdesc_return` の 3 命令）。144 バイトでは 3 つしか入らない
ので、プロセスが 4 つ目以降に読んだ C API 拡張は、どれも呼び出しが約 5%
遅かった。どの拡張がそうなるかは読み込み順で決まり、Rails のように 10 個
以上読むプロセスではほとんどが遅い側だった。

- **構造体 1 つにまとめる。** 状態はすべて `struct capi_thread` に入れ、
  `__thread` 変数はそこへのポインタ `capi_tp` だけにした。TLS ブロックは
  8 バイトで、64 個の拡張が静的 TLS に入る。65 個目からは読み込みは
  失敗せず、以前と同じ遅い経路になるだけ。
- **初期値は読み取り専用の番兵。** `capi_tp` は「まだ層に入っていない
  スレッドの状態」である `const` の `capi_thread_none` を指して始まるので、
  読む側に「未確保か」の検査は要らない（`frame()` は `capi_tp->cur` を
  読むだけ）。スレッド自身の構造体は、最初に書く可能性のある場所で
  `capi_own()` が確保する: インタプリタからの入口（`capi_dispatch` ほか、
  `cur` を書く）、`ambient_frame`、それ以外のフィールドへの書き込み。
  呼び出しから戻って `cur` を書き戻すところはフレームのあるスレッドなので
  `capi_tp` をそのまま使う。番兵は `.rodata` にあり、確保前に書くコードが
  あれば全スレッド共有の初期値を黙って壊すのではなくその場で落ちる。
- **解放。** 構造体は pthread キーのデストラクタ（`capi_thread_free`）が
  スレッド終了時に解放する。Fiddle から呼ばれたとき用のフレーム（§3.33）も
  ここからたどる（別の pthread キーだったものを 1 つにした）。空きの
  `struct capi_io` と `rb_sourcefile` の文字列も一緒に解放する（以前は
  スレッド終了で漏れていた）。
- **`initial-exec` にはしない。** ポインタに
  `tls_model("initial-exec")` を付けるとアクセスは 2 命令になりさらに
  1.3% 速いが、静的 TLS が尽きたとき遅い経路に落ちるのではなく `dlopen`
  自体が失敗する（215 個目で「cannot allocate memory in static TLS
  block」）。テストハーネスはインタプリタごとに拡張の私的な写しを読むので
  届く数である。
- **インタプリタ側には持たない。** 拡張の中の `rb_*` 関数はコンテキストを
  引数にもらえないので、状態をインタプリタに置くと ABI の関数呼び出しで
  取りに行くことになる。試作は今の遅い経路よりさらに 5% 遅かった（関数
  呼び出しは TLS ディスクリプタと違い呼び出し側のレジスタを壊し、結果を
  関数内で使い回せない）。

callgrind の命令数（release、`Date.new` / `+` / `yday` / `jd` /
`strftime` を 60,000 回。同じ 6 つの拡張を読み、date の順番だけ変える）:

| | 変更前 | 変更後 | 差 |
|---|---|---|---|
| date を 1 番目に読む | 903.5 M | 904.9 M | +0.16% |
| date を 6 番目に読む | 949.4 M | 904.9 M | −4.68% |

4 番目以降に読んだ他の拡張では stringio（gets / read / write）−6.3%、
digest（`SHA256.hexdigest`）−6.7%、bigdecimal（四則 + round）−5.9%、
psych（`Psych.load`）−1.4%、zlib（deflate / inflate）−1.1%。1 番目の
+0.16% はポインタをたどる 1 命令の分。

`tests/capi.rs` の `capi_extension_tls_block_is_one_pointer` が、
インストールされた C API 拡張すべての `PT_TLS` が 8 バイト以下であることを
見る（`__thread` 変数を足すとここで落ちる）。すでに `gem install` した
C 拡張は、ビルドし直すまで古い層のまま（動作は変わらず、144 バイト使う）。
x86-64 では Rust 製の拡張の TLS は `__tls_get_addr` で読まれ、この 512
バイトは使わない。

### 3.35 Ractor ローカル記憶域: `ruby/ractor.h`（段階 26、#3087）

monoruby の Ractor は GVL の下のスレッドで、オブジェクトは隔離しない
（`builtins/ractor.rb`）。それでも `Ractor.current` は Ractor ごとに違うので、
Ractor ローカル記憶域は本物にした。`rb_ractor_local_storage_value*` /
`_ptr*` の 7 関数、`rb_ractor_make_shareable(_copy)` / `rb_ractor_shareable_p`、
`rb_ractor_std{in,out,err}(_set)` と、クラスを最初の使用で読む `rb_cRactor`
（変数ではなく式）がある。

- **main の値はキーの中**に置く。Ractor を使わないプログラムでは
  `Thread.__current_ractor` が nil を返すだけで、`Ractor` の autoload は走らない。
- **他の Ractor の値は Ractor オブジェクトの隠し ivar**（キーごとに 1 つ）に
  置く。値は 1 要素の Array（nil を入れたことと未設定を区別するため）、
  ポインタは `rb_ractor_local_storage_type` の `mark` / `free` を持つ TypedData
  なので、Ractor が回収されるときに解放される。
- CRuby と同じく、キーは解放されず、上書きは前のポインタを解放しない。

これで `ruby.h` が `HAVE_RB_EXT_RACTOR_SAFE` を定義できるようになった。この
マクロを見て static 変数と Ractor ローカル記憶域を切り替える拡張（ffi gem、
`ext/openssl` の `ossl_bn.c`）は後者になり、ffi gem のコールバックは
作った Ractor のスレッドで走る。

### 3.36 `ruby/atomic.h` と Ruby 4.1 の追加分（段階 27、#3146）

Ruby 4.1.0 が同梱する C 拡張（date、socket など）は、4.0.9 の層に無い名前を
使う。どれも足すだけで済み、4.0.9 向けの拡張の動きは変わらないので、pin を
動かす前に入れた。

- **`ruby/atomic.h`**: `rb_atomic_t` と `RUBY_ATOMIC_*` の一式。CRuby の
  ヘッダは処理系ごとの分岐を持つが、層の対象は GCC / Clang だけなので
  `__atomic_*` 組み込みだけで書いた。4.1 で増えた `RUBY_ATOMIC_SIZE_LOAD`
  もある。関数は要らず、インタプリタ側の追加も無い。
- **`rb_len_t`**: 長さの型（4.1 の新設）。CRuby 4.1 と同じく `long` と同じ幅で、
  `NUM2LEN` / `LEN2NUM`、`PRIdLEN`、`RB_LEN_MAX`、`HAVE_RB_LEN_T` も揃えた。
- **`rb_str_no_gvl_safe_acquire` / `_release`**: GVL を放している間に読む
  文字列を固定する。層では凍結した共有コピー（`rb_str_new_frozen`）で足りる。
- **`RUBY_TYPED_THREAD_SAFE_FREE`**: 4.1 のフラグ。層は解放を GVL の下で行う
  ので値は 0。

**`rb_data_type_t` の配置は変えていない**。4.1 では構造体の形が変わるので、
pin を 4.1 に動かすときに一緒に変える。

テスト: `tests/capi/capi_atomic.c`（CRuby 4.0.9 と比較。4.0.9 に無い
マクロは `#ifdef` の内側）。

### 3.37 ruby/spec `optional/capi` に残っていた差（段階 28、#3200〜#3203）

`optional/capi` の失敗を 69 件から 11 件に減らした（残りは §6 に挙げた制約）。

- **メソッド定義（#3200）**: 同じ C 関数を複数の名前・クラスに定義しても、
  それぞれが独立したメソッドになる（§3.17）。`rb_call_super` は自分の名前と
  所有クラスから次を探すので、その取り違えも無くなった。
- **`rb_str_*` の長さ（#3201）**: `RSTRING_PTR` が NUL を書くのは、その長さで
  まだ書いていないときだけ。`RStringInner::c_term` に「長さ + 1」を覚え、
  Rust 側がバッファを書き換えると 0 に戻る。以前は毎回書いていたので、
  `rb_str_set_len` の前に末尾より先へ書いたバイトが、2 度目の `RSTRING_PTR`
  で 1 つ壊れた。NUL の幅は UTF-16 で 2、UTF-32 で 4。
  `rb_str_modify_expand` / `rb_str_buf_new` は長さを変えずに容量だけを広げる
  （ABI `str_modify_expand`）。
- **`rb_errinfo`（#3202）**: 層の変数ではなくインタプリタ
  （`Executor::c_errinfo`、ファイバーごと）が持ち、Ruby の `$!` からも見える。
  例外が Ruby のフレームに届くと消える（CRuby の `vm_exec` と同じ）。
  `rb_rescue2` / `rb_ensure` は終わると前の値に戻す。その値は `rb_protect`
  の入口で 1 回読むので、例外の起きない `rb_rescue` は 1 回 178 → 197 Ir。
- **ブロック（#3203）**: `rb_proc_new` の Proc は `lambda?` が false
  （`ProcInner::c_function`）。`rb_block_lambda` は Proc で渡されたブロックを
  そのまま返す。C のメソッドの中の `rb_iter_break` は、いま動いている Ruby の
  ブロックの `break` と同じ（`runtime::iter_break`）。`rb_iterate` のブロックは
  最初の `rb_funcallv` が受け取る（`capi_thread.pass_block`）。
- **定数・クラス（#3203）**: 定数名でない名前の `rb_const_set` /
  `rb_const_get` / `rb_const_defined` は、Ruby からは見えない定数として働く
  （`rb_define_const` は警告も出す）。`rb_const_remove`、`rb_eFatal`、
  `inherited` を呼ばない `rb_class_new`、`rb_define_class` /
  `rb_define_module` / `rb_const_set` での `const_added`、
  `rb_str_locktmp` のロック。

テスト: `tests/capi/capi_{define,strbuf,errinfo,iter}.c`。

### 3.38 cgi/escape も CRuby の C 拡張に（段階 29、#3198、#3204）

`cgi/escape` は `stdlib/cgi/escape.rb`（Ruby 実装）が vendored の
`cgi/escape.rb` を隠していて、`escapeElement` / `unescapeElement` が無く、
`to_str` を持つ引数や不正なバイト列の扱いも違っていた（#3198）。CRuby 4.0.9 の
`ext/cgi/escape/escape.c`（cgi gem 0.5.1 と同じ）をそのまま
`monoruby_capi/ext/cgi/escape/` に置き、`ext/cgi/escape.so` としてビルドする。
Ruby 側は vendored の `cgi/escape.rb` で、CRuby と同じく
`require 'cgi/escape.so'` する。

足したのは `ruby/util.h` の `ruby_hexdigits`・
`ruby_digit36_to_number_table` と、`ruby_malloc_size_overflow` /
`ruby_malloc_add_size_overflow` の宣言と本体。前の 2 つが無いために、`gem install cgi`
の拡張はビルドできても読めなかった（#3204）。

速さ（1 回、`CGI.` の各メソッド、Ir は呼び出し側のループを除く）:

| | 以前 | いま |
|---|---|---|
| `escapeHTML`、27 バイト、置換なし | 840 | 1,551 |
| `escapeHTML`、22 バイト、置換 7 箇所 | 1,299 | 1,887 |
| `escapeHTML`、1,100 バイト（置換 350 箇所） | 30,813 | 17,188 |
| `escape` | 26,788 | 7,160 |
| `unescape` | 16,001 | 9,255 |
| `unescapeHTML` | 30,364 | 8,771 |

短い `escapeHTML` は層の入口の分だけ遅くなった（48 → 92 ns、CRuby は
106 ns）。テンプレートが使う `ERB::Escape.html_escape` は別で、
`stdlib/erb/escape.rb` のまま。

テスト: `tests/erb_escape.rs`、ruby/spec `library/cgi`（全通過）。

### 3.39 双方向の `popen` の書き込み側: `rb_io_get_write_io`（#3249）

`IO.popen(cmd, "r+")` のストリームを、CRuby は 2 つの IO で持つ。`fptr->fd` は
読み込み側で、書き込み側は `tied_io_for_writing`（`rb_io_get_write_io` が返す）
という別の IO になる。monoruby は 1 つのストリームが両方の fd を持つので、
書き込み側の IO（`write_side_io`、`builtins/io.rs`）は最初に求められたときに作り、
以後は同じものを返す。

- fd と書き込みバッファはストリームと共有する（`FileDescriptor::write_side`、
  `Rc<RefCell<WriteBuf>>`）。どちらに書いても順序が保たれ、`sync` も 1 つ。fd を
  閉じるのはストリームだけで、`autoclose=` は答えが変わるだけ。
- 書き込み側の IO を閉じると、ストリームの書き込み側が閉じる。ストリームの
  `close` / `close_write` / `close_read` は書き込み側の IO も閉じる（`close_read` の
  後はストリーム自身が書き込み側になる）。
- `fptr->mode` は CRuby と同じく、`popen` のストリームに `FMODE_DUPLEX` が立ち、
  双方向のものからは `FMODE_WRITABLE` が落ちる（`rb_io_check_writable` は
  `rb_io_get_write_io` の答えに対して呼ぶ）。`fptr->pid` は 0 のまま。
- 読み込みの前には、書き込みバッファに残っているものを必ず送り出す（#3265）。
  子プロセスはそれを待っていることがある。Ruby のメソッドでは
  `flush_before_read`（`builtins/io.rs`）、C 拡張では
  `rb_io_check_{,char_,byte_}readable` が CRuby と同じくこれを行う。
- CRuby と違うのは、書き込み側の IO だけを閉じた後。CRuby はストリームの
  読み込みが "closed stream" を上げるが、ここでは読める。

## 4. ABI への追加（`MrApi`、末尾に追記、版は据え置き）

| 項目 | 用途 |
|---|---|
| `define_method_data` | `data` ポインタ付きのメソッド登録（`capi_dispatch` 1 本で全メソッドを受ける） |
| `str_cptr` | `RSTRING_PTR`: NUL 終端・書き込み可能な自前バッファ |
| `str_resize` / `str_cat` | `rb_str_resize` / `rb_str_set_len` / `rb_str_cat`（frozen チェック付き） |
| `ary_ptr` | `RARRAY_CONST_PTR` / `RARRAY_LEN` |
| `gc_register_address` / `gc_unregister_address` | `rb_gc_register_address` |
| `class_set_alloc` | 定義済みクラスをネイティブにする（`rb_define_alloc_func` は `MR_ALLOC_DEFINE` で外れた alloc も戻す、`Data_Wrap_Struct` は `MR_ALLOC_DATA` で `rb_data_object_check`）/ alloc を外す（`rb_undef_alloc_func`） |
| `native_take` | ペイロードを解放せずに外す（遅延 alloc でできたオブジェクトから本物へ移す） |
| `call_super` | `rb_call_super` |
| `regexp_prepare` / `regexp_ptr` | `rb_reg_prepare_re` / `RREGEXP_PTR`: monoruby が持つ `regex_t`（§3.13） |
| `onig_api` | `MrOnigApi`: monoruby 内の Onigmo の関数群（`onig_search` ほか） |
| `enc_precise_mbclen` | `rb_enc_precise_mbclen` を monoruby の encoding 走査で |
| `keyword_given` | `rb_keyword_given_p`: 入ってきた call site のキーワード有無（§3.14） |
| `enc_codepoint` | `rb_enc_codepoint_len` を monoruby の復号で（UTF-8 以外も） |
| `backref_get` / `backref_set` | `rb_backref_get` / `rb_backref_set`: 呼び出し元 Ruby フレームの `$~`（C メソッド内の照合はそこに入るので、拡張が退避・復元する。date のパーサが行う） |
| `gvar_hook` | `rb_define_hooked_variable` 系: グローバル変数の読み書きを data ポインタ付きの C 関数に委ねる（setter NULL で読み取り専用、§3.18） |

| `lastline_get` / `lastline_set` | `rb_lastline_get` / `set`: 呼び出し元 Ruby フレームの `$_`（`StringIO#gets`） |
| `obj_frozen` | `OBJ_FROZEN` を `frozen?` の呼び出しなしで |
| `gvar_get` / `gvar_set` | `rb_gv_get` / `rb_gv_set`（フック込み、`$/` など） |
| `funcall_kw` | `rb_funcallv_kw` 系 |
| `str_rptr` | `RSTRING_PTR` の読み取り専用版: 共有バッファの String をコピーせずに読む |
| `str_subseq` / `str_dup` / `str_capacity` | `rb_str_subseq` / `rb_str_dup` / `rb_str_capacity` |
| `str_enc_name` / `str_set_enc` / `str_coderange` | `rb_enc_get`（プロセス寿命の名前ポインタ）/ `rb_enc_associate`（Regexp にも）/ `rb_enc_str_coderange`（キャッシュ付き） |
| `thread_current` / `thread_local_aref` | `rb_thread_current` / `rb_thread_local_aref` をディスパッチなしで（§3.20） |
| `obj_freeze` | `rb_obj_freeze` を `Kernel#freeze` の呼び出しなしで |
| `io_state` / `io_update` | 層の `struct rb_io` と IO オブジェクトの同期（§3.22） |
| `str_modify` | `rb_str_modify`: 長さより後ろのバイトに触れない（§3.22） |
| `obj_class` | `rb_obj_class`: 特異クラスを飛ばした本当のクラス（§3.23） |
| `intern_check` | `rb_check_symbol_cstr` / `rb_check_id_cstr`: intern 済みの名前だけを返す（§3.24） |
| `obj_respond_to` | `rb_respond_to` / `rb_obj_respond_to`（と、それを使う `rb_check_funcall`）: 組み込みの `respond_to?` なら呼び出さずにメソッド表と `respond_to_missing?` で答える。プログラムが定義した `respond_to?` は CRuby の `vm_respond_to` と同じ引数（`priv` 指定かつ 1 引数でないときだけ第 2 引数）で呼ぶ。以前は毎回 `respond_to?` の funcall で、liquid-c は 1 レンダリングあたり 60,900 回 × 約 1,300 Ir を払っていた |
| `hash_aref` | `rb_hash_aref`: `[]` を呼ばずに引く（CRuby と同じく、`Hash` のサブクラスが `[]` を再定義していても使わない）。キーがなければ `default` メソッドの答えで、`default` が組み込みのままなら既定値・既定の proc を直接読む（`Hash#[]` も同じ経路、`builtins::hash::hash_aref`）。以前は `[]` の funcall で、キーがないとさらに `default` を dispatch していた（liquid-c の環境探索は 1 回 1,600 Ir → 620 Ir） |
| `ivar_get_sym` / `ivar_set_sym` | `rb_ivar_get` / `rb_ivar_set` / `rb_attr_get` を名前の文字列に戻さずに。`@` のない名前（隠し ivar、liquid-c の `vm` など）は `/` 付きの名前にした ID を層が小さなキャッシュに持つ。以前は毎回名前を組み立てて intern し直していた（1 回 550 Ir） |
| `str_append` | `rb_str_buf_append`（`rb_str_append` も）: `String#<<` に String を渡したときと同じ処理を呼び出しなしで（frozen 判定、エンコーディングの合わせ方、`Encoding::CompatibilityError`）。以前はエンコーディングを ABI で 3 回問い合わせてから追記していた（1 回 890 Ir → 510 Ir） |
| `enc_define_dummy` / `enc_alias` | `rb_define_dummy_encoding` / `rb_enc_alias`: 実行時のダミーエンコーディングと別名（§3.6） |
| `ary_new_from_values` | 値の並びから Array を一度に作る（`monoruby_ext` の `Ctx::ary_from`）。sqlite3 拡張は 1 行ぶんの列をこれで Array にする。以前は `ary_new` のあと列ごとに `ary_push` で、1 行 8 列なら ABI を 9 回渡っていた |
| `int_pack_le` / `int_unpack_le` / `int_abs_bit_length` | `rb_integer_pack` / `rb_integer_unpack` / `rb_absint_size`（と `rb_big_pack` / `rb_big_unpack`）: 下位 `n` バイトを最下位バイトから書く・読むところまでを Rust の `BigInt` で一度に行い、ワード順・バイト順の並べ替えだけを層がする。以前は `<=>`・`abs`・`<<`・`-`・`&`・`digits(256)` を rb_funcall で呼び、unpack は 16 進文字列を経由していた（naraku の 257 ビット集合で 1 回 48,500 Ir → 1,100 Ir）。`2COMP` と `NEGATIVE` を同時に指定したときは CRuby と同じく「バイト列 − 2**(8n)」を返す（以前は最上位ビットが 0 だと正の値を返していた） |
| `range_new` | `rb_range_new`: `Range.new` / `initialize` を呼ばずに作る。`range_init` と同じく、両端が Fixnum でも nil でもないときだけ `<=>` で確かめる（1 回 2,360 Ir → 310 Ir） |
| `hash_fetch` | `rb_hash_fetch`: `Hash#fetch(key)` の本体を呼び出しなしで。キーがなければ `receiver` と `key` の付いた KeyError（980 Ir → 220 Ir） |
| `hash_aset` | `rb_hash_aset` のキーが String のとき: `Hash#[]=` と同じく新しいキーは複製して freeze する（`compare_by_identity` ではそのまま）。以前は `[]=` の funcall。String 以外のキーは従来どおり `hash_set` |
| `hash_size` / `ary_store` | `rb_hash_size` / `rb_ary_store`（負の添字は末尾から、足りない分は nil で埋める、先頭より前は IndexError）を呼び出しなしで |
| `call_builtin` | CRuby がメソッド呼び出しなしで処理する関数（`rb_ary_clear`、`rb_str_length`、`rb_mod_name`、`rb_proc_call`、`rb_struct_size` など 300 余り）の受け口: `owner` から上の祖先にある**組み込みの**メソッドを、可視性を見ずに直接起動する（下記）。モンキーパッチ・サブクラスの再定義・prepend したモジュールには届かない。レシーバが `owner` でなければ（`rb_io_gets` に StringIO を渡したときなど）、組み込みがなければ、通常のメソッド呼び出しに戻る |
| `match_nth` | `rb_reg_nth_match`: `MatchData#[]` を呼ばずに n 番目のキャプチャ（範囲外・負の添字の扱いは CRuby と同じ）。date のパーサが多用する（1 回 1,220 Ir → 400 Ir） |
| `str_to_inum` | `rb_str_to_inum`（String のとき）: `badcheck` なら `Integer()`、そうでなければ `String#to_i` の本体を呼び出しなしで（1,320 Ir → 630 Ir） |
| `hash_delete` | `rb_hash_delete`: `Hash#delete` を呼ばずに消す。CRuby と同じく既定値は見ず、frozen 判定もしない（`Hash#delete` だけがする）（`rb_hash_aset` 込みで 1,180 Ir → 580 Ir） |
| `time_new` | `rb_time_new` / `rb_time_nano_new`: `Time.at` を呼ばずに地方時の Time を作る（5,760 Ir → 2,340 Ir） |
| `obj_alloc` | `rb_obj_alloc`: `allocate` を呼ばずにクラスのアロケータを直接（840 Ir → 340 Ir） |
| `foreign_ctx` | 層のフレームの外で走っている拡張の関数のための文脈: このスレッドが GVL を持ったまま C への呼び出し（Fiddle の外部呼び出しか、別の拡張のメソッド）の中にいれば `MrContext` と呼び出しの通し番号を渡して 2、インタプリタのスレッドだがその状態でなければ 1、インタプリタのスレッドでなければ 0（`ruby_native_thread_p`、§3.33） |
| `foreign_return` | `foreign_ctx` が教える C への呼び出しが戻るときに `f(data)` を走らせる（§3.33）。`foreign_ctx` が 2 を返さないところでは -1 |
| `define_method_func` | `rb_define_method` 系: C 関数のアドレスを覚えたメソッドを作る（§3.37） |
| `call_super_kw` | `rb_call_super_kw` / `rb_call_super`: 末尾の Hash をキーワードとして渡せる。定義が無ければ `method_missing` |
| `errinfo_get` / `errinfo_set` | `rb_errinfo` / `rb_set_errinfo`: インタプリタが持つ値（§3.37） |
| `str_modify_expand` | `rb_str_modify_expand`、`rb_str_buf_new`: 長さを変えずに容量を足す |
| `str_tmplock` | `rb_str_locktmp` / `rb_str_unlocktmp` |
| `block_lambda` / `proc_no_lambda` | `rb_block_lambda`、`rb_proc_new` の Proc の `lambda?` |
| `iter_break` | C のメソッドの中の `rb_iter_break_value` |
| `const_remove` / `fatal_class` / `class_new` | `rb_const_remove`、`rb_eFatal`、`rb_class_new` |
| `frame_callee` | `rb_frame_callee`: 呼ばれた名前（`alias` なら別名の方。#3207） |
| `io_write_io` | `rb_io_get_write_io` と `fptr->tied_io_for_writing`: 双方向の `popen` の書き込み側の IO（§3.39） |

あわせて `ary_push` / `hash_set` が frozen なレシーバを拒むようにした
（以前は素通りしていた）。

**CRuby が呼び出しなしで処理する関数は組み込みを直接起動する。** 以前の
`capi.c` は、CRuby では C の内部処理である関数（`rb_ary_join` は
`rb_ary_join` の本体、`rb_mod_name` はクラスパスの読み取り）の多くを
`rb_funcall(ary, "join", ...)` で実装していた。これだと `Array#join` の
モンキーパッチやサブクラスの再定義が C 拡張の内部にまで届き、CRuby と
挙動が変わる（ruby/spec の「`Time.at` を直接呼ばない」など）。いまは
`capi.c` の `BCALL(owner, name, recv, ...)`（`owner` が `recv` 自身なら
`BCALLS`、`rb_obj_class(recv)` なら `BCALLC`）がこれらを ABI の
`call_builtin` に渡す。

- `Store` は起動完了後に置き換えられた・消された組み込みを
  `original_builtins`（`(クラス, 名前)` → 置き換え前の FuncId）に覚える。
  `Executor::init` の `arm_original_builtins()` 以降に有効になる。
- `Store::builtin_call_target` はレシーバのクラスの祖先から `owner` を
  探し、そこから上で最初の組み込み（`builtin_method_from`）を答える。
  `owner` がレシーバ自身なら特異クラスの祖先から（`Time.at`、
  `GC.start`、`Kernel.format`）。答えはクラスバージョンでメモ化する。
- 起動は `invoke_func_inner`（可視性は見ない。private な組み込みも
  CRuby の C 関数と同じく呼べる）。
- CRuby でもメソッドを呼ぶもの（`rb_funcall` 系、`rb_equal`、`rb_inspect`、
  `rb_obj_as_string`、`rb_io_write`、`rb_check_convert_type`、`Warning.warn`、
  `rb_obj_call_init`、`rb_block_call` など）は従来どおり動的に呼ぶ。

汎用の `call_builtin` の 1 回のコストは以前の funcall と同程度で
（探索のメモ化で funcall より少し軽い）、速さが要るものは上の専用口
（`match_nth` など）にした。`tests/capi/capi_builtin.{c,rb}` が、
対象のメソッドをモンキーパッチする前後で各関数を呼び、CRuby と出力を比べる。
Encoding オブジェクトは層がインデックスごとにキャッシュし
（`rb_enc_from_encoding` / `rb_to_encoding`）、`Encoding.default_external` の
読み取りは 5,350 Ir → 770 Ir になった。

## 5. 段階計画

| 段階 | 内容 | 状態 |
|---|---|---|
| 1 | ローダ（`monoruby_capi_init` 判別、`$LOAD_PATH` 上の `.so`）、`ruby.h` 互換ヘッダ、`capi.c`: クラス / モジュール / メソッド定義（arity -2〜15）、即値・数値・文字列・シンボル・配列・ハッシュ・Range、`rb_funcall` 系、ブロック（`rb_yield` 系、`rb_block_proc`）、例外（`rb_raise`、`rb_protect` / `rb_ensure` / `rb_rescue2` / `rb_jump_tag`）、`rb_scan_args` / `rb_get_kwargs`、ivar / 定数 / cvar / gvar、GC 登録、`rb_sprintf`（`PRIsVALUE`）、最小限の encoding、`rb_thread_call_without_gvl` | 済（`tests/capi.rs`: 同じ C ソースを CRuby と monoruby で動かし出力一致） |
| 2 | `Data` / `TypedData`（`TypedData_Make_Struct`、`DATA_PTR` の lvalue、dmark / dfree）、`rb_define_alloc_func` / `rb_undef_alloc_func`、`rb_block_call` / `rb_proc_new` / `rb_iterate` / `rb_iter_break`（C 関数をブロックとして渡す）、`rb_call_super`、`rb_struct_*`、`rb_obj_call_init`、`rb_class_new` | 済（§3.7〜3.9、`tests/capi/capi_data.c`）。`rb_keyword_given_p` は段階 7 |
| 3 | `RbConfig::CONFIG`（`rubyhdrdir` などを install root に）、`mkmf` が monoruby を相手に `Makefile` を作れること、`capi.c` を `libmonoruby_capi.a` として `LIBRUBYARG` に、`gem install` で C 拡張 gem がビルドされ `extensions/<arch>/…` から読めること | 済（§3.10、`tests/mkmf.rs` と `bin/test-gems`）。gem home は monoruby 専用 |
| 4 | 実 gem で面積を詰める（`rb_io_*`、`rb_enc_*`、Bignum 系、`ALLOCV`、`ruby/util.h`、シンボル可視性）。`bcrypt` と `msgpack` が CRuby と一致 | 済（§3.11、`bin/test-gems`）。`json` は段階 8、`strscan` は段階 6 |
| 5 | `st_table`（`ruby/st.h` + CRuby の `st.c`） | 済（§3.12、`tests/capi/capi_st.c`） |
| 6 | `ruby/re.h`（Onigmo を `MrOnigApi` 経由で、`rb_reg_prepare_re` / `rb_reg_onig_match`、`rb_enc_precise_mbclen` を本物に、`require` の `.so` 解決） | 済（§3.13、`tests/capi/capi_re.c`、`bin/test-gems` の strscan） |
| 7 | Time API（`rb_time_*`、`rb_timespec_now`）、`rb_keyword_given_p`、UTF-8 以外の `rb_enc_codepoint_len`、`OBJ_INIT_COPY`、`UNREACHABLE`、config.h の時刻系 `HAVE_*`、`HAVE_RUBY_*_H` | 済（§3.14、`tests/capi/capi_time.c`、`bin/test-gems` の strptime / yajl-ruby） |
| 8 | 拡張内の `VALUE` を CRuby のビット列に（`Qfalse == 0`）、層が境界で変換 | 済（§3.15、`tests/capi/capi_value.c`、`bin/test-gems` の json 2.18.0 と 3.1.0） |
| 9 | 層に無い API への参照はロードを通し呼ばれたら NotImplementedError（スタブアーカイブ）、CRuby の `ext/date` を層でビルドして同梱（`require "date"` / `time` / YAML）、1 文字演算子 ID、`RETURN_ENUMERATOR`、`$~` の退避復元 ABI、mkmf `depend` 用の CRuby ヘッダ名 | 済（§3.16〜3.17、`tests/capi/capi_ids.c`、`tests/date.rs`、ruby/spec `library/date` / `datetime` 全通過） |
| 10 | C で裏打ちされたグローバル変数（`rb_define_*_variable`、ABI `gvar_hook`）、C++ の ANYARGS overload（`ruby/backward/cxxanyargs.hpp`）、`HAVE_RB_DEFINE_ALLOC_FUNC`、alloc 関数が置いた ivar の引き継ぎ、`rb_obj_instance_eval` 系、`strlcpy`、`.so` の判別を dlopen からシンボル表へ。gosu（SWIG の C++ ラッパー）がビルドでき dewasm の DOOM が動く | 済（§3.18、`tests/capi/capi_vars.c`、`tests/capi/capi_cxx.cpp`） |
| 11 | CRuby の `ext/strscan` / `ext/stringio` / `ext/zlib` を層でビルドして同梱（monoruby 専用実装と `ext/zlib` を削除）、IO / encoding / econv / mutex の API、GVL 再取得の直列化省略、1 プロセス複数インタプリタでの拡張マッピング分離 | 済（§3.19、ruby/spec `library/zlib` / `stringio` / `stringscanner` 全通過） |
| 12 | bigdecimal gem 4.0.1 の C 拡張を層でビルドして同梱（Ruby 実装を削除）、`ruby_snprintf`、スレッドローカル / freeze の ABI | 済（§3.20、ruby/spec `library/bigdecimal` 全通過） |
| 13 | strscan を Ruby 実装に戻す（呼び出しごとの層の固定費がトークナイザで支配的）、`rb_enc_check` の二乗コスト除去、`RSTRING_PTR` / `LEN` の inline 化、トランポリンの引数受け渡し | 済（§3.21、ruby-bench の StringScanner 系 4 本が #1800 前の速度に、`library/stringscanner` 全通過） |
| 14 | CRuby の `ext/socket` を層でビルドして同梱（`src/builtins/socket.rs` を削除）、`rb_io_t`、待ちと fd 集合の API、`IO#timeout` | 済（§3.22、ruby/spec `library/socket` 1463 例で 1F） |
| 15 | CRuby の `ext/openssl` を層でビルドしシステムの OpenSSL にリンク（`ext/openssl` crate と Ruby 実装を削除）、`rb_attr`、`ruby_verbose`、`rb_obj_class` の ABI | 済（§3.23、ruby/spec `library/openssl` / `net-ftp` 全通過） |
| 16 | ホストの CRuby が入れた gem の C 拡張を層で建て直して読む、alloc 関数の self、`rb_str_capacity` の下限、`ruby_vsnprintf` の無限ループ、`rb_check_symbol` 系 | 済（§3.24、ruby-bench の graphql-native / liquid-c が完走、liquid-c の出力は CRuby と一致） |
| 17 | CRuby の `ext/etc` を層でビルドして同梱（`stdlib/etc.rb` と隠し builtin を削除）、`RUBY_EXTCONF_H` の include、ロケール / ファイルシステムのエンコーディング、符号なし変換の nil の文言 | 済（§3.25、ruby/spec `library/etc` 全通過、`resolve_feature_path("etc")` が `:so`） |
| 18 | アーキテクチャを変えずに足せる API（リフレクション、`rb_path_to_class`、`rb_exec_recursive` 系、警告カテゴリ、ArithmeticSequence、public 呼び出し、`rb_stdout` などのマクロ化、`rb_alloc_func_t`） | 済（§3.26、`tests/capi/capi_reflect.c`、ruby/spec `optional/capi` 822 → 1255 通過） |
| 19 | データ型の残りの関数（String / Array / Hash / Set / Struct / Data / 数値 / Complex / ID）、`rb_str_encode` の ECONV フラグ、Float の範囲外の文言 | 済（§3.27、`tests/capi/capi_datatypes.c`、ruby/spec `optional/capi` 1255 → 1359 通過） |
| 20 | Proc / Fiber / Thread / 例外 / IO / GC / プロセスの関数、`rb_str_format`・`rb_enumeratorize_with_size`・`rb_class_new`・`rb_define_class` の検査・`rb_undef_method`・`rb_define_const` の直し | 済（§3.28、`tests/capi/capi_procio.c`、ruby/spec `optional/capi` 1359 → 1422 通過） |
| 21 | CRuby の `ext/digest` を層でビルドして同梱（`ext/digest` crate と Ruby 実装を削除）、入れ子の拡張（`digest/md5.so`）の解決とインストール、拡張をまたぐ Data、`RUBY` マクロ | 済（§3.29、ruby/spec `library/digest` 全通過） |
| 22 | `ruby/debug.h`: TracePoint の C API（`rb_tracepoint_*`、`rb_tracearg_*`）、debug inspector（`rb_debug_inspector_*`）、`RUBY_EVENT_*` | 済（§3.30、`tests/capi/capi_trace.c`、bindex / debug_inspector / debug の拡張がビルド可、#2325） |
| 23 | `ruby/config.h` を CRuby 4.0 の答えに揃える（`HAVE_*`、型の変換と `PRI_*`、属性マクロ、feature-test マクロ、`RUBY_PLATFORM`） | 済（§3.31、`tests/capi/capi_config.c`、#2324） |
| 24 | psych gem 5.3.1 の C 拡張を libyaml ごと層でビルドして同梱（Rust の拡張と代役を削除）、例外の隠し ivar `mesg` | 済（§3.32） |
| 25 | あとから付いた alloc 関数を既存のサブクラスへ、Fiddle から呼ばれた拡張の関数の文脈（ABI `foreign_ctx`）、`long` を超える `to_int` の符号なし変換 | 済（§3.33、`tests/capi/capi_gaps.c`、ffi gem の C 拡張が手直しなしでスペック 5,014 / 5,033 例通過、#2594 #2595 #2596） |
| 26 | `ruby/ractor.h`: Ractor ローカル記憶域、共有可能オブジェクト、`HAVE_RB_EXT_RACTOR_SAFE` | 済（§3.35、`tests/capi/capi_ractor.c`、#3087） |
| 27 | `ruby/atomic.h`、`rb_len_t` など Ruby 4.1 の拡張が使う追加分 | 済（§3.36、`tests/capi/capi_atomic.c`、#3146） |
| 28 | メソッドを名前ごとに、`RSTRING_PTR` の NUL、`rb_errinfo` と `$!`、ブロック・定数・クラスの細かな差 | 済（§3.37、`tests/capi/capi_{define,strbuf,errinfo,iter}.c`、ruby/spec `optional/capi` の失敗 69 → 11、#3200〜#3203） |
| 29 | CRuby の `ext/cgi/escape` を層でビルドして同梱（`stdlib/cgi/escape.rb` を削除）、`ruby_hexdigits`、`ruby_digit36_to_number_table` | 済（§3.38、ruby/spec `library/cgi` 全通過、#3198 #3204） |

## 6. 既知の制約

- `rb_scan_args` の `:` は「末尾の引数が Hash ならキーワード」とみなす
  （`f({a: 1})` と `f(a: 1)` を区別しない。`rb_keyword_given_p` は区別する、
  §3.14）。
- `rb_protect` で捕まえた大域脱出（§5）は、`rb_errinfo` で取り出すと
  クラス `Exception` のオブジェクトに見える（`rb_jump_tag` で再送すれば
  元の脱出に戻る）。
- GC 中に走る `dfree` / mark 関数から C API の関数を呼ぶと止まる
  （markly の `RTYPEDDATA_DATA(self) = NULL`、sqlite3 の aggregate の
  finalize）。`rb_gc_mark` 系だけが使える。
- Fiddle から呼ばれた拡張の関数の中で `ruby_thread_has_gvl_p()` は 1
  （CRuby の Fiddle は既定で GVL を放す）。
- C API 層を持つ拡張の関数を、層の無い拡張（`monoruby_ext` で書いた Rust の拡張）が
  ポインタで呼び、そこから例外が出ると abort する（Rust のフレームを
  飛び越えられない）。`rb_nogvl` の区間と、§3.33 の `frame_leave` を通らずに
  間接的に Ruby を走らせる API 関数の間は `capi_cur` が残る。
- `rb_iter_break` は、`rb_block_call` / `rb_iterate` のブロックでは隠し例外、
  C のメソッドの中では動いている Ruby のブロックの `break` として働く。
  どちらでもないところ（`rb_proc_new` の Proc の中、`proc { }.call` で走る
  ブロックが呼んだメソッドの中）では LocalJumpError
  （`unexpected break`）。CRuby は後者では `call` から戻る。
- alloc 関数は遅延して呼ばれる（§3.7）。ペイロードが読まれるか、その
  インスタンスで C のメソッドが走るまでは alloc 関数はまだ走っておらず、
  alloc 関数が置く ivar も無い（§3.18）。写すのは `#instance_variables` に
  出る ivar だけで、隠し ivar は写らない。
- C で裏打ちされたグローバル変数の getter が raise しても、読み出しは
  警告を出して nil になる（VM / JIT の gvar 読み出しに例外経路が無い）。
  setter の例外は伝播する。
- `cxxanyargs.hpp` は `rb_define_method` 系の template dispatcher と、
  `rb_hash_foreach` / `rb_fiber_new` / `rb_thread_create` の overload を
  持たない（前二者はマクロが受ける、後二者は層に無い）。
- `dsize` / `dcompact` は使わない。`RUBY_TYPED_*` のフラグはすべて無視。
- `rb_warn` / `rb_warning` / `rb_category_warn` / `rb_sys_warning` は
  CRuby の `warn_vsprintf` と同じ `<file>:<line>: warning: ...\n` を
  `Warning.warn` に渡す（#2530）。位置は拡張を呼んだ Ruby のもの
  （`caller_locations`）で、`Init_` の中（`monoruby_capi_init` の
  フレームから直接）では CRuby の `load_ext` フレームと同じく拡張自身の
  パスと行 0（`<path>: warning: ...`、パスは `Kernel.__loading_extension`）。
  `rb_sourcefile` / `rb_sourceline` も同じ位置を返す。
- mkmf の `create_header` は使えるが、`$(hdrdir)/ruby/backward/2/*` の中身
  は無い。`RbConfig::CONFIG["CC"]` は Linux では
  スナップショットの `gcc` のまま（`CC` 環境変数で上書きできる）。
- `RARRAY_CONST_PTR` / `RARRAY_PTR` が指すのは要素のコピー（§3.15）。
  書き込みは Array に届かず、1 回の Ruby 呼び出しの中で 9 本目の Array の
  ポインタを取ると最初のものが使い回される。
- `ruby/re.h` は `onig_new` と Onigmo のテーブル群を出さない（§3.13）。
  `rb_reg_prepare_re` のバッファは解放されない。
- `ENC_CODERANGE` は String 自身のキャッシュを ABI の `str_coderange` で読む
  関数呼び出しで、`ENC_CODERANGE_SET` / `CLEAR` は何もしない。
- `ALLOCV` の確保は例外で巻き戻ると解放されない（CRuby は String に
  載せて GC に任せる）。
- ホスト CRuby に同じ gem があると、`require "msgpack"` の Ruby 側
  （`lib/msgpack.rb`）はプローブ結果にあるホストの `lib/` から読まれ、
  `.so` だけ monoruby の gem home のものになる。`gem "msgpack"` で
  monoruby 側を先に activate すれば両方そろう。
- `gem install` は monoruby の gem home に入れる。ホスト CRuby で
  入れた C 拡張 gem の `.so` はそのままでは読めないが、stub のあるものは
  stub が読まれ、拡張がすべて `extconf.rb` の gem は最初の `require` で
  gem のソースから層に対して自動で建て直される（§3.24）。入れ直しが要るのは、
  ソースを含まないビルド済み gem（§3.10）、`extconf.rb` 以外でビルドする
  拡張、建て直しに失敗した gem。
- 組み込みのレイアウトを持つクラス（String / Array などの派生）には
  `rb_define_alloc_func` できない（TypeError）。普通のクラスでも alloc
  関数は遅延して走るので、`klass.allocate` の直後にはまだ走っていない（§3.7）。
- `rb_id2str` などが返す名前の encoding は Symbol のものでなく
  US-ASCII / UTF-8（層の ID はバイト列で引くので、UTF-16 の Symbol の
  encoding が落ちる）。
- `rb_struct_define_without_accessor` は親が Struct のときだけ使え、
  alloc 関数は無視する。`rb_set_foreach` は呼んだ時点の要素の写しを回す。
- `rb_method_basic_definition_p` はソース位置の有無で決める近似。
  `rb_io_mode` は `FMODE_CREATE` / `FMODE_TRUNC` を返さない（core が開いた
  ときのフラグを持たない）。`rb_io_set_write_io`
  と `rb_io_stdio_file` は無い。`rb_exc_fatal` は `fatal` にはせず、
  渡した例外をそのまま上げる。
