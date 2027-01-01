# monoruby の GC — 機構と実装

monoruby のガベージコレクタの**現行実装**を、コードに即して解説するドキュメント。
本書は「いま実際に動いているもの」を対象とする。

> 補足: `CLAUDE.md` は GC を「mark-and-sweep」と一言で書いているが、現行実装は
> より正確には **非移動(non-moving)・stop-the-world の
> 世代別 mark & sweep**(CRuby の RGenGC に相当)である。世代別化は既に有効で、
> オブジェクトは実際に old 世代へ昇格し、マイナー/メジャー GC が使い分けられる。
> `alloc.rs` に残る一部コメント(「old_bits is always empty」「not enabled yet」等)は
> 実装より古い名残りである。実挙動は本書と該当コードを正とする。

主な実装ファイル:

| 対象 | ファイル |
| --- | --- |
| アロケータ・ページ・GC 本体 | `monoruby/src/alloc.rs` |
| `RValue` のヘッダ / マーク / 書き込みバリア | `monoruby/src/value/rvalue.rs` |
| セーフポイント・ルート走査・`execute_gc` | `monoruby/src/executor.rs` |
| GC poll のコード生成 | `monoruby/src/codegen/arch/{x86_64,aarch64}/…` |
| `GC` モジュールのビルトイン | `monoruby/src/builtins/gc.rs` |

---

## 1. 全体像

- **非移動 (non-moving)**: オブジェクトは一度確保したセルから動かない。コピーや
  コンパクションを行わないので、生ポインタ(`*const RValue`)を保持したまま GC を
  跨いでも安全。ページ・フリーリスト・スイープ機構をそのまま世代別化に流用できる。
- **stop-the-world**: Ruby の `Thread` はそれぞれカーネルスレッドだが、ヒープに触れるのは
  GVL を持つ 1 本だけである(`doc/threads.md` §12)。GC は GVL を持つスレッドが VM
  セーフポイントで同期的に実行し、並行 GC やインクリメンタル GC は持たない。
- **世代別 (generational)**: 弱い世代別仮説(多くのオブジェクトは若くして死ぬ)に
  基づき、マイナー GC ではマーク対象を「若い世代 + old→young 参照」に限定する。
  長命オブジェクトを多数抱えるワークロード(Rails 系・optcarrot 等)でのマーク
  コストを削減する。
- **保守的ではない (precise)**: ルートは明示的に列挙してマークする(スタックの
  値スキャンではない)。JIT コンパイル済みコードのセーフポイントでは、生きた
  レジスタをスタックに退避してからマークする。

コンパイルパイプライン全体における GC の位置づけは `CLAUDE.md` の
"Custom GC (`alloc.rs`)" と本書を対応させて読むとよい。

オブジェクトの状態遷移(世代間の移動と OLD / WB_ARMED / age
各フラグの変化)を 1 枚にまとめた図が
[gc_state_transitions.svg](gc_state_transitions.svg) にある(§6・§7 の図解版)。

---

## 2. ヒープのレイアウト

### 2.1 アロケータ

```
pub(crate) static ALLOC: VmField<RefCell<Allocator<RValue>>>   // vm.rs(alloc.rs が再エクスポート)
```

`Allocator<RValue>` はインタプリタ・インスタンス(`vm::Vm`、`src/vm.rs`)が持つ
シングルトン。`Vm` は最初に触れた OS スレッドが遅延生成し、Ruby の `Thread` の
カーネルスレッドは起動側の `Vm` を共有する(`vm::adopt`)。
`RValue` は 64 バイト固定(`GCBOX_SIZE`、`Allocator::new` で
`assert_eq!(64, GCBOX_SIZE)`)。

主なフィールド(`alloc.rs` の `Allocator`):

| フィールド | 意味 |
| --- | --- |
| `current_page` / `head_page` / `pages` | 現ページ / 最上位ページ / 割り当て済みページ一覧 |
| `used_in_current` | 現ページのバンプ位置 |
| `free` / `free_list_count` | フリーリスト先頭と要素数 |
| `free_pages` | 空きになって再利用待ちのページ(常駐したまま) |
| `released_pages` / `total_released_pages` | 空きページのうち OS に返したもの(`madvise`)と、その累計 |
| `total_gc_counter` / `minor_gc_count` / `major_gc_count` | GC 回数の各カウンタ |
| `minors_since_major` | 直近メジャー以降のマイナー回数(kind 判定に使用) |
| `old_count` | old 世代オブジェクト数(昇格で +1、メジャーで 0 リセット) |
| `old_major_threshold` | 適応的メジャー閾値(`old_count` がこれに達したら次はメジャー) |
| `promoting` | マーク中に昇格候補を収集するか(実マーク中のみ true) |
| `promoted` | 今サイクルで昇格したオブジェクト(マーク後に remembered/armed へ分類) |
| `mark_queue` | マーク済み・未走査オブジェクトのキュー(幅優先走査 + 先読み) |
| `remembered` | remembered set(old→young 参照を持つ old オブジェクト) |
| `pages_since_gc` | 前回の収集以降に `THRESHOLD` まで充填したページ数(`gc_trigger_pages()` で GC レーンを立てる。§4.1) |

### 2.2 アリーナとページ

```
const SIZE: usize        = 64;
const GCBOX_SIZE: usize  = size_of::<RValue>();          // 64
const PAGE_LEN: usize    = 64 * SIZE;                     // 4096 セル/ページ
const DATA_LEN: usize    = 64 * (SIZE - 1);               // 4032 データセル
const THRESHOLD: usize   = 64 * (SIZE - 2);               // 3968(ページ圧力を数える位置)
const ALLOC_SIZE: usize  = PAGE_LEN * GCBOX_SIZE;         // 262144 = 256KB
const MAX_PAGES: usize   = 1 << 18;                       // 262144
```

- アリーナは起動時に **`ALLOC_SIZE * MAX_PAGES`(= 64GiB)を 1 回だけ予約**する
  (`reserve_arena`、`MAP_NORESERVE` の `mmap`)。OS が断れば `MIN_ARENA_PAGES`(1024
  ページ)まで半分ずつ減らす。実 RSS はページを使うぶんだけ増える
  (予約は仮想アドレス空間)。ページは 256KB 境界に整列。
- 予約のうちまだ配っていない部分は、コアダンプから外す(Linux の
  `MADV_DONTDUMP`、`core_dump.rs`)。`new_page` が進むにつれて 16MiB 単位で
  ダンプに戻すので、使ったページは必ず入る。JIT の領域(コード 2GiB、
  データ 1GiB)も同じ。外さないとコアは 73GB になる(#3337)。
- ページからポインタへの逆引きは**アドレスマスク**で O(1):
  `get_page(ptr) = ptr & !(ALLOC_SIZE - 1)`(`alloc.rs`)。これにより任意の
  `*const RValue` から所属ページ(とマークビット)を即座に求められる。

`Page<T>`(`alloc.rs`)の構造:

```
struct Page<T> {
    data:      [T; DATA_LEN],       // 4032 セル
    mark_bits: [u64; SIZE - 1],     // 63 ワード = セル1つにつき1ビットのマークビットマップ
    old_bits:  [u64; SIZE - 1],     // 63 ワード = old 世代ビットマップ(mark_bits と並行)
    sweep_pending: bool,            // 遅延スイープ待ち(§9)
}
```

`size_of::<Page<T>>() <= ALLOC_SIZE` が `Allocator::new` で保証される。
`data` の後ろにビットマップ 2 枚が同居する(セル本体の外にマークを置く
mark-external 方式なので、生存中のオブジェクト内容を汚さない)。

---

## 3. 割り当て(`Allocator::alloc`)

`alloc.rs`。順序は以下:

1. **フリーリスト**が空でなければそこから 1 セル pop(`self.free`)。直前の GC で
   スイープされたセルの再利用。
2. 空でなければ**現ページのバンプ割り当て**。
   - `used_in_current == THRESHOLD`(3968)に達したら `on_page_pressure()` で
     `pages_since_gc += 1`、`gc_trigger_pages()` に達したら poll ワードの GC レーンを
     立てる(GC を要求;§4)。
   - `used_in_current == DATA_LEN`(4032)でページ満杯 → `free_pages` から再利用、
     なければ `new_page()` で新規ページ。新ページは `clear_old_bits()` で
     old ビットマップを 0 初期化(マイナー GC のシード整合性のため)。

### JIT インライン高速パス

上の 1・2(フリーリスト pop とバンプ割り当て)は JIT が機械語で行えるよう、
アロケータがフィールドのアドレスを公開している:

- `free_list_head_addr()`(`self.free`)
- `free_list_count_addr()` / `total_allocated_addr()` — 統計の同期用
- `used_in_current_addr()` / `current_page_addr()` — バンプ割り当て

`Codegen::new` はこれらを `AllocFastState`(`Allocator` 自身のアドレス +
各フィールドの変位)として一度だけ取り込み、セル取得コード
(`emit_cell_acquire`、各 backend)は基底アドレスを 1 回だけ組み立てて
`[base + off]` で全フィールドを読み書きする。バンプ位置が `BUMP_INLINE_LIMIT`
(= `THRESHOLD`)に達したとき(GC 要求・ページ切り替え)だけ Rust の
`alloc_func` に落ちる。

- リテラル(Array / Hash / 深いコピー)のサイトは共有スタブ `alloc_cell` を call する
  (`emit_alloc_cell`、コードサイズ優先)
- `Class#allocate` / `Foo.new` のサイトは同じ本体をサイトに展開する
  (`emit_alloc_cell_inline`、call/ret と aarch64 の x30 退避がない)

JIT コードはセーフポイント外でのみこれらを触る(Rust 側が `ALLOC` を借用中や
`gc()` 実行中は触らない)ため、単一スレッド前提でエイリアスは生じない。

割り当てた直後のオブジェクトは、セーフポイントを通るまで一度も収集を経験して
いないので若い。そのため `Foo.new` の展開(`StructSlots` のスロットストア、
frameless な `initialize` のうち `self_fresh` が保たれている間の ivar ストア)は
ライトバリアを出さない。

---

## 4. GC のトリガとセーフポイント

GC は「アロケーションの延長で即実行」はしない。JIT の生きたレジスタが未退避の
まま GC ルート走査に入るのは危険なため、**フラグを立てて次のセーフポイントで
実行**する。

### 4.1 poll ワードの GC レーン(`poll_flag.rs`)

VM/JIT が参照する poll ワード(`u32`、8bit×4 レーン。全体像は `doc/safepoint.md` §3)の
**byte 0 が GC レーン**。これを立てる経路:

| 経路 | 実装 | 操作 |
| --- | --- | --- |
| ページ圧力 | `on_page_pressure`(`alloc.rs`) | `pages_since_gc` が `gc_trigger_pages()`(下記)に達したら `set_gc()` |
| malloc 圧(§8) | `request_gc_if_malloc_over` | `set_gc()` |
| `GC.start` | `request_gc(true)` | `set_gc()` + メジャー強制 |
| `GC.stress` | `set_stress(true)` / 各収集の末尾 | `set_gc()`(再武装) |

すべて冪等な `fetch_or` で、シグナル(SIGNAL レーン)・プリエンプト(PREEMPT レーン)とは
byte が分かれているため互いを踏み潰す競合は原理的にない。GC 判定は GC レーン単体で行うので、
純粋なプリエンプト tick やシグナル到着が偽の full GC を起こすことはない(§4.3 手順 2)。
収集の完了時は `ack_gc_request`(`alloc.rs`)が **GC レーンの byte だけ**を落とし、
`pages_since_gc` を 0 に戻す(並行して立った他レーンは保存される)。`--no-gc` 時の
空収集も同じ経路で要求を無効化するため、レーンが立ちっぱなしで poll が空回りすることはない。

#### 収集間隔はヒープに比例する(`gc_trigger_pages`)

ページ圧力の閾値は固定値ではなく、**稼働中ページ数の一定割合**:

```
gc_trigger_pages() = max(PAGES_PER_GC_TRIGGER, 稼働ページ数 / GC_HEAP_FRACTION)
                   = max(32, pages / 16)
```

収集 1 回のコスト(ルート走査・remembered set 走査・ビットマップ走査)は**生存量**で
決まるのに対し、固定予算はそれを一定量の確保にしか償却しない。生存量が増え続ける
プログラムでは総 GC コストが O(生存量 × 総確保量) になってしまうため、予算をヒープに
比例させてコレクタ/ミュータタ比を有界に保つ。

- 512 ページ(128MB)未満のヒープでは `max` の下限(32 ページ = 8MB のセル)が効く。
  下限は以前 8 だった。マイナー GC も毎回ルート全体(全 ISeq のリテラル、全クラス)を
  走査するので、Rails 規模のコードを読み込んだ小さなヒープでは、固定費が回収する若い
  世代を上回っていた。32 にして graphql −8%、activerecord −6.5%、RSS は +3〜10 MB。
- 代償は浮遊ゴミで、ヒープの最大 1/16 が回収を先送りされる。plb2 bedcov(生存 270 万
  オブジェクト)では マイナー 202 → 83 回、GC 時間 −35%、実行時間 −12%、RSS +23%
  (それでも同プログラムの CRuby の RSS より小さい)。
- 収集で全滅したページは `pages` を離れて `free_pages` に移るため、生存量が落ちた
  ヒープは自動的に予算も縮む。

### 4.2 poll のコード生成

`execute_gc_inner`(`codegen/arch/x86_64/jit_module.rs`)が poll を出力:

```asm
cmpl [rip + poll_flag], 0
jne  gc          ; いずれかのレーンが立っていれば slow path へ
exit:
; gc: (別ページ)
;   write_back(生きたレジスタを退避)
;   call exec_gc      ; = execute_gc()
;   testq rax, rax
;   jeq  error        ; None(=例外/シグナル)なら伝播
;   jmp  exit         ; それ以外は復帰(JIT は POLL_DEOPT なら deopt、doc/safepoint.md §7)
```

この poll は**呼び出し先エントリ(callee entry)とループのバックエッジ**という
セーフポイントで実行される(`vm_execute_gc`;`vmgen/init_method.rs` / `vm_loop_start` ほか。
call-site には poll を置かない — `doc/threads.md` §8.3)。aarch64 backend も
同等のゼロ判定(`ldr; cbz`)を出力する。

### 4.3 `execute_gc`(`executor.rs`)

セーフポイントから呼ばれる `extern "C"` 関数。順に:

1. `watchdog::poll()` — ハングウォッチドッグのカウントダウンをリセット。
2. `poll_flag::consume_preempt()` で **PREEMPT レーンを消費**する。GC 判定は GC レーンで
   独立に行う(§4.1)。
3. **保留シグナルの処理** — SIGNAL レーンをクリアしてから `PENDING_SIGNALS` ビットマップを
   drain し、最小番号のシグナルを `Signal.trap` ハンドラ呼び出し / 既定例外(SIGINT ⇒
   `Interrupt` 等)に変換(`doc/signal.md`)。
4. **GC レーンが立っているときだけ** GC 本体を実行:`parent_fiber` を辿って
   **ルート Executor(最上位ファイバ)**へ行き、
   `ALLOC.with(|a| a.borrow_mut().gc(&Root { globals, executor }))`。
   drain できなかった保留シグナルがある poll では収集を次の poll へ延期する
   (`doc/signal.md` §4.1)。
5. **ファイナライザの実行** — 収集の直後に `FinalizerTable::settle` が、その収集で
   死んだオブジェクトのエントリを実行待ちの列へ移す。列が空でなければ
   `Executor::run_pending_finalizers` がここで実行する(§6.6)。
6. プリエンプトビットが立っていて `scheduler::preempt_ok()` なら `scheduler::pass`
   (タイムスライス切替。`doc/threads.md` §8.4)。

---

## 5. オブジェクトヘッダとフラグ

`RValue` 先頭の `Header` は union(`rvalue.rs`):

```
union Header { next: Option<NonNull<RValue>>, meta: Metadata }

struct Metadata {          // rvalue.rs
    flag:  u16,
    ty:    Option<ObjTy>,  // 1 バイト
    ty_flags: u8,          // ObjTy 固有のメタデータ(HASH: 小ハッシュ表現ビット)
    class: Option<ClassId>,
}
```

- フリーリスト上のセルは `next`(次の空きセル)として解釈され、生存セルは `meta`。
- `ty_flags` は ObjTy 固有のメタデータバイト。JIT の型判定は両アーキテクチャとも
  1 バイト読み(x86-64 `cmpb` / aarch64 `ldrb`)なので、隣接バイトが任意の値でも
  問題ない。HASH オブジェクトはここにインライン表現のビット(hash.rs の
  `HashFlags`)を置く。STRING は bit 0 が `STR_TMPLOCK`、bit 1 が
  `SHARED_ROOT`、bit 2 が `FSTR_BIT`、bit 3 が `CHILLED_LITERAL_BIT`。
  `Header::newborn` は STRING の fstring 登録を継承しない。JIT の String / Array
  リテラル複製も `NEWBORN_LITERAL_MASK` で同じビットを落とす。

### `flag: u16` のビット割り当て(`rvalue.rs` 以降)

| ビット | マスク | 意味 |
| --- | --- | --- |
| 0 | `0b0000_0001` | LIVE(生存;確保時 `flag = 1`) |
| 1 | `0b0000_0010` | FROZEN |
| 2 | `0b0000_0100` | MUTATION_CHECK (chilled または一時ロック中の String。bit 1 と合わせて変更時に検査する) |
| 3 | `0b0000_1000` | **OLD**(old 世代へ昇格済み) |
| 4 | `0b0001_0000` | WB_UNPROTECTED(shady 用に予約。現状**未使用** — §7.3) |
| 5 | `0b0010_0000` | 未使用。remembered set 登録済みは `OLD ∧ ¬WB_ARMED` で判定 |
| 6 | `0b0100_0000` | **WB_ARMED**(old かつ未 remembered = 書き込みバリアの slow path 対象) |
| 7 | `0b1000_0000` | 未使用 |
| 8..13 | `0x3f00` | **age**(生存回数;`RGENGC_OLD_AGE` で昇格、`AGE_MAX` = 63 で飽和。`set_age` がまとめて書き換えるので、下位バイトのフラグはここに置かないこと) |
| 14 | `0x4000` | OBJECT_ID(`object_id` を発行済みで、`globals::ObjectIdTable` の自分のアドレスのエントリが有効。§6.7。`NEWBORN_FLAG_MASK` には含めない) |
| 15 | `0x8000` | FINALIZER(`ObjectSpace.define_finalizer` の表 `globals::FinalizerTable` にエントリがある。CRuby の `FL_FINALIZE` 相当。`dup` / `clone` はこのビットが立っているときだけ表を引く。`NEWBORN_FLAG_MASK` には含めず、コピーはビットなしで始まる) |

新規オブジェクトは `flag == 1` なので、OLD / WB_ARMED はともに 0
(= young・バリア対象外)、age は 0 から始まる。

old オブジェクトの 2 状態は WB_ARMED 1 ビットで表す:
**armed = OLD ∧ WB_ARMED**、**remembered = OLD ∧ ¬WB_ARMED**。
remembered set の実体(列挙)は `Allocator::remembered`(Vec)であり、ヘッダ側は
バリアの高速パスが見る WB_ARMED だけを持つ。`arm_barrier`(WB_ARMED を立てる)と
`enter_remembered`(WB_ARMED を落とす)は単一ビットの反転で、
書き込みバリアの高速パスはこの 1 ビット(WB_ARMED)テストだけで済む。
「OLD=0 なのに WB_ARMED=1」は発生しない不正状態である。

---

## 6. 世代別 GC 本体(`Allocator::gc`, `alloc.rs`)

### 6.1 マイナー / メジャーの選択(`decide_gc_kind`, `alloc.rs`)

```
old_count >= old_major_threshold  ||  minors_since_major >= MAX_MINORS_PER_MAJOR
  ||  (頼まれた収集でなく && major_pays && major_is_cheap(old_count, live_after_gc))
    → Major     それ以外 → Minor
```

- **適応的メジャー閾値** `old_major_threshold`: メジャー直後に
  `old_major_threshold_after(old_count, 直前の閾値)` へ再設定。基本は
  `max(old_count * OLD_GROWTH_FACTOR, OLD_OBJECT_FLOOR)`
  (`OLD_GROWTH_FACTOR = 2`, `OLD_OBJECT_FLOOR = 16384`)。old 世代が安定していれば
  メジャーは稀(世代別の利得を保つ)、浮遊ゴミを昇格し続けるワークロードでは
  頻繁にメジャーして RSS を抑える。CRuby の `RGENGC_OLD_OBJECT_LIMIT_FACTOR` に相当。
- **閾値の伸びの上限**(#3313): 閾値は 1 回のメジャーで直前の
  `OLD_THRESHOLD_GROWTH_CAP = 2` 倍までしか伸びない。ただし `old_count` の 1.25 倍
  (`OLD_MIN_HEADROOM_DIVISOR = 4`)は下回らない。全体で
  `max(min(old * 2, 直前 * 2), old * 1.25, OLD_OBJECT_FLOOR)`。
  メジャーが見た old 世代が、いま越えた閾値より大きい(= 前のメジャーから 2 倍を
  超えて増えた)ときだけ効く。1 回の計測では「伸びている」のか「数回の収集だけ
  生きて昇格し、まもなく死ぬ山」なのかを区別できないので、山から 2 倍にせず、
  次のメジャーを早めて数え直す。本当に伸びているヒープでは、メジャーが 1 回早く
  来るだけで、その後は 2 倍ずつに戻る。上限がないと、lobsters は起動の終わりの
  山(old 313,714 個、直前の閾値 104,812)から閾値が 627,428 になり、生きている
  old が 118,817 個に戻ったあとも実行の終わりまでメジャーが来なかった
  (死んだ old 45 万個、RSS 651 MiB。上限つきで 574 MiB)。
- **`MAX_MINORS_PER_MAJOR = 64`**: 安全上限。適応閾値が発火しなくても、64 回に 1 度は
  必ずメジャーして remembered set を作り直し、浮遊 old ゴミを回収する。
- **マイナーに続くメジャー**(#3342, #3343; `live_growth_calls_for_major`,
  `follow_up_major`): マイナーが終わった時点で、生きているセルの数
  (`live_after_gc`: `prepare_sweep` がページごとに数えているマーク済みセルの合計)が、
  直前のメジャーが残した数(`live_after_major`)の 1.5 倍(`LIVE_GROWTH_DIVISOR = 2`)、
  かつ `LIVE_GROWTH_MIN_CELLS`(割り当て予算 1 回分 = 32 ページ分のセル)以上の
  増加に達していたら、GC レーンを立て直して次のセーフポイントでメジャーを走らせる。
  この判定だけは `decide_gc_kind` の外にある(マークが終わらないと分からないため)。
  - マイナーが「生きている」と数えるものには、メジャーでしか死んだと分からないものが
    入っている: どこからも参照されなくなった old と、その old が指している若い
    オブジェクト(マイナーは残すしかなく、加齢して昇格し、同じことを繰り返す)。
    `old_major_threshold` だけだと old が 2 倍になるまで待つので、splay では生きた
    102 万セルに対してマイナーが 397 万セルを残し、ヒープが 1,071 ページまで伸びた
    (最大 RSS 455 MiB。この規則で 260 MiB、GC の割合 59.0% → 53.8%)。hexapdf は
    反復ごとの文書(43 万オブジェクト)を 2〜3 個分抱えていた(最大 RSS 298 → 244 MiB)。
  - 「次の収集をメジャーにする」のでは遅い。hexapdf は文書を 2〜3 回の収集のうちに
    読み込むので、1 回遅れると新しい文書が古い文書のページの空きセルに入り込み、
    古い方が死んでもページが丸ごと空かない。ヒープは生きたセルの 2 倍のまま縮まず、
    遅延スイープが毎回なめる空きセルも 2 倍になった(スイープ 480 ms → 970 ms)。
  - 続けて走るメジャーは加齢しない(`promoting = false`)。直前のマイナーが同じ
    生存者を加齢したばかりで、1 回分の割り当てに対して年齢を 2 つ進めると、splay で
    昇格が 2.3 倍になった。
  - `GC.start(full_mark: false)` の後には続けない(頼まれた 1 回で終える)。
    `rgengc_allow_full_mark: false` のときも続けない。
  - 倍率 1.25 は splay の RSS がさらに 25 MiB 下がるが GC の時間が splay で 13%、
    hexapdf で 10% 増える。2 倍は hexapdf に効かない(最大 303 MiB)。
  - 定常状態の splay は変わらない(生きた 102 万セルの大半が若いまま入れ替わるので、
    マイナーでもほぼ全部をマークする。CRuby も同じベンチで GC が約 50%)。
- **安くて効くときのメジャー**(#3370; `major_is_cheap`, `major_paid`,
  `major_pays`): 次の二つを両方満たすあいだ、マイナーで済む収集をメジャーにする。
  - 費用: old 世代が若い生存者の 1/4 以下(`CHEAP_MAJOR_DIVISOR = 4`。
    `old_count <= (live_after_gc - old_count) / 4`)。メジャーはマイナーがマークする
    ものに加えて old 世代をマークするので、マークの量は多くて 25% 増える。
  - 効果: 直前のメジャーが、出会った old 世代の 1/4 以上を死んでいると見つけた
    (`PAYING_MAJOR_DIVISOR = 4`)。メジャーのたびに測る(マークの前の `old_count` と、
    `prepare_sweep` が死んだ old を落とす前後の差)。頼まれたメジャーや
    「マイナーに続くメジャー」でも測る。最初は偽で、どれかのメジャーがごみを
    見つけるまでこの規則は働かない。old 世代が空だったメジャーは何も示していない
    ので偽にする。
  - マイナーは old 世代を生きているものとして扱い、死んだ old が指すものも残す。
    splay の木のようにオブジェクトが年齢に関係なく死ぬと、昇格したものの大半が
    まもなく死に(メジャーは毎回 old 世代の 41〜45% を死んでいると見つける)、
    あいだのマイナーはそれとそのバッファを抱え続ける。全部の収集をメジャーにすると
    splay のヒープは 534 ページが 404 ページになった。
  - 効果の条件がないと、効かないプログラムで損をする。string_malloc_pressure は
    メジャーが 3 回から 147 回、ruby-lsp は 0 回から 24 回になり(GC の時間が
    10〜20% 増)、どちらも何も回収しない(old 世代は起動時に読み込んだもので、
    死なない)。erubi と chunky-png では起動直後(生存 2,000 セル)のメジャー 1 回で
    その後のヒープの並びが変わり、収集が 4%、14% 増えた。
  - 18 本のベンチマークで、この規則で変わったのは splay(80 反復でマイナー 46 回と
    メジャー 18 回が 7 回と 32 回。§11 の下限だけのときの RSS 303 MiB が 260 MiB)、
    hexapdf(メジャー 22 回が 26 回)、string_malloc_pressure(3 回が 4 回)だけ。
  - `GC.start(full_mark: false)` はマイナーを頼んでいるので、この規則の対象外。
  - rubykon と binarytrees もメジャーが old 世代の 91%、65% をごみと見つけるが、
    old 世代が若い側の 1/4 を超えるので費用の条件を満たさない。
- `GC.start` は `GC_FORCE_MAJOR` を立てるので、次の収集は無条件にメジャー。

### 6.2 マークビットマップの準備

| kind | 操作 |
| --- | --- |
| **Major** | `clear_mark()`(mark_bits=0)のみ。全オブジェクトが収集候補に戻り、ルートから再マーク・全スイープ。**`old_bits` と remembered set は保持**する(下記)。 |
| **Minor** | `seed_marks()`。各ページで `mark_bits ← old_bits` をコピー(`seed_mark_from_old`)。old オブジェクトは**最初からマーク済み**とみなされ、再走査もスイープもされない。 |

#### メジャーは old 世代を維持する

メジャー GC は old を**降格しない**。old だったオブジェクトがメジャーを生き延びたら
old のままで、remembered / armed の区別(ヘッダの OLD + WB_ARMED、および
`remembered`)もそのまま引き継ぐ。

降格していた頃は、生きている old 世代**全件**が毎メジャーで
「`aging` への push → age 加算 → `promote_to_old` → `young_child_exists` の全子走査」
をやり直していた(age は飽和済みなので昇格自体は同じサイクル内で完了するが、
old 世代の参照辺をもう一度全走査するコストがそのまま乗る)。さらにメジャー直後の
マイナーは old 世代が空の状態から始まるため、シードマークの利得も失われていた。

維持に伴い、**死んだ old セルのビットを畳む場所**が変わる:

- `prepare_sweep`(マーク直後、収集の停止中):全ページの各ビットマップ語で
  `old_bits &= mark_bits` とし、落ちたビット数を `old_count` から引く
  (`retire_dead_old`)。セルの解放そのものは遅延 sweep(§9)に回すが、old の
  ビットはここで確定させる。解放セルは free list 経由で**若い**オブジェクトとして
  再利用されるので、古いビットが残っていると次のマイナーで seed-mark され、新しい
  オブジェクトの子が一度も走査されない。全セルが死んだページはビットが全部落ちる
  (`clear_old_bits` と同じ)。
- 適応的メジャー閾値 `old_major_threshold` の再計算は `prepare_sweep` の後に行う
  (生きている old 世代を基準にするため)。

remembered set は、マイナーの `mark_remembered` に加えて、メジャーでは
`reclassify_remembered`(§6.4)が young の子を失った entry を落として `arm_barrier`
する。コストは remembered set のサイズ(生きた old→young 辺)に比例し、
old 世代全体には比例しない。

### 6.3 マークフェーズ

1. `self.promoting = true` にしてから `root.mark(self)`(ルートは §8)。
2. `RValue::mark` → `Allocator::mark`(`alloc.rs`)は、**ページのビットマップだけ**を
   見てマークビットを立て、未マークだったセルを `mark_queue`(`VecDeque`)に積む。
   オブジェクト本体(ヘッダ)はここでは読まない。
3. **Minor のみ** `mark_remembered()`:remembered set の各 old オブジェクトの
   *子だけ*を `mark_children` で辿る(親 old は既にシードマーク済み)。これにより
   「old からしか参照されていない young オブジェクト」に到達する。走査後、若い子が
   いなくなった entry は set から外して `arm_barrier`(自己クリーニング)。
4. 上記 1・3 の直後に `drain_mark_queue()`。キューが空になるまで先頭から取り出し、
   各オブジェクトについて (a) `check_live`(死んだセルなら forensics 付きで abort)、
   (b) 加齢と昇格(§6.4)、(c) `mark_children` の順に処理する。ここで到達した子も
   また `mark` でキューに積まれるので、1 回の drain でグラフの残り全体に届く。
   **マークビットを読む処理(`remember_promoted`・`filter_remembered`・スイープ)より
   前に必ず drain されている**必要がある。
5. `self.promoting = false`。

#### マークキュー(`mark_queue`)と先読み(`MARK_PREFETCH_DISTANCE`)

マークは再帰せずキューで行う。再帰ではスタック消費が**オブジェクトグラフの深さに
比例**し、`a = [a]` を 7.5 万回、連結リスト、ivar チェーン、入れ子 Hash などで
8MB のメインスタックを溢れさせてしまう。

現在は**全オブジェクトをキュー経由で幅優先に**辿る。決め手はスタックではなく
キャッシュミスで、マークの費用はほぼ「オブジェクトのヘッダを 1 行読む DRAM
アクセス」そのものだった(splay: 1 マークあたり 60–90 ns)。再帰では子のヘッダを
読むまで次のアドレスが分からずミスが直列化するが、キューなら数個先のエントリの
アドレスが既に手元にあるので、`drain_mark_queue` は `MARK_PREFETCH_DISTANCE`
(= 8)個先のヘッダを `prefetch` してからいまのオブジェクトを走査する。これで
ミスが重なり、splay のマーク走査は **1 オブジェクト 28–35 ns(2 倍強の高速化)**、
GC 時間全体で −50% になった(§6.4 の変更込み。12 反復の GC 合計 1415 → 714 ms)。
`mark` 側でヘッダを読まない(ビットマップのみ)ことが前提で、`is_live` の検査と
昇格判定はすべて drain 側に移してある。

キューの実体はヒープなので、500 万段の連結リストでも通り、ネイティブスタックの
使用量はグラフの深さに依らず 1 段で済む。

### 6.4 加齢と昇格(`drain_mark_queue` / `remember_promoted`)

加齢と昇格は `drain_mark_queue` がオブジェクトを取り出した**その場**で行う
(§6.3 の 4-(b))。取り出した生ポインタからヘッダを書き換えてから、`mark_children`
用の `&T` を作る — この時点でそのセルへの共有参照は存在しない(キューに積んだ
`&T` は `mark` から戻った時点で消えている)ので、ヘッダ書き込みはエイリアスしない。
マーク後に生存者を別パスでなめ直して加齢すると、生存者全員をもう一度ランダム
アクセスすることになる(splay ではマーク時間の 20–30%)ので、走査が読むヘッダ行の
上でそのまま加齢する。

- **加齢**: `promoting` かつ `is_promotable()` の生存者の age を +1
  (`age_and_check_promote`)。`age >= RGENGC_OLD_AGE`(= 5)に達したものを昇格:
  `old_bits` をセット + ヘッダ OLD をセット + `old_count += 1` + `promoted` に記録。
  → **即時昇格ではなく「5 回生存したら昇格」**。1 回の収集でたまたま生きていた
    短命オブジェクトを old に上げてしまい浮遊ゴミ化するのを避ける。
  CRuby の `RVALUE_OLD_AGE` は 3 だが、CRuby のマイナーはヒープの空きスロットを
  使い切るまで起きない。monoruby は新しいページ `gc_trigger_pages` 枚ごと、または
  malloc の圧力で収集するので、同じ 3 回でもアロケーションの量にすると短い。
  3 のとき、昇格したオブジェクトのうち後のメジャーで死んでいたのは lee で 84%、
  string_malloc_pressure でほぼ全部、lobsters で 79%。5 にすると lee と
  string_malloc_pressure ではほぼ 0 になり(lee の GC 時間 17.1% → 12.8%、
  string_malloc_pressure の RSS 706 → 643 MiB、メジャー 33 → 4 回)、lobsters は
  45 万 → 14 万個。代償は、長く生きるオブジェクトが old になるまでにマークされる
  回数が 3 → 5 回になること(hexapdf の GC 時間 24.0% → 25.9%)。6 は 5 より
  良くならなかった(optcarrot の RSS +2.5 MiB、hexapdf +3.0 ポイント)。
  収集の回数でなくアロケーションの量で加齢する案は、malloc の圧力で収集が頻繁な
  とき長寿命のデータが young のまま毎回マークされ直すので採らなかった
  (hexapdf 24.0% → 31.6%)。#3313。
  メジャーは old も普通にマークするため、既に old のセル(`old_bits`)は加齢しない
  (`major_mark` フラグで、この余分なビットマップ読みをマイナー側に持ち込まない)。
- **`remember_promoted`**(マーク完了後): remember-on-promote。昇格したオブジェクトが
  **まだ young を参照している**(`young_child_exists`)なら remembered set に追加
  (バリア導入前から存在した old→young 辺をカバー)。young 参照が無ければ
  `arm_barrier` して以後の young ストアに備える。今サイクルの昇格が全部見えてから
  走るので、子より先に昇格した親が無駄に remembered されることはない。

メジャーではこの後に `reclassify_remembered`(`filter_remembered` で死んだ entry を
落とした後)が走る。生き残った entry のうち young の子を失ったもの
(この収集で子が昇格した/死んだ)を set から外し `arm_barrier` する — マイナーの
`mark_remembered` に内蔵された自己クリーニングと同じ役割で、メジャーが set を
作り直さなくなった分をここで担保する。

> **注**: メジャーは remembered set を作り直さないので、書き込みバリアの漏れは
> メジャーでも自己修復されない。バリア契約(§7.3 の `is_promotable`)の破れは
> マスクされずに顕在化する。`gc-stress` + `gc-verify` で検証すること。

### 6.5 マイナー後の検証(`gc-verify` フィーチャ)

マイナー GC の後、シード無し・昇格無しでルートから全ライブグラフを独立に再マーク
する(`alloc.rs`)。もしマイナーが到達可能なオブジェクトを解放していれば
(バリア漏れ/remembered set 漏れ)、この走査が解放済みセルに到達し
`RValue::mark` の `is_live` アサートが発火する。世代別 GC の健全性テスト。

### 6.6 弱参照とファイナライザ(`Root::clear_weak_refs`, `executor.rs`)

マークが終わり、まだ何も回収していない時点で `GCRoot::clear_weak_refs` が 1 回呼ばれる。
マークビットが「この回で生きている」を意味し、かつ指す先のセルがまだ存在する唯一の窓。

- `ObjectSpace::WeakMap` / `WeakKeyMap`(`weakmap.rs`)は、死んだ側を含む組を捨てる。
- `ObjectSpace.define_finalizer` の表(`globals::FinalizerTable`)は callable だけを
  ルートとして持ち、オブジェクトは弱く持つ。マークされなかったオブジェクトのエントリを
  「死んだ」と記録し(`collect_dead`)、その時点のマークで WeakMap を掃除したうえで、
  死んだオブジェクトとそこから辿れるものをマークし直す(`resurrect` →
  `Allocator::scan_resurrected`)。この回では回収しない。ファイナライザに渡す
  `object_id` を実行時に引く(未発行ならそこで発行する)ため。昇格フェーズは
  終わっているので加齢はしない。
- 収集から戻ると `settle` が死んだエントリを登録順に実行待ちの列へ移し、`execute_gc` が
  同じセーフポイントで実行する。実行待ちの列と実行中のエントリはルート。ファイナライザ内の
  例外・`exit`・`throw` はそのファイナライザだけを止め、`$!` は元に戻す。実行中の収集で
  新たに死んだものは列に足すだけで、入れ子では実行しない(`running`)。
- ファイナライザが例外を出したら(`Executor::report_finalizer_error`)、CRuby の
  `run_finalizer` と同じく、警告 `Exception in finalizer <ファイナライザの inspect>` を
  `rb_warn` として出し、続けてその例外を捕捉されなかった例外と同じ形(`detailed_message`、
  バックトレース、cause)で `$stderr` に書く。`$VERBOSE` が nil なら何も出さない。
  警告の位置は、セーフポイントで割り込まれた Ruby コードの行、終了時はスクリプト名だけ。
  バックトレースは割り込まれたコードの呼び出し元まで続く(割り込まれたフレーム自身の行と
  ネイティブのフレームは入らない)。
- 実行したオブジェクトは次の収集で普通に回収される。1 回のセーフポイントで
  `FINALIZER_BATCH_FOR_GC`(16,384)個以上を実行したときは、すぐに次の収集を要求する。
  死んだオブジェクトが 1 回分だけ残ることで、割り当てた全ページにセルが 1 つずつ残り、
  空になるページがなくなってヒープが伸び続けるのを防ぐ(640 万個で 399 MB → 70 MB)。
- プロセス終了時は、実行待ちの列、表の残りの順に実行する(`Executor::run_finalizers`)。

### 6.7 `object_id` の表(`globals::ObjectIdTable`)

`object_id` はアドレスではなく、初めて呼ばれたときに発行する連番(8 から始まる 8 の倍数。
CRuby と同じ)。CRuby はオブジェクトの内部フィールドに持つが、monoruby は `Globals` の
ハッシュ表にアドレスをキーとして持つ。

- エントリは、セルのヘッダに OBJECT_ID ビットがあるときだけ有効。再利用されたセルは
  ビットなしで始まるので、前のオブジェクトの番号が読まれることはなく、新しいオブジェクトが
  `object_id` を呼んだ時点で上書きされる。
- したがってコレクタはこの表に何もしない。ルートではなく、マークもスイープも表を見ない。
- 死んだオブジェクトのエントリは、表が前回の掃除の後の 2 倍に育ったときにまとめて捨てる。
  残すのは、生きていて、ビットがあり、`is_unswept_garbage` でないセルのエントリ。
  アリーナのページは OS に返した後もマップされたままなので、古いアドレスのヘッダを読んでよい。
- アドレスが要る表示(`Thread#to_s` など)は `ObjectSpace.__address` を使う。

CRuby との違い: 死んだオブジェクトの中身とそこから辿れるものが、収集 1 回分(旧世代なら
次のメジャーまで)長く残る。CRuby は中身をすぐ解放し、セルだけを保持する。

### 6.8 ヒープの集計(`ObjectSpace.count_objects`, `builtins/object_space.rs`)

`count_objects` と objspace の `count_tdata_objects` は、`each_object` と同じ走査
(`Allocator::for_each_live`。先に残りのスイープを終わらせる)でセルを数える。普段の割り当てと
GC には何も足していない。

- 型の名前は CRuby のもの(`HeapTypes::of`)。`ObjTy` だけでは決まらないものが 2 つある。Set は
  `ObjTy::HASH` だが `T_DATA`、クラスが Ruby で書かれた `Thread::Mutex` や `Random` などの
  インスタンスは `ObjTy::OBJECT` だが `T_DATA` と数える(`DATA_CLASSES_IN_RUBY`)。
- 退避したフレームは `T_IMEMO`(CRuby の imemo_env)。共有バッファの隠れた根は、CRuby と同じく
  `T_STRING` / `T_ARRAY` に入る。
- Symbol はすべて即値なので `T_SYMBOL` はなく、`count_symbols` では全部が static になる。
- `TOTAL` は `GC.stat(:heap_available_slots)` と同じ、使用中のページのセル数。

### 6.9 オブジェクトのサイズ(`ObjectSpace.memsize_of`, `RValue::memsize`)

objspace の `memsize_of` / `memsize_of_all` / `count_objects_size` が答えるバイト数は、
「セルの 64 バイト + そのオブジェクトが死ぬときに一緒に解放される外部メモリ」。
`RValue::memsize` の型の並びは `release_owned` と同じで、外部メモリを持つ型を足すときは
両方に書く。

- 大きさは各 payload の `memsize`(`value/rvalue/*.rs`)がバッファの容量から計算する。普段の
  割り当てには何も足していない。
- **共有しているものは数えない**。String / Array のビューはセルだけで、バッファは隠れた根の
  もの。Proc / Binding が捕まえたフレームも、フレームのセル(`T_IMEMO`)のもの。
  `memsize_of_all` は引数がなければ隠れた根も足すので、合計から抜けない。引数があれば、
  プログラムに見えない根は足さない。
- クラスのメソッド表や定数表は `Store` の `ClassInfo` にあるので `Globals::memsize_of` が足す。
  iclass はモジュールの表を指すだけなので、セルしか数えない。
- 正規表現はコンパイル時に naraku が確保したバイト数(`Regex::memsize`。スレッドごとの
  カウンタの差)。後から付くマッチの状態と JIT のコードは入らない。同じソースの Regexp が
  プログラムを共有していても、それぞれに数える。
- C 拡張のオブジェクトは型の `dsize` に聞く(ABI の `native_set_size`、`doc/c_api.md`
  §3.33)。拡張のコードを呼ぶので、ヒープの走査中ではなく走査の後に聞く。
- セルが 40 バイト刻みの CRuby とは、値そのものは一致しない。

### 6.10 参照(`ObjectSpace.reachable_objects_from`, `Allocator::collect_marked`)

objspace の `reachable_objects_from` は、そのオブジェクトから直接たどれるオブジェクトを
答える。参照の一覧を型ごとに書く代わりに、マークフェーズのコードをそのまま使う。

- `Allocator::collect_marked(visit)` は sweep を終わらせ、`visit`(ふつうは
  `mark_children` 1 回)を走らせて、**マークキューに積まれたものを走査せずに取り出す**。
  マークビットがあるので 1 つのオブジェクトは 1 度しか出ない。
- マークビットは「保留中の sweep」と「次の GC」のためのもので、sweep が終われば空いている。
  GC の後の最初の呼び出しだけが全ページのビットを消し(`marks_clear`)、以後は自分が立てた
  ビットだけを戻すので、全オブジェクトについて呼んでも O(参照の数) で済む。
- GC の辺に加えて、`references_of` がクラス(先頭)と、`Store` にあるクラスの持ち物
  (定数、クラス変数、`define_method` のブロック)を足す。Integer と Float は CRuby と同じく
  何も答えない。
- プログラムに渡さないもの(フレーム、共有バッファの隠れた根、iclass、Queue の中の配列など。
  `each_object` が隠すものと同じ判定、`is_internal` / `internal_state`)は
  `ObjectSpace::InternalObjectWrapper` に包む。包んだものを渡せば、その先もたどれる。
- `reachable_objects_from_root` は `Root` のマークを種類ごとに分けて走らせる(`"vm"`、
  `"global_tbl"`、`"machine_context"`)。Symbol はヒープのオブジェクトではないので、CRuby の
  `"global_symbols"` はない。

### 6.11 ヒープのダンプ(`ObjectSpace.dump` / `dump_all`, `builtins/object_space/dump.rs`)

1 オブジェクト 1 行の JSON で、キーとその順序は CRuby の `objspace_dump.c` に合わせる
(heapy などの道具がそのまま読める)。中身は §6.8 の型、§6.9 の大きさ、§6.10 の参照。

- ダンプの間はオブジェクトを割り当てず、Ruby のコードも走らせないので、GC は起きず、
  アドレスは一つの時点のものになる。参照先はすべてダンプの中に行がある。
- 出力先が普通のファイルなら 64 KB ごとに直接書く。それ以外(文字列、パイプなど)は
  全体を文字列にしてから渡す。GVL を持ったまま、Ruby のスレッドが読む側のパイプに
  書いて止まることを避けるため。
- フレームは `"IMEMO"`(`"imemo_type":"env"`)、共有バッファの隠れた根は `"class"` のない
  `"STRING"` / `"ARRAY"` の行になる。`full: true` なら空きセルも `"NONE"` の行になる。
- `"shape_id"` と `"SHAPE"` の行はない(シェイプがない。`dump_shapes` は
  NotImplementedError)。`"file"` / `"line"` / `"method"` / `"generation"` は、割り当てが
  記録されたオブジェクト(§6.12)の行にだけある。`since:` はその世代で選ぶので、記録の
  ないオブジェクトの行は出ない(CRuby と同じ)。

### 6.12 割り当ての記録(`ObjectSpace.trace_object_allocations`, `alloc_trace.rs`)

記録中に作られたオブジェクトごとに、ファイルと行、メソッド、世代(`GC.count`)が残る。

- **どこで割り当てたか**は、割り当てる側からは渡されない。記録中はインタプリタだけで
  動かし(TracePoint の trace mode と同じ。`Store::trace_level` の `TRACE_ALLOC`,
  `doc/tracepoint.md` §4.5)、各命令の前のスタブ(`gen_alloc_step`)が「このフレームは
  この命令にいる」を `Places` に書く。JIT のインライン割り当ては、記録中は存在しない。
- `Places` はフレームのアドレスで引く表(4096 個)。1 個だけだと、`"#{obj}"` のように
  命令の途中で Ruby のメソッド(`to_s`)を呼んでから割り当てる場合に、位置が上書きされて
  失われる。
- `RValue::pack` は、割り当ての後に `Allocator::trace` があるかを見る。普段の負担は
  このロードと分岐だけ。記録中は実行中の `Executor`(`fiddle::running_executor`)の
  フレームをたどり、最初の「プログラムのフレーム」(ネイティブでも `builtins/*.rb` でも
  ない)の命令と、いちばん内側のメソッドを残す。行番号や名前に直すのは、尋ねられたとき。
- 記録は 1 個 24 バイトで、ページごとの表に置く。GC がマークを終えた後、死んだセルの
  記録を消す(`retain_marked`)ので、再利用されたセルに前のオブジェクトの記録が残る
  ことはない。
- `_start` / `_stop` は数える(`TraceHooks::alloc_tracers`)。止めても記録は残り、
  `_clear` かオブジェクトの死で消える。

CRuby 4.0.9 と違うのはメソッドの名前で、monoruby のバックトレースにあるフレームに
従う。`Object.new` は `Class#new`(CRuby 4.0 では呼び出し元のメソッド)、演算子の命令が
作った Float や Bignum は呼び出し元のメソッドになる。また、すべての要素が定数の
複数行の Array リテラルは一度に複製されるので、中の String の行はリテラルの先頭になる。

---

## 7. 書き込みバリア

world 停止型・非移動なので、必要なのは **old→young 辺を remembered set に記録する
だけ**の単純なバリア。

バリアと remembered set が「なぜ必要か」(世代別 GC なし / remembered set なしの
minor GC / 完全な minor GC の 3 通りでのマーク走査の比較と、バリアが必要な辺の
分類)を図解したものが [gc_write_barrier.svg](gc_write_barrier.svg) にある。

![write barrier と remembered set](gc_write_barrier.svg)

### 7.1 実体(`RValue::write_barrier`, `rvalue.rs`)

```rust
pub(crate) fn write_barrier(&mut self, child: Value) {
    if self.is_wb_armed() && !child.is_packed_value() {
        self.enter_remembered_set();
    }
}
```

- **高速パスはヘッダ 1 ビットのテスト**(`is_wb_armed` = WB_ARMED ビット)。
  young オブジェクトも、既に remembered な old オブジェクトも、このビットが 0 なので
  即 return(アロケータに触れない)。
- 子の世代は見ない(old→old を覚える過剰近似は無害)。即値(`is_packed_value`)は除外。
- `write_barrier_bulk`(`rvalue.rs`)は `Array#concat` / `Hash#[]=` などの
  複数要素ストア用。個々の子を見ず、armed なら無条件に記録する過剰近似。

呼び出しは「参照型フィールド(ivar / 配列・ハッシュ要素 / struct スロット)へ
`child` を格納した**後**」。インタプリタ経路(`set_ivar`、Array/Hash ラッパ、
`Value::set_struct_slot` 等)と、JIT が出力するインラインバリア
(`emit_write_barrier_rdi`)の両方でカバーされる。

### 7.2 状態遷移

![世代別 GC オブジェクト状態遷移図](gc_state_transitions.svg)

```
young(flag=1) ──[age>=3 で昇格]──▶ old
   昇格時に young 子あり ─▶ enter_remembered (WB_ARMED=0) ── remembered set 登録
   昇格時に young 子なし ─▶ arm_barrier      (WB_ARMED=1) ── 以後の young ストアを待つ
   armed な old に young ストア ─▶ write_barrier ─▶ enter_remembered_set ── set 登録 + WB_ARMED=0
   minor 走査で young 子が消えた remembered ─▶ arm_barrier に戻す(自己クリーニング)
```

生きている old については「WB_ARMED=0 ⇔ `Allocator::remembered` に登録済み」が
不変条件(専用の REMEMBERED ビットは持たない — §5)。remembered set の大きさは
「生きた old→young 辺の数」に比例し続ける(かつて young 子を持っていた全昇格
オブジェクトには比例しない)。

### 7.3 昇格可能性(`is_promotable`, `rvalue.rs`)

昇格してよいのは「**そのオブジェクトへの Value 格納経路がすべてバリア保護されている**」
型のみ。現状 `ty()` で判定し、以下が `true`:

```
OBJECT | STRING | BIGNUM | FLOAT | ARRAY | STRUCT | HASH | CLASS | MODULE
| TIME | REGEXP | UMETHOD | RATIONAL | RANGE | COMPLEX
```

- OBJECT と各リーフ(String バイト列 / Bignum / ヒープ Float)は ivar 経由でしか
  Value を持たず、ivar ストアは全経路バリア済み。
- Array/Struct の要素ストア、Hash ストアもインタプリタ・JIT 双方でバリア済み。
- クラスオブジェクトは superclass / origin / ivar の書き込みがすべてバリア済み。
- TIME / REGEXP / UMETHOD / RATIONAL は自分では `Value` を持たない。RANGE は書き込みが
  `Range#initialize` だけ(バリア済み)、COMPLEX は生成後に書き換わらない。
- それ以外の型は昇格しない(マイナーで毎回走査される young のまま)。

> **WB_UNPROTECTED(bit4)** は「shady(バリアで追えない)オブジェクトは昇格しない」
> ための予約フラグだが、現状 `is_promotable` は型のみで判定し、このフラグは
> 参照されていない(`set_wb_unprotected` の呼び出し箇所は無い)。将来のための予約。

---

## 8. ルート(マーク開始点)

`Root`(`executor.rs`)の `mark`(`executor.rs`)が起点:

```
Root::mark → Globals::mark     (globals.rs)
           → Executor::mark    (executor.rs)
           → thread_root の Executor::mark (ファイバ実行中の GC で、スレッドの root も辿る)
           → scheduler::mark   (scheduler.rs — Ruby スレッドの root)
```

`Executor::mark`(`executor.rs`)が辿るもの:

- `temp_stack` の全 Value(ビルトインが GC を跨いで生かしたい一時値の退避先)。
- `cfp` 連鎖の各 `lfp()`(= すべての生きたスタックフレームのローカル変数・レシーバ等。
  `Lfp::mark_running` なので一時レジスタも含む。§10)。
- 保留例外 `exception`(`MonorubyErr` は packed Value を持つ;`MonorubyErr::mark`)。
- マッチ処理の一時退避 `sp_match_regex` / `sp_match_haystack`。
- `deferred_unwind`(ensure で中断した `MethodReturn`/`Throw` が握る Value と Lfp)。
- `$!`(`errinfo`)、`$~` / `$_` のコンテナ(`root_svar`)、fiber-local、現在の `Fiber`
  オブジェクトなど、その実行コンテキストだけが持つ値。

`Globals::mark` はクラステーブル・定数・グローバル変数・呼び出しサイト等の
恒久ルートをマークする。

### Ruby スレッド(`scheduler::mark`)

GC ルートには**スレッド registry** が含まれる(`scheduler::mark`, `scheduler.rs`)。
`Scheduler::mark` は `threads` / `current` / `main` の全 Thread オブジェクトをマークし、
current が main でない間は main の Executor(`main_exec`)も deref してマークする。
各 Thread は `impl GC for ThreadInner` を通じて自分の `handle` Executor
(→ その CFP チェーン)と proc/args/result/exception/joiners/pending/masks/last_status
をマークする。

したがって GC は事実上**複数の Executor**をマークする:各スレッドの `handle` と、
`main_exec` 経由で辿る埋め込み側所有の main Executor。GVL の受け渡しは
セーフポイントでしか起きないので、GVL を待っているどのスレッドのフレームも
GC-complete(詳細は `doc/threads.md` §2・§3.1・§12)。

### 8.1 ビルトインの一時値 — 素の `Vec<Value>` は**ルートではない**

ルート走査は上記の列挙がすべてなので、Rust 側のローカル(`Vec<Value>`、
`HashMap<_, Value>`、単なる `Value` 束など)は **GC からまったく見えない**。
`vm.invoke_block` / `vm.invoke_method_inner` / `vm.invoke_proc` はいずれも
任意の Ruby を走らせる = セーフポイントを跨ぐので、

> **原則**: Ruby 呼び出しを跨いで生かしたい `Value` は、必ず `temp_stack`
> (`temp_push` / `temp_array_new` + `temp_array_push` /
> `temp_array_extend_from_slice` / `with_temp_scope`)に載せる。

引数ベクタのように「組み立てた直後に 1 回だけ invoke へ渡す」用途は、
その間にセーフポイントが無いので素の `Vec` で構わない。危険なのは
**invoke をループで回しながら結果を貯めるアキュムレータ**である。

`Executor` にはこの型の定型処理を安全側に閉じ込めたヘルパがある:

| ヘルパ | 用途 |
| --- | --- |
| `invoke_block_iter1` | `each` 系(結果を捨てる) |
| `invoke_block_map1` | `map` 系(結果を 1 個ずつ push) |
| `invoke_block_flat_map1` | `flat_map` 系(Array なら展開して push) |

**実例(gc-stress CI の optcarrot abort)**: `Array#flat_map` は `#to_ary` 対応を足した際に
`invoke_block_flat_map1` から素の `let mut res: Vec<Value>` に書き換えられ、
ブロック呼び出しを跨いで貯めた要素がすべて未ルートになっていた。通常ビルドでは
GC の閾値に届かず表面化しなかったが、`gc-stress`(毎セーフポイント収集)では
optcarrot の `Palette.defacto_palette`(512 要素の `flat_map`)が返す Array が
解放済み RValue で埋まり、次のマークで `DEAD RVALUE reached in mark` で abort した。
再現は 9 行で足りる:

```ruby
src = [[1.0, 1.0, 1.0]] * 8
res = src.flat_map { |rf, gf, bf| (0...64).map { |i| [i * rf, i * gf, i * bf] } }
```

診断のコツ: `RValue::mark` の DEAD 検出点で、(a) `Lfp::mark` 側に
「いまマーク中のフレームの `func_id` とスロット番号」、(b) `RValue::mark` 側に
「いま children を辿っている親 RValue」を thread-local で持たせて出力すると、
*どのメソッドのどの一時値が壊れているか*が一発で分かる。今回は
`func=Video#initialize(driver.rb:67) slot=2 / parent=Array(len=512)` まで出て、
そこから `flat_map` に到達した。

(b) の「直接の親」は常にバックトレースに出る — 失敗した `mark` を呼んだのは
親の `mark_children` フレームだからである。ただし §6.3 のマークキューに積まれた
地点より**上の祖先はバックトレースから切れる**ので、DEAD 検出点は
`scanning from: <ptr> ty=...`(`Allocator::mark_referrer`)としてその
キュー entry を併せて出力する。`scanning from: root set` なら、走査はまだルート集合の
中にいた — つまり壊れた辺はオブジェクトの中ではなくルート側(ビルトインの
未ルート一時値、古いフレームスロット)にある。

---

## 9. スイープと空きページの回収

### 遅延スイープ(`prepare_sweep` / `lazy_sweep_step`, `alloc.rs`)

スイープは**遅延**である(CRuby の lazy sweep と同じ考え方)。収集の停止中に行うのは
`prepare_sweep` だけで、マークビットから「何が死んだか」を決めるが、セルを解放
するのはバンプ割り当て中のカレントページだけである。

- 全セルが死んだページ → `pages` から外して `salvage_pending` へ(セルは未ドロップ)。
- 死んだセルを含むページ → `unswept` へ。`unswept_free` に未マーク数を足す。
- 全セルが生きているページ → スイープ不要。

前サイクルのフリーリストは捨てる(その上のセルも未マークなので、ページのスイープで
もう一度つながる)。以後、割り当て(`Allocator::alloc`)はフリーリストが空になると
`lazy_sweep_step` で `unswept` のページを 1 枚ずつスイープし(`sweep_page`)、
セルが返ってきた時点で止まる。`unswept` が尽きてから初めてバンプ割り当てに進むので、
GC のトリガー(ページ圧)の進み方は以前の一括スイープと変わらない。JIT のインライン
割り当て(フリーリスト pop → カレントページのバンプ)はそのままで、フリーリストが
空のときの実行時フォールバックがスイープを進める。

各ページのスイープは `mark_bits` を 64 ビット単位で読み、ビットを反転して**未マークの
セルだけ**を `trailing_zeros` で順にたどる(`sweep_bits`)。セルごとに `release()`
(`rvalue.rs`)を呼んでからフリーリストに連結する。連結は「1 つ前のセルのヘッダに
このセルのアドレスを書く」1 回の書き込みで、最後のセルだけ呼び出し側がリストの
終端(またはそれまでのリスト)につなぐ。

`release()` はセルが持っているものを捨て、セルがオブジェクトだったかどうかを返す
(ヘッダは書き換えない。連結が上書きする)。ヘッダを 1 回読めば、空きセル(`next`
ポインタか 0。どちらも最下位ビットが 0)かオブジェクトかが分かり、型とフラグも
同じ語から取れる。前サイクルのフリーリスト上のセルはもう一度通るが、ここで `false`
を返して連結し直されるだけである。`total_freed_objects` は `true` の数を数える。

死んだセルの大半はセルの外に何も持たない。ivar 表が無く、ペイロードが

- ただの語である型(`PLAIN_TYPES`:OBJECT / FLOAT / RANGE / PROC / METHOD / UMETHOD /
  COMPLEX。ペイロードが `needs_drop` でないことを const アサートで固定している)、
- まだインライン形の Array / String / Struct / Hash(Array と String はビューも含む。
  String は fstring でないこと)

のどちらかなら、ドロップしても何も起きないので、`release()` はループの中で `true` を
返して終わる(`RValue::owns_memory`)。それ以外だけが関数呼び出し
(`RValue::release_owned`、型に応じた `ManuallyDrop::drop` と ivar 表の解放)に進む。
`owns_memory` が `true` を返しすぎても遅くなるだけで正しい。rubykon では死んだセル
545 万個のうち呼び出しに進むのは約 6% で、スイープの命令数は 4.03 億 → 2.6 億に
なった。

ただしスイープの時間を決めているのは命令数ではなく**キャッシュミス**である。死んだ
セルは死んでから誰にも読まれていないので、そのヘッダの行はほぼキャッシュに無い
(rubykon では `sweep_page` だけでプログラム全体の D1 読み込みミスの 25%)。上の
命令数の削減だけでは壁時計は変わらなかった。そこで `sweep_page` は、次のビットマップ語の
未マークセルを 1 語先行してプリフェッチする(`prefetch_dead`)。ビットマップが
次に触るセルのアドレスを先に教えてくれるので、ミスが今の語の処理と重なる。距離は
1 語が最良だった(スイープ時間:lee 67 → 54 ms、rubykon 277 → 259 ms。2〜8 語先では
効果が減る)。

未スイープのページには `Page::sweep_pending` が立つ。その上の未マークセルは
「死んでいるがヘッダはまだ生きている」ので、次の 3 か所が遅延を意識する。

- **次の収集**:`gc()` は最初に `finish_sweep` で残りを全部スイープする(マークビットを
  リセットする前に)。`gc-verify` の再マークの前も同様。
- **ヒープ走査**:`for_each_live`(`ObjectSpace.each_object`、終了時の File フラッシュ)
  は先に `finish_sweep` する。
- **トレースしない表**:fstring 表(`value/rvalue/fstring.rs`)はエントリを弱く持つ。
  マークで死んだと分かった String を、スイープ前に Ruby コードへ再び渡すと、その後の
  スイープが新しい保持者の下で解放してしまう。`alloc::is_unswept_garbage`
  (ページの `sweep_pending` と mark ビットを見る)で、そのエントリは無いものとして
  扱い、新しい String のエントリを別に作る。また、スイープはどの割り当ての中でも走りうる(= 死んだ fstring の
  `forget` が走る)ので、表の borrow を持ったまま割り当ててはいけない(`intern` は
  `make()` を borrow の外で呼ぶ)。

ドロップ(`RValue::release`)が任意の割り当ての中で走るようになった点は、C 拡張の dfree
を割り当ての中で走らせる CRuby と同じ制約である。ドロップの中で割り当てや他の
オブジェクトへのアクセスをしてはいけない(一括スイープでも既に同じ制約があった)。

`GC.start(immediate_sweep: true)`(既定)は収集の後に `complete_sweep` を呼び、
スイープと全滅ページのドロップを済ませてから戻る。malloc 圧だけで要求された収集
(`GC.start` でもページ圧でも stress でもない)は、前回のゴミが残っていれば、まず
`finish_sweep` と全滅ページのドロップを行い、それで malloc が閾値を下回れば収集
せずに戻る。malloc の閾値は収集の終わりに(未解放のバッファ込みの量から)設定し、
スイープがページを 1 枚処理するたびに、解放したバイト数だけ基準(`malloc_live`)を
引いて下げる(`note_swept`。上げはしない)。スイープが終わると、基準は一括スイープが
見たはずの生存量になる。解放量はスレッドローカルの計数(`thread_malloc_net`)の差で
測るので、他スレッドの確保は混ざらない。スイープ完了時に「その時点の量」を読み直す
だけでは下がらない: スイープは割り当てに引かれて進むので、完了した頃には解放した
分と同じだけ新しいバッファができていて、閾値が「生存量 + ゴミ」の 1.5 倍に張り付く
(#2581: 短命な String のループが約 190 MB の死んだバッファを抱えた)。遅延スイープの
時間は `GC.stat(:time)` / `:sweeping_time` に含める(CRuby と同じ)。停止時間は
`GC::Profiler` の `GC_TIME` に出る。

Rails のサンプル(`samples/rails` の /posts、puma 1 スレッド)では、1 回の停止が
中央値 23 ms → 3.2 ms(最大 45 ms → 11〜17 ms)、wrk -c1 の p99 が 28 ms → 7 ms
になった。GC の合計時間は 11% 減った。

### 空きページの回収(`salvage_pending` / `take_free_page`, `alloc.rs`)

全セルが死んだページは `prepare_sweep` で `pages` から外れ、`salvage_pending` に
セルを持ったまま並ぶ。ドロップがページのスイープ代の大半なので、ドロップは
ページが再び要るとき(`take_free_page` は `salvage_pending` を最優先に取り、
その場でドロップする)、OS に返すとき、または上記の malloc 起因の要求のときに行う。
ドロップ済みのページは `free_pages` にある。

`free_pages` と `salvage_pending` を合わせた予備(稼働中ページ数の 1/8、`gc_trigger_pages()`、2 枚の
うち最大のもの: `free_page_reserve`)を超えた分は
`release_excess_free_pages` が OS に返す(`released_pages` へ移し、Linux は
`madvise(MADV_DONTNEED)`、macOS は `MADV_FREE_REUSABLE`)。アドレスはアリーナ予約内に
留まり、`salvage_pending` と `free_pages` が尽きたときに `take_free_page` が(macOS では `MADV_FREE_REUSE`
を打って)再び稼働に戻す。返したページの中身は不定だが、稼働に戻るページは
`clear_old_bits` とバンプ割り当てが読む前にすべて書き直すので問題ない。

空きページを常駐させたままにすると、ワークロードのピーク時のヒープがそのまま
RSS に残る(lee: 生存 22 ページに対して常駐 ~140 ページ、30 MB)。予備は収集 1 回ぶんの割り当て予算(§4.1)を下回らないので、
定常状態のヒープは常駐ページを回し、縮んだヒープだけが再タッチのページフォルトを払う。

---

## 10. ヒープに退避したフレーム(`ObjTy::FRAME`)

クロージャ等でスタックフレームがその生成メソッドより長生きする場合、フレームは
`move_frame_to_heap` / `heap_frame`(`executor/frame.rs`)により `Box<[u64]>` として
ヒープへ退避される。このバッファは `ObjTy::FRAME` のアリーナオブジェクト
(`FrameInner`、`value/rvalue.rs`)が所有し、普通のオブジェクトと同じく
ページのマークビットとスイープで回収される。サイドテーブルは無い。

- バッファの末尾 1 ワードに wrapper の `Value` を置く(LFP_OUTER の 1 つ上)。
  `Lfp::mark` はそれを辿って wrapper をマークし、wrapper の `mark` が
  フレームの中身(`mark_captured`)をマークする。
- wrapper がマークするレジスタは `self`・引数・ローカル変数だけで、式の
  一時レジスタは含めない(#2696)。一時レジスタは起動(activation)のもので、
  フレームを作った Proc / ブロック / Binding からは読めない。一方で最後に
  使った式の値を持ち続けるので、wrapper がマークすると
  `register(Object.new, proc { })` の `Object.new` が Proc の寿命だけ
  生き続ける。境界は `Meta::temp_start`(バイトコード生成時に
  `1 + local_num` を記録。0 は不明=全レジスタをローカル扱い。ネイティブ
  関数と、ローカルが 254 個を超える本体)。
- 起動がまだ実行中の退避フレームは一時レジスタも必要(退避後はインタプリタが
  ヒープ側のコピーで走る)。これは `Executor::mark` の制御フレーム走査が
  `Lfp::mark_running` で wrapper に加えて一時レジスタを直接マークする。
  スレッド・ファイバーの中断中のフレームも、それぞれの `Executor` の
  制御フレーム走査で同じく拾われる。実行中フレームの一時レジスタは
  `reg_num` まですべてマークするので、戻った呼び出しの引数はレジスタが
  再利用されるまで残る(#2715)。
- フレームに到達できなくなれば、スイープが wrapper の `release()` でバッファを解放する。

---

## 11. malloc 連動トリガ(外部バッファ圧)

`RValue` アリーナの圧力だけでは、`String#<<` ループのように **`RValue` をほとんど
作らずに malloc メモリだけ膨らむ**ケースを検知できない。そこでグローバル
アロケータ自身が外部バッファ量を追跡する:

- `RurubyAlloc`(`#[global_allocator]`, `alloc.rs`)が `alloc`/`dealloc` で
  `MALLOC_AMOUNT` を増減。実際の確保は既定で mimalloc に委ねる(`mimalloc`
  フィーチャ。既定フィーチャを外したビルドではシステムの malloc)。C API 層の
  `ruby_xmalloc` などは libc の `malloc`/`free` を直接呼ぶので、二つの
  アロケータの間でポインタは行き来しない。
  mimalloc は `no_thp` 付きでビルドする(既定フィーチャ `mimalloc-no-thp`、`Cargo.toml`)。mimalloc は既定で
  自分のアリーナに `madvise(MADV_HUGEPAGE)` を呼び、システムの THP 設定が `madvise`
  (Ubuntu の既定)だとアリーナが 2 MB 単位で常駐する。1 プロセスあたり 18〜27 MB
  (`-e ''` で 43.6 → 25.1 MiB)増え、返したメモリも 2 MB 単位で残る(#3290)。
  `MIMALLOC_ALLOW_THP=0` ではなくビルド時の定義にしているのは、あのオプションが
  `prctl(PR_SET_THP_DISABLE)` でプロセス全体と子プロセスに及ぶため。
  代償は大きなヒープでの TLB ミスで、railsbench で実行時間 +6%、hexapdf で +5%
  (小〜中規模のベンチは変わらない)。`--no-default-features` で `mimalloc` だけを
  名指しすれば、ヒュージページありのビルドになる。
- **`MALLOC_TRACK_LIMIT = 64MB` 以上の確保は無視**。これは JIT メモリ予約
  (monoasm が起動時に 1 ページ 1GiB で予約する)のような一過性インフラ確保を除外するため。
  無視すると閾値が GB 級に張り付き、通常の String/Array/Hash 成長で永遠に GC が
  発火しなくなる。同じ判定で `dealloc` も gate するので `MALLOC_AMOUNT` は
  アンダーフローしない。
- `request_gc_if_malloc_over`(`alloc.rs`)が `MALLOC_AMOUNT >= MALLOC_GC_THRESHOLD`
  で poll ワードの GC レーンを立てる(GC 要求;割り当てフリーで安全)。
- 閾値 `MALLOC_GC_THRESHOLD` は各 GC 後に
  `live + max((live - metadata)/2, cells * MALLOC_HEADROOM_PER_CELL, MALLOC_THRESHOLD)`
  へ再設定(`malloc_trigger`, `alloc.rs`)。
  加算のみだと巨大ヒープでも 256KB ごとに GC してしまうので、乗算項で比例させる。
  `live` は収集が見た量から、そのスイープが解放した分を引いたもの(§9 の遅延スイープ)。
- `cells` は直前の収集が残したセルの数(`live_after_gc`)、
  `MALLOC_HEADROOM_PER_CELL = 40` バイト(#3369)。生存バッファの半分という余裕は
  生きている**バイト**に比例するが、収集の費用はセルのマークで決まる。小さな
  オブジェクトが多いヒープはバイトが少ない: splay は生きた 103 万オブジェクトが
  41 MB しか持たず(葉は 10 要素の Array と 35 バイトの String)、1 反復で 16 MB を
  確保するので、20 MB ごと、オブジェクトヒープの半分が空いたまま収集されていた。
  下限はオブジェクト 1 個あたりのバッファが 80 バイト未満のヒープでだけ効く。
  18 本のベンチマークでは splay だけで(erubi は 1 個あたり 1.2 KB)、ほかは収集の
  回数が変わらない。splay は §6.1 の「安くて効くときのメジャー」と合わせて、
  80 反復の収集が 64 回から 39 回、GC の時間が 3.0 秒から 2.0 秒、RSS は 262 MiB が
  260 MiB。下限だけだと 41 回、303 MiB。64 バイトにすると 30 回、338 MiB。
- `metadata`(`METADATA_AMOUNT`)は `live` のうち、読み込んだコードを表すバイト数:
  ソース文字列、`ISeqInfo`、バイトコード、呼び出しサイトなど、どの収集でも解放
  されないもの。アプリケーションでは `live` の大半を占め(railsbench で 64%)、
  これを比例項に入れると、60 MB のオブジェクトに対して 90 MB の余裕を与えていた
  (#3293)。数え方は区間の差分: 構文解析とバイトコード生成の入口が
  `MetadataScope` を開き、閉じるときにそのスレッドの `thread_malloc_net` の差を
  加える(入れ子は最外だけ)。差分なので、コンパイラの作業領域のように区間内で
  解放されたものは入らない。構文解析の分はその場では数えず、`ParseResult::metadata`
  に持たせて、それを受け取るコンパイル(`bytecode_compile_script` /
  `bytecode_compile_eval`)が数える。構文木はそのコンパイルの区間で解放されて
  差し引かれ、後で遅延コンパイルされる `def` の本体の分は残る
  (`compile_lazy_with` の区間で引かれる)。構文エラーや `Kernel.__check_syntax` の
  ようにコンパイルに渡らない解析は何も数えない。JIT の表やクラス・メソッド表は
  入っていないので控えめな値になる。`MONORUBY_STORE_STATS=1` の末尾に
  `live`、`metadata`、次の閾値が出る。
- 正規表現エンジン(naraku)は libc の `malloc` を直接呼ぶが、確保・解放のバイト数を
  フックで `MALLOC_AMOUNT` に計上する(`count_regexp_heap`)。コンパイル済みパターンが
  GC から見えないと、Regexp を作り続けるループで収集が走らない(#2578)。
- この経路の収集は**メジャー強制しない**(一過性バッファは若くして死ぬのでマイナーで
  回収でき、old のバッファゴミは §6.1 のメジャートリガが拾う)。

---

## 12. GC の制御(`GC` モジュール, `builtins/gc.rs`)

| メソッド | 実装 | 挙動 |
| --- | --- | --- |
| `GC.start` | `builtins/gc.rb` + `__request_gc` | `request_gc(full_mark)` で収集を要求したあと、**ループ後方辺(セーフポイント)を跨いで `GC.count` が進むまで回る**ので、CRuby 同様に回収を終えてから返る。builtin の中で直接 `gc()` を呼べないのは、JIT 呼び出し元の生きたレジスタがセーフポイント以外では退避されておらずルート走査から見えないため。`full_mark: false` はマイナーを許す(強制しない)。 |
| `GC.disable` / `GC.enable` | `Globals::gc_enable(false/true)` | GC の有効/無効を切り替え、直前の disable 状態を bool で返す。`GC_ENABLED`(§4 の malloc 経路が参照)も同期。 |
| `GC.count` | `total_gc_counter` | 総 GC 回数。 |
| `GC.stat` | `stat`(CRuby 4.0 のキー順) | ページ数・スロット数・累計確保/解放オブジェクト数・old 世代・malloc 量・フェーズ別時間まで実カウンタ。圧縮とファイナライザ、CRuby 固有の old malloc 会計だけが 0(概念が無いため)。 |
| `GC.total_time` / `GC.measure_total_time` | `gc_time_ns` | `gc()` の実測ナノ秒。`measure_total_time = false` の間は計測自体を行わない(`GC::Profiler` が有効なら計測は続く)。 |
| `GC.stress` | `Allocator::stress` | 収集の最後に poll フラグをトリガ帯へ戻すので、**以降すべてのセーフポイントで収集**する。CRuby の「確保ごと」は JIT が確保の高速路をインライン化する都合で再現できないが、ルート漏れの炙り出しという用途は同じ。 |
| `GC.config` | `builtins/gc.rb` + `__allow_full_mark` | `:rgengc_allow_full_mark` は実ノブで、false の間 `decide_gc_kind` はメジャーを選ばない(明示的な `GC.start` は依然メジャーを強制する)。`:implementation` は読み取り専用。 |
| `GC.auto_compact` / `GC.compact` | — | `NotImplementedError`。monoruby の収集器はオブジェクトを移動しないので、CRuby が圧縮非対応環境で返すのと同じ答えを返す。 |
| `GC::Profiler` | `Allocator::profile` | 有効な間、収集ごとに `GcProfileRecord`(invoke time / 所要時間 / live バイト / ヒープ総バイト / 総スロット / メジャーか)を積む。`result` は CRuby と同じ表形式、`raw_data` は同じキー、`total_time` は秒の Float。 |

コマンドラインでは `--no-gc` で GC を無効化できる。GC 無効時は `gc()` が即 return
するため、`request_gc_if_malloc_over` は `GC_ENABLED` を見て要求自体をスキップする
(さもないとフラグがトリガ帯に張り付いて poll が空回りする)。

---

## 13. デバッグ・検証用フィーチャ

| フィーチャ | 効果 |
| --- | --- |
| `gc-log` | 終了時に GC 統計を出力(old 数の実 popcount 等)。 |
| `gc-debug` | GC 中の各種アサート・ダンプ。`old_count` と実 popcount の一致検証など。 |
| `gc-stress` | **毎セーフポイントで無条件に強制 GC**(実行時 `GC.stress` フラグとは独立。`execute_gc` が常に収集し、GC レーンを常時再アーム)。既定では使わない: `GC_STRESS=1` を付けた `bin/test` と、手動の `gc-stress` ワークフローだけが有効にする。世代別のバリア/remembered set 漏れや、Rust ローカルに保持したままの未ルート `Value` を最も強く炙り出す。 |
| `gc-verify` | マイナー GC 後に独立フル再マークで健全性検証(§6.5)。 |

環境変数 `MONORUBY_MALLOC_HARD_LIMIT`(例 `3G`。K/M/G サフィックス可)を設定すると、
malloc 総量がこれを超える確保が要求された瞬間に、要求サイズとバックトレースを
stderr へ出力して abort する(`alloc.rs` の `malloc_hard_limit`)。OOM でマシン/
ランナーごと死んでログが失われる環境(darwin CI)で、暴走アロケーションを
「名前付きで診断可能なクラッシュ」に変換するための装置。ポーリング型の監視では
捕捉できない単発の巨大確保も、アロケータ内の同期チェックなので確実に捕まる。
未設定なら無効(コストは relaxed load 1 回)。

---

## 14. まとめ

- monoruby の GC は **非移動の世代別 mark & sweep**(GVL を持つスレッドが実行)。マークは
  stop-the-world、スイープは割り当てが進める**遅延スイープ**(§9)。
- 256KB ページ + マーク/old の 2 枚のビットマップ(mark-external)で、非移動と
  世代別を両立。ページはアドレスマスクで O(1) 逆引き。
- 割り当てはフリーリスト → バンプ。ページ圧力の閾値到達で poll ワードの GC レーンを立て、
  **次のセーフポイント**で `execute_gc` が同期収集する(JIT レジスタ退避のため即実行はしない)。
- 世代別の心臓部は、**5 回生存で昇格(aging)**・**適応的メジャー閾値**・
  **1 ビット高速パスの書き込みバリア + remembered set(自己クリーニング付き)**。
  マイナーは old をシードマークして young + old→young 辺だけを辿る。
- **メジャーも old 世代を維持する**(降格して作り直さない)。old のビットと
  remembered/armed の区別はオブジェクトと寿命を共にし、死んだ old セルの後始末は
  スイープとページ回収が担う。old 世代が大きいほどメジャーが安くなる
  (old 61 万で 1 回あたり 74ms → 27ms)。
- マークの走査は**幅優先のマークキュー**(`mark_queue`)一本で、数個先の
  エントリのヘッダを先読みしてキャッシュミスを重ねる。加齢・昇格も取り出した
  その場で行い、生存者を二度なめない。ネイティブスタックの使用量はグラフの
  深さから切り離されている。
- 外部 malloc 圧・シグナル・`GC.start` も同じ poll ワード経由で同一のセーフ
  ポイント収集に集約される(レーン分割は `poll_flag.rs` / `doc/safepoint.md` §3)。
