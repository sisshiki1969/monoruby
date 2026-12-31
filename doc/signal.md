# シグナル処理

monoruby の POSIX シグナル処理の**現行実装**を、コードに即して解説する。
シグナルは GC・プリエンプションと同じ**セーフポイント機構**(`doc/safepoint.md`)の上に
載っており、非同期に到着したシグナルを「フラグを立てて次のセーフポイントで Ruby 例外 /
`Signal.trap` ハンドラに変換する」遅延配送モデルで扱う。

> 注: コードコメントが参照する節ラベル(A2 / A3 / A4 / A6 / A7 / B+)は本書の見出しに対応する。

主な実装ファイル:

| 対象 | ファイル |
| --- | --- |
| ペンディングビットマップ・signo↔例外・disposition | `codegen/signal_table.rs` |
| ハンドラ(async-signal-safe) | `codegen/signal_table.rs`(`signal_handler`)/ `poll_flag.rs` |
| sigaction インストール | `codegen.rs`(`install_signal_handler` ほか) |
| セーフポイント配送 | `executor.rs`(`execute_gc`) |
| `Signal` / `Kernel#trap` ビルトイン・名前表 | `builtins/process.rs` / `builtins/kernel.rs` |
| trap テーブル(GC ルート) | `globals.rs` |
| `signal_interrupt` マーカー | `globals/error.rs` |
| ブロッキング IO 統合 | `builtins/io.rs`(`blocking_io_region`)/ `value/rvalue/io.rs` |
| ハングウォッチドッグ | `watchdog.rs` |
| 終了時のシグナル死 | `main.rs` / `executor.rs`(`terminate_with_signal`) |

---

## 1. 全体設計 — 遅延配送

シグナルハンドラは async-signal 文脈で走るため、そこでは Rust のアロケータ・`RefCell`・
libc 呼び出しに触れられない。そこで **2 段階**にする:

1. **記録(async-signal 文脈)**: Rust ハンドラ(`signal_table::signal_handler`)が、
   プロセスグローバルなビットマップに自分のビットを `fetch_or` し、poll ワード
   (`poll_flag.rs`)の SIGNAL レーンを `fetch_or` して即 return。lock-free な
   アトミック演算 2 つだけ(ロックなし・確保なし・TLS なし)。
2. **配送(セーフポイント)**: 次に VM/JIT がセーフポイント(callee-entry / ループ
   バックエッジ、`doc/safepoint.md` §4)へ到達すると `execute_gc`(`executor.rs`)が
   ビットマップを drain し、最小番号のシグナルを Ruby 例外 / `Signal.trap` ハンドラ呼び出しに
   変換する。

この構造により、シグナルは GC・プリエンプションと同一の poll ワード・同一の poll・
同一の `execute_gc` を共有する。ワードは 8bit×4 のレーン(GC / PREEMPT / SIGNAL / 予備)に
分割されており、poll はワード全体のゼロ判定 1 個(`poll_flag.rs` 参照)。

---

## 2. ペンディングビットマップ(`signal_table.rs`)

```rust
pub(crate) static PENDING_SIGNALS: AtomicU32 = AtomicU32::new(0);
```

- **プロセスグローバル**な `AtomicU32`。ビット `n` = シグナル `n+1`(SIGINT=2 ⇒ bit1)。
- プロセスグローバルにする理由: `sigaction` はプロセス全体に効くので、`Codegen` ごとに
  ビットマップを分けると、2 個目の `Codegen` がハンドラを自分のビットマップへ向け直した際に
  シグナルを取りこぼす。1 枚のグローバルにすれば、記録側(ハンドラ)と drain 側が
  どの `Codegen` がインストールしたかによらず一致する。
- `take_pending_signals()` — `swap(0, Relaxed)` でアトミックに drain。
- `lowest_pending_signo(bitmap)` — `bitmap.trailing_zeros() + 1`。**最小番号の signo が優先**
  (§6)。1 回の drain で配送するのは 1 シグナルだけ。

### Rust ハンドラ(A2;`signal_table::signal_handler`)

`sa_handler` 形式で `sigaction(2)` される単一の `extern "C" fn(signo: i32)`:

```rust
pub(crate) extern "C" fn signal_handler(signo: i32) {
    if (1..=32).contains(&signo) {
        PENDING_SIGNALS.fetch_or(1 << (signo - 1) as u32, Ordering::Relaxed);
    }
    crate::poll_flag::set_signal_from_handler(); // SIGNAL レーンを fetch_or
    wake_from_handler();                         // wake パイプに 1 byte(§7.1)
}
```

**async-signal-safe な理由**: 本体は lock-free な relaxed アトミック演算 2 つと、
non-blocking な fd への `write(2)` 1 回(`errno` は保存して戻す)だけ。
ロックなし・確保なし・TLS なし。poll ワードのアドレスは
`poll_flag.rs` のプロセスグローバルなレジストリ(`AtomicUsize`、最後に登録した
`Codegen` が勝つ — `sigaction` のプロセスワイド性と対応)から取得する。

ハンドラを JIT コードにしないのは、(1) lock なし RMW だとプリエンプトタイマの
`fetch_or` と競合してどちらかの更新を失いうる、(2) インストール元 `Codegen` の解放後に
シグナルが来ると解放済み JIT メモリを実行する、の 2 点を避けるため。

---

## 3. sigaction のインストール(A3)

`codegen.rs` の `sigaction_to` / `install_signal_handler` がプロセスワイドに `libc::sigaction` する。

- **`SA_RESTART` を付けない**(`flags = 0`)。これは意図的(§8)。シグナルがブロッキング
  syscall を EINTR で中断させ、インタプリタを poll 地点へ到達させるため。
- ハンドラは全 signo 共通の Rust 関数(§2)なので事前生成物はなく、実行時の trap は
  `sigaction(2)` だけで済む(稼働中のバッファに JIT コード生成を行わない、という
  旧スタブ方式の利点はそのまま)。`install_signal_handler` は `is_trappable` で守られる。
- **デフォルトインストール**: 起動時に `POSIX_SIGNALS`(HUP, INT, QUIT, ALRM, TERM,
  USR1, USR2)へ自動で `sigaction`。CHLD/CONT/WINCH/TSTP は既定では張らない。
  ウォッチドッグが armed のとき(§9)は SIGALRM をスキップしてハンドラを奪わない。
- **起動時に無視されていたシグナル**(`nohup`、シェルの `trap '' INT`)には張らず、
  プログラムが `trap` するまで無視のままにする(`signal_table::ignored_at_start`。
  `trap` は `"IGNORE"` を返す。#3314)。PIPE だけは、Rust のランタイムが `main` の前に
  無視に設定するため、元の状態がわからない。
- **SIGPIPE と SIGSYS の既定は「何もしないハンドラ」**(`install_noop`、CRuby の
  `sig_do_nothing`。対象は `signal_table::default_is_noop`)。`SIG_IGN` にはしない: 自プロセスにとっては同じ(閉じたパイプへの
  write は `Errno::EPIPE`)だが、`execve` はハンドラのあるシグナルを既定に戻し、無視中の
  シグナルは無視のまま引き継ぐ。新しいプログラムは既定の SIGPIPE を受け取り、失敗した
  `exec` には戻すものがない(#3309)。`trap("PIPE", "DEFAULT")` もこの状態に戻す。
  SIGSYS は起動時に無視されていれば無視のまま(上の項目と同じ)。
- **SIGCHLD を無視している間**(`trap("CHLD", "IGNORE")`)は、子はゾンビにならず
  カーネルが回収し、`waitpid(2)` は子がいなくなるまで待ってから `ECHILD` で失敗する。`Process.wait` はそれを
  `Errno::ECHILD` として上げるが、`Kernel#system` は上げない: CRuby の `rb_f_system` と
  同じく、pid が -1 で status が 0 の `Process::Status` を `$?` に入れて `true` を返す
  (`process::system_wait`。#3315)。バッククォートと `IO#close` は `$?` を `nil` のままにする。

### 新しいプログラムへの引き継ぎ(`spawn.rs`)

- **`spawn` / `system` / バッククォート / `popen`**: fork した子が `reset_child_signals` で
  ハンドラを外し(`execve` までの間に親と共有の wake パイプへ書かないように)、マスクを空に
  する。無視中のシグナルは無視のまま、ただし SIGPIPE は必ず既定に戻す(CRuby の
  `disable_child_handler_fork_child`)。
- **プロセス内 `exec`**: disposition には触らない。ハンドラは `execve` 自身が外すので、
  失敗したときは trap も INT の変換もそのまま残る。マスクだけを空にし、失敗したら戻す
  (`EmptySigmask`)。

### シグナル集合

| 集合 | 内容 |
| --- | --- |
| `POSIX_SIGNALS` | デフォルトで `sigaction` する集合。既定で rescuable な `SignalException`(INT のみ `Interrupt`)へ変換される。 |
| `TRAPPABLE_SIGNALS` | `Signal.trap` でハンドラを張ってよい集合(Linux/非 Linux で cfg 分岐)。KILL/STOP(捕捉不能)、SEGV/BUS/FPE/ILL(フォールト。CRuby も予約済みとして拒否する)を除外。TRAP と ABRT は CRuby と同じく trap できる(#3325)。SIGPWR は Linux のみ、SIGEMT / SIGINFO は Linux 以外のみ。 |

---

## 4. セーフポイントでの配送(A6;`execute_gc`)

`execute_gc`(`executor.rs`)がセーフポイントで実行する処理のうち、シグナル部分:

1. `watchdog::poll()`(§9)。
2. `poll_flag::consume_preempt()` で PREEMPT レーンを消費する。
3. **シグナル drain**: SIGNAL レーンをクリアしてから `take_pending_signals()` →
   `lowest_pending_signo()`(クリア→drain の順序: 間に届いたシグナルはレーンとビットを
   立て直すので余分な poll 1 回で済む。逆順はビットの arming を失いうる)。signo があれば
   `globals.signal_disposition(signo)` で分岐:
   - `Handler(handler)` → `arg = Value::integer(signo)`、`#call` を `invoke_method_inner` で
     呼ぶ。`Err` なら `set_error` + `return None`。
   - `Command(src)` → Ruby のソース文字列。割り込んだフレームの上の `eval` として
     `Executor::eval_trap_command` で評価する(下記「文字列コマンド」)。`Err` なら同様。
     コンパイル済みコードの poll では評価せず、シグナルを保留に戻して `POLL_DEOPT` を返す。
   - `Exit` → `SystemExit`(status 0、メッセージ `"exit"`)を `set_error` して `return None`。
     `exit` を呼んだのと同じで、`rescue SystemExit` で捕まえられ、`ensure` と `at_exit` が走る。
   - `Ignore{..}` → no-op(防御的。SIG_IGN のシグナルは通常ビットを立てない)。
   - `Default | SystemDefault` → `signo_to_error(signo)`。`Some(err)` なら
     `set_error(err); return None`。マップ外は何もしない。
   - 同じ drain 窓に複数立っていても**最小 signo だけ**配送し、残りは捨てる
     (CRuby も coalesce したシグナルの全配送を保証しない)。
4. GC 本体(GC レーンが立っているとき)。
5. プリエンプション(`scheduler::pass`)。

**シグナル配送は GC・プリエンプションより前**に同じ poll 内で行われる。
`execute_gc` は**ハンドラ呼び出し中に CODEGEN 借用を保持しない**ので、trap ハンドラが
その内部で JIT コンパイルや GC を起こしても自由に再入できる。

### 4.1 配送ゲート(`scheduler::signal_delivery_ok`)

すべての poll 地点で配送してよいわけではない。**メインスレッド上**
(`current == main`)の poll だけが drain する。CRuby と同じく、非メインスレッド
実行中に届いたシグナルはメインの次の poll まで保留される(非メインのホルダは
その poll で GVL を譲る、`doc/threads.md` §12.8)。

---

## 5. signo → 既定例外(A4;`signo_to_error`)

`Signal.trap` ハンドラが無い場合、`Default`/`SystemDefault` は既定例外に落ちる:

| signo | 例外 |
| --- | --- |
| SIGINT | `Interrupt`(専用クラス。`Interrupt < SignalException`) |
| SIGTERM / SIGHUP / SIGQUIT / SIGALRM / SIGPIPE / SIGUSR1 / SIGUSR2 | `SignalException("SIG…")` |
| その他 | `None`(防御的フォールスルー) |

`Interrupt < SignalException`(A4)なので、`rescue SignalException` は SIGINT も捕まえる。
これらはいずれも rescuable な例外として VM の unwind 経路に乗る。

---

## 6. `Signal.trap` / `Kernel#trap`(A7)

### 登録

- モジュール `Signal` に `list` / `signame` / `trap`(`builtins/process.rs`)。
- `Kernel#trap`(`builtins/kernel.rs`)は同じ `process::signal_trap` に委譲。

### `Signal.trap` / `Kernel#trap` の挙動

1. `trap_signo` で signo を解決(Integer は妥当な signo、Symbol/String/`#to_str` は名前で。
   `"SIG"` 有無どちらも可。`#to_int` は呼ばない。それ以外は `ArgumentError: bad signal type`)。
2. 予約シグナル(SEGV/BUS/ILL/FPE/VTALRM)→ `ArgumentError: "can't trap reserved signal"`。
3. disposition はコマンド引数(`command_disposition`)かブロック
   (`Handler(generate_proc(...))`)から決まる(コマンド優先)。
   KILL/STOP(捕捉不能)はここまで読んだあとで `Errno::EINVAL`(`"Invalid argument - SIGKILL"`。
   CRuby が `sigaction(2)` の失敗として上げるもの)。
4. **先に OS レベルでインストールし、その後 trap テーブルへ記録**する。`CODEGEN` 借用下で
   disposition ごとに `install_signal_handler` / `install_signal_ignore` /
   `install_signal_default` / `install_signal_system_default` を呼ぶ。失敗時は `Errno`。
   `set_signal_disposition` が**前の disposition** を返し、`disposition_to_value` で Ruby 値に
   変換して返す。

### コマンド文字列と disposition

| コマンド引数 | disposition | Ruby へ返る表現 |
| --- | --- | --- |
| `nil` | `Ignore{from_nil:true}` | `nil` |
| `""` / `"SIG_IGN"` / `"IGNORE"` | `Ignore{from_nil:false}` | `"IGNORE"` |
| `"SIG_DFL"` / `"DEFAULT"` | `default_disposition(signo)` | 下記 |
| `"SYSTEM_DEFAULT"` | `SystemDefault` | `"SYSTEM_DEFAULT"` |
| `"EXIT"` | `Exit` | `"EXIT"` |
| その他の String/Symbol | `Command(その String)` | その String 自身(Symbol は名前の frozen な String) |
| String/Symbol 以外のオブジェクト | `Handler(cmd)` | そのオブジェクト |

`SignalDisposition`(`signal_table.rs`)は `Default` / `SystemDefault`(OS の `SIG_DFL`)/
`Ignore{from_nil}` / `Handler(Value)` / `Command(Value)` / `Exit` の 6 種。OS レベルでは
`Handler` / `Command` / `Exit` のどれも monoruby 自身のハンドラを入れる(配送は poll 地点)。

コマンドは CRuby の `trap_handler` と同じく `rb_check_string_type` 相当で読む: String、
`to_str` で String になるもの、Symbol(名前)の順。予約語との比較は完全一致で、`"exit"` や
`" EXIT"`、`"IGNORE "` はソースである。

#### 文字列コマンド(#3329、#3356)

`Command` の String は、シグナルが届くたびに**その時点の内容**を評価する(`trap` が返すのも
渡したのと同じオブジェクト)。評価は main スレッドの poll 地点で行い、例外・`throw`・`exit`
はそこから main スレッドに伝わる。

CRuby と同じく、**シグナルが割り込んだ Ruby フレームに書かれた `eval`** として評価する
(`rb_eval_cmd_kw`。`self` だけは main オブジェクト)。そのフレームのローカル変数を読み書きでき、
`__FILE__` / `__LINE__` / `__method__`、定数や `def` の行き先(cref)、バックトレースの位置と
ラベルもそのフレームのものになる。複数行のコマンドの 1 行目が、フレームが止まっている行に当たる。

「割り込んだフレーム」は、カレントフレームから下へたどって最初に見つかる**プログラムのフレーム**
(`Executor::trap_command_scope`)。ネイティブメソッドのフレームと、`builtins/*.rb` の
メソッドのフレーム(CRuby では C 関数)は飛ばす。そのフレームに `eval` を与えられるかどうかは、
poll がどこから来たか(`executor::PollSite`。VM とコンパイル済みコードの poll は
`execute_gc_from_code` に自分の命令の pc を渡し、コンパイル済みならそれに
`POLL_SITE_COMPILED` のビットを立てる)と、
フレームがどう止まっているかで決まる(`Option<TrapScope>`):

| フレームの状態 | 扱い |
| --- | --- |
| 呼び出しの途中(呼んだメソッドが待っている間にシグナルが来た。普通はこれ) | `Frame`。コンパイル済みフレームは先にインタプリタのフレームへ変換する(`Codegen::convert_caller_for_capture`。`send(:binding)` と同じ仕組み) |
| VM 自身の poll(メソッド入口、`LoopStart`、`retry` / `redo` の後退辺) | `Frame`。フレームはスロットにそろっている。コマンドが Proc や Binding を作るとフレームがヒープへ移るので、VM の poll は戻ったあと LFP を読み直す |
| コンパイル済みコードの poll(そのフレーム自身のもの、または上にいる core の Ruby フレームのもの) | `None`(この poll では評価しない)。ローカル変数がレジスタにあるので、ここでは評価しない。シグナルを保留に戻し(`put_back_pending_signals`)、チェーン上のコンパイル済みフレームを全部インタプリタのフレームに変換して(`chain_deopt_into(cfp, None)`)、poll は `POLL_DEOPT` を返す。BOP 再定義と同じ出口でフレームは VM に移り、VM の次の poll がコマンドを走らせる。コンパイル済みのコードは捨てないので、ループは次の `LoopStart` からまたコンパイル済みコードに戻る |
| 命令の途中で invoker 経由でメソッドに入っている(演算子・変換から呼ばれた core / ネイティブのメソッドが待っている) | `Detached`。その命令はフレームを使い続けるので `eval` は与えられない。フレームのファイル・行・ラベルを持つ独立したトップレベルの本体として実行する(ローカル変数は見えない) |
| プログラムのフレームがもう無い(EXIT 擬似シグナル、メインスレッドの終わりで配送されるシグナル) | `Detached`。メインスクリプトのファイルの**行 0**、ラベル `<main>`。行 0 のフレームはバックトレースで行なしに表示する(`-e:in '<main>'`。`eval(src, nil, file, 0)` も同じ。`globals::located`) |

`fork { }` の子の EXIT コマンドは、`fork` のフレームがまだ生きているうちに走るので、`fork` を
呼んだフレームの上で評価される(CRuby も同じ)。

CRuby と違いが残るところ: CRuby で Ruby で書かれている組み込みメソッド(`Kernel#loop`、
`Integer#times`、`Thread::SizedQueue#push` など、`<internal:...>` のフレーム)に割り込んだ
場合、CRuby はそのフレームで評価する(`__method__` が `:loop` になり、プログラムのローカル
変数は見えない)。monoruby はその下のプログラムのフレームで評価する。

#### poll から呼ぶものの呼び出し位置(#3361)

ハンドラ(`call`)、文字列コマンドの `eval`、ファイナライザは、poll の中から invoker 経由で
呼ぶ。invoker で入ったフレームは呼び出し元の pc を持たないので、そのままでは `caller` が
割り込まれたフレームを `def` の行で表示してしまう。poll は自分の位置を知っている: VM の poll は
pc を、コンパイル済みコードの poll はその poll をコンパイルした命令の pc に
`POLL_SITE_COMPILED`(最下位ビット)を立てたものを `execute_gc_from_code` に渡す
(`PollSite::Interpreter(pc)` / `PollSite::Compiled(pc)`)。`Executor::at_poll_site` は
その pc を呼び出し位置として(`at_site_pc`)呼ぶので、呼ばれた側のフレームの cont-frame
スロットに pc が入り(`Invokers::method_at_site`、文字列コマンドは
`block_with_self_at_site`)、`caller` / `caller_locations` は割り込まれた行を示す。
Rust コードからの poll(`PollSite::Runtime`。`sleep` などネイティブメソッドの待ち)は
何も渡さない。その下のフレームはネイティブメソッドのもので、自分の呼び出し位置を持っている。

ループの poll(`LoopStart`)の位置は**ループの条件式**にしてある(`gen_while` /
`gen_while_begin_postfix`)。CRuby は後退分岐でシグナルを確認するので、
`begin ... end until cond` では最後の行になる。本体に分岐があるループでは、CRuby は
通った分岐ごとに確認するため、どの行で割り込まれるかはタイミング次第で、monoruby は常に
条件式の行を示す。

poll の中でスレッドを切り替える間(`scheduler::pass`)、そのスレッドの一番内側のフレームは
呼び出しの途中ではないので、他スレッドから `Thread#backtrace` を取ると同じ理由で `def` の行に
なる。poll は自分のフレームと pc を `Executor::polling` に置き、`Thread#backtrace` は
それを一番内側のフレームの位置として使う(`Executor::polling_pc`)。

#### EXIT 擬似シグナル

`trap("EXIT", ...)`(signo 0)は `Globals::exit_trap` に同じ `SignalDisposition` を持つ。
`Handler` は `call(0)`、`Command` は評価を、`at_exit` ハンドラより前に 1 回だけ行う
(`Executor::run_at_exit_handlers`)。それ以外(`"EXIT"` を含む)は何もしない。`trap` の
返り値は、OS のハンドラで区別できないので `"DEFAULT"` / `"IGNORE"` / `nil` のどれを
設定したあとでも `nil`、`Handler` / `Command` はそのオブジェクト、`"EXIT"` は `"EXIT"`。
EXIT トラップが上げた例外は、後続の `at_exit` ハンドラの `$!` にはならない(`$!` は nil に
なる。CRuby と同じ)。

終了シーケンスの中のエラー(#3353。CRuby の `rb_ec_teardown` / `rb_ec_exec_end_proc` /
`rb_ec_cleanup` の規則をそのまま写している。`Executor::run_at_exit_handlers`):

- 報告の順序: メインスレッドのスケジューラの `close` のエラーはその場で、`at_exit`
  ハンドラのエラーもその場で、**EXIT トラップのエラーはハンドラが全部走ったあと**に
  報告する。プログラム自身の例外の報告はそのあと、残りのスレッドを終わらせてから
  (`ensure` が走る)、**ファイナライザと `$stdout` の最後のフラッシュより前**に出す
  (#3357。`rb_ec_cleanup` の第 3 段。`Globals::run_with_prelude` / `exit_forked_child`)。
  報告するのはバイナリの入口 `run_with_prelude` で、返るのはプロセスの終了を表す
  `SystemExit` になる。ライブラリとして呼ぶ `Globals::run`(テストハーネス)は報告せず、
  例外そのものを返す。
- 原因(`#cause`)の連鎖: トラップのエラーは連鎖ごと報告する。トラップの `$!` は
  プログラムの例外なので、それが原因として付き、プログラムの例外は 2 回出る(原因として
  1 回、最後の報告で 1 回。`SystemExit` も原因としては出る)。ハンドラのエラーも連鎖ごと
  報告するが、そのハンドラに入る前の `$!` と、先のハンドラの報告が見せた原因は出さない
  (`show_error_message_and_unshown_causes` の `shown`)。
- `SystemExit` と素の `SignalException` は報告しない(`Interrupt` は報告する)。
- 終わり方は、シーケンスが最後に残したエラーが決める(`ExitBy`): トラップが例外を上げた
  ならそれ(ハンドラが何をしても)、そうでなければ最後に失敗したハンドラ、それも無ければ
  スケジューラの `close`。`SystemExit` はそのステータス、シグナル例外はそのシグナルでの死
  (ファイナライザのあとで自分に送る)、それ以外は 1。途中のハンドラの `exit 5` は、あとの
  ハンドラが例外を上げれば効かない。プログラム自身がシグナル例外で終わっていれば、
  そちらのシグナルで死ぬ。
- 報告は、プログラムが `$stderr` を差し替えていればそこへ書く
  (`report_through_replaced_stderr`)。未捕捉の `Interrupt` の報告も同じ。

EXIT トラップと `at_exit` ハンドラの `$!` は、プログラムを終わらせた例外である。
未捕捉の例外だけでなく、`exit` / `abort` / メインスレッドの kill / `trap(sig, "EXIT")`
の `SystemExit` も入る(`$!.status` で失敗終了かどうかを見るライブラリがある。#3336)。
ハンドラの中の `exit` が上げた `SystemExit` は、それ以降のハンドラの `$!` になる。

`"DEFAULT"` に戻したシグナル(と一度も trap していないシグナル)が次の `trap` で何と
返るかは、そのシグナルの既定が何であるかで決まる(`signal_table::default_disposition`、
CRuby の `default_handler` に対応。#3315):

| シグナル | 既定 | 記録される disposition | Ruby へ返る表現 |
| --- | --- | --- | --- |
| `POSIX_SIGNALS`(HUP, INT, QUIT, ALRM, TERM, USR1, USR2) | 例外へ変換するハンドラ | `Default` | `"DEFAULT"` |
| CHLD | OS の `SIG_DFL`(CRuby は自前のハンドラを張る) | `Default` | `"DEFAULT"` |
| PIPE, SYS | 何もしないハンドラ | `Ignore{from_nil:true}` | `nil` |
| それ以外(TRAP, ABRT, CONT, TSTP, TTIN, TTOU, URG, XCPU, XFSZ, PROF, WINCH, IO, PWR) | OS の `SIG_DFL` | `SystemDefault` | `"SYSTEM_DEFAULT"` |

一度も trap していない状態(`initial_disposition`)は ABRT だけがこの表と違い、最初の `trap` は
`nil` を返す。CRuby は起動時に ABRT へクラッシュ報告用のハンドラを必ず張り(無視で起動されて
いても)、`trap` はそれを名前で呼べないので `nil` になる。monoruby はハンドラを張らず OS の
既定のまま(`abort` でそのまま終了する)だが、返り値は合わせる。無視で起動されていた場合は
既定に戻す(`reset_sigabrt_at_start`)。

### trap テーブル(`globals.rs`)

- `signal_handlers: Vec<SignalDisposition>`(signo で添字、0 は未使用)。初期値は
  `initial_disposition(signo)`(上の表と ABRT の例外)、起動時に無視されていたものは `Ignore{from_nil:false}`。
- `signal_disposition(signo)` / `set_signal_disposition(signo, disp)`(後者は前値を返す)。
- **GC ルート**: `Globals::mark` が各 `Handler(v)` / `Command(v)` をマークする
  (`SignalDisposition::held_value`。trap ハンドラの Proc やコマンドの String は
  この表からしか到達できないが、将来任意の poll 地点で使われうるため)。`exit_trap` も同様。

### 名前 ↔ 番号(`SIGNAL_TABLE`)

`process.rs` の `SIGNAL_TABLE` が唯一の真実:`Signal.list`(名前→番号 Hash)、
`Signal.signame`(番号→名前)、`trap`、`Process.kill` が共有する。正準名がエイリアスに先行
(IOT=ABRT, CLD=CHLD, POLL=IO)。cfg 分岐(POLL/PWR は Linux、EMT/INFO はそれ以外)。

---

## 7. EINTR / ブロッキング IO 統合

### `SA_RESTART` を付けない理由(§3 再掲)

シグナルはブロッキング syscall を EINTR で中断させ、インタプリタを poll 地点へ運ぶ必要がある。
`SA_RESTART` を付けると、0 バイト転送で中断した `read(2)` が透過的に再開され、アイドルな
パイプでブロックしたプロセスを SIGTERM で終了させられなくなる。ブロッキングプリミティブは
**シグナルの伴わない素の EINTR は自前で再試行**する。
(ウォッチドッグ自身の SIGALRM は変換経路ではないので `SA_RESTART` を使う。)

### `signal_interrupt` マーカー(`globals/error.rs`)

- `MonorubyErr::signal_interrupt()` — 「ブロッキング IO プリミティブが、シグナル保留中に
  EINTR を見た」ことを表す内部マーカー例外(メッセージ `__monoruby_signal_interrupt__`)。
- `is_signal_interrupt()` で呼び出し側が判定。非ブロッキングの would-block 用に
  `is_would_block_interrupt` という同型マーカーもある(`doc/threads.md` §7)。
- プリミティブ(`value/rvalue/io.rs` の割り込み可能 read/write)は、EINTR がシグナル保留と
  重なったとき素の再試行をやめて `signal_interrupt()` を返す。シグナルの無い素の EINTR は
  再試行。入口で既にシグナル保留(EINTR なしでビットが立っている)なら、それも浮上させる。

### `blocking_io_region`(`builtins/io.rs`)

ブロッキング IO を包む単一のチョークポイント:

1. 入口で保留シグナルを先に drain(`PENDING_SIGNALS != 0` なら `execute_gc`)。
2. `f()` を実行。
3. `is_signal_interrupt()` なら poll 地点(`execute_gc`)を通す。既定 disposition は変換した
   SignalException を read の外へ raise、trap ハンドラなら実行して正常復帰時に操作を再開
   (消費済みバイトは pushback 済みなので失われない)。
4. `is_would_block_interrupt()` ならスケジューラの fd ポーラで park(`doc/threads.md` §7)。

### その他の EINTR→poll 経路(いずれも `SA_RESTART` なし)

`Process.waitpid`、`IO#write`/flush、`native_pool`(素の EINTR は再試行)。
**自分宛の `Process.kill`** は、単一スレッドではシグナルが `kill(2)` 復帰前に配送されビットが
既に立っているので、`kill` 呼び出し内で `execute_gc` を**インライン**で回して配送する(CRuby 同様)。

### 7.1 wake パイプ — EINTR が来ない隙間(#2816)

「保留ビットマップを見る → カーネルで待つ」という待ちは、`EINTR` だけでは守れない。
**見た後・syscall に入る前**に届いたシグナルは、syscall が始まる時点でハンドラが
走り終えているので何も中断せず、待ちは他の理由で終わるまで続く。fork した子が
`sleep 5` の中で `SIGTERM` を逃して 5 秒後に status 0 で終わる、というのがこれだった
(隙間を 2 ms に広げると 300 回中 173 回)。カーネルが別のカーネルスレッドでハンドラを
走らせた場合も、main の syscall は中断されない。

そこでハンドラは **wake パイプ**(`signal_table::WAKE_PIPE`、プロセスグローバル、両端
non-blocking + close-on-exec、最初の待ちで作る)に 1 byte 書き、main スレッドの park
(`scheduler/native.rs` の `park`)は自分の wake パイプ・待つ fd と一緒にその読み端も
`poll` する。パイプの byte は poll が始まる時点でも残っているので、どれだけ早く
書かれていても poll は即座に返る。

- **失わない順序**: 「`drain_wake` → ビットマップを見る → poll」。見る前のシグナルは
  ビットマップで、見た後のシグナルは byte で拾う。park は poll の後で drain し、
  保留があれば `EINTR` のときと同じ経路(待ちの中で `execute_gc`)に入る。
  通常の poll 地点で変換されたシグナルの byte は残るが、次の park が 1 回空振りする
  だけ(呼び出し側は条件を見直してもう一度 park する)。
- **待ちはすべて park**: `Kernel#sleep`、`IO.select`、`IO#wait*`、would-block の
  fd 待ちは、他スレッドの有無にかかわらず park を通る(以前は単独スレッドのとき
  自前の `nanosleep` / `select(2)` / `poll(2)` で待っており、それぞれ同じ隙間があった)。
  park のタイムアウトは Linux では `ppoll`(ナノ秒)、他では `poll`(ミリ秒)+
  最後の 1 ms 未満だけ `nanosleep`。
- **fork**: 子は親とパイプを共有してしまうので、作り直す
  (`reset_wake_pipe_in_child`、スレッドの wake パイプと同じ場所)。
- **poll でない待ち**: 単独スレッドでの `read(2)` / `write(2)` そのもの
  (`blocking_io_region` の `f()`)、`waitpid`、`flock`、FIFO の `open`、
  `getaddrinfo`、拡張の blocking 呼び出し(`without_gvl`)には見張る fd がない。
  こちらは §7.2 の送り直しで塞ぐ。
- **終了時の変換**: main スレッドの終わり(スクリプト本体・`fork { }` のブロックが
  正常に終わった時点)で保留シグナルが残っていれば、終了シーケンスの前に poll 地点を
  1 回通す(`Globals::deliver_signals_at_exit`。CRuby の `rb_ec_cleanup` 冒頭の
  `RUBY_VM_CHECK_INTS` に相当)。poll 地点のない native メソッドの中で届いたシグナルが、
  status 0 の終了に化けない。

### 7.2 送り直し — poll でない待ち(#2840、`scheduler/kicker.rs`)

`read(2)` や `waitpid(2)` には wake パイプを並べて待つ手段がないので、同じ隙間に落ちた
シグナルは syscall が自分で戻るまで変換されなかった(隙間を 2 ms に広げると 100 回中
`read` で 2 回、`Process.wait` で 16 回。CRuby 4.0.9 は 0 回)。

CRuby もこの隙間自体は塞いでおらず、タイマースレッドがブロック中のスレッドを戻るまで
何度も割り込む(`ubf_wakeup_all_threads`)。monoruby も同じ治し方をする:
**シグナルが保留のあいだ、main のカーネルスレッドに `SIGVTALRM`(§12.7 の ubf と同じ、
ハンドラは空)を送り続ける**。最初は 1 ms 後、その後は 10 ms 以内の間隔。syscall の中に
当たった 1 発が `EINTR` を起こし、呼び出し側の poll 地点がシグナルを変換する。
syscall の前に当たっても次が来る。

- **ほとんどのシグナルでは 1 発も送らない**: main が走っていれば数 µs で次の poll 地点が
  変換するので、最初の 1 ms が来る前に保留は消えている。
- **送る相手は main、場所は問わない**: ブロック中でも、poll 地点のない長い native 処理の
  途中でもよい。害は実行中の syscall が `EINTR` になることだけで、それはシグナル本体が
  少し遅く届いていれば起きたことと同じ(IO プリミティブは保留のない `EINTR` を再試行する)。
- **Linux はカーネルのタイマー**: `timer_create(CLOCK_MONOTONIC, SIGEV_THREAD_ID)` で
  main のカーネルスレッド宛のタイマーを 1 つ持ち(`Codegen::new`)、シグナルハンドラが
  `timer_settime` で arm し、main がビットマップを空にしたとき
  (`take_pending_signals`)に disarm する。disarm の直前にハンドラが走っていた場合に
  備えて、disarm 後にビットマップを見直して arm し直す。glibc の `timer_*` ではなく
  生の syscall を使う(ハンドラから id だけで arm できるように)。
  **スレッドは作らない**: 2 本目のスレッドがあると、プロセス(とくに fork した子)が
  終わるたびにそのスレッドがスケジュールされて死ぬのを待つことになり、仮想マシン上で
  fork 1 回あたり 1.2 ms 遅くなった。
- **それ以外(macOS には `timer_create` がない)はスレッド**: ハンドラが 2 本目のパイプ
  (`KICK_PIPE`)に 1 byte 書いて起こし、スレッドが保留を見ながら `pthread_kill` する。
  アトミックと生の syscall だけで動き、全シグナルをブロックする。終了したスレッドへの
  `pthread_kill` は未定義なので、送り先はスピンフラグの下で読み、登録したスレッドは
  終了時(thread-local のデストラクタ)に同じフラグの下で自分を外す。
- **fork**: タイマーは子に引き継がれない(スレッドも)ので作り直す
  (`kicker::reset_in_child`)。
- **exec**: 新しいプログラムでは `SIGVTALRM` は既定の動作、つまり終了に戻るので、
  プロセス内 `exec` のあいだは送り直しを止める(`kicker::suspend`。
  失敗して戻ったら再開)。
- **`EINTR` を握り潰していた 2 箇所**もあわせて直した: バッククォートの読み取り
  (`read_to_end` は `EINTR` を無条件に再試行する)と、popen の `close` / バッククォートが
  子を待つ `waitpid` ループ(poll 地点を通さず再試行していた)。どちらも隙間に関係なく、
  子が終わるまでシグナルに反応しなかった。
- **残り**: main だけが動いているときに、unblock 関数つきの
  `rb_thread_call_without_gvl` が `EINTR` を自分で再試行する C のループに入っていると、
  送り直しでは戻らない(他スレッドがいれば `unblock_main_for_signal` が関数を呼ぶ)。

---

## 8. ハングウォッチドッグ(B+;`watchdog.rs`)

単一スレッド・非プリエンプティブなプログラムは、前進のないままスピン/ブロックしうる。
`MONORUBY_HANG_WATCHDOG_SEC=N`(N>0)で N 秒間 poll 地点に到達しなければ強制終了する
ウォッチドッグを arm する(既定では無効)。

- 状態は `BUDGET` / `COUNTDOWN`(`AtomicI32`)。`arm_from_env()` が **SIGALRM**(こちらは
  `SA_RESTART` 付き)ハンドラと **1 Hz の `setitimer(ITIMER_REAL)`** を仕込む。
- armed 中はウォッチドッグが SIGALRM を**所有**する(`Codegen::new` のデフォルトインストールは
  SIGALRM をスキップ)。
- `poll()` は `execute_gc` から呼ばれ、`COUNTDOWN` を `BUDGET` に戻す(=「前進した」)。
  無効時は relaxed ロード 1 回だけ。
- `handler(signo)` は async-signal-safe(atomics + `write(2)` + `_exit(2)` のみ)。毎秒
  `COUNTDOWN` を 1 減らし、0 で fd 2 に中断メッセージを書いて `_exit(134)`。
  **中断判断は poll 地点ではなくハンドラに置く** — 本当にハングしていれば poll 地点に
  そもそも到達しないため。

---

## 9. スレッド / スケジューラとの関係

- **どのスレッドが変換するか**: main スレッド(§4.1 の配送ゲート、CRuby と同じ)。
  非 main スレッドの poll ではビットマップと SIGNAL レーンが残り、main の次の poll が配送する。
- poll ワードは GC・プリエンプションと共有の `u32` で、8bit×4 のレーンに分割
  (`poll_flag.rs`)。書き手はアリーナのページ圧力 / malloc / `GC.start`(GC レーン)、
  **シグナルハンドラ(SIGNAL レーン)**、プリエンプトタイマ(PREEMPT レーン)。
  全書き込みは冪等なアトミック `fetch_or`/`fetch_and`(`doc/threads.md` §8.2 /
  `doc/gc.md` §4.1)。
- ブロッキング IO は GVL を手放して fd を `poll(2)` する(park)。シグナルは main の
  カーネルスレッドに配られ、その EINTR が待機を起こし poll 地点を通すので、他スレッドが
  park していてもシグナル応答性が保たれる。

---

## 10. 終了時の SignalException(シグナル死)

捕捉されなかった `SignalException` / `Interrupt` は、プロセスを `exit(1)` ではなく
**同じシグナルで自死**させる(`main.rs::handle_error`):

- `Interrupt` はまずエラーレポートを出力、素の `SignalException` は静かに死ぬ。
- `terminate_with_signal(signo)`(`executor.rs`)が `SIG_DFL` に戻し、`sigprocmask` で
  ブロック解除して `kill(getpid(), signo)`。これで親プロセスからはシグナル死に見え
  (`$?.signaled?` / `termsig`)、`Process.kill("TERM", child); $?.signaled?` が CRuby 同様に動く。

---

## 11. まとめ

- シグナルは async-signal 文脈で**ビットマップと SIGNAL レーンを立てるだけ**、実配送は
  次のセーフポイント(`doc/safepoint.md`)で `execute_gc` が行う遅延モデル。GC・
  プリエンプションと poll・ワード・入口関数を完全に共有する。
- ビットマップ・trap テーブルはプロセス/インタプリタ単位で、trap ハンドラは GC ルート。
- `SA_RESTART` を意図的に外し、ブロッキング IO は `signal_interrupt` マーカー経由で
  EINTR を poll 地点へ運ぶ(SIGTERM 応答性の担保)。
- 最小 signo 優先(A6)、SIGINT→`Interrupt`(A4)、`Signal.trap`(A7)、共通 Rust ハンドラ(A2)、
  デフォルトインストール(A3)、ハングウォッチドッグ(B+)。
- 捕捉されない SignalException は同じシグナルで自死し、親に正しいシグナル死を見せる。
