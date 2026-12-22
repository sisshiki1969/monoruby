extern crate monoruby;
use monoruby::tests::*;

// String methods that splice, split or walk a short receiver (#2643,
// #2658, #2659): each test compares a family of calls with CRuby. An
// exception is recorded as its class and message.

// `partition` / `rpartition` with a String separator are one native
// byte search aligned to the receiver's characters (#2643): positions,
// misses, empty separators, multibyte / broken / Shift_JIS / UTF-16
// receivers, shared tails of long receivers, `$~` left alone.
#[test]
fn partition_and_rpartition_by_string() {
    run_test(
        r####"
        chk = ->(&b) { begin; b.call; rescue Exception => x; "#{x.class}: #{x.message}"; end }
        class SpliceStr < String; end
        conv = Object.new; def conv.to_str = "b"
        out = []
        out << chk.call { "hello world".partition("o") }
        out << chk.call { "hello world".rpartition("o") }
        out << chk.call { "hello".partition("x") }
        out << chk.call { "hello".rpartition("x") }
        out << chk.call { "hello".partition("") }
        out << chk.call { "hello".rpartition("") }
        out << chk.call { "".partition("") }
        out << chk.call { "héllo wörld".partition("ö") }
        out << chk.call { "héllo wörld".rpartition("l") }
        out << chk.call { SpliceStr.new("abc").partition("b").map(&:class) }
        out << chk.call { SpliceStr.new("abc").partition("x").map(&:class) }
        out << chk.call { "abc".encode("UTF-16LE").partition("b".encode("UTF-16LE")).map { |x| [x.encoding.to_s, x.bytes] } }
        out << chk.call { "abc".b.partition("b").map { |x| x.encoding.to_s } }
        out << chk.call { "abc".force_encoding("US-ASCII").partition("x").map { |x| x.encoding.to_s } }
        out << chk.call { "abc".partition(1) }
        out << chk.call { s = "b"; r = "abc".partition(s); r[1].equal?(s) }
        out << chk.call { "a\xffb".partition("b") }
        out << chk.call { "abc".partition("b".encode("UTF-16LE")) }
        out << chk.call { "あいうえお".partition("う") }
        out << chk.call { "あいうあいう".rpartition("い") }
        out << chk.call { "あいう".partition("\x81") }
        out << chk.call { "あいう".rpartition("\x82") }
        out << chk.call { "あいう".partition("\x81".b) }
        out << chk.call { "a\xffb\xffc".partition("\xff") }
        out << chk.call { "a\xffb\xffc".rpartition("\xff") }
        out << chk.call { "a\xffb\xffc".rpartition("b") }
        out << chk.call { s = "\x82\xa0A\x81A".force_encoding("Shift_JIS"); s.partition("A").map(&:bytes) }
        out << chk.call { s = "\x82\xa0A\x81AA".force_encoding("Shift_JIS"); s.rpartition("A").map(&:bytes) }
        out << chk.call { s = "abcabc".encode("UTF-16LE"); s.partition("b".encode("UTF-16LE")).map(&:bytes) }
        out << chk.call { s = "abcabc".encode("UTF-16LE"); s.rpartition("b".encode("UTF-16LE")).map(&:bytes) }
        out << chk.call { s = "\x00a\x00a".force_encoding("UTF-16BE"); s.partition("a\x00".force_encoding("UTF-16BE")).map(&:bytes) }
        out << chk.call { "あいう".partition("") }
        out << chk.call { "あいう".rpartition("") }
        out << chk.call { "あいう".partition("え").map { |x| [x, x.encoding.to_s] } }
        out << chk.call { "あいう".partition("い".encode("EUC-JP")) }
        out << chk.call { ("x" * 50 + "--" + "y" * 50).partition("--").map(&:bytesize) }
        out << chk.call { s = "x" * 50 + "--" + "y" * 50; a = s.rpartition("--"); a[0] << "!"; [s.bytesize, a.map(&:bytesize)] }
        out << chk.call { "abc".freeze.partition("b").map(&:frozen?) }
        out << chk.call { $~ = nil; "abc".partition("b"); $~ }
        out << chk.call { "abc".partition(/b/); $~[0] }
        out << chk.call { "hello".rpartition(/l/) }
        out << chk.call { "abc".b.partition("\xff".b).map { |x| x.encoding.to_s } }
        out << chk.call { "ab\xE3\x81".partition("\xE3\x81") }
        out << chk.call { "abc".partition(conv) }
        out << chk.call { "abcb".rpartition(conv) }
        out << chk.call { "あいう".encode("EUC-JP").partition("い".encode("EUC-JP")).map(&:bytes) }
        out
        "####,
    );
}

// `delete_suffix` / `delete_suffix!` are native (#2643), and answer a
// plain String when nothing is deleted (#2659).
#[test]
fn delete_suffix_and_bang() {
    run_test(
        r####"
        chk = ->(&b) { begin; b.call; rescue Exception => x; "#{x.class}: #{x.message}"; end }
        class SpliceStr < String; end
        conv = Object.new; def conv.to_str = "b"
        out = []
        out << chk.call { "hello".delete_suffix("llo") }
        out << chk.call { "hello".delete_suffix("x") }
        out << chk.call { "hello".delete_suffix("") }
        out << chk.call { SpliceStr.new("hello").delete_suffix("llo").class }
        out << chk.call { SpliceStr.new("hello").delete_suffix("x").class }
        out << chk.call { "héllo".delete_suffix("llo") }
        out << chk.call { "あ".delete_suffix("\x82".b) }
        out << chk.call { "あ".delete_suffix("\x82") }
        out << chk.call { "hello".delete_suffix(1) }
        out << chk.call { "hello".delete_suffix(/o/) }
        out << chk.call { "hello".delete_suffix("o".encode("UTF-16LE")) }
        out << chk.call { "héllo".delete_suffix("é".encode("ISO-8859-1")) }
        out << chk.call { "hello".freeze.delete_suffix("lo").frozen? }
        out << chk.call { "hello".delete_suffix!("lo") }
        out << chk.call { "hello".delete_suffix!("x") }
        out << chk.call { "あいう".delete_suffix("う") }
        out << chk.call { "あいう".delete_suffix!("\x86") }
        out << chk.call { s = +"hello"; [s.delete_suffix!("lo"), s] }
        out << chk.call { s = +"hello"; [s.delete_suffix!(""), s] }
        out << chk.call { s = +"hello"; [s.delete_suffix!("x"), s] }
        out << chk.call { "hello".freeze.delete_suffix!("x") }
        out << chk.call { "hello".freeze.delete_suffix!(1) }
        out << chk.call { "hello".dup.delete_suffix!(1) }
        out << chk.call { s = "x" * 50 + "yz"; t2 = s.delete_suffix("yz"); t2 << "!"; [s.bytesize, t2.bytesize] }
        out << chk.call { s = SpliceStr.new("hello"); [s.delete_suffix!("lo").class, s] }
        out << chk.call { "a\xff".delete_suffix("\xff") }
        out << chk.call { "\x82\xa0A".force_encoding("Shift_JIS").delete_suffix("A").bytes }
        out << chk.call { "\x81A".force_encoding("Shift_JIS").delete_suffix("A").bytes }
        out << chk.call { "hello".delete_suffix("hello") }
        out << chk.call { "hello".delete_suffix("xhello") }
        out << chk.call { "abcb".delete_suffix(conv) }
        out << chk.call { "abcb".dup.delete_suffix!(conv) }
        bad = Object.new; def bad.to_str = 1
        out << chk.call { "hello".delete_suffix(bad) }
        out
        "####,
    );
}

// `prepend` / `concat` are native and variadic (#2643). A frozen
// receiver is refused before any argument is looked at, even with no
// argument (#2659); arguments that are the receiver contribute the
// value it had on entry.
#[test]
fn prepend_and_concat() {
    run_test(
        r####"
        chk = ->(&b) { begin; b.call; rescue Exception => x; "#{x.class}: #{x.message}"; end }
        class SpliceStr < String; end
        conv = Object.new; def conv.to_str = "b"
        out = []
        out << chk.call { "world".dup.prepend("hello ") }
        out << chk.call { "world".dup.prepend("a", "b") }
        out << chk.call { "world".dup.prepend }
        out << chk.call { "world".freeze.prepend }
        out << chk.call { "world".freeze.prepend("a") }
        out << chk.call { s = +"ab"; s.prepend(s) }
        out << chk.call { s = +"ab"; s.prepend(s, s) }
        out << chk.call { "wörld".dup.prepend("é") }
        out << chk.call { "world".dup.prepend(1) }
        out << chk.call { "wörld".dup.prepend("é".encode("ISO-8859-1")) }
        out << chk.call { s = "world".dup.prepend("é"); [s.encoding.to_s, s.valid_encoding?, s.ascii_only?] }
        out << chk.call { s = "world".b.prepend("é"); [s.encoding.to_s, s.bytes] }
        out << chk.call { s = SpliceStr.new("x"); s.prepend("y").class }
        out << chk.call { s = "world".encode("UTF-16LE"); s.prepend("a") }
        out << chk.call { "world".freeze.prepend(1) }
        out << chk.call { "a".dup.concat("b") }
        out << chk.call { "a".dup.concat("b", "c") }
        out << chk.call { "a".dup.concat }
        out << chk.call { "a".freeze.concat }
        out << chk.call { "a".freeze.concat("b") }
        out << chk.call { s = +"a"; s.concat(s, s) }
        out << chk.call { s = +"a"; s.concat(s) }
        out << chk.call { "a".dup.concat(98) }
        out << chk.call { "a".dup.concat(98, 99) }
        out << chk.call { "a".dup.concat(nil) }
        out << chk.call { "a".dup.concat(-1) }
        out << chk.call { "a".freeze.concat(nil, nil) }
        out << chk.call { "a".freeze.prepend(nil, nil) }
        out << chk.call { s = +"a"; s.concat("é", 0x3042) }
        out << chk.call { s = "a".b; s.concat(200, 201); [s, s.encoding.to_s] }
        out << chk.call { s = "a".force_encoding("US-ASCII"); s.concat("é", "b"); [s, s.encoding.to_s] }
        out << chk.call { s = +"wörld"; s.prepend("é".encode("ISO-8859-1"), "x") }
        out << chk.call { s = +"a"; s.concat(1, 2.5) }
        out << chk.call { s = "a".encode("UTF-16LE"); s.prepend("b".encode("UTF-16LE"), "c".encode("UTF-16LE")).bytes }
        out << chk.call { s = "world".b; s.prepend("é", "x"); [s.encoding.to_s, s.bytes] }
        out << chk.call { s = +""; s.prepend("a".b, "b".b).encoding.to_s }
        out << chk.call { s = SpliceStr.new("a"); [s.concat("b", "c").class, s.prepend("b", "c").class, s] }
        out << chk.call { "world".dup.prepend(conv) }
        out << chk.call { s = +"a"; s.prepend(conv, "y", s) }
        out << chk.call { "a".dup.concat(conv, conv) }
        class SafeBuf < String; alias << concat; def concat(x) = super; end
        out << chk.call { SafeBuf.new("a") << "b" }
        out
        "####,
    );
}

// `insert`: -1 appends, another negative index counts from one past
// the end, and the IndexError names the index `rb_str_update` was
// given (#2659).
#[test]
fn insert_follows_rb_str_insert() {
    run_test(
        r####"
        chk = ->(&b) { begin; b.call; rescue Exception => x; "#{x.class}: #{x.message}"; end }
        class SpliceStr < String; end
        conv = Object.new; def conv.to_str = "b"
        out = []
        out << chk.call { "abcd".dup.insert(2, "X") }
        out << chk.call { "abcd".dup.insert(-1, "X") }
        out << chk.call { "abcd".dup.insert(-3, "X") }
        out << chk.call { "abcd".dup.insert(5, "X") }
        out << chk.call { "abcd".dup.insert(-6, "X") }
        out << chk.call { "aébcd".dup.insert(2, "あ") }
        out << chk.call { "abcd".dup.insert(4, "") }
        out
        "####,
    );
}

// `[]=` with an Integer index or a Range splices the receiver in place
// whatever its encoding (#2658).
#[test]
fn index_assign_splices_in_place() {
    run_test(
        r####"
        chk = ->(&b) { begin; b.call; rescue Exception => x; "#{x.class}: #{x.message}"; end }
        class SpliceStr < String; end
        conv = Object.new; def conv.to_str = "b"
        out = []
        out << chk.call { s = +"hello"; s[1] = "E"; s }
        out << chk.call { s = +"hello"; s[1, 3] = "EY"; s }
        out << chk.call { s = +"hello"; s[1..2] = ""; s }
        out << chk.call { s = +"héllo wörld"; s[1] = "e"; [s, s.encoding.to_s, s.ascii_only?, s.valid_encoding?] }
        out << chk.call { s = +"héllo"; s[1, 2] = "あい"; [s, s.length, s.bytesize] }
        out << chk.call { s = +"hello"; s[-1] = "あ"; [s, s.encoding.to_s] }
        out << chk.call { s = +"hello"; s[5] = "!"; s }
        out << chk.call { s = +"hello"; s[6] = "!"; s }
        out << chk.call { s = +"hello"; s[-6] = "!"; s }
        out << chk.call { s = +"hello"; s[1..] = "i"; s }
        out << chk.call { s = +"hello"; s[...-1] = "j"; s }
        out << chk.call { s = +"hello"; s[2, 0] = "\xff"; [s, s.valid_encoding?] }
        out << chk.call { s = "hello".force_encoding("US-ASCII"); s[0] = "é"; [s, s.encoding.to_s] }
        out << chk.call { s = +"héllo"; s[0] = "x".force_encoding("US-ASCII"); [s, s.encoding.to_s] }
        out << chk.call { s = +"hello"; s[0] = "x".b; [s, s.encoding.to_s] }
        out << chk.call { s = +"hello"; s[0] = "\xe9".b; [s, s.encoding.to_s, s.valid_encoding?] }
        out << chk.call { s = +"héllo"; s[0] = "\xe9".b; [s, s.encoding.to_s] }
        out << chk.call { s = +"hello"; s[0, 10] = "x"; s }
        out << chk.call { s = +"hello"; s[0, -1] = "x"; s }
        out << chk.call { s = +"hello"; s[7..8] = "x"; s }
        out << chk.call { s = +"hello"; s[1] = s; s }
        out << chk.call { s = +"あいう"; s[1] = s; s }
        out << chk.call { s = +"あいう"; s[-1, 1] = "abc"; [s, s.length] }
        out << chk.call { s = +"abc"; r = (s[1] = "x"); r }
        out << chk.call { s = "\xffab".dup; s[1] = "é"; [s, s.valid_encoding?] }
        big = "ab" * 40
        out << chk.call { s = big.dup; s[1] = s; [s.bytesize, s == "a" + big + big[2..]] }
        out << chk.call { s = big.dup; s.prepend(s); s == big * 2 }
        out << chk.call { s = big.dup; s.insert(3, s); s == big[0, 3] + big + big[3..] }
        out << chk.call { s = big.dup; s[/b/] = s; s == "a" + big + big[2..] }
        out << chk.call { s = big.dup; s["a"] = s; s == big + big[1..] }
        out << chk.call { s = big.dup; s[0, 0] = s; s[-1, 1] = s; s.bytesize }
        out << chk.call { s = "あい" * 20; s[1] = s; [s.length, s.valid_encoding?] }
        out
        "####,
    );
}

// The same on receivers past the inline capacity: views sharing the
// buffer are not disturbed, and the replacement may be the receiver.
#[test]
fn index_assign_on_long_receivers() {
    run_test(
        r####"
        out = []
        s = "a" * 1000; 100.times { |i| s[i * 7] = "b" }
        out << [s.count("b"), s.bytesize, s.encoding.to_s, s.ascii_only?, s[0, 9]]
        m = "あ" * 100; m[50] = "x"; m[0, 2] = "yz"; m[-1] = "え"
        out << [m.length, m.bytesize, m.valid_encoding?, m[0, 3], m[49, 2], m[-2, 2]]
        u = "a" * 100; u[10] = "é"
        out << [u.length, u.bytesize, u.ascii_only?, u.valid_encoding?, u[9, 3]]
        u[10] = "e"
        out << [u.length, u.bytesize, u.ascii_only?, u == "a" * 10 + "e" + "a" * 89]
        v = "x" * 100; v[10..19] = ""; v[0, 0] = "head"; v[v.length, 0] = "tail"
        out << [v.length, v[0, 6], v[-6, 6]]
        w = ("a" * 50).b; w[3] = "\xff".b
        out << [w.encoding.to_s, w.getbyte(3), w.valid_encoding?, w.bytesize]
        f = "a" * 50; g = f[10, 35]; f[12] = "Z"
        out << [g, f[10, 5], g.equal?(f)]
        h = "a" * 50; k = h.dup; k[0] = "Z"
        out << [h[0, 2], k[0, 2]]
        z = "ab" * 30; z[1] = z
        out << [z.bytesize, z[0, 4], z[-3, 3]]
        j = "x" * 40; j[5] = "\xff"
        out << [j.valid_encoding?, j.bytesize, j.encoding.to_s]
        j[5] = "y"
        out << [j.valid_encoding?, j.ascii_only?, j == "x" * 5 + "y" + "x" * 34]
        q = "あ" * 20 + "\xff" + "い" * 20; q[3] = "ZZ"; q[-2, 1] = ""
        out << [q.length, q.bytesize, q.valid_encoding?]
        out
        "####,
    );
}

// A splice that replaces the last non-ASCII character leaves the
// receiver `ascii_only?` (#2686).
#[test]
fn code_range_after_a_splice() {
    run_test(
        r####"
        out = []
        s = +"aéa"; s.bytesplice(1, 2, "e"); out << [s, s.ascii_only?, s.valid_encoding?]
        s = "a\xE9a".force_encoding("ISO-8859-1"); s[1] = "e"; out << [s, s.ascii_only?]
        s = +"aéa"; s[1] = "e"; out << [s, s.ascii_only?]
        s = +"aéa"; s[/é/] = "e"; out << [s, s.ascii_only?]
        s = +"aéa"; s["é"] = "e"; out << [s, s.ascii_only?]
        s = "aあa".encode("EUC-JP"); s[1] = "e"; out << [s.bytes, s.ascii_only?]
        s = +"aéaé"; s[1] = "e"; out << [s, s.ascii_only?, s.valid_encoding?]
        s = +"aéa"; s[0] = "x"; out << [s, s.ascii_only?, s.valid_encoding?]
        s = +"aéa"; s[1] = "ü"; out << [s, s.ascii_only?, s.valid_encoding?]
        s = +"aéa"; s[1, 0] = "x"; out << [s, s.ascii_only?]
        s = +"aéa"; s[1] = ""; out << [s, s.ascii_only?, s.length]
        s = +"aea"; s[1] = "é"; s[1] = "e"; out << [s, s.ascii_only?, s.bytesize]
        s = +"éé"; s[0, 2] = "ab"; out << [s, s.ascii_only?]
        s = +"aéa"; s.prepend("x"); out << [s, s.ascii_only?]
        s = +"aéa"; s.insert(1, "y"); out << [s, s.ascii_only?, s.valid_encoding?]
        out
        "####,
    );
}

// `replace`: the receiver itself is a no-op, a frozen receiver is still
// refused.
#[test]
fn replace_with_itself() {
    run_test(
        r####"
        chk = ->(&b) { begin; b.call; rescue Exception => x; "#{x.class}: #{x.message}"; end }
        class SpliceStr < String; end
        conv = Object.new; def conv.to_str = "b"
        out = []
        out << chk.call { s = +"abc"; s.replace(s).equal?(s) }
        out << chk.call { s = +"abc"; s.replace("xyz".b); [s, s.encoding.to_s] }
        out << chk.call { "abc".freeze.replace("abc") }
        out << chk.call { s = "abc".freeze; s.replace(s) }
        out
        "####,
    );
}

// `upto` yields instead of calling a materialized block (#2643).
#[test]
fn upto_matches_cruby() {
    run_test(
        r####"
        chk = ->(&b) { begin; b.call; rescue Exception => x; "#{x.class}: #{x.message}"; end }
        class SpliceStr < String; end
        conv = Object.new; def conv.to_str = "b"
        out = []
        out << chk.call { r = []; "a".upto("e") { |x| r << x }; r }
        out << chk.call { r = []; "a".upto("e", true) { |x| r << x }; r }
        out << chk.call { r = []; "8".upto("11") { |x| r << x }; r }
        out << chk.call { r = []; "08".upto("11", true) { |x| r << x }; r }
        out << chk.call { r = []; "9".upto("A") { |x| r << x }; r }
        out << chk.call { r = []; "az".upto("bc") { |x| r << x }; r }
        out << chk.call { r = []; "".upto("") { |x| r << x }; r }
        out << chk.call { r = []; "".upto("a") { |x| r << x }; r }
        out << chk.call { r = []; "abc".upto("abc") { |x| r << x }; r }
        out << chk.call { "a".upto("c").to_a }
        out << chk.call { "a".upto("c", true).size }
        out << chk.call { "a".upto(1) { } }
        out << chk.call { r = []; "あ".upto("う") { |x| r << x }; r }
        out << chk.call { "あ".encode("EUC-JP").upto("う") { } }
        out << chk.call { r = []; "a".upto("c") { |x| r << x; break 5 if x == "b" } }
        out << chk.call { s = "a"; r = nil; s.upto("a") { |x| r = x.equal?(s) }; r }
        out << chk.call { r = []; "1a".upto("1c") { |x| r << x }; r }
        out << chk.call { r = []; "b".upto("a") { |x| r << x }; r }
        out << chk.call { r = []; "a".upto("a", true) { |x| r << x }; r }
        out << chk.call { e = "a".upto("c"); [e.class, e.next, e.next] }
        out << chk.call { a = []; "a".upto(conv) { |x| a << x }; a }
        out
        "####,
    );
}

// `inspect` of printable ASCII takes the one-pass route; anything to
// escape does not.
#[test]
fn inspect_of_printable_ascii() {
    run_test(
        r####"
        chk = ->(&b) { begin; b.call; rescue Exception => x; "#{x.class}: #{x.message}"; end }
        class SpliceStr < String; end
        conv = Object.new; def conv.to_str = "b"
        out = []
        out << chk.call { "abc".inspect }
        out << chk.call { 'a"b'.inspect }
        out << chk.call { 'a#{b'.inspect }
        out << chk.call { 'a#b'.inspect }
        out << chk.call { "a\nb".inspect }
        out << chk.call { "".inspect }
        out << chk.call { SpliceStr.new("abc").inspect.class }
        out << chk.call { "a\x7fb".inspect }
        out << chk.call { "a\\b".inspect }
        out << chk.call { ["abc", :a, "d e"].inspect }
        out << chk.call { "abc".inspect.frozen? }
        out << chk.call { "x" * 40 == ("x" * 40).inspect[1..-2] }
        out << ["abc".inspect.encoding == Encoding.default_external, "abc".b.inspect.encoding == Encoding.default_external]
        out
        "####,
    );
}

// `crypt` through the table-driven DES rounds.
#[test]
fn crypt_vectors() {
    run_test(
        r####"
        chk = ->(&b) { begin; b.call; rescue Exception => x; "#{x.class}: #{x.message}"; end }
        class SpliceStr < String; end
        conv = Object.new; def conv.to_str = "b"
        out = []
        out << chk.call { ["".crypt("aa"), "nutmeg".crypt("Mi"), "ellen1".crypt("ri"), "Sharon".crypt("./"), "norahs".crypt("am"), "norahs".crypt("7a")] }
        out << chk.call { ("a".."z").map { |c| ("pw" + c).crypt(c + "Z") } }
        out << chk.call { %w[.. zz Az 9/ ab].map { |salt| "0123456789".crypt(salt) } }
        out << chk.call { [0xFF, 0xFE].pack("C*").crypt("aa") }
        out
        "####,
    );
}
