extern crate monoruby;
use monoruby::tests::*;

// A Hash big enough to have an index table (more than 8 entries) leaves a
// tombstone where `delete` / `shift` took a pair out, rather than shifting
// every later pair down, and compacts once the tombstones outnumber the
// live pairs. These cases drive a Hash through that state and read it
// back every way a Ruby program can. Each case is `[label, answer]`.

const PRELUDE: &str = r##"
def t = (yield rescue "#{$!.class}: #{$!.message}")
def big(n = 20) = (1..n).to_h { |i| [i, i * 10] }
# n pairs with the first `d` taken out by shift: d tombstones lead.
def holed(n, d) = (h = big(n); d.times { h.shift }; h)
# A key with its own #hash / #eql?, so a lookup asks the key.
class K
  attr_reader :n
  def initialize(n) = @n = n
  def hash = n.hash
  def eql?(o) = K === o && n == o.n
  def inspect = "K#{n}"
end
"##;

fn check(cases: &str) {
    run_test_once(&format!("{PRELUDE}\n[\n{cases}\n].inspect"));
}

// `shift` and `delete` in every order, and what each answers.
#[test]
fn hash_tombstone_shift_and_delete() {
    check(
        r##"
        ["shift drain", t { h = big(100); r = []; r << h.shift until h.empty?; [r.size, r.first, r.last, h, h.shift, h.size] }],
        ["shift then add", t { h = big(30); 25.times { h.shift }; h[100] = 1; h[3] = 2; [h, h.first, h.size, h.keys] }],
        ["shift default", t { h = big(12); h.default = :d; 13.times { h.shift }; [h.shift, h, h[1]] }],
        ["delete perm", t { n = 97; h = big(n); r = (0...n).map { |i| h.delete((i * 37) % n + 1) }; [r.sum, h, h.size] }],
        ["delete missing", t { h = big(20); h.delete(3); [h.delete(3), h.delete(99), h.delete(3) { |k| k * 2 }, h.size] }],
        ["delete back", t { h = big(40); 30.times { |i| h.delete(40 - i) }; [h, h.size, h.first, h.keys.last] }],
        ["delete middle", t { h = big(40); (10..30).each { |i| h.delete(i) }; [h.keys, h.values.sum, h.size] }],
        ["delete reinsert", t { h = big(16); 1000.times { |i| k = h.first[0]; v = h.delete(k); h[k] = v + 1 }; [h.keys, h.values.sum] }],
        ["lru", t { h = {}; 2000.times { |i| k = (i * 7) % 53; h[k] = h.delete(k).to_i + 1; h.shift if h.size > 20 }; [h.keys, h.values.sum, h.size] }],
        ["lru first", t { h = {}; 2000.times { |i| k = (i * 11) % 61; h[k] = h.delete(k).to_i + 1; h.delete(h.first[0]) if h.size > 30 }; [h.keys, h.size] }],
        ["queue", t { h = {}; 500.times { |i| h[i] = i; h.shift if h.size > 10 }; [h, h.size, h.first, h.min_by { |k, v| v }] }],
        ["string keys", t { h = (1..30).to_h { |i| ["k#{i}", i] }; (1..30).step(3) { |i| h.delete("k#{i}") }; 5.times { h.shift }; [h, h["k2"], h["k8"], h.key?("k1")] }],
        ["object keys", t { h = (1..30).to_h { |i| [K.new(i), i] }; (1..30).step(2) { |i| h.delete(K.new(i)) }; 3.times { h.shift }; [h.keys, h[K.new(8)], h[K.new(1)], h.size] }],
        ["float keys", t { h = (1..30).to_h { |i| [i + 0.5, i] }; 10.times { |i| h.delete(i + 1.5) }; [h.keys.first(3), h[20.5], h[2.5], h.size] }],
        ["identity", t { h = {}.compare_by_identity; ks = (1..30).map { |i| "s#{i}" }; ks.each { |k| h[k] = k.size }; ks.first(20).each { |k| h.delete(k) }; 4.times { h.shift }; [h.values, h[ks[25]], h["s26"], h.size] }],
        ["nil value", t { h = big(20); h[5] = nil; [h.delete(5), h.delete(5), h.shift, h.size] }],
        "##,
    );
}

// The compaction threshold: dead > 8 and dead > live, from either end.
#[test]
fn hash_tombstone_compaction_boundary() {
    check(
        r##"
        ["front", t { (0..18).map { |d| h = holed(18, d); [h.size, h.first, h.keys.sum, h.to_a.last] } }],
        ["front then add", t { (7..11).map { |d| h = holed(18, d); h[:x] = 1; h[1] = 2; [h.size, h.keys.first(2), h.keys.last(2)] } }],
        ["front then delete", t { (7..11).map { |d| h = holed(18, d); h.delete(18); h.delete(d + 1); [h.size, h.first, h.keys] } }],
        ["back", t { (0..18).map { |d| h = big(18); d.times { |i| h.delete(18 - i) }; [h.size, h.keys.last, h.keys.sum] } }],
        ["live pm 1", t { [8, 9, 10].map { |live| h = big(live + 9); 9.times { h.shift }; h[:a] = 0; [h.size, h.first, h.keys.last] } }],
        ["grow after holes", t { h = holed(40, 15); (100..200).each { |i| h[i] = i }; [h.size, h.first, h[100], h[200], h[3]] }],
        "##,
    );
}

// A Hash holding tombstones, read and changed through every other method.
#[test]
fn hash_tombstone_readers() {
    check(
        r##"
        ["each", t { h = holed(20, 5); r = []; h.each { |k, v| r << k }; r }],
        ["each_pair", t { h = holed(20, 5); r = []; h.each_pair { |k, v| r << v }; r }],
        ["each_key", t { h = holed(20, 5); r = []; h.each_key { |k| r << k }; r }],
        ["each_value", t { h = holed(20, 5); r = []; h.each_value { |v| r << v }; r }],
        ["each_with_index", t { h = holed(20, 5); h.each_with_index.map { |(k, v), i| k * i } }],
        ["first", t { h = holed(20, 5); [h.first, h.first(2), h.keys.first, h.values.first] }],
        ["min max sum", t { h = holed(20, 5); [h.min_by { |k, v| -v }, h.max_by { |k, v| -v }, h.sum { |k, v| v }, h.count] }],
        ["find", t { h = holed(20, 5); [h.find { |k, v| k > 10 }, h.find_index { |k, v| k == 9 }, h.any? { |k, v| k == 3 }] }],
        ["select reject", t { h = holed(20, 5); [h.select { |k, v| k.even? }, h.reject { |k, v| k.even? }, h.filter_map { |k, v| k if k % 3 == 0 }] }],
        ["map", t { h = holed(20, 5); [h.map { |k, v| k }, h.to_a.last, h.to_h { |k, v| [v, k] }.first] }],
        ["transform", t { h = holed(20, 5); [h.transform_values { |v| v + 1 }.first, h.transform_keys { |k| k * 2 }.first, h.transform_keys(6 => :six).first] }],
        ["transform!", t { h = holed(20, 5); h.transform_values! { |v| -v }; g = holed(20, 5); g.transform_keys! { |k| -k }; [h.first, g.first, g.size, g[-6]] }],
        ["keys values", t { h = holed(20, 5); [h.keys, h.values, h.values_at(1, 6, 7), h.key(70), h.key(10)] }],
        ["invert sort", t { h = holed(20, 5); [h.invert.first, h.sort_by { |k, v| -k }.first, h.sort.first, h.min, h.max] }],
        ["inspect", t { h = holed(12, 9); [h.inspect, h.to_s, h.to_a] }],
        ["eq hash", t { h = holed(20, 5); g = (6..20).to_h { |i| [i, i * 10] }; [h == g, h.eql?(g), h.hash == g.hash, g == h] }],
        ["dup clone", t { h = holed(20, 5); d = h.dup; c = h.clone; d[1] = 1; c.shift; [h.size, d.size, c.size, d.first, c.first, h.first] }],
        ["marshal", t { h = holed(20, 5); m = Marshal.load(Marshal.dump(h)); [m, m.size, m.first] }],
        ["compare_by_identity", t { h = holed(20, 5); h.compare_by_identity; h[100] = 1; [h.size, h.first, h[6], h.compare_by_identity?] }],
        ["rehash", t { a = [1]; h = (1..20).to_h { |i| [[i], i] }; 5.times { h.shift }; h[a] = 0; a << 2; h.rehash; [h.size, h[[1, 2]], h.first] }],
        ["replace", t { h = holed(20, 5); g = {a: 1}; g.replace(h); h.replace({b: 2}); [g.size, g.first, h] }],
        ["update merge", t { h = holed(20, 5); h.update(1 => 1, 7 => 7); [h.size, h.first, h[7], h.merge(30 => 3).size] }],
        ["delete_if", t { h = holed(20, 5); h.delete_if { |k, v| k.odd? }; [h, h.size, h.first] }],
        ["select! keep_if", t { h = holed(20, 5); h.select! { |k, v| k > 10 }; g = holed(20, 5); g.keep_if { |k, v| k < 10 }; [h.first, h.size, g.keys] }],
        ["reject! compact", t { h = holed(20, 5); h[50] = nil; h.reject! { |k, v| k == 7 }; [h.compact.size, h.size, h.keys.last] }],
        ["filter_map!", t { h = holed(20, 5); h.filter_map { |k, v| h.delete(k + 1); k } }],
        ["slice except", t { h = holed(20, 5); [h.slice(1, 6, 8), h.except(6, 7).first, h.dig(6)] }],
        ["to_a group", t { h = holed(20, 5); [h.group_by { |k, v| k % 3 }.keys, h.partition { |k, v| k.even? }.map(&:size), h.each_slice(4).to_a.size] }],
        ["tally", t { h = holed(20, 5); [1, 6, 6, 99].tally(h); [h[1], h[6], h[99], h.size, h.keys.last] }],
        ["default proc", t { h = Hash.new { |hh, k| hh[k] = k }; (1..20).each { |i| h[i] }; 10.times { h.shift }; [h[3], h.size, h.first] }],
        ["clear reuse", t { h = holed(20, 5); h.clear; h[1] = 1; 12.times { |i| h[i] = i }; 3.times { h.shift }; [h, h.size] }],
        ["each with delete", t { h = holed(30, 5); r = []; h.each { |k, v| r << k; h.delete(k + 2); h.shift if k == 10 }; [r, h.keys, h.size] }],
        ["each then add", t { h = holed(30, 5); h.each { |k, v| h.delete(k) if k.even? }; h[1] = 1; h[2] = 2; [h.keys, h.size] }],
        ["enum next", t { h = holed(20, 5); e = h.each; a = e.next; h.delete(7); b = e.next; [a, b, h.size] }],
        "##,
    );
}

// A small Hash (no index table) with tombstones a walk left, grown past
// the size that builds the table: the deleted keys must stay gone.
#[test]
fn hash_tombstone_small_then_grown() {
    check(
        r##"
        ["grow", t { h = (1..6).to_h { |i| [i, i] }; h.each { |k, v| h.delete(k) if k.odd? }; (10..30).each { |i| h[i] = i }; [h.keys, h[1], h.key?(3), h.delete(5), h.size] }],
        ["grow delete", t { h = (1..6).to_h { |i| [i, i] }; h.each { |k, v| h.delete(k) if k.odd? }; (10..30).each { |i| h[i] = i }; h.delete(2); 3.times { h.shift }; [h.keys, h.size, h[1]] }],
        ["shift small", t { h = (1..8).to_h { |i| [i, i] }; h.each { |k, v| h.delete(k + 1) if k == 1 }; [h.shift, h.shift, h, h.size] }],
        "##,
    );
}

// Set is a Hash underneath.
#[test]
fn hash_tombstone_set() {
    check(
        r##"
        ["set", t { s = Set.new(1..100); (1..100).step(2) { |i| s.delete(i) }; [s.size, s.first, s.include?(3), s.include?(4), s.min, s.to_a.last] }],
        ["set drain", t { s = Set.new(1..50); r = []; s.each { |x| r << x }; 45.times { |i| s.delete(i + 1) }; s << 1; [s.to_a, s.size, r.size] }],
        "##,
    );
}

// The same patterns, warmed up so the walks run JIT-compiled.
#[test]
fn hash_tombstone_jit() {
    run_test(
        r##"
        h = {}
        r = 0
        300.times do |i|
          k = (i * 7) % 41
          h[k] = h.delete(k).to_i + 1
          h.shift if h.size > 16
          r += h.first[0]
        end
        s = 0
        h.each { |k, v| s += k * v }
        h.each_key { |k| s += k }
        h.each_value { |v| s += v }
        [r, s, h.size, h.keys, h.transform_values { |v| v * 2 }.first]
        "##,
    );
}
