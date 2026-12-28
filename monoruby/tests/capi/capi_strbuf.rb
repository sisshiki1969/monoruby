require "capi_strbuf"
S = CapiStrbuf

def t(name)
  r = begin
    yield.inspect
  rescue Exception => e
    "#{e.class}: #{e.message}"
  end
  puts "#{name}: #{r}"
end

# What C writes past the length stays there until rb_str_set_len takes it in.
[3, 23, 24, 31, 32, 33, 64].each do |n|
  t("write past the end, #{n}") do
    s = "a" * n
    S.expand(s, 20)
    "xyz".each_byte.with_index { |b, i| S.write(s, n + i, b) }
    [s.size, S.set_len(s, n + 3) == "a" * n + "xyz"]
  end
  t("expanded again, #{n}") do
    s = "a" * n
    S.expand(s, 100)
    S.write(s, n, 120)
    S.write(s, n + 1, 121)
    S.expand(s, 50)
    S.capacity(s)
    S.modify(s)
    S.set_len(s, n + 2) == "a" * n + "xy"
  end
  t("buf_new #{n}") { b = "é" * (n / 2); S.buf_new(n, b) == [b.b, 0, true] }
end
t("set_len past the NUL it wrote") { s = +"abcdefghij"; S.modify(s); S.set_len(s, 5); S.set_len(s, 8) }
t("resize past the NUL it wrote") { s = +"abcdefghij"; S.resize(s, 3); S.resize(s, 6) }
%w[UTF-16LE UTF-16BE UTF-32LE UTF-32BE UTF-8 EUC-JP].each do |enc|
  t("set_len, #{enc}") do
    s = ("abcdefgh" * 8).dup.force_encoding(enc)
    S.modify(s)
    S.set_len(s, 8)
    S.set_len(s, 16).b
  end
end

# ... but a String is terminated after whatever the interpreter did to it.
t("appended to in between") { s = +"abc"; S.write(s, 3, 120); s << "d"; [s, S.after(s, 1)] }
t("back to the same length") do
  s = "abcdefgh" * 8
  S.after(s, 1)
  s << "zz"
  2.times { s.chop! }
  [S.after(s, 1), s.size]
end
t("appended to in a loop") do
  r = []
  200.times do
    s = +"abc"
    r << S.after(s, 1)
    50.times { s << "k"; r << S.after(s, 1) }
    s.slice!(-3, 3)
    r << S.after(s, 1)
    s.setbyte(0, 65)
    s.replace("q" * 40)
    r << S.after(s, 1)
  end
  r.uniq
end
t("every length") do
  (0..80).flat_map do |n|
    s = "x" * n
    a = S.after(s, 1)
    s = s.dup
    b = S.after(s, 1)
    S.set_len(s, n / 2)
    [a, b, S.after(s, 1), S.after(("y" * 90)[90 - n..], 1), S.after(("y" * 90)[1, n], 1)]
  end.uniq
end
t("a literal's bytes are not written") do
  f = -> { "lit" }
  s = f.()
  S.modify(s)
  S.write(s, 3, 65)
  S.set_len(s, 4)
  [s, f.()]
end
t("expand by a negative number") { S.expand(+"abc", -1) }
t("frozen") { S.set_len("abc".freeze, 1) }
t("frozen, expand") { S.expand("abc".freeze, 1) }

# rb_str_locktmp.
OPS = {
  "<<" => ->(s) { s << "z" }, "upcase!" => ->(s) { s.upcase! }, "replace" => ->(s) { s.replace("z") },
  "clear" => ->(s) { s.clear }, "freeze" => ->(s) { s.freeze }, "setbyte" => ->(s) { s.setbyte(0, 1) },
  "set_len" => ->(s) { S.set_len(s, 2) }, "resize" => ->(s) { S.resize(s, 2) }, "cat" => ->(s) { S.cat(s) },
  "modify" => ->(s) { S.modify(s) }, "expand" => ->(s) { S.expand(s, 5) }
}
OPS.each { |name, op| t("locked, #{name}") { s = +"abcdef"; S.lock(s); op.(s) } }
t("locked, read") { s = +"abcdef"; S.lock(s); [s + "x", s.dup << "y", s[0, 2], S.after(s, 1), S.unlock(s) << "k"] }
t("locked, shared") do
  s = "abcdefgh" * 10
  q = s[40..]
  S.lock(q)
  e = (q << "a" rescue $!.message)
  S.unlock(q)
  [e, q << "a", s.size]
end
t("locked in a loop") { s = +"a"; 100.times { S.lock(s); S.unlock(s); s << "b" }; s.size }
t("locked twice") { s = +"abc"; S.lock(s); S.lock(s) }
t("unlocked, not locked") { S.unlock(+"abc") }
t("lock, frozen") { S.lock("abc".freeze) }
t("unlock, frozen") { S.unlock("abc".freeze) }
t("lock, an Integer") { S.lock(1) }
t("lock, a literal") { s = "lit"; S.lock(s); S.unlock(s); s << "x" }
