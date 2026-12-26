require "capi_atomic"
A = CapiAtomic
p A.atomics, A.sizes, A.pointers, A.values("a", [1])
p A.lengths("héllo")
[0, -1, 2**62, -(2**63), 1.9, 2**63, nil, "1"].each do |n|
  p [n, (A.num2len(n) rescue [$!.class, $!.message])]
end
[0, 2**62, 2**64 - 1, 2**64].each do |n|
  p [n, (A.num2ulen(n) rescue [$!.class, $!.message])]
end
s = "short".dup
l = ("long" * 20).dup
f = "frozen".freeze
p A.no_gvl_safe(s), s, A.no_gvl_safe(l), l, A.no_gvl_safe(f), f
p A.cell(12)
