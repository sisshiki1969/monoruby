require "capi_iter"
I = CapiIter

def t(name)
  r = begin
    yield.inspect
  rescue Exception => e
    "#{e.class}: #{e.message}"
  end
  puts "#{name}: #{r.gsub(/0x\h+/, "0x")}"
end

# rb_iter_break in a method: `break` in the innermost Ruby block running.
def breaks(v) = (I.break_value(v); :not_reached)
def yields = [yield, :yields]
t("break_") { 3.times { |i| I.break_ if i == 1 } }
t("break_value") { [1, 2].each { |i| I.break_value(i) } }
t("in a method called from the block") { r = [1, 2].each { |x| breaks(x) }; r }
t("out of a yield") { r = yields { I.break_value(5); 6 }; r }
t("nested") { yields { yields { I.break_value(7) } } }
t("lambda") { [-> { I.break_value(4); 1 }.call] }
t("define_method") { o = Object.new; o.define_singleton_method(:dm) { I.break_value(11); 1 }; [o.dm] }
t("through send") { r = [1].each { I.send(:break_value, 8); 1 }; r }
t("ensure") { a = []; r = [1].each { begin; I.break_value(8); ensure; a << :ensure; end }; [r, a] }
t("rescue Exception") { a = []; r = [1].each { begin; I.break_value(8); rescue Exception; a << :rescue; end }; [r, a] }
def breaks_in_each = [:returned, [1, 2].each { |x| I.break_value(x) }]
t("in a loop") { 200.times.map { breaks_in_each }.uniq }
t("loop") { r = loop { I.break_value(2) }; r }
t("a Hash") { r = { a: 1 }.each { |k, _| I.break_value(k) }; r }
t("a Thread") { Thread.new { I.break_value(3); 1 }.tap { |th| th.report_on_exception = false }.value }

# rb_iterate gives its block to the first call its function makes.
3.times { |k| t("iterate #{k}") { I.iterate([1, 2], k) } }
t("iterate, block_given?") { I.iterate_given }
t("iterate, break") { I.iterate_break([4, 5]) }
t("block_call, break") { 3.times.map { |i| I.block_call_break([i]) } }

# A C function as a Proc.
t("proc_new") do
  pr = I.proc_new
  [pr.lambda?, pr.arity, pr.parameters, pr, pr.call(1, 2), pr.source_location, pr.to_proc.equal?(pr)]
end
t("proc_new, yielded to") { [[1, 2], [3]].each(&I.proc_new) }
t("proc_new, define_method") { o = Object.new; o.define_singleton_method(:q, &I.proc_new); o.q(9) }
t("proc_new, instance_exec") { 5.instance_exec(8, &I.proc_new) }
t("proc_new, lambda") { lambda(&I.proc_new) }
t("proc_new, break") { [1, 2].each(&I.proc_break) }
t("proc_new, break in call") { I.proc_break.call(3) }
t("the block of block_call") { o = Object.new; def o.m(&b) = [b.lambda?, b.arity]; I.block_call(o, :m) }

t("block_lambda") do
  l = I.block_lambda { |x, y| [x, y] }
  [l.lambda?, l.arity, (l.call(1) rescue $!.message), l.call(1, 2)]
end
t("block_lambda, return") { [I.block_lambda { return 5 }.call] }
PROC = proc { |x| x }
LAMBDA = ->(x) { x }
t("block_lambda, a Proc") { l = I.block_lambda(&PROC); [l.equal?(PROC), l.lambda?] }
t("block_lambda, a lambda") { l = I.block_lambda(&LAMBDA); [l.equal?(LAMBDA), l.lambda?] }
t("block_lambda, a Symbol") { l = I.block_lambda(&:to_s); [l.lambda?, l.arity, l.call(3)] }
t("block_lambda, a Method") { l = I.block_lambda(&method(:Integer)); [l.lambda?, l.call("3")] }
t("block_lambda, no block") { I.block_lambda }
