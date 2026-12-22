require "capi_trace"
T = CapiTrace

def try
  yield
rescue Exception => e
  puts "#{e.class}: #{e.message}"
end

# --- a TracePoint with a C hook ---
tp = T.tracer(T::RAISE)
p tp.class, tp.enabled?
p T.enable(tp), tp.enabled?
class Thrower
  def boom(x)
    raise ArgumentError, "boom #{x}"
  end
  alias bang boom
end
thrower = Thrower.new
def thrower.inspect = "#<Thrower>"
try { thrower.boom(1) }
try { thrower.bang(2) }
try { { a: 1 }.fetch(:b) }
p T.disable(tp), tp.enabled?
try { thrower.boom(3) }
T.log.each { |e| p e }

# --- class and thread events ---
tp = T.tracer(T::CLASS)
T.enable(tp)
class Traced; end
module TracedModule
end
T.disable(tp)
T.log.each { |e| p e }

tp = T.tracer(T::THREAD)
T.enable(tp)
th = Thread.new { 1 }
th.join
T.disable(tp)
p T.log.map { |e| [e[1], e[2], e[3], e[8] == th] }

# --- the events of the execution path ---
tp = T.tracer(T::FRAME)
class Stepper
  def run(x)
    y = [x].map { |v| v + 1 }
    y.first
  end
end
stepper = Stepper.new
def stepper.inspect = "#<Stepper>"
T.enable(tp)
stepper.run(1)
T.disable(tp)
T.log.each { |e| p e if e[4] == File.basename(__FILE__) && e[5] }

# --- a Ruby block hook and a C hook together, and the errors ---
tp = T.tracer(T::RAISE)
seen = []
ruby_tp = TracePoint.new(:raise) { |t| seen << t.raised_exception.message }
tp.enable
ruby_tp.enable
try { thrower.boom(4) }
ruby_tp.disable
tp.disable
p seen, T.log.size

try { T.outside(tp) }

# --- the debug inspector ---
def frames_here(a)
  local = a * 2
  T.frames
end

def outer_frames
  frames_here(21)
end

mine = ["CapiTrace.frames", "Object#frames_here", "Object#outer_frames", "<main>"]
main = self
frames = outer_frames
p frames.shift
frames.each do |label, slf, klass, bound, iseq|
  next unless mine.include?(label)
  p [label, slf.equal?(main) ? :main : slf, klass, bound, iseq]
end

def bindings_here(secret)
  inner = secret + 1
  T.bindings
end

20.times { bindings_here(1) }
b = bindings_here(41)
p b.size >= 2, b.all?(Binding)
p b[0].local_variables, b[0].local_variable_get(:secret), b[0].local_variable_get(:inner)
p b[0].receiver.equal?(main), b[-1].local_variable_defined?(:thrower)

def depths_here = T.depths
p depths_here

# --- the bindings of the stack on every exception (bindex) ---
tp = T.binding_tracer
tp.enable
class Account
  def initialize(balance) = @balance = balance

  def withdraw(amount)
    fee = 3
    raise "insufficient funds" if amount + fee > @balance
    @balance -= amount + fee
  end
end

def pay(account, amount)
  tag = :pay
  account.withdraw(amount)
end

25.times { pay(Account.new(1000), 1) }
begin
  pay(Account.new(10), 50)
rescue => e
  bs = e.instance_variable_get(:@bindings)
  p bs[0].local_variables, bs[0].local_variable_get(:amount), bs[0].local_variable_get(:fee)
  p bs[0].receiver.class, bs[0].receiver.instance_variable_get(:@balance)
  p bs[1].local_variables, bs[1].local_variable_get(:tag)
  p bs[0].source_location[1] == e.backtrace_locations[0].lineno
end

# From a method written in C (Rust in monoruby): the innermost binding is
# the Ruby frame that called it.
def lookup(table, key)
  table.fetch(key)
end

begin
  lookup({ a: 1 }, :b)
rescue KeyError => e
  bs = e.instance_variable_get(:@bindings)
  p bs[0].local_variables, bs[0].local_variable_get(:key)
end
tp.disable

# An attribute the event does not have. Last: after a C hook has raised
# from inside a `:raise`, CRuby treats the next traced raise as reentered.
bad = T.bad_attr_tracer
bad.enable
try { thrower.boom(5) }
bad.disable
