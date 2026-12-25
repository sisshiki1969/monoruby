# Exceptions out of a C function that is called through a pointer (#3088),
# and such calls while a method of the function's own extension is further
# out (#3097).
require "capi_foreign"
require "capi_foreign_caller"
require "fiddle"

INT = Fiddle::TYPE_INT

def by_extension(name, i, &block)
  CapiForeignCaller.call_at(CapiForeign.address(name), i, &block)
end

def fiddle(name, ret = INT)
  Fiddle::Function.new(CapiForeign.address(name), [INT], ret, need_gvl: true)
end

def by_fiddle(name, i) = fiddle(name).call(i)

# The call as it is, and with the extension's own method further out, on
# this fiber or on another one.
PLACES = {
  plain: ->(&b) { b.call },
  outer: ->(&b) { CapiForeign.outer { b.call } },
  fiber: ->(&b) { CapiForeign.outer { Fiber.new { b.call }.resume } },
  inner_fiber: ->(&b) { Fiber.new { CapiForeign.outer { b.call } }.resume },
  thread: ->(&b) { CapiForeign.outer { Thread.new { b.call }.value } },
}

def error
  yield
rescue => e
  "#{e.class}: #{e.message}"
end

BAD = Object.new
def BAD.call(i) = i.odd? ? raise("odd #{i}") : i
def BAD.ensured(i) = puts("ensured #{i}")

%i[by_extension by_fiddle].product(PLACES.keys) do |way, place|
  puts "== #{way} #{place}"
  at = PLACES[place]
  CapiForeign.target = BAD

  p at.call { error { send(way, :call, 1) } }
  p error { at.call { send(way, :call, 1) } }
  p at.call { error { send(way, :raise_it, 7) } }
  p at.call { error { send(way, :ensure, 3) } }
  p at.call { send(way, :ensure, 4) }
  p at.call { send(way, :rescue, 3) }

  # Often enough to be compiled, with the right one of two rescues.
  p at.call {
    (0...200).sum do |i|
      begin
        send(way, :call, i)
      rescue RuntimeError
        -1
      end
    rescue ArgumentError
      1_000_000
    end
  }

  begin
    at.call do
      send(way, :call, 1)
    ensure
      puts "ensure"
    end
  rescue => e
    p e
  end

  # The other ways out.
  def (thrower = Object.new).call(i) = throw(:done, i + 1)
  CapiForeign.target = thrower
  p at.call { catch(:done) { send(way, :call, 5) } }

  # Such calls nested: each exception stops at the innermost rescue.
  CapiForeign.target = lambda { |i|
    raise "bottom" if i == 0
    i % 3 == 0 ? error { by_extension(:call, i - 1) }.size : by_fiddle(:call, i - 1)
  }
  p at.call { error { send(way, :call, 2) } }
  p at.call { send(way, :call, 8) }

  # A fiber that is switched away from inside the call.
  CapiForeign.target = ->(i) { raise "resumed with #{Fiber.yield(i)}" }
  p at.call {
    fibers = [1, 2].map { |i| Fiber.new { error { send(way, :call, i) } } }
    [fibers.map(&:resume), fibers.map { |f| f.resume(:x) }]
  }
end

# The rb_protect of the extension that makes the call.
PLACES.each do |place, at|
  puts "== rb_protect #{place}"
  CapiForeign.target = BAD
  protect = ->(name, i) { CapiForeignCaller.protect_at(CapiForeign.address(name), i) }
  p at.call { protect[:call, 1] }
  p at.call { protect[:raise_it, 1] }
  p at.call { protect[:rescue, 1] }
  p at.call { protect[:call, 2] }

  # One pointer below another: caught there, and raised once more.
  reraise = CapiForeignCaller.reraise_address(CapiForeign.address(:call))
  p at.call { CapiForeignCaller.call_at(reraise, 1) }
  p at.call { error { CapiForeignCaller.call_at(reraise, -1) } }
  p at.call { CapiForeignCaller.protect_at(reraise, -1) }
  p at.call { Fiddle::Function.new(reraise, [INT], INT, need_gvl: true).call(1) }
  p at.call { error { Fiddle::Function.new(reraise, [INT], INT, need_gvl: true).call(-1) } }
end

# From one extension to the other and back, on fibers that take turns: which
# frames are in use differs at every switch.
puts "== taking turns"
CapiForeign.target = lambda { |i|
  got = Fiber.yield(i)
  got ? raise("got #{got}") : i
}
reraise = CapiForeignCaller.reraise_address(CapiForeign.address(:call))
[CapiForeign, CapiForeignCaller].each do |mod|
  fibers = [3, -4, 5, -6].map { |i|
    Fiber.new { error { [mod.call_at(reraise, i), mod.call_at(reraise, i)] } }
  }
  p fibers.map(&:resume)
  p fibers.map { |f| f.resume(nil) }
  p fibers.reverse.map.with_index { |f, i| f.resume(i) }
end

# The block is that of the method that made the call.
puts "== block"
PLACES.each_value do |at|
  p at.call { by_extension(:block, 4) }
  p at.call { by_extension(:block, 4) { |i| i * 10 } }
  p at.call { error { by_extension(:block, 4) { |i| raise "block #{i}" } } }
end

# A fiber that ended while a method called on another one is still running.
puts "== fibers"
CapiForeign.target = ->(i) { i + 1 }
inner = nil
CapiForeign.outer do
  Fiber.new {
    inner = Fiber.new { CapiForeign.outer { Fiber.yield 1 }; 2 }
    CapiForeign.outer { inner.resume }
  }.resume
end
p inner.resume
def deep(n) = n == 0 ? 0 : 1 + deep(n - 1)
p deep(500)
p by_extension(:call, 1), by_fiddle(:call, 1)
e = Enumerator.new { |y| 3.times { |i| y << by_extension(:call, i) } }
p CapiForeign.outer { [e.next, e.next, by_extension(:call, 10), e.next] }
