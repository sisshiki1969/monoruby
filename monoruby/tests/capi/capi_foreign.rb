require "capi_foreign"
require "capi_foreign_caller"
require "fiddle"

def by_extension(name, i)
  CapiForeignCaller.call_at(CapiForeign.address(name), i)
end

def by_fiddle(name, i)
  int = Fiddle::TYPE_INT
  Fiddle::Function.new(CapiForeign.address(name), [int], int, need_gvl: true).call(i)
end

WAYS = %i[by_extension by_fiddle]

WAYS.each do |way|
  puts "== #{way}"
  CapiForeign.target = ->(i) { i * 2 }
  p send(way, :call, 20)
  p (0...300).sum { |i| send(way, :call, i) }

  # Such calls nest, one kind in the other.
  CapiForeign.target = lambda { |i|
    GC.start if i == 0
    i == 0 ? 0 : send(WAYS[i % 2], :keep, i - 1)
  }
  p send(way, :keep, 9)

  # An exception that is rescued in C.
  CapiForeign.target = ->(i) { i.odd? ? raise("odd") : i }
  p send(way, :rescue, 3), send(way, :rescue, 4)

  # Each on the fiber or thread that makes the call, whichever was the
  # first and whether or not it still exists.
  CapiForeign.target = ->(i) { Fiber[:n] + i }
  p 3.times.map { |n| Fiber.new(storage: { n: n }) { send(way, :call, 10) }.resume }
  GC.start
  Fiber[:n] = 100
  p send(way, :call, 1)
  p Thread.new { Fiber[:n] = 200; send(way, :call, 2) }.value

  # Two fibers inside such calls at once.
  CapiForeign.target = ->(i) { Fiber.yield(i); i + 1 }
  a, b = [5, 6].map { |i| Fiber.new { send(way, :keep, i) } }
  p a.resume, b.resume, a.resume, b.resume
end
