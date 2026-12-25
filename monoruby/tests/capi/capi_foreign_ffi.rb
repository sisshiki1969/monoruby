# Exceptions out of a C function of an extension that the ffi gem calls
# (#3106): the gem holds the GVL, so the function may raise.
require "ffi"
require "capi_foreign"
require "capi_foreign_caller"

def ffi(address, ret = :int, params = [:int])
  FFI::Function.new(ret, params, FFI::Pointer.new(address))
end

def error
  yield
rescue => e
  "#{e.class}: #{e.message}"
end

BAD = Object.new
def BAD.call(i) = i.odd? ? raise("odd #{i}") : i
def BAD.ensured(i) = puts("ensured #{i}")
CapiForeign.target = BAD

call = ffi(CapiForeign.address(:call))
p error { call.call(1) }, call.call(2)
p error { ffi(CapiForeign.address(:raise_it)).call(7) }
p error { ffi(CapiForeign.address(:ensure)).call(3) }
p ffi(CapiForeign.address(:rescue)).call(3)

# A result in a buffer, and one read back as a String.
p error { ffi(CapiForeign.address(:raise_it), :long_double).call(1) }
p error { ffi(CapiForeign.address(:raise_it), :string).call(1) }

# Often enough to be compiled; the locals live on in registers across it.
p (0...500).sum { |i|
  x = i * 2
  y = i * 0.5
  begin
    call.call(i) + x
  rescue RuntimeError
    x + y
  end
}

# Attached to a module, and with the extension's method further out.
module Lib
  extend FFI::Library
  ffi_lib FFI::Library::LIBC
  attach_function :abs, [:int], :int
end
p CapiForeign.outer { [error { call.call(3) }, Lib.abs(-4)] }

# Other ways out.
def (thrower = Object.new).call(i) = throw(:done, i + 1)
CapiForeign.target = thrower
p catch(:done) { call.call(5) }

# Nested: each exception stops at the innermost rescue.
CapiForeign.target = lambda { |i|
  raise "bottom" if i == 0
  i % 3 == 0 ? error { call.call(i - 1) }.size : call.call(i - 1)
}
p error { call.call(2) }, call.call(8)

# Below another extension's rb_protect, and one of its functions.
CapiForeign.target = BAD
reraise = ffi(CapiForeignCaller.reraise_address(CapiForeign.address(:call)))
p reraise.call(1), error { reraise.call(-1) }

# On fibers that take turns, and on threads.
CapiForeign.target = ->(i) { raise "resumed with #{Fiber.yield(i)}" }
fibers = [1, 2].map { |i| Fiber.new { error { call.call(i) } } }
p fibers.map(&:resume), fibers.map { |f| f.resume(:x) }
CapiForeign.target = BAD
p 4.times.map { |t| Thread.new { (0...50).map { |i| error { call.call(2 * i + 1) } }.uniq.size } }.map(&:value)
