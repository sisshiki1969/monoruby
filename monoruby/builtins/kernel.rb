# Kernel: pure-Ruby pieces of the Kernel module. Consolidated from
# the fragments formerly spread through startup.rb / builtins.rb;
# every constant referenced here (Warning, Thread::Backtrace::Location,
# File, Random, ...) is resolved at call time, not load time, so this
# file can load before those classes are defined.

module Kernel
  # `Kernel#tap` — defined on Kernel (not Object) so the frame label in
  # `caller_locations` reads `Kernel#tap`, as CRuby's does.
  def tap
    yield self
    self
  end

  # `Kernel#display` — `port.write(self)`, answering nil.
  def display(port = $>)
    port.write(self)
    nil
  end

  private

  # Tag a `#<…>` rendering the way CRuby's `rb_sprintf` leaves it: that
  # buffer starts with *no* encoding, so a rendering that came out
  # all-ASCII is handed back tagged ASCII-8BIT, while one carrying a
  # non-ASCII name or path keeps that text's own encoding (#1494).
  def __sprintf_repr(s)
    s.ascii_only? ? s.b : s
  end

  # The same for a String CRuby builds in US-ASCII while it is all ASCII
  # (`Exception#detailed_message`).
  def __usascii_repr(s)
    s.ascii_only? ? String.new(s, encoding: Encoding::US_ASCII) : s
  end

  # How a type error names an argument (CRuby's rb_builtin_class_name):
  # nil / true / false by keyword, anything else by its class — "no
  # implicit conversion of nil into String", "wrong argument type true
  # (expected Module)", but "... of Symbol into String".
  def __builtin_class_name(v)
    case v
    when nil then "nil"
    when true then "true"
    when false then "false"
    else v.class
    end
  end

  # How a failed coercion or comparison names the operand (CRuby's
  # coerce_failed / rb_cmperr): a special constant — nil, true, false, a
  # Symbol, an Integer, a Float — by inspect, so `1 + :a` says ":a can't
  # be coerced into Integer" and `1 < nil` says "comparison of Integer
  # with nil failed"; anything else by its class.
  def __coerce_failed_name(v)
    case v
    when nil, true, false, Symbol, Integer, Float then v.inspect
    else v.class
    end
  end

  # `__to_int(val)` (CRuby's rb_to_int), `__to_str(val)` (StringValue)
  # and `__num2long_slow(val)` (NUM2LONG) are native: they ask for the
  # conversion through rb_check_funcall, which a `respond_to?` test
  # written here would only approximate (src/builtins/kernel.rs).

  # (The helpers below raise through `::Kernel.raise`: they also run with a
  # Thread as `self`, where a bare `raise` is the asynchronous
  # `Thread#raise`.)
  #
  # CRuby's `rb_check_id` argument rule: a Symbol or a String as it is,
  # anything else through `to_str` (asked by `rb_check_funcall`, so a
  # `method_missing`-backed one counts).
  def __check_id(val)
    return val if val.is_a?(::Symbol) || val.is_a?(::String)
    str = __check_str(val)
    ::Kernel.raise ::TypeError, "#{val.inspect} is not a symbol nor a string" if str.nil?
    str
  end

  # CRuby's `rb_convert_type(val, type, name, mid)` for the conversions
  # that have no native helper: `val` when it is a `klass` already, else
  # what `mid` answers — asked by `rb_check_funcall` — which must be one.
  def __convert_type(val, klass, name, mid, implicit = true)
    return val if klass === val
    undef_ = __undef
    res = __check_funcall(val, mid, undef_)
    if undef_.equal?(res)
      if implicit
        ::Kernel.raise ::TypeError, "no implicit conversion of #{__builtin_class_name(val)} into #{name}"
      end
      ::Kernel.raise ::TypeError, "can't convert #{__builtin_class_name(val)} into #{name}"
    end
    unless klass === res
      ::Kernel.raise ::TypeError, "can't convert #{val.class} to #{name} (#{val.class}##{mid} gives #{res.class})"
    end
    res
  end

  # CRuby's `do_coerce(&x, &y, TRUE)`: `y.coerce(x)`, asked by
  # `rb_check_funcall`, has to answer a pair.
  def __num_coerce(x, y)
    undef_ = __undef
    pair = __check_funcall(y, :coerce, undef_, x)
    if undef_.equal?(pair)
      ::Kernel.raise ::TypeError, "#{__coerce_failed_name(y)} can't be coerced into #{x.class}"
    end
    ::Kernel.raise ::TypeError, "coerce must return [x, y]" unless pair.is_a?(::Array) && pair.size == 2
    pair
  end

  # CRuby's NUM2LONG, which is how a C method reads a count, a size or a
  # limit: an Integer that fits a C long, a Float truncated (one outside
  # the range is a RangeError), anything else through #to_int. The
  # conversion comes before any check of the sign, so `take(-2**64)` is
  # the RangeError of a Bignum, not "attempt to take negative size"
  # (#1930).
  def __num2long(val)
    # A Fixnum is its own answer; kept this small so that the JIT inlines
    # it into `take(n)`, `each_slice(n)` and the like.
    if val.is_a?(Integer) && val <= 0x3fff_ffff_ffff_ffff && val >= -0x4000_0000_0000_0000
      return val
    end
    __num2long_slow(val)
  end

  # The count of `min(n)` / `max(n)` (`by`: of `min_by(n)` / `max_by(n)`),
  # with the checks of CRuby's `rb_nmin_run`. It keeps a buffer of four
  # times the count (eight for `_by`), so a count that buffer cannot be
  # made for is refused before any element is looked at: "too big size"
  # when the multiplication would overflow a C long, "array size too
  # big" when the Array would be too long (#1956).
  def __nmin_n(n, by = false)
    n = __num2long(n)
    raise ArgumentError, "negative size (#{n})" if n < 0
    __nmin_n_big(n, by) if n > 0x01ff_ffff_ffff_ffff
    n
  end

  def __nmin_n_big(n, by)
    # LONG_MAX / 4 (/ 2), then ARY_MAX_SIZE / 4 (/ 2).
    raise ArgumentError, "too big size" if n > (by ? 0x0fff_ffff_ffff_ffff : 0x1fff_ffff_ffff_ffff)
    raise ArgumentError, "array size too big" if n > (by ? 0x01ff_ffff_ffff_ffff : 0x03ff_ffff_ffff_ffff)
  end

  # A count CRuby allocates an Array of up front (`rb_ary_new2(n)`):
  # longer than ARY_MAX_SIZE is refused. (`Enumerable#take` / `first(n)`
  # spell the same check out, to stay one frame shallower.)
  def __ary_capa(n)
    raise ArgumentError, "array size too big" if n > 0x0fff_ffff_ffff_ffff
    n
  end
end

module Kernel
  # Faithful Kernel#warn: combine the (flattened) messages, gate by
  # $VERBOSE / Warning[category], then delegate to Warning.warn so a
  # user-overridden Warning.warn takes effect (matches CRuby).
  def warn(*messages, uplevel: nil, category: nil)
    unless category.nil?
      # `rb_to_symbol_type`, then `Warning[category]`, which refuses an
      # unknown category — before the messages are looked at.
      category = __convert_type(category, Symbol, "Symbol", :to_sym)
      Warning[category]
    end
    messages = messages.flatten
    return nil if messages.empty?

    # $VERBOSE == nil silences all warnings.
    return nil if $VERBOSE.nil?

    # A disabled category silences the message, in verbose mode too:
    # `Warning.warn` is not called.
    return nil if category && !Warning[category]

    str = +""
    unless uplevel.nil?
      uplevel = __to_int(uplevel)
      raise ArgumentError, "negative level (#{uplevel})" if uplevel < 0
      # `uplevel` counts frames from the caller of `warn` — including
      # the core-library frames written in Ruby, since a builtin here is
      # a C function in CRuby and its `uplevel: 1` means "my caller".
      # Only once the level has been counted out does an internal
      # (`<internal:...>`) frame get skipped, as CRuby does since
      # Bug #20968: a warning attributed to an internal frame is
      # useless, so the walk continues outward to the first user frame.
      locs = __caller_locations(1)
      if locs
        i = uplevel
        i += 1 while (l = locs[i]) && l.path&.start_with?("<internal:")
        loc = locs[i]
      end
      # An uplevel beyond the stack still gets the bare "warning: "
      # prefix (CRuby).
      if loc
        str << "#{loc.path}:#{loc.lineno}: warning: "
      else
        str << "warning: "
      end
    end
    messages.each do |m|
      s = m.to_s
      str << s
      str << "\n" unless s.end_with?("\n")
    end

    # When self *is* the Warning module (a redefined Warning#warn calling
    # `super`, or Warning's own use of Kernel#warn), write directly —
    # dispatching Warning.warn again would recurse (CRuby behaves the
    # same way).
    if ::Warning.equal?(self)
      $stderr.write(str)
      return nil
    end
    # Pass the category keyword, but fall back to a positional-only
    # call if Warning.warn was redefined without keyword support
    # (matches CRuby, and stays robust when Warning.warn is a mock).
    begin
      Warning.warn(str, category: category)
    rescue ArgumentError
      Warning.warn(str)
    end
    nil
  end
  module_function :warn

  # Internal: deprecation warnings raised from the Rust runtime (e.g.
  # assigning non-nil to $/). Routed through Kernel#warn so the
  # :deprecated category gating and Warning.warn overrides apply.
  def __warn_deprecated(msg)
    warn(msg, category: :deprecated)
  end
  module_function :__warn_deprecated

  # Internal: a deprecation warning attributed to the Ruby frame the Rust
  # runtime was running when it raised it (CRuby's `rb_category_warn`
  # prefix), with an optional second line already carrying its own
  # `file:line: warning:` prefix.
  def __warn_deprecated_here(msg, detail = nil)
    at = caller(1, 1)&.first&.sub(/:in .*\z/, "")
    msg = at ? "#{at}: warning: #{msg}" : "warning: #{msg}"
    msg += "\n#{detail}" if detail
    warn(msg, category: :deprecated)
  end
  module_function :__warn_deprecated_here

  # Internal: CRuby's `rb_warn` for the Rust runtime (`Executor::ruby_warn`)
  # and `__warn_caller`. `msg` already carries its `file:line: warning: `
  # prefix. Silent under `$VERBOSE = nil` (`-W0`), otherwise handed to
  # `Warning.warn`, so an override of it sees the warning.
  def __rb_warn(msg)
    Warning.warn("#{msg}\n") unless $VERBOSE.nil?
    nil
  end
  module_function :__rb_warn

  # Internal: `rb_category_warn(RB_WARN_CATEGORY_PERFORMANCE, ...)`.
  # Silent unless `Warning[:performance]` is on; not gated on $VERBOSE.
  def __warn_performance(msg)
    warn(msg, category: :performance)
  end
  module_function :__warn_performance

  # Internal: the prism lowerer desugars a top-level `return <arg>`
  # into a call to this helper followed by the return, so the warning
  # fires only when the return actually executes (CRuby behavior).
  # rb_warn-level: silenced by -W0 ($VERBOSE == nil), not by default.
  def __warn_toplevel_return(path)
    warn("#{path}: warning: argument of top-level return is ignored") unless $VERBOSE.nil?
  end
  module_function :__warn_toplevel_return
end

module Kernel
  module_function

  # Ruby, as CRuby's own `Kernel#loop` is (kernel.rb). A `break` or a
  # `return` out of the block is then an exit from this frame's `while`,
  # which the JIT compiles with the block inlined, instead of a
  # control-flow error unwinding through a native frame — which also
  # attached a backtrace entry on every exit (`push_builtin_trace`):
  # 3 iterations and a `break` cost ~350 ns as a builtin, ~80 ns here.
  # StopIteration (and any subclass) ends the loop with its `#result`;
  # everything else propagates.
  def loop
    return __sized_enum(:loop, Float::INFINITY) unless __block_given?
    begin
      while true
        yield
      end
    rescue StopIteration => e
      e.result
    end
  end

  # `Kernel#Float`, Ruby as CRuby's kernel.rb version is: the common
  # call is the one whose argument already is the answer (or an Integer),
  # and here the JIT folds that class test into the caller instead of
  # calling a native (149 -> 33 Ir for `Float(1.5)`). Parsing a String,
  # `to_f` coercion and the check of a non-boolean `exception:` are the
  # native `__float` (src/builtins/kernel.rs). `Integer()` stays native:
  # its fast case is a single class test there too, and a Ruby wrapper
  # only added the wrapper's cost to the String case.
  def Float(arg, exception: true)
    if exception == true
      return arg if arg.instance_of?(Float)
      return arg.to_f if arg.instance_of?(Integer)
      return __float(arg)
    end
    __float(arg, exception: exception)
  end

  # What the numeric methods here convert with (`rb_Float`): a program's
  # own `Float()` is not theirs (#3195). `__Rational` and `__Complex` are
  # in src/builtins/kernel.rs.
  alias __Float Float
  private :__Float

  # `Kernel#print` is a native builtin (see builtins/kernel.rs): it
  # delegates to `$stdout.print` but additionally writes `$_` when
  # called with no arguments, which a pure-Ruby definition can't do
  # because `$_` is frame-local (it would read print's own nil slot).

  def p(*args)
    # `rb_f_p` flushes stdout once it has written everything, unlike
    # `puts` — `p` is a debugging aid, so its output must not sit in the
    # buffer while the program keeps running.
    #
    # `__inspect` is `rb_inspect`: it dispatches `#inspect` and then
    # escapes the answer if `Encoding.default_external` cannot show it
    # (`p "\u3044"` is `"\u3044"` under a `C` locale). Calling
    # `.inspect` directly here would skip that, as it does in CRuby.
    #
    # Each line goes to `$stdout.write` (`rb_p_write`), and the flush is
    # only for an IO, so any object with a `write` can be `$stdout`.
    if args.size == 1
      __p_write(__inspect(args[0]))
      __p_flush
      args[0]
    elsif args.empty?
      nil
    else
      args.each { |a| __p_write(__inspect(a)) }
      __p_flush
      args
    end
  end

  # `rb_f_printf`: a first argument that is not a String is the stream.
  def printf(*args)
    return nil if args.empty?
    if args[0].is_a?(String)
      $stdout.write(format(*args))
    else
      out = args.shift
      raise ArgumentError, "too few arguments" if args.empty?
      out.write(format(*args))
    end
    nil
  end

  # Prevent CRuby's bundled_gems.rb from patching require with warning
  # logic.  monoruby provides its own implementations of formerly-bundled
  # gems (fiddle, strscan, etc.) so the warnings are not applicable.
  # bundled_gems.rb's replace_require checks for this method and returns
  # early if it already exists.
  alias no_warning_require require
  module_function :no_warning_require
end

module Kernel
  module_function

  def open(name, *args, **kw, &block)
    if name.respond_to?(:to_open)
      res = kw.empty? ? name.to_open(*args) : name.to_open(*args, **kw)
      if block
        begin
          return yield res
        ensure
          res.close if res.respond_to?(:close)
        end
      end
      res
    else
      if args.size > 2
        raise ArgumentError,
              "wrong number of arguments (given #{1 + args.size}, expected 1..3)"
      end
      name = __to_path(name)
      File.open(name, *args, **kw, &block)
    end
  end

  def String(arg)
    __String(arg)
  end

  def Hash(arg)
    __Hash(arg)
  end

  def srand(*args)
    Random.srand(*args)
  end

  def putc(ch)
    if ch.is_a?(String)
      s = ch[0]
    else
      i = ch.is_a?(Integer) ? ch : __to_int(ch)
      s = (i & 0xff).chr
    end
    $stdout.write(s)
    ch
  end

  # Kernel#test(cmd, file1[, file2]): CRuby's `rb_f_test`. `cmd` is the
  # first byte of a String or the low byte of an Integer (NUM2CHR), and
  # the number of files is checked once the command is known.
  def test(*args)
    argc = args.size
    raise ArgumentError, "wrong number of arguments (given 0, expected 2..3)" if argc == 0
    cmd = args[0]
    if String === cmd && cmd.bytesize >= 1
      c = cmd.getbyte(0)
    elsif nil.equal?(cmd)
      raise TypeError, "no implicit conversion from nil to integer"
    else
      c = __to_int(cmd) & 0xff
    end
    files = case c
            when 0x2d, 0x3d, 0x3c, 0x3e then 2 # - = < >
            when 0x62, 0x63, 0x64, 0x65, 0x66, 0x67, 0x47, 0x6b, 0x6c, 0x6f, 0x4f, 0x70, 0x72,
                 0x52, 0x73, 0x53, 0x75, 0x77, 0x57, 0x78, 0x58, 0x7a, 0x4d, 0x41, 0x43
              1 # bcdefgGkloOprRsSuwWxXz MAC
            end
    unless files
      if c >= 0x20 && c < 0x7f
        raise ArgumentError, "unknown command '#{'\\' if c == 0x27 || c == 0x5c}#{c.chr}'"
      end
      raise ArgumentError, format('unknown command "\\x%02X"', c)
    end
    if argc != files + 1
      raise ArgumentError, "wrong number of arguments (given #{argc}, expected #{files + 1})"
    end
    file1 = args[1]
    case c
    when 0x65 then File.exist?(file1)          # e
    when 0x66 then File.file?(file1)           # f
    when 0x64 then File.directory?(file1)      # d
    when 0x72 then File.readable?(file1)       # r
    when 0x52 then File.readable_real?(file1)  # R
    when 0x77 then File.writable?(file1)       # w
    when 0x57 then File.writable_real?(file1)  # W
    when 0x78 then File.executable?(file1)     # x
    when 0x58 then File.executable_real?(file1) # X
    when 0x6c then File.symlink?(file1)        # l
    when 0x70 then File.pipe?(file1)           # p
    when 0x53 then File.socket?(file1)         # S
    when 0x62 then File.blockdev?(file1)       # b
    when 0x63 then File.chardev?(file1)        # c
    when 0x75 then File.setuid?(file1)         # u
    when 0x67 then File.setgid?(file1)         # g
    when 0x6b then File.sticky?(file1)         # k
    when 0x6f then File.owned?(file1)          # o
    when 0x4f then File.__rowned?(file1)       # O
    when 0x47 then File.grpowned?(file1)       # G
    when 0x73 then File.size?(file1)           # s
    when 0x7a then File.zero?(file1)           # z
    when 0x4d, 0x41, 0x43 then File.__test_time(file1, c) # M A C
    when 0x2d then File.identical?(file1, args[2]) # -
    else
      # = < >: the modification times; false when either file is missing.
      begin
        t1 = File.mtime(file1)
        t2 = File.mtime(args[2])
      rescue SystemCallError
        return false
      end
      c == 0x3d ? t1 == t2 : c == 0x3c ? t1 < t2 : t1 > t2
    end
  end
end

# Fired by the runtime for `trace_var` String commands. `eval` reads
# its caller's bytecode context, so it must be entered from a real Ruby
# frame — the raw gvar-store runtime helper has no call-site pc to hang
# the eval on.
def __gvar_trace_eval(cmd)
  eval(cmd)
end

# `caller` shares `caller_locations`' argument handling (Array#[] edge
# semantics, Range forms, ArgumentError on negatives, #to_int coercion)
# by going through the same `Thread::Backtrace.__slice` helper over the
# structured frames' pre-rendered strings. Defined as a module function
# so `Kernel.caller` gets the same semantics.
module Kernel
  def caller(start = 1, length = nil)
    frames = Kernel.__caller_frames(1)
    strs = frames.map { |f| f[0] }
    Thread::Backtrace.__slice(strs, length.nil? ? [start] : [start, length])
  end
  module_function :caller
end

# `caller_locations` builds `Thread::Backtrace::Location`s from the
# structured native frames (`Kernel.__caller_frames`), which carry the
# load-time canonical path alongside the display path/label — string
# parsing can't recover `absolute_path` after a chdir or file removal.
# A module function like `caller`: private instance method of Kernel,
# public singleton.
module Kernel
  def caller_locations(start = 1, length = nil)
    frames = Kernel.__caller_frames(1)
    locs = frames.map { |f| Thread::Backtrace::Location.new(f) }
    # `Thread::Backtrace.__slice` implements the shared (start), (start,
    # length) and (range) argument forms with Array#[] edge semantics.
    Thread::Backtrace.__slice(locs, length.nil? ? [start] : [start, length])
  end
  module_function :caller_locations
  # `Kernel#warn` finds the frame of its `uplevel:` with this one.
  alias __caller_locations caller_locations
  private :__caller_locations

  # What `rb_debug_inspector_backtrace_locations` answers: a Location for
  # each frame of `Kernel.__debug_frames`.
  def self.__inspector_locations
    Kernel.__caller_frames(1, true).map { |f| Thread::Backtrace::Location.new(f) }
  end
end

module Kernel
  module_function

  # `Kernel#select` is `IO.select` (CRuby defines it on Kernel too).
  def select(*args)
    IO.select(*args)
  end

  # CRuby defines Kernel#syscall on platforms that support it and makes
  # it raise NotImplementedError elsewhere; monoruby never implements
  # raw syscalls, but the method must exist (and be a private instance
  # method / public module function).
  def syscall(*)
    raise ::NotImplementedError, "syscall() function is unimplemented on this machine"
  end

  # `pp` lazily loads the 'pp' library, which redefines Kernel#pp; the
  # re-dispatch below then reaches the real implementation (CRuby's
  # bootstrap does the same).
  def pp(*objs)
    require "pp"
    pp(*objs)
  end
  # Said once more, by name as in CRuby's prelude, so that the library's
  # own `pp` gives no "method redefined" under -w.
  module_function :pp
end

module Kernel
  # `fail` is a true alias of `raise`: ruby/spec compares the
  # UnboundMethod/Method objects for equality.
  __define_twin :fail, :raise
  private :fail
  class << self
    __define_twin :fail, :raise
  end
end

module Kernel
  # core/kernel/format_spec.rb: `format` is a strict alias of `sprintf`, both
  # as the private instance method and as the module (singleton) method.
  # monoruby registered them as separate builtins sharing one Rust fn (distinct
  # FuncId), so re-point them as real aliases.
  class << self
    __define_twin :format, :sprintf
  end
  __define_twin :format, :sprintf

  # core/kernel/respond_to_missing_spec.rb: the default
  # `Kernel#respond_to_missing?` is a *private* instance method that returns
  # false (and is therefore not a module/singleton method). monoruby handled the
  # protocol internally without defining the method, so define the default here.
  private def respond_to_missing?(name, include_all = false)
    false
  end
end

module Kernel
  # Creates a Pathname object. Defined here and not with the class
  # (pathname_builtins.rb), which is loaded when `Pathname` is first
  # referenced -- by this method, for one.
  def Pathname(path) # :doc:
    return path if Pathname === path
    Pathname.new(path)
  end
  module_function :Pathname
end

# `Binding#irb`, as CRuby's prelude has it: the method loads irb, whose
# own `Binding#irb` replaces this one and is what the call then reaches.
class Binding
  def irb(...)
    require "irb"
    irb(...)
  end
  alias irb irb # no "method redefined" for the library's own under -w
end
