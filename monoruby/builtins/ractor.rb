# monoruby-hidden-ivars: true
#
# Ractor — a sequential-consistency emulation on top of monoruby's
# threads (one at a time under the GVL).
#
# monoruby has no parallel execution and no object-isolation machinery;
# every Ractor here is a Thread with an inbox (`#send` / `Ractor.receive`)
# and an outbox (`Ractor.yield` / `#take`), and the block's return value is
# the thread's value (`#value` / `#take` after completion). Objects are
# passed by reference, never copied or moved; `Ractor.make_shareable`
# deep-freezes as CRuby does, so code that relies on it still gets frozen
# data, but the isolation errors CRuby raises for unshareable captures are
# not reproduced.
#
# What is covered is the API surface a program written for real Ractors
# touches when it just wants its work done: `Ractor.new(*args) { |*args| }`,
# `#value`, `#take`, `#join`, `#send` / `#<<`, `Ractor.receive` /
# `Ractor.recv`, `Ractor.yield`, `Ractor.current` / `.main` / `.main?` /
# `.count`, `Ractor.make_shareable` / `.shareable?`, `#name`, `#inspect`,
# and ractor-local storage (`Ractor.[]` / `.[]=` / `.store_if_absent`).
class Ractor
  # A C struct in CRuby, with no `_dump_data`: `Marshal.dump` refuses it.
  @__no_dump_data = true

  class Error < StandardError; end
  class IsolationError < ArgumentError; end
  class MovedError < Error; end
  class ClosedError < StopIteration; end
  class UnsafeError < Error; end

  # Raised by `#value` / `#take` when the block raised; the original
  # exception is `#cause`, as in CRuby.
  class RemoteError < Error
    attr_reader :ractor

    def initialize(ractor, message = "thrown by remote Ractor.")
      super(message)
      @ractor = ractor
    end
  end

  class MovedObject < BasicObject
    def method_missing(*)
      ::Kernel.raise ::Ractor::MovedError, "can not send any methods to a moved object"
    end

    def respond_to_missing?(*)
      false
    end
  end

  @__count = 0
  @__multi = false
  @__main = nil
  @__sequence = 0

  class << self
    # Every Ractor other than the main one runs its block on its own
    # thread; the thread's value is the Ractor's value.
    def new(*args, name: nil, &block)
      raise ArgumentError, "must be called with a block" unless block
      # CRuby warns while the main ractor is still the only one ever
      # made (`ruby_single_main_ractor`), so once per process.
      unless @__multi
        Kernel.warn("Ractor API is experimental and may change in future versions of Ruby.",
                    uplevel: 1, category: :experimental)
      end
      unless name.nil? || name.is_a?(String)
        raise TypeError, "no implicit conversion of #{__builtin_class_name(name)} into String"
      end
      # Set before the ractor's thread starts, so that `current` looks
      # the ractor up from then on (see `current`).
      @__multi = true
      r = __builtin_allocate__
      r.__send__(:__ractor_init, args, name, block)
      r
    end

    # A thread belongs to the ractor of the thread that created it (nil
    # in the thread is the main ractor). Until the first `Ractor.new`
    # every thread belongs to the main ractor, which spares the lookup on
    # the common path, `Ractor.store_if_absent` included.
    def current
      return main unless @__multi
      Thread.__current_ractor || main
    end

    # Ractor has no allocator: instances come only from `Ractor.new` and
    # the main ractor, which use the privileged spelling above. CRuby
    # raises this for `allocate`, and — since `dup` / `clone` allocate
    # their copy — for those too (#1624).
    def allocate
      Kernel.raise TypeError, "allocator undefined for #{self}"
    end

    def main
      @__main ||= begin
        r = __builtin_allocate__
        r.__send__(:__ractor_init_main)
        r
      end
    end

    def main?
      current.equal?(main)
    end

    # Live (unfinished) ractors, the main one included.
    def count
      @__count + 1
    end

    def receive
      current.__send__(:__receive)
    end
    alias recv receive

    def receive_if(&block)
      raise ArgumentError, "no block given" unless block
      current.__send__(:__receive_if, &block)
    end

    def yield(obj, move: false)
      current.__send__(:__yield, obj)
      nil
    end

    # Deep-freeze `obj` (its instance variables, elements, keys, values and
    # struct members) and return it. With `copy: true` a deep copy is
    # frozen instead and the original is left untouched.
    def make_shareable(obj, copy: false)
      obj = __deep_copy(obj, {}.compare_by_identity) if copy
      __deep_freeze(obj, {}.compare_by_identity)
      obj
    end

    # Immediates, frozen leaves, and objects whose entire reachable graph
    # is frozen. Modules and classes are shareable as in CRuby.
    def shareable?(obj)
      __shareable?(obj, {}.compare_by_identity)
    end

    def select(*ractors, yield_value: nil, move: false)
      raise ArgumentError, "specify at least one ractor or `yield_value`" if ractors.empty?
      loop do
        ractors.each do |r|
          if r.__send__(:__ready?)
            return [r, r.take]
          end
        end
        Thread.pass
      end
    end

    # Ractor-local storage of the current ractor (CRuby's
    # `ractor_local_value`): `nil` for a key never set.
    def [](sym)
      current.__send__(:__local_get, sym)
    end

    def []=(sym, val)
      current.__send__(:__local_set, sym, val)
    end

    # The current ractor's value for `sym`; when there is none, the
    # block's value (called with `nil`, as CRuby does) is stored and
    # returned. The block runs under the ractor's store lock, so threads
    # racing for the same key run it once; a key stored as `nil` counts as
    # present. Written out here rather than delegated, so that the block
    # is never turned into a Proc on the hit path.
    def store_if_absent(sym)
      r = current
      locals = r.__send__(:__locals)
      key = sym.is_a?(Symbol) ? sym : r.__send__(:__local_key, sym)
      v = locals.fetch(key, Ractor)
      return v unless v.equal?(Ractor)
      r.__send__(:__store_lock).synchronize do
        v = locals.fetch(key, Ractor)
        if v.equal?(Ractor)
          raise LocalJumpError, "no block given" unless block_given?
          v = locals[key] = yield(nil)
        end
        v
      end
    end

    def __next_id
      @__sequence += 1
    end

    def __started
      @__count += 1
    end

    def __finished
      @__count -= 1
    end

    private

    def __deep_freeze(obj, seen)
      return if seen.key?(obj)
      return if obj.is_a?(Module)
      seen[obj] = true
      case obj
      when Array
        obj.each { |e| __deep_freeze(e, seen) }
      when Hash
        obj.each { |k, v| __deep_freeze(k, seen); __deep_freeze(v, seen) }
      when Struct
        obj.each { |e| __deep_freeze(e, seen) }
      when Range
        __deep_freeze(obj.begin, seen)
        __deep_freeze(obj.end, seen)
      end
      if obj.respond_to?(:instance_variables)
        obj.instance_variables.each do |iv|
          __deep_freeze(obj.instance_variable_get(iv), seen)
        end
      end
      obj.freeze unless obj.frozen?
    end

    def __deep_copy(obj, seen)
      return obj if obj.is_a?(Module) || obj.is_a?(Symbol) || obj.is_a?(Numeric) ||
                    obj.nil? || obj == true || obj == false
      return seen[obj] if seen.key?(obj)
      copy = case obj
             when Array
               seen[obj] = obj.class.new
               obj.each { |e| seen[obj] << __deep_copy(e, seen) }
               seen[obj]
             when Hash
               h = seen[obj] = obj.class.new
               h.compare_by_identity if obj.compare_by_identity?
               obj.each { |k, v| h[__deep_copy(k, seen)] = __deep_copy(v, seen) }
               h
             when String
               seen[obj] = obj.dup
             else
               seen[obj] = obj.dup
             end
      if copy.respond_to?(:instance_variables)
        copy.instance_variables.each do |iv|
          copy.instance_variable_set(iv, __deep_copy(copy.instance_variable_get(iv), seen))
        end
      end
      copy
    end

    def __shareable?(obj, seen)
      return true if obj.is_a?(Module) || obj.is_a?(Symbol) || obj.is_a?(Numeric) ||
                     obj.nil? || obj == true || obj == false || obj.is_a?(Ractor) ||
                     obj.equal?(::ENV)
      return true if seen.key?(obj)
      return false unless obj.frozen?
      seen[obj] = true
      case obj
      when Array, Struct
        return false unless obj.all? { |e| __shareable?(e, seen) }
      when Hash
        return false unless obj.all? { |k, v| __shareable?(k, seen) && __shareable?(v, seen) }
      when Range
        return false unless __shareable?(obj.begin, seen) && __shareable?(obj.end, seen)
      when Proc, Method, UnboundMethod, Binding
        return false
      end
      if obj.respond_to?(:instance_variables)
        obj.instance_variables.each do |iv|
          return false unless __shareable?(obj.instance_variable_get(iv), seen)
        end
      end
      true
    end
  end

  def name
    @__name
  end

  # CRuby's private `Ractor#receive` (`Ractor.receive` for `self`), and
  # `recv` its `alias`.
  private def receive = __receive
  alias recv receive

  # `dup` / `clone` allocate a copy, and Ractor has no allocator (see
  # `Ractor.allocate`).
  private def initialize_copy(_)
    Kernel.raise TypeError, "allocator undefined for #{self.class}"
  end

  def send(obj, move: false)
    raise ClosedError, "The incoming-port is already closed" if @__inbox_closed
    @__inbox.push(obj)
    self
  end
  alias << send

  # The next value the Ractor yielded, or its final value once the block
  # has returned. Raises `ClosedError` once the final value was consumed.
  def take
    raise ClosedError, "The outgoing-port is already closed" if @__outbox_closed
    v = @__outbox.pop
    if v.equal?(@__terminator)
      @__outbox_closed = true
      __final_value
    else
      v
    end
  end

  # The block's return value; raises `RemoteError` (with the original
  # exception as `cause`) when the block raised.
  def value
    __final_value
  end

  def join
    @__thread.join if @__thread
    self
  end

  def close_incoming
    was = @__inbox_closed
    @__inbox_closed = true
    was
  end

  def close_outgoing
    was = @__outbox_closed
    @__outbox_closed = true
    was
  end

  def alive?
    @__thread.nil? ? true : @__thread.alive?
  end

  def inspect
    loc = @__loc ? " #{@__loc}" : ""
    name = @__name ? " #{@__name}" : ""
    state = @__thread.nil? ? "running" : (@__thread.alive? ? "running" : "terminated")
    "#<Ractor:##{@__id}#{name}#{loc} #{state}>"
  end
  alias to_s inspect

  # Obsolete in CRuby 4.0 (`Ractor.[]` / `.[]=`), and only for the
  # current ractor.
  def [](sym)
    unless equal?(Ractor.current)
      raise RuntimeError, "Cannot get ractor local storage for non-current ractor"
    end
    __local_get(sym)
  end

  def []=(sym, val)
    unless equal?(Ractor.current)
      raise RuntimeError, "Cannot set ractor local storage for non-current ractor"
    end
    __local_set(sym, val)
  end

  private

  def __locals
    @__locals ||= {}
  end

  def __store_lock
    @__store_lock ||= Thread::Mutex.new
  end

  # A key is named by a Symbol or a String (or what `to_str` converts),
  # as CRuby's `rb_check_id` / `rb_to_symbol` take it.
  def __local_key(sym)
    case sym
    when Symbol
      sym
    when String
      sym.to_sym
    else
      s = String.try_convert(sym)
      raise TypeError, "#{sym.inspect} is not a symbol nor a string" unless s
      s.to_sym
    end
  end

  def __local_get(sym)
    __locals[__local_key(sym)]
  end

  def __local_set(sym, val)
    __locals[__local_key(sym)] = val
  end

  def __ractor_init(args, name, block)
    @__id = Ractor.__next_id
    @__name = name
    @__inbox = Thread::Queue.new
    @__outbox = Thread::Queue.new
    @__terminator = Object.new
    @__inbox_closed = false
    @__outbox_closed = false
    @__loc = block.source_location&.join(":")
    ractor = self
    Ractor.__started
    @__thread = Thread.new do
      Thread.__set_current_ractor(ractor)
      begin
        block.call(*args)
      ensure
        Ractor.__finished
        @__outbox.push(@__terminator)
      end
    end
    @__thread.report_on_exception = false
  end

  def __ractor_init_main
    @__id = Ractor.__next_id
    @__name = nil
    @__inbox = Thread::Queue.new
    @__outbox = Thread::Queue.new
    @__terminator = Object.new
    @__inbox_closed = false
    @__outbox_closed = false
    @__thread = nil
  end

  def __final_value
    raise Error, "the main Ractor has no value" if @__thread.nil?
    begin
      @__thread.value
    rescue Exception => e
      raise RemoteError.new(self), "thrown by remote Ractor.", cause: e
    end
  end

  def __receive
    raise ClosedError, "The incoming-port is already closed" if @__inbox_closed && @__inbox.empty?
    @__inbox.pop
  end

  def __receive_if
    kept = []
    begin
      loop do
        v = @__inbox.pop
        return v if yield(v)
        kept << v
      end
    ensure
      kept.each { |v| @__inbox.push(v) }
    end
  end

  def __yield(obj)
    raise ClosedError, "The outgoing-port is already closed" if @__outbox_closed
    @__outbox.push(obj)
  end

  def __ready?
    !@__outbox.empty?
  end
end
