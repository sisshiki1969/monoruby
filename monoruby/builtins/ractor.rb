# monoruby-hidden-ivars: true
#
# Ractor — a sequential-consistency emulation on top of monoruby's
# threads (one at a time under the GVL).
#
# monoruby has no parallel execution. Every Ractor here is a Thread, and
# a Ractor::Port a queue that one of them reads. What a program can see of
# the isolation is there: a block may not touch the variables around it
# (`Ractor.new`), or only read the ones assigned once whose value is
# shareable (`Ractor.shareable_proc`), and runs in frames of its own
# (`src/builtins/ractor.rs`). Some things of CRuby's are not:
#
# - Objects are passed by reference, never copied or moved (`move:` is
#   accepted and ignored), so both sides see a later change to one.
# - A constant or a global variable holding an unshareable object can be
#   read from any ractor.
# - `eval` and `binding` in an isolated block still know the names of the
#   variables around it, which are nil there.
class Ractor
  # A C struct in CRuby, with no `_dump_data`: `Marshal.dump` refuses it.
  @__no_dump_data = true

  class Error < RuntimeError; end
  class IsolationError < Error; end
  class MovedError < Error; end
  class ClosedError < StopIteration; end
  class UnsafeError < Error; end

  # Raised by `#value` / `#join` when the block raised; the original
  # exception is `#cause`.
  class RemoteError < Error
    attr_reader :ractor
  end

  # What is left of an object that was moved. Nothing makes one here.
  class MovedObject < BasicObject
    def self.new(*)
      ::Kernel.raise ::TypeError, "allocator undefined for #{self}"
    end

    def self.allocate = new

    def method_missing(*)
      ::Kernel.raise ::Ractor::MovedError, "can not send any methods to a moved object"
    end

    alias __send__ method_missing
    alias ! method_missing
    alias == method_missing
    alias != method_missing
    alias __id__ method_missing
    alias equal? method_missing
    alias instance_eval method_missing
    alias instance_exec method_missing
  end

  @__count = 0
  @__multi = false
  @__main = nil
  @__sequence = 0
  # Guards the monitors of the ractors and the waiters of the ports.
  @__lock = Thread::Mutex.new

  # `shareable_proc` / `shareable_lambda`
  ::Proc.__setup_ractor(self)

  # A queue any ractor sends to and the one that made it receives from.
  class Port
    def self.__for(ractor)
      port = allocate
      port.__send__(:__setup, ractor)
      port
    end

    attr_reader :__queue, :__ractor, :__id

    # Every item is boxed, so that a nil out of the queue means it is
    # closed (or, with a timeout, empty).
    def receive
      unless @__ractor.equal?(Ractor.current)
        raise Error, "only allowed from the creator Ractor of this port"
      end
      box = @__queue.pop
      raise ClosedError, "The port was already closed" unless box
      box[0]
    end

    def send(obj, move: false)
      raise ClosedError, "The port was already closed" unless __try_send(obj)
      self
    end
    alias << send

    def close
      unless @__ractor.equal?(Ractor.current)
        raise Error, "closing port by other ractors is not allowed"
      end
      __close
      self
    end

    def closed?
      @__queue.closed? || @__ractor.__terminated?
    end

    def inspect
      "#<Ractor::Port to:##{@__ractor.__id} id:#{@__id}>"
    end

    def __try_send(obj)
      return false if closed?
      begin
        @__queue.push([obj])
      rescue ClosedQueueError
        return false
      end
      __wake
      true
    end

    def __close
      @__queue.close
      __wake
    end

    # The next item in its box, or nil when there is none by now.
    def __try_receive
      raise ClosedError, "The port was already closed" if @__queue.closed? && @__queue.empty?
      @__queue.pop(timeout: 0)
    end

    # `Ractor.select` waits on *queue* for something to happen to any of
    # its ports. The list is replaced, not changed: `__wake` reads it
    # without the lock.
    def __add_waiter(queue)
      Ractor.__synchronize { @__waiters[0] += [queue] }
    end

    def __remove_waiter(queue)
      Ractor.__synchronize { @__waiters[0] = @__waiters[0].reject { |q| q.equal?(queue) } }
    end

    private

    def initialize
      __setup(Ractor.current)
    end

    # A copy is the same port.
    def initialize_copy(port)
      @__queue = port.__queue
      @__waiters = port.__send__(:__waiters)
      @__ractor = port.__ractor
      @__id = port.__id
      freeze
    end

    def __setup(ractor)
      @__queue = Thread::Queue.new
      @__waiters = [[]]
      @__ractor = ractor
      @__id = ractor.__next_port_id
      freeze
    end

    def __waiters = @__waiters

    def __wake
      @__waiters[0].each { |q| q.push(true) }
    end
  end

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
      loc = caller_locations(1, 1)&.first
      loc = "#{loc.path}:#{loc.lineno}" if loc
      unless name.nil?
        str = String.try_convert(name)
        unless str
          raise TypeError, "no implicit conversion of #{__builtin_class_name(name)} into String"
        end
        name = str
        unless name.encoding.ascii_compatible?
          raise ArgumentError, "ASCII incompatible encoding (#{name.encoding})"
        end
      end
      __check_isolated(block)
      # Set before the ractor's thread starts, so that `current` looks
      # the ractor up from then on (see `current`).
      @__multi = true
      r = __builtin_allocate__
      r.__send__(:__ractor_init, args, name, loc, ::Proc.__for_ractor(block, r, true))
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

    # CRuby's hook for a `require` made inside a ractor, which the main
    # ractor runs on its behalf. Every ractor here loads into the one
    # interpreter, so it is `require`.
    def _require(feature)
      require(feature)
    end

    # What CRuby calls when the first Ractor is made, to route `require`
    # through `_require` from then on. Nothing to route here.
    private def _activated
      ::Kernel
    end

    # Live (unfinished) ractors, the main one included.
    def count
      @__count + 1
    end

    def receive
      current.default_port.receive
    end
    alias recv receive

    # Waits until one of *ports* has an item, or a ractor among them has
    # ended: `[port, item]` or `[ractor, its value]`.
    def select(*ports)
      raise ArgumentError, "specify at least one Ractor::Port or Ractor" if ports.empty?
      monitors = {}.compare_by_identity
      ports = ports.map do |arg|
        case arg
        when Ractor
          port = Port.new
          monitors[port] = arg
          arg.monitor(port)
          port
        when Port
          arg
        else
          raise ArgumentError, "should be Ractor::Port or Ractor"
        end
      end
      begin
        port, obj = __select(ports)
        if (r = monitors[port])
          [r, r.value]
        else
          [port, obj]
        end
      ensure
        monitors.each do |port, r|
          r.unmonitor(port)
          port.close
        end
      end
    end

    # Deep-freeze `obj` (its instance variables, elements, keys, values and
    # struct members) and return it. With `copy: true` a deep copy is
    # frozen instead and the original is left untouched.
    def make_shareable(obj, copy: false)
      obj = __deep_copy(obj, {}.compare_by_identity) if copy
      __deep_freeze(obj, {}.compare_by_identity)
      obj
    end

    # The rest of `shareable_proc` / `shareable_lambda`, which make *proc*
    # of their block.
    def __shareable_proc(proc, self_val)
      unless shareable?(self_val)
        raise IsolationError, "self should be shareable: #{self_val}"
      end
      __make_proc_shareable(proc, self_val, true)
    end

    # Immediates, frozen leaves, and objects whose entire reachable graph
    # is frozen. Modules and classes are shareable as in CRuby.
    def shareable?(obj)
      __shareable?(obj, {}.compare_by_identity)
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
          raise LocalJumpError, "no block given" unless __block_given?
          v = locals[key] = yield(nil)
        end
        v
      end
    end

    def __synchronize(&block)
      @__lock.synchronize(&block)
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

    def __select(ports)
      seen = {}.compare_by_identity
      ports.each do |port|
        raise ArgumentError, "already added" if seen.key?(port)
        seen[port] = true
      end
      waiter = Thread::Queue.new
      begin
        ports.each { |port| port.__add_waiter(waiter) }
        while true
          ports.each do |port|
            box = port.__try_receive
            return [port, box[0]] if box
          end
          waiter.pop
        end
      ensure
        ports.each { |port| port.__remove_waiter(waiter) }
      end
    end

    # The message for a block that takes from outside what it may not.
    def __refuse_outer(action, names, uses_yield)
      msg = "can not #{action} because it "
      if names.empty?
        msg << "uses 'yield'."
      else
        msg << "accesses outer variables (#{names.join(", ")})"
        msg << (uses_yield ? " and uses 'yield'." : ".")
      end
      raise ArgumentError, msg
    end

    # The block of a ractor takes nothing from outside.
    def __check_isolated(proc)
      uses_yield, vars = ::Proc.__outer_variables(proc)
      return unless vars
      return if vars.empty? && !uses_yield
      __refuse_outer("isolate a Proc", vars.map(&:first), uses_yield)
    end

    # A shareable Proc may read the variables that keep one shareable
    # value.
    def __make_proc_shareable(proc, self_val, copy)
      outer = ::Proc.__outer_variables(proc)
      raise RuntimeError, "not supported yet" unless outer
      unless outer == true
        unless shareable?(self_val)
          raise IsolationError, "Proc's self is not shareable: #{proc}"
        end
        uses_yield, vars = outer
        written = vars.select { |v| v[1] }
        unless written.empty? && !uses_yield
          __refuse_outer("make a Proc shareable", written.map(&:first), uses_yield)
        end
        # The nearest scope first, and the last variable of each.
        vars.each_with_index.sort_by { |v, i| [v[4], -i] }.each do |(name, _, reassigned, value), _|
          if reassigned
            raise IsolationError, "cannot make a shareable Proc because the outer variable '#{name}' may be reassigned."
          end
          unless shareable?(value)
            raise IsolationError, "cannot make a shareable Proc because it can refer unshareable object #{value.inspect} from variable '#{name}'"
          end
        end
      end
      ::Proc.__for_ractor(proc, self_val, copy).freeze
    end

    def __deep_freeze(obj, seen)
      return if seen.key?(obj)
      return if obj.is_a?(Module) || obj.is_a?(Ractor)
      seen[obj] = true
      case obj
      when String, Symbol, Numeric
        # Nothing to look into but the instance variables.
      when Proc
        return if ::Proc.__shareable?(obj)
        __make_proc_shareable(obj, ::Proc.__self(obj), false)
      when Array
        obj.each { |e| __deep_freeze(e, seen) }
      when Hash
        __deep_freeze(obj.default_proc || obj.default, seen)
        obj.each { |k, v| __deep_freeze(k, seen); __deep_freeze(v, seen) }
      when Struct
        obj.each { |e| __deep_freeze(e, seen) }
      when Range
        __deep_freeze(obj.begin, seen)
        __deep_freeze(obj.end, seen)
      when Data
        obj.to_h.each_value { |e| __deep_freeze(e, seen) }
      when Set
        obj.each { |e| __deep_freeze(e, seen) }
      when Method
        unless shareable?(obj.receiver)
          raise Error, "can not make shareable object for #{obj.inspect} because it refers unshareable objects"
        end
      else
        if __never_shareable?(obj)
          raise Error, "can not make shareable object for #{obj.inspect}"
        end
      end
      if obj.respond_to?(:instance_variables)
        obj.instance_variables.each do |iv|
          __deep_freeze(obj.instance_variable_get(iv), seen)
        end
      end
      obj.freeze unless obj.frozen?
    end

    # Objects of the classes whose state CRuby can not share, frozen or
    # not. The ones loaded on demand are not loaded for the question.
    def __never_shareable?(obj)
      case obj
      when Thread, Fiber, Thread::Mutex, Thread::Queue, Thread::SizedQueue,
           Thread::ConditionVariable, ThreadGroup, Thread::Backtrace::Location,
           Enumerator, Binding, Random, Dir, File::Stat, ObjectSpace::WeakMap
        true
      else
        [:Monitor, :TracePoint, :StringIO, :StringScanner].any? do |name|
          !Object.autoload?(name) && !Object.__core_autoload?(name) && Object.const_defined?(name) && Object.const_get(name) === obj
        end
      end
    end

    def __deep_copy(obj, seen)
      return obj if obj.is_a?(Module) || obj.is_a?(Symbol) || obj.is_a?(Numeric) ||
                    obj.nil? || obj == true || obj == false
      return seen[obj] if seen.key?(obj)
      raise TypeError, "allocator undefined for #{obj.class}" if obj.is_a?(Proc)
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
                     obj.equal?(::ENV) ||
                     (obj.is_a?(Proc) && ::Proc.__shareable?(obj))
      return true if seen.key?(obj)
      return false unless obj.frozen?
      seen[obj] = true
      case obj
      when Array, Struct
        return false unless obj.all? { |e| __shareable?(e, seen) }
      when Hash
        return false unless __shareable?(obj.default_proc || obj.default, seen)
        return false unless obj.all? { |k, v| __shareable?(k, seen) && __shareable?(v, seen) }
      when Range
        return false unless __shareable?(obj.begin, seen) && __shareable?(obj.end, seen)
      when Data
        return false unless obj.to_h.all? { |_, v| __shareable?(v, seen) }
      when Set
        return false unless obj.all? { |e| __shareable?(e, seen) }
      when Method
        return false unless __shareable?(obj.receiver, seen)
      when String
        # Nothing to look into but the instance variables.
      when Proc
        return false
      else
        return false if __never_shareable?(obj)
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

  # The port `#send` puts to and `Ractor.receive` reads.
  def default_port
    @__default_port
  end

  private def receive = default_port.receive
  alias recv receive

  # `dup` / `clone` allocate a copy, and Ractor has no allocator (see
  # `Ractor.allocate`).
  private def initialize_copy(_)
    Kernel.raise TypeError, "allocator undefined for #{self.class}"
  end

  def send(...)
    default_port.send(...)
    self
  end
  alias << send

  def close
    default_port.close
  end

  # Has *port* sent `:exited` or `:aborted` when the block ends: false
  # when it has already, and the token is sent at once.
  def monitor(port)
    Ractor.__synchronize do
      unless @__status
        @__monitors << port
        return true
      end
    end
    port.send(@__status)
    false
  end

  def unmonitor(port)
    Ractor.__synchronize do
      @__monitors.reject! { |p| p.__queue.equal?(port.__queue) }
    end
    self
  end

  # Waits for the block to end; raises `RemoteError` when it raised.
  def join
    port = Port.new
    monitor(port)
    __result if port.receive == :aborted
    self
  ensure
    port.close
  end

  # The block's return value, for the first ractor that asks.
  def value
    join
    __result
  end

  def inspect
    loc = @__loc ? " #{@__loc}" : ""
    name = @__name ? " #{@__name}" : ""
    state = if @__status
              "terminated"
            elsif @__thread&.status == "sleep"
              "blocking"
            else
              "running"
            end
    "#<Ractor:##{@__id}#{name}#{loc} #{state}>"
  end
  alias to_s inspect

  attr_reader :__id

  def __terminated?
    !@__status.nil?
  end

  def __next_port_id
    id = @__next_port_id
    @__next_port_id = id + 1
    id
  end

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

  def __ractor_init(args, name, loc, block)
    __ractor_setup(name, loc)
    ractor = self
    Ractor.__started
    @__thread = Thread.new do
      Thread.__set_current_ractor(ractor)
      ractor.__send__(:__run, args, block)
    end
  end

  def __ractor_init_main
    __ractor_setup(nil, nil)
  end

  def __ractor_setup(name, loc)
    @__id = Ractor.__next_id
    @__name = name
    @__loc = loc
    @__next_port_id = 0
    @__default_port = Port.__for(self)
    @__monitors = []
    # `:exited` or `:aborted` once the block has ended.
    @__status = nil
    @__successor = nil
  end

  def __run(args, block)
    @__value = block.call(*args)
  rescue Exception => e
    @__error = e
    raise
  ensure
    __terminate(@__error ? :aborted : :exited)
  end

  def __terminate(status)
    monitors = Ractor.__synchronize do
      @__status = status
      @__monitors
    end
    Ractor.__finished
    @__default_port.__close
    monitors.each { |port| port.__try_send(status) }
    @__monitors = []
  end

  # What the block left, for the ractor that takes it.
  def __result
    @__successor ||= Ractor.current
    unless @__successor.equal?(Ractor.current)
      raise Error, "Only the successor ractor can take a value"
    end
    return @__value unless @__error
    e = RemoteError.new("thrown by remote Ractor.")
    e.instance_variable_set(:@ractor, self)
    raise e, cause: @__error
  end
end
