# monoruby's stand-in for CRuby's coverage.so and lib/coverage.rb.
#
# What is counted lives in the interpreter (src/coverage.rs): a unit
# compiled while coverage is set up carries counter instructions, so
# the JIT keeps running. This file is ext/coverage/coverage.c's option
# handling and result shapes over the primitives that
# String.__coverage_setup puts on the module (src/builtins/coverage.rs).
# See doc/coverage.md.

module Coverage
end

::String.__coverage_setup(::Coverage)

module Coverage
  MODE_LINES = 1
  MODE_BRANCHES = 2
  MODE_METHODS = 4
  MODE_EVAL = 8
  MODE_ONESHOT_LINES = 16
  private_constant :MODE_LINES, :MODE_BRANCHES, :MODE_METHODS, :MODE_EVAL,
                   :MODE_ONESHOT_LINES

  def self.supported?(mode)
    unless mode.is_a?(::Symbol)
      raise ::TypeError, "wrong argument type #{mode.class} (expected Symbol)"
    end
    mode == :lines || mode == :branches || mode == :methods || mode == :eval
  end

  def self.__type_name(obj) # :nodoc:
    case obj
    when nil, true, false then obj.inspect
    else obj.class
    end
  end
  private_class_method :__type_name

  module_function

  def setup(*args)
    if ::Coverage.__send__(:__state) != :idle
      raise ::RuntimeError, "coverage measurement is already setup"
    end
    if args.size > 1
      raise ::ArgumentError, "wrong number of arguments (given #{args.size}, expected 0..1)"
    end
    if args.empty?
      mode = 0
    elsif args[0] == :all
      mode = MODE_LINES | MODE_BRANCHES | MODE_METHODS | MODE_EVAL
    else
      opt = args[0]
      unless opt.is_a?(::Hash)
        unless opt.respond_to?(:to_hash, true)
          raise ::TypeError, "no implicit conversion of #{::Coverage.__send__(:__type_name, opt)} into Hash"
        end
        h = opt.to_hash
        unless h.is_a?(::Hash)
          raise ::TypeError, "can't convert #{opt.class} to Hash (#{opt.class}#to_hash gives #{h.class})"
        end
        opt = h
      end
      mode = 0
      mode |= MODE_LINES if opt[:lines]
      mode |= MODE_BRANCHES if opt[:branches]
      mode |= MODE_METHODS if opt[:methods]
      if opt[:oneshot_lines]
        if mode & MODE_LINES != 0
          raise ::RuntimeError, "cannot enable lines and oneshot_lines simultaneously"
        end
        mode |= MODE_LINES | MODE_ONESHOT_LINES
      end
      mode |= MODE_EVAL if opt[:eval]
    end
    ::Coverage.__send__(:__setup, mode)
    nil
  end

  def start(*args)
    setup(*args)
    resume
    nil
  end

  def resume
    ::Coverage.__send__(:__resume)
    nil
  end

  def suspend
    ::Coverage.__send__(:__suspend)
    nil
  end

  def peek_result
    if ::Coverage.__send__(:__state) == :idle
      raise ::RuntimeError, "coverage measurement is not enabled"
    end
    mode = ::Coverage.__send__(:__mode)
    res = {}
    ::Coverage.__send__(:__peek).each do |path, lines, methods, branches|
      if mode == 0
        res[path] = lines.freeze
      else
        h = {}
        h[:lines] = lines.freeze if mode & MODE_LINES != 0
        if mode & MODE_BRANCHES != 0
          b = {}
          id = 0
          branches.each do |label, l1, c1, l2, c2, arms|
            children = {}
            b[[label, id, l1, c1, l2, c2]] = children
            id += 1
            arms.each do |alabel, al1, ac1, al2, ac2, count|
              children[[alabel, id, al1, ac1, al2, ac2]] = count
              id += 1
            end
          end
          h[:branches] = b
        end
        if mode & MODE_METHODS != 0
          m = {}
          methods.each do |owner, name, l1, c1, l2, c2, count|
            m[[owner, name, l1, c1, l2, c2]] = count
          end
          h[:methods] = m
        end
        res[path] = h
      end
    end
    res.freeze
  end

  def result(*args)
    if ::Coverage.__send__(:__state) == :idle
      raise ::RuntimeError, "coverage measurement is not enabled"
    end
    if args.size > 1
      raise ::ArgumentError, "wrong number of arguments (given #{args.size}, expected 0..1)"
    end
    stop = clear = true
    unless args.empty?
      opt = args[0]
      unless opt.is_a?(::Hash)
        unless opt.respond_to?(:to_hash, true)
          raise ::TypeError, "no implicit conversion of #{::Coverage.__send__(:__type_name, opt)} into Hash"
        end
        opt = opt.to_hash
      end
      stop = !!opt[:stop]
      clear = !!opt[:clear]
    end
    res = peek_result
    if stop && !clear
      warn "stop implies clear", uplevel: 1
      clear = true
    end
    ::Coverage.__send__(:__clear) if clear
    ::Coverage.__send__(:__stop) if stop
    res
  end

  def state
    ::Coverage.__send__(:__state)
  end

  def running?
    ::Coverage.__send__(:__state) == :running
  end

  # call-seq:
  #   line_stub(file) -> array
  #
  # A simple helper function that creates the "stub" of line coverage
  # from a given source code.
  def self.line_stub(file)
    ::Coverage.__send__(:__line_stub, file, ::File.binread(file))
  end
end
