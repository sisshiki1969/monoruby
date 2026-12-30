# Ruby::Box, as CRuby 4.0 has it while the feature is off, which is how
# every `ruby` starts that was not given `RUBY_BOX=1`: the class and its
# methods are there, `enabled?` says no, and making a box is refused.
# monoruby has no boxes, so this is all of it.
#
# Loaded when `Ruby::Box` is first named (`startup.rb`).
module Ruby
  class Box < ::Module
    # What `Box#load`, `#require` and `#require_relative` hand a file
    # over to inside a box. With none, the loading is Kernel's.
    module Loader
      def load(*args)
        ::Kernel.load(*args)
      end

      def require(feature)
        ::Kernel.require(feature)
      end

      def require_relative(feature)
        # Kernel's resolves against the file that calls it: here that is
        # the caller's, not this one.
        base = ::Kernel.caller_locations(1, 1)&.first&.absolute_path
        ::Kernel.raise ::LoadError, "cannot infer basepath" unless base
        ::Kernel.require(::File.expand_path(feature, ::File.dirname(base)))
      end

      module_function :load, :require, :require_relative
    end

    # A box's record of a loaded file. Nothing here makes one.
    class Entry
    end

    class << self
      undef_method :allocate

      def enabled?
        false
      end

      # The box the caller runs in: none.
      def current
        nil
      end
    end

    def initialize
      __disabled
    end

    def eval(str)
      __disabled
    end

    def load(*args)
      __disabled
    end

    def load_path
      __disabled
    end

    def require(feature)
      __disabled
    end

    def require_relative(feature)
      __disabled
    end

    def inspect
      "#<Ruby::Box>"
    end

    private def __disabled
      ::Kernel.raise ::RuntimeError,
                     "Ruby Box is disabled. Set RUBY_BOX=1 environment variable to use Ruby::Box."
    end
  end
end
