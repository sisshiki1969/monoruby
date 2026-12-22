# frozen_string_literal: true

# `require "monitor"`. Monitor, MonitorMixin and MonitorMixin::ConditionVariable
# are monoruby's own (builtins/monitor.rb, an autoload startup.rb registers
# for both constants), so this file only has to name them: it loads them if
# nothing has yet, and it keeps `require "monitor"` from reaching the host
# CRuby's monitor.rb, which needs its C extension (monitor.so).
#
# It must not define them a second time: the builtin definitions are the
# ones in use, and their `source_location` is `<internal:monitor>` (redis 4.8
# takes `File.expand_path("..", MonitorMixin.instance_method(:synchronize)
# .source_location.first)` at load time and fails on nil).
Object.const_get(:Monitor)
Object.const_get(:MonitorMixin)
