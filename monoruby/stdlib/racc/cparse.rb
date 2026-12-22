# frozen_string_literal: true

# racc's parser runtime exists twice: `racc/cparse`, the gem's C
# extension, and the same table-driven loop in Ruby (`_racc_do_parse_rb`
# in `racc/parser.rb`). `racc/parser.rb` asks for the extension first and
# takes the Ruby one when that `require` raises LoadError.
#
# On monoruby the Ruby runtime is the faster of the two. The extension
# calls back into Ruby for every token (`next_token`) and for every
# reduction (the action method, through `__send__`), so the loop spends
# its time crossing the C API boundary, where the JIT can neither inline
# the calls nor keep the parser's state in registers. Parsing a 2,463-line
# file with the parser gem (`Parser::Ruby33`) takes 88-93 ms with the
# extension and 37-38 ms with the Ruby runtime.
#
# So this file, which `require "racc/cparse"` finds ahead of the gem's
# `cparse.so` — also ahead of one that `gem install racc` built for
# monoruby (`Globals::built_override_of_stand_in`) — raises that LoadError.
# A program that sets `::Racc_No_Extensions = false` itself before it
# requires racc has asked for the extension and gets it; leaving the
# constant alone, or setting it to true, selects the Ruby runtime.
if defined?(::Racc_No_Extensions) && !::Racc_No_Extensions
  require "racc/cparse.so"
else
  error = LoadError.new("monoruby uses racc's Ruby parser runtime, which is faster here than racc/cparse")
  error.instance_variable_set(:@path, "racc/cparse")
  raise error
end
