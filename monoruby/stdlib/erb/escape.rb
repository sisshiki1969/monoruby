# frozen_string_literal: true
#
# Stand-in for erb's C extension `erb/escape.so` (ext/erb/escape).
#
# The extension defines the `ERB` class and `ERB::Escape.html_escape`, so
# `require "erb/util"` (which requires this and then reopens `ERB::Escape`
# and `ERB::Util`) works on its own, without `require "erb"` first. It also
# defines `CGI`, which it calls for a string in a non-ASCII-compatible
# encoding.
#
# The extension builds on the C API layer, but one C API crossing per call
# made it slower than this file on the short strings templates escape:
# `String#__erb_escape_html` (src/builtins/string.rs) is its byte scan.

class ERB; end
class CGI; end

module ERB::Escape
  # :stopdoc:

  # Same conversion as the extension's `rb_convert_type(s, T_STRING,
  # "String", "to_s")`, same scan as its `optimized_escape_html`: the
  # argument itself comes back when nothing needs escaping.
  def html_escape(s)
    unless s.is_a?(String)
      str = s.to_s
      unless str.is_a?(String)
        raise TypeError, "can't convert #{s.class} to String (#{s.class}#to_s gives #{str.class})"
      end
      s = str
    end
    if s.encoding.ascii_compatible?
      s.__erb_escape_html
    else
      CGI.escapeHTML(s)
    end
  end
  module_function :html_escape
end
