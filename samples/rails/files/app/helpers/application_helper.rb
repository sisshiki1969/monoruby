module ApplicationHelper
  # The name of the Ruby serving this request. monoruby's RUBY_ENGINE is
  # "ruby", as CRuby's is, so tell it apart by RUBY_DESCRIPTION.
  def ruby_runtime_name
    RUBY_DESCRIPTION.start_with?("monoruby") ? "monoruby" : RUBY_ENGINE
  end

  # Ruby, violet, magenta, indigo, sky, amber, teal.
  HUES = [ 345, 275, 318, 245, 200, 28, 170 ].freeze

  # A hue for the record's gradient, fixed per id.
  def hue_for(record)
    HUES[record.id.to_i % HUES.size]
  end

  def initial_of(text)
    text.to_s.strip[0]&.upcase || "?"
  end
end
