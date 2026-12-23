module FileTest
  def self.empty?(path)
    File.zero?(path)
  end

  # core/filetest/zero_spec.rb: `FileTest.zero?` is a strict alias of
  # `FileTest.empty?` (identity check `method(:zero?) == method(:empty?)`),
  # so re-point it rather than defining a second method sharing the body —
  # as a twin: CRuby defines both names with `define_filetest_function`, so
  # each is its own `original_name`.
  class << self
    __define_twin :zero?, :empty?
  end

  # The private instance copies a module function has, as the other
  # functions of FileTest have theirs.
  def empty?(path)
    File.zero?(path)
  end
  __define_twin :zero?, :empty?
  private :empty?, :zero?
end
