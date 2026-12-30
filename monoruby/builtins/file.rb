module File::Constants
  FNM_SYSCASE = 0
  FNM_SHORTNAME = 0
  FNM_NOESCAPE = 1
  FNM_PATHNAME = 2
  FNM_DOTMATCH = 4
  FNM_CASEFOLD = 8
  FNM_EXTGLOB = 16
  # The open(2) flags. Their values are the platform's `O_*`, which the
  # core hands over in this order (`File.__open_flags`): Linux and Darwin
  # disagree on almost every one (O_APPEND is 0o2000 on Linux and 0x8 on
  # Darwin), and comparisons against fcntl(F_GETFL) depend on them.
  flags = ::File.__open_flags
  RDONLY, WRONLY, RDWR, APPEND, CREAT, EXCL, TRUNC, NOCTTY, NONBLOCK, SYNC, DSYNC, NOFOLLOW = flags
  # Linux's own: Darwin's open(2) has none of them, and CRuby defines
  # each only where the platform does.
  RSYNC, DIRECT, NOATIME, TMPFILE = flags[12, 4] if flags.size > 12
  # No-op outside Windows; defined for source compatibility (CRuby).
  SHARE_DELETE = 0
  BINARY   = 0
  LOCK_SH  = 1
  LOCK_EX  = 2
  LOCK_UN  = 8
  LOCK_NB  = 4
  # Frozen, as `Init_File`'s strings are (#2162), and US-ASCII.
  NULL = "/dev/null".dup.force_encoding("US-ASCII").freeze
end

class File
  # The open(2) flags, the flock(2) operations, the fnmatch(3) flags and
  # NULL are File::Constants', which IO includes (`startup.rb`):
  # `File::RDONLY` finds them there, and `File.constants(false)` lists
  # none of them, as in CRuby.

  # One frozen String under both names, as in `Init_File` (#2162).
  SEPARATOR = "/".dup.force_encoding("US-ASCII").freeze
  Separator = SEPARATOR
  ALT_SEPARATOR = nil
  PATH_SEPARATOR = ":".dup.force_encoding("US-ASCII").freeze
end

class File
  # Instance timestamp readers (core/file/{atime,mtime,ctime,birthtime}_spec.rb).
  # monoruby only defined the File.<name>(path) class methods; delegate the
  # instance form through the receiver's #path.
  # CRuby's work on the descriptor (fstat), so a closed stream raises —
  # and one that was never initialized says so, through #closed?.
  def atime
    raise IOError, "closed stream" if closed?
    File.atime(path)
  end

  def mtime
    raise IOError, "closed stream" if closed?
    File.mtime(path)
  end

  def ctime
    raise IOError, "closed stream" if closed?
    File.ctime(path)
  end

  def birthtime
    raise IOError, "closed stream" if closed?
    File.birthtime(path)
  end

  # Instance chmod/chown (core/file/{chmod,chown}_spec.rb): only the class
  # forms existed. Delegate through #path and return 0, as CRuby's instance
  # forms do (the class forms return the number of files affected).
  def chmod(mode)
    raise IOError, "closed stream" if closed?
    File.chmod(mode, path)
    0
  end

  def chown(owner, group)
    raise IOError, "closed stream" if closed?
    File.chown(owner, group, path)
    0
  end

  def self.zero?(path)
    # A missing file is not an error here (returns false), but a non-path
    # argument (nil/true/Integer/...) must still raise the TypeError that
    # `File.size` produces — so rescue only filesystem errors, not everything.
    begin
      s = File.size(path)
    rescue SystemCallError
      return false
    end
    s == 0
  end

  # One method under two names, so `File.method(:empty?) ==
  # File.method(:zero?)` holds like in CRuby; a twin, since CRuby defines
  # each name with `rb_define_singleton_method` (its own `original_name`).
  class << self
    __define_twin :empty?, :zero?
  end

  def self.readable_real?(path)
    File.readable?(path)
  end

  def self.writable_real?(path)
    File.writable?(path)
  end

  def self.executable_real?(path)
    File.executable?(path)
  end
end
