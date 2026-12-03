#!/bin/bash
# Generate the sample Rails app on monoruby.
#
#   samples/rails/setup.sh [APP_DIR]
#
# APP_DIR defaults to samples/rails/blog (git-ignored). The script
#   1. installs Rails for monoruby, unless it is there already
#      (RAILS_VERSION, default "~> 8.1.0", into monoruby's own gem home,
#      ~/.monoruby/gems/<api version>), and
#   2. runs `rails new APP_DIR -m template.rb` on monoruby: a stock
#      `rails new` (default Gemfile, bundle install, importmap, Turbo,
#      Stimulus, Solid Queue/Cache/Cable, …), then the template adds the
#      blog, migrates and seeds the database.
#
# MONORUBY names the interpreter (default: `monoruby` on PATH; `bin/install`
# puts it there). Extra arguments after APP_DIR go to `rails new`.
set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
app="${1:-$here/blog}"
shift || true
monoruby="${MONORUBY:-monoruby}"
rails_version="${RAILS_VERSION:-~> 8.1.0}"

if ! command -v "$monoruby" > /dev/null; then
  echo "monoruby not found; run bin/install first, or set MONORUBY=/path/to/monoruby" >&2
  exit 1
fi
if [ -e "$app" ]; then
  echo "$app already exists; remove it or pass another directory" >&2
  exit 1
fi

# monoruby's install root (where RbConfig's rubyhdrdir, <root>/include, is)
# carries CRuby's own bin/gem; `gem install` through it builds C extensions
# against monoruby's C API layer. (With MONORUBY=ruby, for comparison, it is
# CRuby's gem next to the ruby executable.)
gem=("$monoruby" "$("$monoruby" -e '
  gem = File.expand_path("../bin/gem", RbConfig::CONFIG["rubyhdrdir"])
  gem = File.join(RbConfig::CONFIG["bindir"], "gem") unless File.file?(gem)
  print gem')")

if ! "$monoruby" -e 'gem "rails", ARGV[0]' "$rails_version" 2> /dev/null; then
  echo "== installing rails ($rails_version) for $monoruby"
  "${gem[@]}" install rails --version "$rails_version" --no-document
fi

# The `rails` executable is railties'. Ask for it by gem rather than looking
# in Gem.bindir: when the rails monoruby found is a host CRuby's (its gem
# directories are on monoruby's Gem.path), the check above installs nothing
# and monoruby's Gem.bindir has no `rails`.
rails="$("$monoruby" -e 'print Gem.bin_path("railties", "rails", ARGV[0])' "$rails_version")"

echo "== $monoruby $rails new $app -m $here/template.rb"
"$monoruby" "$rails" new "$app" -m "$here/template.rb" "$@"

cat <<EOF

The app is ready. Run it on monoruby:

  cd $app
  bin/rails server          # then open http://localhost:3000
  bin/rails test

or check all of it at once (tests, then CRUD over HTTP):

  $here/smoke.sh $app
EOF
