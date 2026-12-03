# Sample: a Rails app on monoruby

A small blog — posts, comments, a JSON API — built with Ruby on Rails 8.1
and served by monoruby. The app is a stock `rails new` app: the default
Gemfile (Puma, SQLite, Propshaft, Importmap, Turbo, Stimulus, Solid
Queue/Cache/Cable, bootsnap, debug, web-console, …) and every file Rails
generates, untouched. Nothing in it is specific to monoruby; it runs on
CRuby too.

On top of that, an [application template](template.rb) adds:

- **Post** (title, body), scaffolded: HTML pages and the JSON API, newest
  first.
- **Comment**, belonging to a post, added and deleted on the post's page (a
  nested resource).
- **Its own look**: a dark theme with glass panels, gradient covers per
  post, and a terminal in the front page showing the server that rendered
  it. Plain CSS ([files/app/assets/stylesheets/application.css](files/app/assets/stylesheets/application.css)),
  no extra gems or build step. The fonts come from Google Fonts and fall
  back to system fonts offline.
- A footer naming the Ruby serving the page (`RUBY_DESCRIPTION`), so you can
  see that it is monoruby. (monoruby's `RUBY_ENGINE` is `"ruby"`, as CRuby's
  is.)
- Validations, seeds, and tests (14 tests, 31 assertions).

The application's own files are in [files/](files/), laid out as in the app;
the template copies them over the scaffold.

## Running it

You need monoruby on `PATH` (from this repository's root):

```sh
bin/install
```

Then generate the app. `setup.sh` installs Rails into monoruby's own gem home
(`~/.monoruby/gems/<api version>`) if it is not there yet, runs
`rails new` with the template on monoruby — which runs `bundle install` and
builds the bundle's C extensions (puma, nio4r, bootsnap, msgpack, date,
bigdecimal, …) against monoruby's C API — and migrates and seeds the database:

```sh
samples/rails/setup.sh              # creates samples/rails/blog (git-ignored)
```

Run the server and open <http://localhost:3000>:

```sh
cd samples/rails/blog
bin/rails server
```

`bin/rails` and the other binstubs start monoruby (their shebang names the
interpreter that generated them), so everything else works as usual:

```sh
bin/rails test
bin/rails console
bin/rails db:seed
bin/rails routes
```

## Checking it

`smoke.sh` runs the app's tests, then starts `rails server` on port 3456 and
walks through the app over HTTP — index, create, show, edit, update, a failed
validation, adding and deleting a comment, the JSON API, CSRF protection,
destroy, the stylesheet and a 404 — checking each response:

```sh
samples/rails/smoke.sh              # [APP_DIR] [PORT]
```

To compare with CRuby, generate a second copy with it and run the same
checks; the tests and every check give the same results:

```sh
MONORUBY=ruby samples/rails/setup.sh /tmp/blog-cruby
MONORUBY=ruby samples/rails/smoke.sh /tmp/blog-cruby 3457
```

## Options

| Variable | Default | Meaning |
|---|---|---|
| `MONORUBY` | `monoruby` | The interpreter that generates the app and runs the checks |
| `RAILS_VERSION` | `~> 8.1.0` | The Rails version `setup.sh` installs and uses |

Arguments after the app directory go to `rails new`, e.g.
`samples/rails/setup.sh /tmp/blog --skip-kamal`.

## Benchmarking it

[benchmark/puma](../../benchmark/puma) measures this app (and a bare Rack
app) under puma on monoruby, CRuby+YJIT and CRuby, and writes an HTML report
with charts. Its `setup` generates the app once per Ruby for that.

## Known limitations

- `debugger` (the debug gem) raises when it is reached
  ([#2353](https://github.com/sisshiki1969/monoruby/issues/2353)); the gem
  itself loads, so the app boots and runs.
- Without a host CRuby, `rails new` stops at `bundle binstubs kamal`
  ([#2352](https://github.com/sisshiki1969/monoruby/issues/2352)); pass
  `--skip-kamal` there.
- Booting takes about three times as long as on CRuby.
