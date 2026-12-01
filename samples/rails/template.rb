# Rails application template for the monoruby sample app, a small blog.
#
#   rails new blog -m samples/rails/template.rb      (or samples/rails/setup.sh)
#
# `rails new` itself is left at its defaults: the Gemfile, the config and
# every file Rails generates are what it writes for CRuby. Once the bundle
# is installed, the template adds the application on top:
#
#   - Post (title, body), scaffolded: the HTML pages and the JSON API.
#   - Comment, belonging to a post, added and deleted on the post's page
#     (a nested resource).
#   - Its own look: the views and the stylesheet under files/app/ replace
#     the scaffold's unstyled pages. Plain CSS, no extra gems.
#   - A footer naming the Ruby that serves the page (RUBY_DESCRIPTION), so
#     the page itself shows it is monoruby.
#   - Validations, seeds, and tests for all of it.
#
# The application's own files are in files/, laid out as in the app.
files = File.join(__dir__, "files")

after_bundle do
  generate "scaffold", "Post", "title:string", "body:text"
  generate "model", "Comment", "post:references", "body:text"

  # Newest first, without a query per card for its comment count.
  gsub_file "app/controllers/posts_controller.rb",
            "@posts = Post.all",
            "@posts = Post.includes(:comments).order(created_at: :desc)"

  gsub_file "config/routes.rb", /^  resources :posts$/, <<~RUBY.chomp
    resources :posts do
      resources :comments, only: [ :create, :destroy ]
    end
  RUBY
  route 'root "posts#index"'

  # Models, CommentsController, helpers, views, stylesheet, seeds and tests.
  directory "#{files}/app", "app", force: true
  directory "#{files}/test", "test", force: true
  copy_file "#{files}/db/seeds.rb", "db/seeds.rb", force: true

  rails_command "db:migrate"
  rails_command "db:seed"
end
