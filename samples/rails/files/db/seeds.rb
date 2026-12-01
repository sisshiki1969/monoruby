# A few posts to look at, created once (`bin/rails db:seed` again is a no-op).
if Post.none?
  hello = Post.create!(
    title: "Hello from monoruby",
    body: <<~TEXT
      This page was rendered by Ruby on Rails running on monoruby, a Ruby
      implementation written from scratch in Rust, with a register-based VM
      and a just-in-time compiler of its own.

      The application is a stock rails new app: the default Gemfile, Puma,
      SQLite, Propshaft, Importmap, Turbo and Stimulus, untouched.
    TEXT
  )
  hello.comments.create!(body: "Wait, this is not CRuby?")
  hello.comments.create!(body: "Nope. Look at the footer.")

  jit = Post.create!(
    title: "Compiled just in time",
    body: <<~TEXT
      A method that has been called often enough is compiled to machine code
      for x86-64 or aarch64, using the types its call sites have seen. When an
      assumption stops holding, the compiled code falls back to the VM.
    TEXT
  )
  jit.comments.create!(body: "How many calls is \"often enough\"?")

  Post.create!(
    title: "Write your own",
    body: "Edit this post, delete it, leave a comment, or write a new one with the button at the top."
  )
end
