# The smallest Rack app: a 14-byte text response, so that what is measured
# is puma itself (HTTP parsing, the reactor, the thread pool) and the Ruby
# running it.
body = "Hello, World!\n".freeze
run ->(env) { [200, { "content-type" => "text/plain", "content-length" => body.bytesize.to_s }, [body]] }
