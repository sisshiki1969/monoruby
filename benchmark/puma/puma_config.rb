# Passed to puma with `-C` instead of the app's own config/puma.rb, which
# would also bind port 3000 and set its own thread count. Everything the
# benchmark varies (bind address, threads, workers, environment) is given on
# the command line, so this file is intentionally empty.
