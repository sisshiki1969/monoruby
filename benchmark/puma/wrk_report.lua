-- Loaded by `wrk -s`: after the run, print one machine-readable line with
-- the totals and the latency percentiles (microseconds) for bench.rb to
-- parse. wrk's own human-readable output is printed before it, unchanged.
done = function(summary, latency, requests)
  local e = summary.errors
  io.write(string.format(
    '@@WRKJSON {"requests":%d,"duration_us":%.0f,"bytes":%.0f,' ..
    '"errors":{"connect":%d,"read":%d,"write":%d,"status":%d,"timeout":%d},' ..
    '"latency_us":{"mean":%.1f,"max":%.1f,"p50":%.1f,"p75":%.1f,"p90":%.1f,"p99":%.1f,"p99_9":%.1f}}\n',
    summary.requests, summary.duration, summary.bytes,
    e.connect, e.read, e.write, e.status, e.timeout,
    latency.mean, latency.max,
    latency:percentile(50), latency:percentile(75), latency:percentile(90),
    latency:percentile(99), latency:percentile(99.9)))
end
