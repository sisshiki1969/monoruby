# frozen_string_literal: true
#
# Turns the results.json written by bench.rb into one self-contained HTML
# file: inline SVG charts, the tables behind them, and the raw data embedded
# at the end. No external scripts, styles or fonts, so the file can be
# mailed, attached or opened offline.

require "json"
require "cgi"

module PumaBench
  module Report
    module_function

    # Fixed colour per Ruby, never per position, so a run that skips one
    # keeps the others' colours.
    SERIES = { "mono" => 1, "yjit" => 2, "cruby" => 3 }.freeze
    APP_TITLES = {
      "hello" => "hello world (Rack)",
      "rails" => "Rails: GET /posts (HTML page)",
      "rails_json" => "Rails: GET /posts.json",
    }.freeze

    def h(s) = CGI.escapeHTML(s.to_s)

    def median(a)
      a = a.compact.sort
      return nil if a.empty?
      a.size.odd? ? a[a.size / 2] : (a[a.size / 2 - 1] + a[a.size / 2]) / 2.0
    end

    def geomean(a)
      a = a.compact.select(&:positive?)
      return nil if a.empty?
      Math.exp(a.sum { Math.log(_1) } / a.size)
    end

    def int(v) = v.nil? ? "–" : v.round.to_s.reverse.scan(/\d{1,3}/).join(",").reverse
    def ms(v) = v.nil? ? "–" : (v < 10 ? format("%.2f", v) : format("%.1f", v))
    def ratio(v) = v.nil? ? "–" : format("%.2f×", v)

    def errors_of(run)
      run.sum { |r| r["errors"].values.sum }
    end

    # Per scenario and Ruby: the medians the report shows.
    def summarize(results)
      results["scenarios"].map do |sc|
        stats = {}
        sc["runs"].each do |id, run|
          load = run["load"]
          lat = run["latency"] || []
          next if load.empty?
          rps = load.map { _1["rps"] }
          cpu = load.map do |r|
            next nil unless r["requests"].positive?
            (r["cpu_user_s"].to_f + r["cpu_sys_s"].to_f) / r["requests"] * 1e6
          end
          user = load.map { |r| r["requests"].positive? ? r["cpu_user_s"].to_f / r["requests"] * 1e6 : nil }
          sys = load.map { |r| r["requests"].positive? && r["cpu_sys_s"] ? r["cpu_sys_s"] / r["requests"] * 1e6 : nil }
          stats[id] = {
            rps: median(rps), rps_min: rps.min, rps_max: rps.max, rounds: rps.size,
            load_p50: median(load.map { _1["latency_us"]["p50"] / 1000.0 }),
            load_p99: median(load.map { _1["latency_us"]["p99"] / 1000.0 }),
            lat_p50: median(lat.map { _1["latency_us"]["p50"] / 1000.0 }),
            lat_p99: median(lat.map { _1["latency_us"]["p99"] / 1000.0 }),
            lat_p999: median(lat.map { _1["latency_us"]["p99_9"] / 1000.0 }),
            cpu_us: median(cpu), cpu_user_us: median(user), cpu_sys_us: median(sys),
            rss_mb: (run["rss_kb"].max.to_f / 1024 if run["rss_kb"]&.any?),
            pss_mb: (run["pss_kb"].max.to_f / 1024 if run["pss_kb"]&.any?),
            errors: errors_of(load) + errors_of(lat),
            non2xx: (load + lat).sum { _1["errors"]["status"] },
          }
        end
        sc.merge("stats" => stats)
      end
    end

    # --------------------------------------------------------------- charts --

    def nice_step(max, ticks = 4)
      return 1.0 if max <= 0
      raw = max / ticks
      mag = 10**Math.log10(raw).floor
      [1, 2, 2.5, 5, 10].map { _1 * mag }.find { _1 >= raw }
    end

    def tick_label(v, step)
      if v >= 10_000 then v % 1000 == 0 ? "#{(v / 1000).round}K" : format("%.1fK", v / 1000.0)
      elsif step < 0.1 then format("%.2f", v)
      elsif step < 1 then format("%.1f", v)
      else int(v)
      end
    end

    # A bar's path: 4px rounded data end, square at the baseline.
    def bar_path(x, y, w, h)
      r = [4.0, h, w / 2.0].min
      y0 = y + h
      format("M%.1f %.1fV%.1fQ%.1f %.1f %.1f %.1fH%.1fQ%.1f %.1f %.1f %.1fV%.1fZ",
             x, y0, y + r, x, y, x + r, y, x + w - r, x + w, y, x + w, y + r, y0)
    end

    # groups: [[line1, line2], ...]; series: [{id:, label:, values:, lo:, hi:, tips:}]
    def bar_chart(title:, subtitle:, groups:, series:, ref: nil, ref_label: nil, label_series: nil, label_fmt: nil, wide: false)
      # drawn at about the size it is shown, so 11px text stays 11px
      w = wide ? 900 : 380
      hgt = wide ? 300 : 240
      ml = 46
      mr = 12
      mt = 18
      mb = 44
      pw = w - ml - mr
      ph = hgt - mt - mb
      all = series.flat_map { (_1[:values] + (_1[:hi] || [])) }.compact
      all << ref if ref
      max = all.max.to_f
      max = 1.0 if max <= 0
      step = nice_step(max * 1.08)
      top = (max * 1.08 / step).ceil * step
      yof = ->(v) { mt + ph - (v / top) * ph }
      band = pw.to_f / groups.size
      n = series.size
      gap = 2.0
      bw = [24.0, (band * 0.72 - gap * (n - 1)) / n].min
      gw = bw * n + gap * (n - 1)

      svg = +%(<svg viewBox="0 0 #{w} #{hgt}" role="img" aria-label="#{h(title)}">)
      # grid and y ticks
      v = 0.0
      while v <= top + step / 1000
        y = yof.(v)
        cls = v.zero? ? "axis" : "grid"
        svg << %(<line class="#{cls}" x1="#{ml}" x2="#{w - mr}" y1="#{y.round(1)}" y2="#{y.round(1)}"/>)
        svg << %(<text class="tick" x="#{ml - 6}" y="#{(y + 4).round(1)}" text-anchor="end">#{tick_label(v, step)}</text>)
        v += step
      end
      groups.each_with_index do |(l1, l2), gi|
        cx = ml + band * (gi + 0.5)
        svg << %(<text class="glabel" x="#{cx.round(1)}" y="#{hgt - mb + 18}" text-anchor="middle">#{h(l1)}</text>)
        svg << %(<text class="glabel sub" x="#{cx.round(1)}" y="#{hgt - mb + 33}" text-anchor="middle">#{h(l2)}</text>) if l2
        series.each_with_index do |s, si|
          x = ml + band * gi + (band - gw) / 2 + si * (bw + gap)
          val = s[:values][gi]
          tip = s[:tips]&.[](gi) || "#{s[:label]}: #{val}"
          # hit target: the whole column of the slot, bigger than the mark
          svg << %(<rect class="hit" x="#{x.round(1)}" y="#{mt}" width="#{bw.round(1)}" height="#{ph}" ) +
                 %(tabindex="0" data-tip="#{h(tip)}" aria-label="#{h(tip)}"/>)
          if val.nil?
            svg << %(<text class="na" x="#{(x + bw / 2).round(1)}" y="#{(mt + ph - 4).round(1)}" text-anchor="middle">–</text>)
            next
          end
          y = yof.(val)
          svg << %(<path class="bar s#{SERIES[s[:id]]}" d="#{bar_path(x, y, bw, mt + ph - y)}"/>)
          lo = s[:lo]&.[](gi)
          hi = s[:hi]&.[](gi)
          if lo && hi && hi > lo
            cx2 = x + bw / 2
            y1 = yof.(lo)
            y2 = yof.(hi)
            svg << %(<path class="whisker" d="M#{cx2.round(1)} #{y1.round(1)}V#{y2.round(1)}M#{(cx2 - 3).round(1)} #{y1.round(1)}H#{(cx2 + 3).round(1)}M#{(cx2 - 3).round(1)} #{y2.round(1)}H#{(cx2 + 3).round(1)}"/>)
          end
          next unless label_series == s[:id]
          ly = [y, hi ? yof.(hi) : y].min - 5
          svg << %(<text class="vlabel" x="#{(x + bw / 2).round(1)}" y="#{ly.round(1)}" text-anchor="middle">#{h(label_fmt.(val))}</text>)
        end
      end
      if ref
        y = yof.(ref)
        svg << %(<line class="ref" x1="#{ml}" x2="#{w - mr}" y1="#{y.round(1)}" y2="#{y.round(1)}"/>)
      end
      svg << "</svg>"

      legend = series.map do |s|
        %(<span class="key"><i class="sw s#{SERIES[s[:id]]}"></i>#{h(s[:label])}</span>)
      end.join
      legend << %(<span class="key"><i class="refkey"></i>#{h(ref_label)}</span>) if ref && ref_label
      <<~HTML
        <figure class="chart">
          <figcaption><span class="ctitle">#{h(title)}</span><span class="csub">#{h(subtitle)}</span></figcaption>
          <div class="legend">#{legend}</div>
          #{svg}
        </figure>
      HTML
    end

    # ----------------------------------------------------------------- page --

    def html(results)
      rubies = results["rubies"]
      labels = rubies.to_h { [_1["id"], _1["label"]] }
      ids = rubies.map { _1["id"] }
      base = ids.include?("yjit") ? "yjit" : (ids.include?("cruby") ? "cruby" : nil)
      base = nil if base && ids == [base]
      scen = summarize(results)
      set = results["settings"]
      conns = set["connections"]
      apps = scen.map { _1["app"] }.uniq

      body = +""
      body << header(results)

      if results["interrupted"]
        body << %(<p class="status serious"><span class="icon" aria-hidden="true">⚠</span><b>Interrupted.</b> This report covers only the scenarios finished before the run was stopped.</p>)
      end
      failures = scen.flat_map do |sc|
        sc["servers"].filter_map do |id, info|
          next unless info["status"] != "ok"
          "#{labels[id]} on #{sc["name"]}: #{info["error"] || info["status"]}"
        end
      end
      errs = scen.flat_map do |sc|
        sc["stats"].filter_map do |id, st|
          next if st[:errors].zero?
          "#{labels[id]} on #{sc["name"]}: #{int(st[:errors])} errors (#{int(st[:non2xx])} non-2xx responses)"
        end
      end
      bad_first = scen.flat_map do |sc|
        sc["servers"].filter_map do |id, info|
          next unless info["first_status"] && info["first_status"] != 200
          "#{labels[id]} on #{sc["name"]}: first response was HTTP #{info["first_status"]}"
        end
      end
      unless failures.empty? && errs.empty? && bad_first.empty?
        body << %(<div class="status serious"><span class="icon" aria-hidden="true">⚠</span><div><b>Problems during the run</b><ul>)
        (failures + bad_first + errs).each { body << "<li>#{h(_1)}</li>" }
        body << "</ul>The numbers of a server that failed or answered with errors are not comparable.</div></div>"
      end

      if base
        body << summary_section(scen, apps, ids, base, labels)
      end

      apps.each do |app|
        body << app_section(app, scen.select { _1["app"] == app }, ids, base, labels, conns, set)
      end
      body << details_section(results, scen, labels)
      body << method_section(results)
      body << %(<script type="application/json" id="data">#{JSON.generate(results).gsub("</", "<\\/")}</script>)

      page(results, body)
    end

    def header(results)
      m = results["machine"] || {}
      set = results["settings"]
      started = results["started_at"].to_s.sub("T", " ").sub(/([+-]\d\d:\d\d|Z)\z/, " \\1")
      mach = [m["cpu"], m["cores"] && "#{m["cores"]} cores", m["memory_gb"] && "#{m["memory_gb"]} GB", m["os"]].compact.join(" · ")
      rubies = results["rubies"].map do |r|
        %(<li><i class="sw s#{SERIES[r["id"]]}"></i><b>#{h(r["label"])}</b> <code>#{h(r["description"])}</code></li>)
      end.join
      <<~HTML
        <header>
          <h1>puma benchmark</h1>
          <p class="lede">monoruby against CRuby, serving the same apps with the same puma, measured with wrk on this machine.</p>
          <dl class="meta">
            <dt>Run</dt><dd>#{h(started)}</dd>
            <dt>Machine</dt><dd>#{h(mach)}</dd>
            <dt>Load</dt><dd>#{h(results.dig("tools", "wrk"))}: #{set["rounds"]} rounds × #{set["duration_s"]} s per Ruby, #{set["wrk_threads"]} threads × #{set["connections"]} connections#{set["latency_run"] ? ", then 1 connection" : ""}; #{set["warmup_s"]} s warm-up</dd>
          </dl>
          <ul class="rubies">#{rubies}</ul>
        </header>
      HTML
    end

    def summary_section(scen, apps, ids, base, labels)
      others = ids - [base]
      tiles = apps.filter_map do |app|
        rows = scen.select { _1["app"] == app }
        r = geomean(rows.map { |sc| (m = sc["stats"]["mono"]) && (b = sc["stats"][base]) && m[:rps] && b[:rps] && m[:rps] / b[:rps] })
        next unless r && ids.include?("mono")
        cfgs = rows.map { _1["config"] }.join(", ")
        %(<div class="tile"><div class="tlabel">#{h(APP_TITLES[app] || app)}</div><div class="tvalue">#{ratio(r)}</div><div class="tnote">monoruby throughput ÷ #{h(labels[base])}, geometric mean over #{h(cfgs)}</div></div>)
      end
      groups = scen.map { [APP_TITLES.fetch(_1["app"], _1["app"]).sub(/:.*/, "").sub(" world (Rack)", "") + (_1["app"] == "rails_json" ? " json" : ""), _1["config"]] }
      series = others.map do |id|
        vals = scen.map { |sc| (s = sc["stats"][id]) && (b = sc["stats"][base]) && s[:rps] && b[:rps] ? s[:rps] / b[:rps] : nil }
        tips = scen.each_with_index.map do |sc, i|
          "#{labels[id]}, #{sc["name"]}: #{ratio(vals[i])} of #{labels[base]} (#{int(sc.dig("stats", id, :rps))} vs #{int(sc.dig("stats", base, :rps))} req/s)"
        end
        { id: id, label: labels[id], values: vals, tips: tips }
      end
      return "" if tiles.empty? && series.all? { |sr| sr[:values].compact.empty? }
      chart = bar_chart(
        title: "Throughput relative to #{labels[base]}",
        subtitle: "median req/s ÷ #{labels[base]}'s median in the same scenario; above the line is faster",
        groups: groups, series: series, ref: 1.0, ref_label: "#{labels[base]} = 1",
        label_series: ("mono" if others.include?("mono")), label_fmt: ->(v) { ratio(v) }, wide: true,
      )
      <<~HTML
        <section>
          <h2>Summary</h2>
          <div class="tiles">#{tiles.join}</div>
          <div class="wide">#{chart}</div>
        </section>
      HTML
    end

    def app_section(app, rows, ids, base, labels, conns, set)
      groups = rows.map do |sc|
        [sc["config"], sc["workers"].zero? ? "#{sc["threads"]} thr" : "#{sc["workers"]}w × #{sc["threads"]} thr"]
      end
      mk = lambda do |key, fmt, unit, whisker: false|
        ids.map do |id|
          vals = rows.map { _1.dig("stats", id, key) }
          tips = rows.each_with_index.map do |sc, i|
            st = sc.dig("stats", id)
            t = "#{labels[id]}, #{sc["config"]}: #{vals[i].nil? ? "no data" : "#{fmt.(vals[i])} #{unit}"}"
            t += " (min #{int(st[:rps_min])}, max #{int(st[:rps_max])}, #{st[:rounds]} rounds)" if whisker && st
            t
          end
          s = { id: id, label: labels[id], values: vals, tips: tips }
          if whisker
            s[:lo] = rows.map { _1.dig("stats", id, :rps_min) }
            s[:hi] = rows.map { _1.dig("stats", id, :rps_max) }
          end
          s
        end
      end
      charts = []
      charts << bar_chart(title: "Throughput", subtitle: "req/s, median of the rounds, whiskers min–max, #{conns} connections; higher is better",
                          groups: groups, series: mk.(:rps, method(:int), "req/s", whisker: true))
      charts << bar_chart(title: "Latency p99 under load", subtitle: "ms, #{conns} connections; lower is better",
                          groups: groups, series: mk.(:load_p99, method(:ms), "ms"))
      if set["latency_run"]
        charts << bar_chart(title: "Latency p50, one connection", subtitle: "ms, one request at a time; lower is better",
                            groups: groups, series: mk.(:lat_p50, method(:ms), "ms"))
        charts << bar_chart(title: "Latency p99, one connection", subtitle: "ms, one request at a time; lower is better",
                            groups: groups, series: mk.(:lat_p99, method(:ms), "ms"))
      end
      charts << bar_chart(title: "CPU time per request", subtitle: "µs of server CPU (user + system, all workers) ÷ requests, #{conns} connections; lower is better",
                          groups: groups, series: mk.(:cpu_us, method(:int), "µs"))
      pss = rows.any? { |sc| sc["stats"].values.any? { _1[:pss_mb] } }
      charts << if pss
                  bar_chart(title: "Memory", subtitle: "MB, proportional set size (PSS) of the server and its workers, largest sample; lower is better",
                            groups: groups, series: mk.(:pss_mb, method(:int), "MB PSS"))
                else
                  bar_chart(title: "Memory", subtitle: "MB, resident set (RSS) of the server and its workers, largest sample; lower is better",
                            groups: groups, series: mk.(:rss_mb, method(:int), "MB RSS"))
                end

      head = %w[Config Ruby req/s min–max]
      head << "vs #{labels[base]}" if base
      head += ["p50 / p99 ms (#{conns} conn)"]
      head += ["p50 / p99 / p99.9 ms (1 conn)"] if set["latency_run"]
      head += ["CPU µs/req (user + sys)", pss ? "PSS (RSS) MB" : "RSS MB", "Errors"]
      trs = rows.flat_map do |sc|
        ids.map do |id|
          st = sc.dig("stats", id)
          info = sc.dig("servers", id) || {}
          if st.nil?
            next %(<tr><td>#{h(sc["config"])}</td><td>#{h(labels[id])}</td><td colspan="#{head.size - 2}" class="muted">#{h(info["error"] || "no data")}</td></tr>)
          end
          b = sc.dig("stats", base, :rps) if base
          cells = [sc["config"], labels[id], int(st[:rps]), "#{int(st[:rps_min])}–#{int(st[:rps_max])}"]
          cells << (b ? ratio(st[:rps] / b) : "–") if base
          cells << "#{ms(st[:load_p50])} / #{ms(st[:load_p99])}"
          cells << "#{ms(st[:lat_p50])} / #{ms(st[:lat_p99])} / #{ms(st[:lat_p999])}" if set["latency_run"]
          cells << (st[:cpu_sys_us] ? "#{int(st[:cpu_us])} (#{int(st[:cpu_user_us])} + #{int(st[:cpu_sys_us])})" : int(st[:cpu_us]))
          cells << (pss ? "#{int(st[:pss_mb])} (#{int(st[:rss_mb])})" : int(st[:rss_mb]))
          cells << (st[:errors].zero? ? "0" : %(<span class="bad">⚠ #{int(st[:errors])}</span>))
          "<tr>" + cells.each_with_index.map { |c, i| i < 2 ? "<td>#{h(c)}</td>" : %(<td class="num">#{c.to_s.start_with?("<span") ? c : h(c)}</td>) }.join + "</tr>"
        end
      end
      <<~HTML
        <section>
          <h2>#{h(APP_TITLES[app] || app)} <span class="path">#{h(rows.first["path"])}</span></h2>
          <div class="grid">#{charts.join}</div>
          <div class="tablewrap"><table>
            <thead><tr>#{head.map { "<th>#{h(_1)}</th>" }.join}</tr></thead>
            <tbody>#{trs.join}</tbody>
          </table></div>
        </section>
      HTML
    end

    def details_section(results, scen, labels)
      rows = scen.flat_map do |sc|
        sc["servers"].map do |id, info|
          "<tr><td>#{h(sc["name"])}</td><td>#{h(labels[id])}</td><td>#{h(info["status"])}#{info["error"] ? ": #{h(info["error"])}" : ""}</td>" \
            "<td class=\"num\">#{info["boot_s"] ? format("%.1f", info["boot_s"]) : "–"}</td>" \
            "<td>#{info["first_status"] ? "HTTP #{info["first_status"]}, #{int(info["first_bytes"])} B" : "–"}</td>" \
            "<td>#{h(info["puma_version"] || "–")}</td><td><code>#{h(info["command"])}</code></td></tr>"
        end
      end
      notes = (results["notes"] || []).map { "<li>#{h(_1)}</li>" }.join
      <<~HTML
        <section>
          <h2>Servers</h2>
          <div class="tablewrap"><table class="small">
            <thead><tr><th>Scenario</th><th>Ruby</th><th>Status</th><th>Boot s</th><th>First response</th><th>puma</th><th>Command</th></tr></thead>
            <tbody>#{rows.join}</tbody>
          </table></div>
          #{notes.empty? ? "" : "<ul class=\"notes\">#{notes}</ul>"}
        </section>
      HTML
    end

    def method_section(results)
      set = results["settings"]
      <<~HTML
        <section class="method">
          <h2>How this was measured</h2>
          <ul>
            <li>For each scenario, one puma server per Ruby is started side by side on its own port, from the same app
              (the Rails app is generated once per Ruby from <code>samples/rails</code>, so each bundle's C extensions are built for the Ruby running it).
              All run in production mode with an empty puma config, so only the command line sets threads and workers.</li>
            <li>Each server gets #{set["warmup_s"]} s of load first, so the JIT compilers have warmed up. Then #{set["rounds"]} rounds;
              in each round every server in turn gets #{set["duration_s"]} s with #{set["connections"]} connections#{set["latency_run"] ? " and then #{set["duration_s"]} s with one connection" : ""}.
              Interleaving the rounds spreads a slow period of the machine over all Rubies. The tables show the median round.</li>
            <li>wrk runs on the same machine and competes with the server for CPU, as do the idle servers' background threads (little).
              Compare Rubies within one report; absolute numbers move between machines and between runs (±10–15% is common on a laptop).</li>
            <li>wrk corrects its latency histogram for coordinated omission: one long pause (a GC, say) is counted as the many requests
              that would have waited behind it. That makes p99 sensitive to rare pauses, which is the point, but it is not the plain percentile of the requests sent.</li>
            <li>CPU time per request is read from the server processes (<code>/proc</code> on Linux, <code>ps</code> elsewhere) around each loaded run.
              It excludes wrk, so it is the cleanest single number for “how much work per request”.</li>
            <li>Memory is summed over the server and its workers, sampled after each round; the largest sample is shown.
              On Linux it is the proportional set size (PSS), which divides a page that forked workers share between them;
              the resident set size (RSS, in parentheses in the tables) counts such a page once per process and so overstates a cluster.</li>
            <li>Raw wrk output and each server's log are in the <code>raw/</code> directory next to this file; the data behind this page is embedded at its end (<code>#data</code>).</li>
          </ul>
        </section>
      HTML
    end

    def page(results, body)
      started = results["started_at"].to_s[0, 10]
      <<~HTML
        <!doctype html>
        <html lang="en">
        <head>
        <meta charset="utf-8">
        <meta name="viewport" content="width=device-width, initial-scale=1">
        <title>puma benchmark #{h(started)}</title>
        <style>
        #{CSS}
        </style>
        </head>
        <body>
        <main>
        #{body}
        </main>
        <div id="tip" role="tooltip" hidden></div>
        <script>
        #{JS}
        </script>
        </body>
        </html>
      HTML
    end

    CSS = <<~CSS
      :root {
        color-scheme: light;
        --page: #f9f9f9; --surface: #ffffff; --text: #191919; --text2: #666666;
        --grid: #e7e7e7; --axis: #c2c2c2; --border: rgba(11,11,11,0.10);
        --s1: #257de0; --s2: #f47230; --s3: #00b894; --serious: #f18a59;
      }
      @media (prefers-color-scheme: dark) {
        :root:not([data-theme="light"]) {
          color-scheme: dark;
          --page: #0b0b0b; --surface: #191919; --text: #efefef; --text2: #9c9c9c;
          --grid: #303030; --axis: #474747; --border: rgba(255,255,255,0.10);
          --s1: #338ced; --s2: #e76624; --s3: #00a888;
        }
      }
      :root[data-theme="dark"] {
        color-scheme: dark;
        --page: #0b0b0b; --surface: #191919; --text: #efefef; --text2: #9c9c9c;
        --grid: #303030; --axis: #474747; --border: rgba(255,255,255,0.10);
        --s1: #338ced; --s2: #e76624; --s3: #00a888;
      }
      * { box-sizing: border-box; }
      body { margin: 0; background: var(--page); color: var(--text);
        font: 15px/1.5 system-ui, -apple-system, "Segoe UI", sans-serif; }
      main { max-width: 1180px; margin: 0 auto; padding: 24px 16px 64px; }
      h1 { font-size: 28px; margin: 0 0 4px; font-weight: 650; }
      h2 { font-size: 19px; margin: 40px 0 14px; font-weight: 600; }
      h2 .path { font: 13px ui-monospace, SFMono-Regular, Menlo, monospace; color: var(--text2); font-weight: 400; margin-left: 6px; }
      .lede { color: var(--text2); margin: 0 0 16px; }
      code { font: 12.5px ui-monospace, SFMono-Regular, Menlo, monospace; overflow-wrap: anywhere; }
      .meta { display: grid; grid-template-columns: max-content 1fr; gap: 2px 14px; margin: 0 0 12px; font-size: 14px; }
      .meta dt { color: var(--text2); }
      .meta dd { margin: 0; }
      .rubies { list-style: none; padding: 0; margin: 0; font-size: 14px; }
      .rubies li { margin: 3px 0; }
      .sw { display: inline-block; width: 10px; height: 10px; border-radius: 3px; margin-right: 7px; vertical-align: 0; }
      .sw.s1, .bar.s1 { background: var(--s1); fill: var(--s1); }
      .sw.s2, .bar.s2 { background: var(--s2); fill: var(--s2); }
      .sw.s3, .bar.s3 { background: var(--s3); fill: var(--s3); }
      .tiles { display: grid; grid-template-columns: repeat(auto-fit, minmax(220px, 1fr)); gap: 12px; margin-bottom: 14px; }
      .tile { background: var(--surface); border: 1px solid var(--border); border-radius: 12px; padding: 14px 16px; }
      .tlabel { font-size: 13px; color: var(--text2); }
      .tvalue { font-size: 34px; font-weight: 600; margin: 2px 0; }
      .tnote { font-size: 12px; color: var(--text2); }
      .grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(340px, 1fr)); gap: 12px; }
      .chart { margin: 0; background: var(--surface); border: 1px solid var(--border); border-radius: 12px; padding: 14px 14px 8px; }
      figcaption { display: flex; flex-direction: column; }
      .ctitle { font-weight: 600; font-size: 15px; }
      .csub { font-size: 12.5px; color: var(--text2); }
      .legend { display: flex; flex-wrap: wrap; gap: 4px 14px; font-size: 12.5px; color: var(--text2); margin: 8px 0 2px; }
      .key { white-space: nowrap; }
      svg { width: 100%; height: auto; display: block; overflow: visible; }
      svg text { font: 11px system-ui, -apple-system, "Segoe UI", sans-serif; fill: var(--text2); font-variant-numeric: tabular-nums; }
      svg .glabel { fill: var(--text); font-size: 11.5px; }
      svg .glabel.sub { fill: var(--text2); font-size: 10.5px; }
      svg .vlabel { fill: var(--text); font-size: 11px; font-weight: 600; }
      svg .grid { stroke: var(--grid); stroke-width: 1; }
      svg .axis { stroke: var(--axis); stroke-width: 1; }
      svg .ref { stroke: var(--text2); stroke-width: 1.5; }
      svg .vlabel { paint-order: stroke; stroke: var(--surface); stroke-width: 4px; stroke-linejoin: round; }
      .refkey { display: inline-block; width: 14px; height: 0; border-top: 1.5px solid var(--text2); margin-right: 7px; vertical-align: 3px; }
      .wide .chart { overflow-x: auto; }
      .wide .chart svg { min-width: 640px; }
      svg .whisker { stroke: var(--text2); stroke-width: 1.5; fill: none; }
      svg .hit { fill: transparent; outline: none; }
      svg .hit:hover, svg .hit:focus-visible { fill: var(--text); fill-opacity: 0.05; }
      .tablewrap { overflow-x: auto; margin-top: 14px; background: var(--surface); border: 1px solid var(--border); border-radius: 12px; }
      table { border-collapse: collapse; width: 100%; font-size: 13.5px; }
      th, td { padding: 7px 10px; text-align: left; border-bottom: 1px solid var(--grid); white-space: nowrap; }
      th { color: var(--text2); font-weight: 500; font-size: 12.5px; }
      tbody tr:last-child td { border-bottom: 0; }
      td.num { text-align: right; font-variant-numeric: tabular-nums; }
      table.small td { font-size: 12.5px; white-space: normal; }
      table.small td code { font-size: 11.5px; }
      .muted { color: var(--text2); }
      .bad { font-weight: 600; }
      .status { display: flex; gap: 10px; align-items: flex-start; background: var(--surface); border: 1px solid var(--border);
        border-left: 4px solid var(--serious); border-radius: 8px; padding: 10px 14px; margin: 16px 0; }
      .status .icon { color: var(--serious); font-size: 18px; line-height: 1.3; }
      .status ul { margin: 4px 0; padding-left: 18px; }
      .notes { color: var(--text2); font-size: 13px; }
      .method li { margin: 6px 0; color: var(--text); }
      #tip { position: fixed; z-index: 10; pointer-events: none; max-width: 320px; background: var(--text); color: var(--page);
        font-size: 12.5px; line-height: 1.4; padding: 6px 9px; border-radius: 6px; box-shadow: 0 2px 8px rgba(0,0,0,0.2); }
      @media (max-width: 480px) { .grid { grid-template-columns: 1fr; } h1 { font-size: 24px; } }
    CSS

    JS = <<~JS
      (function () {
        var tip = document.getElementById("tip");
        function show(text, x, y) {
          tip.textContent = text; tip.hidden = false;
          var w = tip.offsetWidth, h = tip.offsetHeight;
          var left = Math.min(x + 12, window.innerWidth - w - 8), top = y - h - 10;
          if (top < 8) top = y + 16;
          tip.style.left = Math.max(8, left) + "px"; tip.style.top = top + "px";
        }
        function hide() { tip.hidden = true; }
        document.querySelectorAll("[data-tip]").forEach(function (el) {
          el.addEventListener("pointermove", function (e) { show(el.dataset.tip, e.clientX, e.clientY); });
          el.addEventListener("pointerleave", hide);
          el.addEventListener("focus", function () {
            var r = el.getBoundingClientRect(); show(el.dataset.tip, r.left + r.width / 2, r.top);
          });
          el.addEventListener("blur", hide);
        });
        window.addEventListener("scroll", hide, { passive: true });
      })();
    JS
  end
end
