# PASS / FAIL results page (report.html, and the results panel of the dashboard).
# Styled after a QC summary page: title, summary line, tabs, one row per test
# with an expandable detail ("No issues were found!") and a PASS / FAIL badge.

h_esc <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

badge <- function(status) {
  cls <- switch(status, PASS = "pass", FAIL = "fail", ERROR = "error", RUNNING = "run", QUEUED = "queued", SKIP = "skip", `N/A` = "na", "na")
  sprintf("<span class=\"lit-badge %s\">%s</span>", cls, h_esc(status))
}

results_css <- function() {
  "
.lit { font-family: 'Open Sans', 'Segoe UI', system-ui, -apple-system, Helvetica, Arial, sans-serif; color: #212529; font-size: 15px; line-height: 1.45; }
.lit h1 { font-weight: 300; font-size: 34px; margin: 0 0 4px; letter-spacing: -0.3px; }
.lit h2 { font-weight: 300; font-size: 28px; margin: 28px 0 4px; }
.lit .lit-sub { color: #6c757d; margin: 2px 0; }
.lit .lit-path { color: #6c757d; font-size: 15px; margin: 4px 0 14px; word-break: break-word; }
.lit .lit-tabs { display: flex; gap: 4px; border-bottom: 1px solid #dee2e6; margin: 18px 0 14px; flex-wrap: wrap; }
.lit .lit-tab { background: none; border: 1px solid transparent; border-bottom: none; padding: 8px 16px; font: inherit; color: #212529; cursor: pointer; border-radius: 6px 6px 0 0; }
.lit .lit-tab.on { border-color: #dee2e6; background: #fff; margin-bottom: -1px; font-weight: 600; }
.lit .lit-tab:not(.on) { color: #6c757d; }
.lit .lit-panel { display: none; }
.lit .lit-panel.on { display: block; }
.lit .lit-badge { display: inline-block; min-width: 52px; text-align: center; font-weight: 800; font-size: 13px; letter-spacing: .4px; color: #fff; padding: 2px 7px; border-radius: 3px; border: 2px solid transparent; text-transform: uppercase; }
.lit .lit-badge.pass { background: #2e7d32; border-color: #1b5e20; }
.lit .lit-badge.fail { background: #d32f2f; border-color: #b71c1c; }
.lit .lit-badge.error { background: #6a1b9a; border-color: #4a148c; }
.lit .lit-badge.run { background: #1565c0; border-color: #0d47a1; }
.lit .lit-badge.queued { background: #adb5bd; border-color: #9aa2a9; }
.lit .lit-badge.na { background: #e9ecef; border-color: #dee2e6; color: #6c757d; }
.lit .lit-badge.skip { background: #fff; border-color: #adb5bd; color: #6c757d; }
.lit table { border-collapse: collapse; width: 100%; }
.lit th { text-align: left; font-weight: 700; padding: 8px 10px; border-bottom: 2px solid #dee2e6; white-space: nowrap; }
.lit td { padding: 6px 10px; vertical-align: top; border-bottom: 1px solid #f1f3f5; }
.lit td.st, .lit th.st { text-align: right; width: 90px; }
.lit td.num, .lit th.num { text-align: right; white-space: nowrap; color: #495057; }
.lit details > summary { cursor: pointer; list-style: none; color: #1f4e9e; }
.lit details > summary::-webkit-details-marker { display: none; }
.lit details > summary::before { content: '\\25B6'; color: #0b2a6f; font-size: 12px; display: inline-block; width: 18px; transition: transform .15s; }
.lit details[open] > summary::before { transform: rotate(90deg); }
.lit pre.lit-detail { font-family: 'SFMono-Regular', Menlo, Consolas, 'Liberation Mono', monospace; font-size: 13px; white-space: pre-wrap; margin: 6px 0 8px 18px; color: #343a40; }
.lit .lit-study { border-bottom: 1px solid #e9ecef; }
.lit .lit-study > summary { display: flex; gap: 12px; align-items: center; padding: 9px 4px; color: #212529; }
.lit .lit-study > summary .sid { color: #1f4e9e; font-weight: 600; width: 86px; flex: none; }
.lit .lit-study > summary .name { flex: 1; min-width: 0; }
.lit .lit-study > summary .meta { color: #6c757d; font-size: 13px; text-align: right; }
.lit .lit-study > summary .lit-badge { flex: none; }
.lit .lit-study-body { padding: 4px 8px 16px 22px; }
.lit .lit-study-body .spec { color: #6c757d; font-size: 13px; margin: 0 0 8px; }
.lit .lit-fmt { font-weight: 600; color: #495057; background: #f8f9fa; }
.lit .lit-notes { color: #8a6d3b; font-size: 12.5px; margin-left: 6px; }
.lit .lit-filter { margin: 0 0 10px; display: flex; gap: 6px; align-items: center; color: #6c757d; font-size: 13px; }
.lit .lit-filter button { border: 1px solid #ced4da; background: #fff; border-radius: 14px; padding: 3px 12px; font: inherit; cursor: pointer; }
.lit .lit-filter button.on { background: #212529; color: #fff; border-color: #212529; }
.lit .lit-kpis { display: flex; gap: 26px; flex-wrap: wrap; margin: 8px 0 6px; }
.lit .lit-kpi b { display: block; font-size: 26px; font-weight: 300; }
.lit .lit-kpi span { color: #6c757d; font-size: 13px; }
.lit .lit-muted { color: #6c757d; }
"
}

results_js <- function() {
  "
(function () {
  function init(root) {
    if (!root || root.__litInit) return; root.__litInit = true;
    var key = 'lit-tab-' + (root.getAttribute('data-run') || '');
    function show(id) {
      root.querySelectorAll('.lit-tab').forEach(function (b) { b.classList.toggle('on', b.getAttribute('data-tab') === id); });
      root.querySelectorAll('.lit-panel').forEach(function (p) { p.classList.toggle('on', p.id === id); });
      try { sessionStorage.setItem(key, id); } catch (e) {}
    }
    root.querySelectorAll('.lit-tab').forEach(function (b) { b.addEventListener('click', function () { show(b.getAttribute('data-tab')); }); });
    var saved = null; try { saved = sessionStorage.getItem(key); } catch (e) {}
    if (saved && root.querySelector('#' + saved)) show(saved);
    var fkey = 'lit-filter-' + (root.getAttribute('data-run') || '');
    function filter(f) {
      root.querySelectorAll('.lit-filter button').forEach(function (x) { x.classList.toggle('on', x.getAttribute('data-filter') === f); });
      root.querySelectorAll('.lit-study').forEach(function (s) { s.style.display = (f === 'all' || s.getAttribute('data-status') === f) ? '' : 'none'; });
      try { sessionStorage.setItem(fkey, f); } catch (e) {}
    }
    root.querySelectorAll('.lit-filter button').forEach(function (b) {
      b.addEventListener('click', function () { filter(b.getAttribute('data-filter')); });
    });
    var savedFilter = null; try { savedFilter = sessionStorage.getItem(fkey); } catch (e) {}
    if (savedFilter && savedFilter !== 'all') filter(savedFilter);
    // keep expanded rows open across live updates
    var okey = 'lit-open-' + (root.getAttribute('data-run') || '');
    var open = {}; try { open = JSON.parse(sessionStorage.getItem(okey) || '{}'); } catch (e) {}
    root.querySelectorAll('details[data-id]').forEach(function (d) {
      if (open[d.getAttribute('data-id')]) d.open = true;
      d.addEventListener('toggle', function () { open[d.getAttribute('data-id')] = d.open; try { sessionStorage.setItem(okey, JSON.stringify(open)); } catch (e) {} });
    });
  }
  window.litInit = function () { document.querySelectorAll('.lit[data-run]').forEach(init); };
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', window.litInit); else window.litInit();
})();
"
}

detail_text <- function(problems, notes) {
  p <- unlist(problems); n <- unlist(notes)
  if (!length(p) && !length(n)) return("No issues were found!")
  paste(c(if (length(p)) p, if (length(n)) c(if (length(p)) "", "Notes (do not fail the test):", paste(" ", n))), collapse = "\n")
}

test_rows_html <- function(tt, fmt, sid) {
  st <- tt$status
  det <- ifelse(st == "SKIP", "The quick profile runs this check on one study per format (see Run details); --profile=full runs it on every study.",
         ifelse(st == "N/A", "Does not apply to this study (no such data or output).",
                mapply(detail_text, tt$problems, tt$notes, USE.NAMES = FALSE)))
  notes <- ifelse(tt$n_notes > 0, sprintf("<span class=\"lit-notes\">%d note%s</span>", tt$n_notes, ifelse(tt$n_notes > 1, "s", "")), "")
  summary_txt <- ifelse(st == "N/A", "not applicable", ifelse(st == "SKIP", "not run in this profile",
                 ifelse(tt$n_problems > 0, sprintf("%d issue%s", tt$n_problems, ifelse(tt$n_problems > 1, "s", "")), "details")))
  secs <- ifelse(is.na(tt$seconds), "", vapply(tt$seconds, fmt_secs, ""))
  badges <- vapply(st, badge, "")
  sprintf("<tr><td>%s</td><td>%s</td><td><details data-id=\"%s\"><summary>%s%s</summary><pre class=\"lit-detail\">%s</pre></details></td><td class=\"num\">%s</td><td class=\"st\">%s</td></tr>",
          h_esc(tt$test), h_esc(fmt), h_esc(paste(sid, fmt, tt$test_id)), h_esc(summary_txt), notes, h_esc(det), h_esc(secs), badges)
}

study_html <- function(i, sid, st, spec, status, fail_on, ended = FALSE) {
  tt <- if (isTRUE(st$done)) study_tests(st, fail_on)
  verdict <- tt$verdict %||% status
  meta <- paste(c(spec$therapeutic_area, if (!is.null(spec$phase)) paste("phase", spec$phase),
                  if (!is.null(st$N)) sprintf("%s participants", fmt_int(st$N)),
                  if (!is.null(tt)) sprintf("%d/%d tests passed", tt$n_pass, tt$n_tests),
                  if (!is.null(st$seconds) && !is.na(st$seconds)) fmt_secs(st$seconds)), collapse = " \u00b7 ")
  body <- if (is.null(tt)) {
    sprintf("<p class=\"lit-muted\">%s</p>", if (verdict == "RUNNING") "Running\u2026" else if (ended) "Not run: the run ended before this study (see the run's messages above)." else "Waiting for a worker.")
  } else {
    rows <- character(0)
    for (fmt in names(tt$formats)) rows <- c(rows, test_rows_html(tt$formats[[fmt]], fmt, sid))
    if (!is.null(tt$cross)) rows <- c(rows, test_rows_html(tt$cross, "sas7bdat vs parquet", sid))
    harness <- if (length(tt$harness)) sprintf("<p class=\"lit-muted\">Test harness: %s</p>", h_esc(paste(tt$harness, collapse = " | "))) else ""
    spec_line <- sprintf("%s \u00b7 %s \u00b7 %s, %s \u00b7 %s arms (%s) \u00b7 primary endpoint: %s (%s) \u00b7 datasets: %s",
                         h_esc(spec$indication), h_esc(spec$design), h_esc(spec$blinding), h_esc(spec$control_type), spec$n_arms,
                         h_esc(spec$allocation_ratio), h_esc(spec$primary_endpoint), h_esc(spec$primary_dataset), h_esc(gsub(";", ", ", spec$datasets_used)))
    paste0("<p class=\"spec\">", spec_line, "</p>", harness,
           "<table><thead><tr><th>Test</th><th>Files</th><th>Result</th><th class=\"num\">Time</th><th class=\"st\">Status</th></tr></thead><tbody>",
           paste(rows, collapse = ""), "</tbody></table>")
  }
  sprintf("<details class=\"lit-study\" data-status=\"%s\" data-id=\"study-%s\"><summary><span class=\"sid\">%s</span><span class=\"name\">%s</span><span class=\"meta\">%s</span>%s</summary><div class=\"lit-study-body\">%s</div></details>",
          verdict, h_esc(sid), h_esc(sid), h_esc(spec$study_name %||% spec$based_on %||% ""), h_esc(meta), badge(verdict), body)
}

tests_tab_html <- function(state, fail_on) {
  tc <- test_catalog()
  agg <- list()
  for (sid in names(state$studies)) {
    st <- state$studies[[sid]]
    if (!isTRUE(st$done)) next
    tt <- study_tests(st, fail_on)
    all <- do.call(rbind, c(lapply(names(tt$formats), function(f) cbind(tt$formats[[f]], fmt = f)), if (!is.null(tt$cross)) list(cbind(tt$cross, fmt = "both"))))
    if (is.null(all)) next
    all$study <- sid
    agg[[sid]] <- all
  }
  if (!length(agg)) return("<p class=\"lit-muted\">No study finished yet.</p>")
  a <- do.call(rbind, agg)
  ids <- c(tc$id, "cross-format")
  labels <- c(tc$label, "Same story from SAS and parquet files")
  rows <- vapply(seq_along(ids), function(k) {
    g <- a[a$test_id == ids[k], , drop = FALSE]
    if (!nrow(g)) return("")
    fails <- g[g$status == "FAIL", , drop = FALSE]
    det <- if (nrow(fails)) paste(sprintf("%s (%s): %s", fails$study, fails$fmt, vapply(fails$problems, function(p) unlist(p)[1] %||% "", "")), collapse = "\n") else "No issues were found!"
    status <- if (nrow(fails)) "FAIL" else if (all(g$status %in% c("N/A", "SKIP"))) "N/A" else "PASS"
    sprintf("<tr><td>%s</td><td class=\"num\">%d</td><td class=\"num\">%d</td><td class=\"num\">%d</td><td class=\"num\">%d</td><td><details data-id=\"test-%s\"><summary>%s</summary><pre class=\"lit-detail\">%s</pre></details></td><td class=\"st\">%s</td></tr>",
            h_esc(labels[k]), sum(g$status == "PASS"), sum(g$status == "FAIL"), sum(g$status == "SKIP"), sum(g$status == "N/A"), ids[k],
            if (nrow(fails)) sprintf("%d failing", nrow(fails)) else "details", h_esc(det), badge(status))
  }, "")
  paste0("<table><thead><tr><th>Test</th><th class=\"num\">Pass</th><th class=\"num\">Fail</th><th class=\"num\">Skipped</th><th class=\"num\">N/A</th><th>Failures</th><th class=\"st\">Status</th></tr></thead><tbody>",
         paste(rows, collapse = ""), "</tbody></table>")
}

findings_tab_html <- function(state) {
  f <- all_findings(state)
  f <- f[f$severity %in% severities(), , drop = FALSE]
  if (!nrow(f)) return("<p class=\"lit-muted\">No findings yet.</p>")
  key <- paste(f$severity, f$code)
  agg <- do.call(rbind, lapply(split(f, key), function(g) data.frame(severity = g$severity[1], code = g$code[1], studies = length(unique(g$study_id)),
                                                                   n = nrow(g), example = paste0(g$message[1], if (!is.na(g$detail[1])) paste0(" \u2014 ", g$detail[1]) else ""),
                                                                   list = paste(unique(g$study_id), collapse = ", "), stringsAsFactors = FALSE)))
  agg <- agg[order(match(agg$severity, severities()), -agg$studies), ]
  ref <- check_reference()
  rows <- vapply(seq_len(nrow(agg)), function(k) {
    r <- agg[k, ]
    where <- ref$where[match(r$code, ref$code)]
    sprintf("<tr><td>%s</td><td><code>%s</code></td><td class=\"num\">%d</td><td class=\"num\">%d</td><td><details data-id=\"f-%s\"><summary>%s</summary><pre class=\"lit-detail\">Studies: %s%s</pre></details></td></tr>",
            h_esc(r$severity), h_esc(r$code), r$studies, r$n, h_esc(r$code), h_esc(r$example), h_esc(r$list),
            if (!is.na(where)) h_esc(paste0("\nWhere to look in lumen: ", where)) else "")
  }, "")
  paste0("<table><thead><tr><th>Severity</th><th>Code</th><th class=\"num\">Studies</th><th class=\"num\">Times</th><th>Example</th></tr></thead><tbody>",
         paste(rows, collapse = ""), "</tbody></table>")
}

#' The results (tabs) as an HTML fragment
results_html <- function(state, live = NULL, ended = NULL) {
  ended <- ended %||% (!is.null(state$finished) || identical(state$phase, "failed"))
  cfg <- state$config
  fail_on <- cfg$fail_on %||% "warning"
  draw <- state$draw
  st_status <- function(i) {
    sid <- draw$study_id[i]
    if (isTRUE(state$studies[[sid]]$done)) study_tests(state$studies[[sid]], fail_on)$verdict
    else if (!is.null(live)) live[[sid]] %||% "QUEUED" else "QUEUED"
  }
  statuses <- vapply(seq_len(nrow(draw)), st_status, "")
  specs <- lapply(seq_len(nrow(draw)), function(i) state$studies[[draw$study_id[i]]]$spec %||% as.list(draw[i, , drop = FALSE]))
  statuses[statuses == "QUEUED" & ended] <- "NOT RUN"
  studies <- vapply(seq_len(nrow(draw)), function(i) study_html(i, draw$study_id[i], state$studies[[draw$study_id[i]]] %||% list(), specs[[i]], statuses[i], fail_on, ended), "")
  n <- function(s) sum(statuses == s)
  kpis <- sprintf("<div class=\"lit-kpis\"><div class=\"lit-kpi\"><b>%d</b><span>studies</span></div><div class=\"lit-kpi\"><b style=\"color:#2e7d32\">%d</b><span>passed</span></div><div class=\"lit-kpi\"><b style=\"color:#d32f2f\">%d</b><span>failed</span></div><div class=\"lit-kpi\"><b>%d</b><span>running, waiting or not run</span></div></div>",
                  length(statuses), n("PASS"), n("FAIL") + n("ERROR"), n("RUNNING") + n("QUEUED") + n("NOT RUN"))
  filter <- "<div class=\"lit-filter\">Show <button class=\"on\" data-filter=\"all\">All</button><button data-filter=\"FAIL\">Failed</button><button data-filter=\"PASS\">Passed</button><button data-filter=\"RUNNING\">Running</button><button data-filter=\"ERROR\">Could not test</button></div>"
  env <- state$env %||% list()
  details <- paste0(
    "<table><tbody>",
    paste(sprintf("<tr><th>%s</th><td>%s</td></tr>", c("Run", "Started", "Finished", "Draw", "Formats", "Outputs", "Profile", "A test fails on", "lumen", "R and packages", "Quarto", "Browser checks", "Password lock"),
                  h_esc(c(state$run_id, format(state$started, "%Y-%m-%d %H:%M:%S"), if (!is.null(state$finished)) format(state$finished, "%Y-%m-%d %H:%M:%S") else "\u2013",
                          state$draw_note %||% "", state$format_note %||% "", toString(cfg$outputs),
                          sprintf("%s: %s participants at most, %s workers, Quarto render: %s, live Shiny app: %s, browser check: %s", cfg$profile %||% "?",
                                  fmt_int(cfg$max_patients %||% NA), cfg$workers %||% "?", cfg$quarto_cli %||% "?", cfg$shiny_live %||% "?", cfg$probe_mode %||% "?"),
                          paste(fail_severities(fail_on), collapse = " or "), env$lumen_note %||% "", paste(env$r %||% "", env$pkg_note %||% ""),
                          env$quarto_note %||% "", env$browser_note %||% "", env$lock_note %||% "\u2013"))), collapse = ""),
    "</tbody></table>",
    if (length(state$harness)) paste0("<h3>Coverage notes (test harness)</h3><ul>", paste(sprintf("<li>%s</li>", h_esc(state$harness)), collapse = ""), "</ul>") else "")
  paste0(
    sprintf("<div class=\"lit\" data-run=\"%s\">", h_esc(state$run_id)),
    "<h2>Summary</h2>",
    sprintf("<p class=\"lit-path\">%s \u00b7 %s \u00b7 outputs: %s \u00b7 profile %s</p>", h_esc(state$draw_note %||% ""), h_esc(state$format_note %||% ""),
            h_esc(toString(cfg$outputs)), h_esc(cfg$profile %||% "")),
    kpis,
    "<div class=\"lit-tabs\"><button class=\"lit-tab on\" data-tab=\"lit-studies\">Studies</button><button class=\"lit-tab\" data-tab=\"lit-tests\">Tests</button>",
    "<button class=\"lit-tab\" data-tab=\"lit-findings\">Findings</button><button class=\"lit-tab\" data-tab=\"lit-run\">Run details</button></div>",
    "<div class=\"lit-panel on\" id=\"lit-studies\">", filter, paste(studies, collapse = ""), "</div>",
    "<div class=\"lit-panel\" id=\"lit-tests\">", tests_tab_html(state, fail_on), "</div>",
    "<div class=\"lit-panel\" id=\"lit-findings\">", findings_tab_html(state), "</div>",
    "<div class=\"lit-panel\" id=\"lit-run\">", details, "</div>",
    "</div>"
  )
}

render_report_html <- function(state) {
  title <- "Lumen import stress test"
  paste0(
    "<!DOCTYPE html>\n<html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    "<title>", h_esc(paste(title, state$run_id)), "</title><style>body{margin:0;background:#fff}.lit-wrap{max-width:1180px;margin:0 auto;padding:34px 28px 60px}",
    results_css(), "</style></head><body><div class=\"lit-wrap lit\">",
    "<h1>", h_esc(title), " \u2014 run ", h_esc(state$run_id), "</h1>",
    "<p class=\"lit-sub\">", h_esc(format(state$started, "%Y-%m-%d")), if (!is.null(state$finished)) paste0(" \u00b7 finished in ", h_esc(fmt_secs(as.numeric(difftime(state$finished, state$started, units = "secs"))))) else " \u00b7 in progress",
    "</p><p class=\"lit-sub\">Passive run: the suite generates each study's data, runs the story outputs on it and records what happens; nothing in lumen or the data is corrected.</p></div>",
    "<div class=\"lit-wrap\" style=\"padding-top:0\">", results_html(state), "</div>",
    "<script>", results_js(), "</script></body></html>\n"
  )
}
