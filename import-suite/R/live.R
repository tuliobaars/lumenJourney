# Live page of a run started from the command line (or run_import_suite() in a console).
#
# The run's own R process serves a small web page on 127.0.0.1 (httpuv, which shiny already needs)
# and opens it in the browser. The page asks for the progress every second and for the results when
# they change, and updates itself in place: no reload, expanded rows, the chosen tab and the scroll
# position stay as they are. When the run ends the page shows the final results and stops asking.
# No login: the page is reachable from this computer only.
#
#   Rscript import-suite/run_suite.R                 # opens the live page
#   Rscript import-suite/run_suite.R --no-live       # console only
#   Rscript import-suite/run_suite.R --no-open       # serves it without opening a browser window (the address is printed)
#   Rscript import-suite/run_suite.R --port=7788     # a fixed port (default: a free one)

live_start <- function(run_dir, port = NULL, open = TRUE) {
  if (!requireNamespace("httpuv", quietly = TRUE)) {
    suite_log("Live page not available (the httpuv package is missing): follow the run here or with --gui")
    return(invisible(NULL))
  }
  L <- new.env()
  L$run_dir <- run_dir
  L$cache <- list()
  L$clients <- list()      # page id -> last request time
  L$final_to <- character(0)   # pages that received the final results
  port <- as.integer(port %||% tryCatch(httpuv::randomPort(host = "127.0.0.1"), error = function(e) sample(7000:7999, 1)))
  app <- list(call = function(req) live_handle(L, req))
  srv <- tryCatch(httpuv::startServer("127.0.0.1", port, app), error = function(e) e)
  if (inherits(srv, "error")) {
    suite_log("Live page not available (port ", port, ": ", conditionMessage(srv), "). Use another --port, or follow the run with --gui")
    return(invisible(NULL))
  }
  L$server <- srv
  L$url <- sprintf("http://127.0.0.1:%d/", port)
  options(lumen.suite.live = L)
  suite_log("Live page: ", L$url, " (updates by itself; this computer only)")
  if (isTRUE(open)) {
    ok <- tryCatch({ utils::browseURL(L$url); TRUE }, error = function(e) FALSE, warning = function(w) FALSE)
    if (!ok) suite_log("Could not open a browser window: open ", L$url, " yourself")
  }
  invisible(L)
}

# Let the live page's requests through (called while the run waits for its workers). Sleeps `secs`
# when there is no live page.
live_service <- function(secs = 0) {
  L <- getOption("lumen.suite.live")
  if (is.null(L) || is.null(L$server)) {
    if (secs > 0) Sys.sleep(secs)
    return(invisible())
  }
  t_end <- Sys.time() + secs
  repeat {
    left <- as.numeric(difftime(t_end, Sys.time(), units = "secs"))
    tryCatch(later::run_now(max(0, min(left, 0.1))), error = function(e) NULL)
    if (left <= 0.1) break
  }
  invisible()
}

# At the end of the run: give an open page the time to fetch the final results (a few seconds at
# most), then stop serving. The page keeps what it shows.
live_stop <- function(wait = 6) {
  L <- getOption("lumen.suite.live")
  if (is.null(L) || is.null(L$server)) return(invisible())
  # every page that asked in the last 15 s (one per browser tab) gets the final results
  pending <- function() {
    recent <- names(Filter(function(t) as.numeric(difftime(Sys.time(), t, units = "secs")) < 15, L$clients))
    setdiff(recent, L$final_to)
  }
  live_debug(L, "stop: pages", length(L$clients), "waiting for", length(pending()))
  s <- read_json_safe(file.path(L$run_dir, "status.json"))
  ended <- isTRUE(s$phase %in% c("done", "stopped", "failed"))   # not after an interruption (Ctrl-C): stop at once
  if (ended && length(L$clients)) {
    t0 <- Sys.time()
    while (length(pending()) && as.numeric(difftime(Sys.time(), t0, units = "secs")) < wait) live_service(0.2)
    live_service(0.3)
  }
  try(httpuv::stopServer(L$server), silent = TRUE)
  L$server <- NULL
  options(lumen.suite.live = NULL)
  invisible()
}

live_response <- function(body, type = "application/json; charset=utf-8", status = 200L) {
  list(status = status, headers = list(`Content-Type` = type, `Cache-Control` = "no-store"), body = enc2utf8(body))
}

query_param <- function(q, key) {
  q <- q %||% ""
  m <- regmatches(q, regexpr(paste0("(^|[?&])", key, "=[^&]*"), q))
  if (!length(m)) return("")
  utils::URLdecode(sub("^.*?=", "", m))
}

live_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))

live_debug <- function(L, ...) {
  if (nzchar(Sys.getenv("LUMEN_SUITE_LIVE_DEBUG"))) cat(format(Sys.time(), "%H:%M:%OS3"), ..., "\n", file = file.path(L$run_dir, "live-debug.log"), append = TRUE)
}

live_handle <- function(L, req) {
  path <- req$PATH_INFO %||% "/"
  live_debug(L, "request", path)
  res <- tryCatch({
    if (path %in% c("/", "/index.html")) {
      live_response(live_page_html(L), "text/html; charset=utf-8")
    } else if (path == "/api/live") {
      # the progress card and the results together (the page updates both at once)
      have <- query_param(req$QUERY_STRING, "have")
      page <- query_param(req$QUERY_STRING, "page")
      if (nzchar(page)) L$clients[[page]] <- Sys.time()
      p <- live_progress(L)
      r <- live_results(L)
      final <- isTRUE(p$ended) && isTRUE(r$final)
      if (final && nzchar(page)) L$final_to <- union(L$final_to, page)
      live_debug(L, "page", page, "final", final)
      live_response(live_json(list(progress = p$html, phase = p$phase, ended = p$ended, final = final, version = r$version %||% "",
                                   results = if (!is.null(r) && !identical(have, r$version)) r$html)))
    } else if (path == "/report.md" && file.exists(file.path(L$run_dir, "report.md"))) {
      live_response(paste(readLines(file.path(L$run_dir, "report.md"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"), "text/plain; charset=utf-8")
    } else if (path == "/findings.csv" && file.exists(file.path(L$run_dir, "findings.csv"))) {
      live_response(paste(readLines(file.path(L$run_dir, "findings.csv"), warn = FALSE, encoding = "UTF-8"), collapse = "\n"), "text/csv; charset=utf-8")
    } else {
      live_response("not found", "text/plain", 404L)
    }
  }, error = function(e) live_response(live_json(list(error = conditionMessage(e))), status = 500L))
  res
}

# The progress card, rendered once per change of status.json (written at most twice a second),
# whatever the number of pages open
live_progress <- function(L) {
  sf <- file.path(L$run_dir, "status.json")
  key <- paste(as.numeric(file.mtime(sf)), file.size(sf))
  if (!identical(L$progress_key, key)) {
    s <- read_json_safe(sf)
    if (!is.null(s)) {
      L$progress_key <- key
      L$progress <- list(phase = s$phase, ended = isTRUE(s$phase %in% c("done", "stopped", "failed")), html = as.character(progress_ui(s, L$run_dir)))
    }
  }
  L$progress %||% list(phase = "starting", ended = FALSE, html = "<div class=\"progress-card\"><span class=\"big\">Starting\u2026</span></div>")
}

# The results fragment, rendered again only when the state or a study's status changed
live_results <- function(L) {
  sf <- file.path(L$run_dir, "state.rds")
  if (!file.exists(sf)) return(NULL)
  mt <- as.numeric(file.mtime(sf))
  if (!identical(L$cache$mtime, mt)) {
    st <- read_rds_safe(sf)
    if (is.null(st)) return(L$cache$res)
    L$cache$state <- st
    L$cache$mtime <- mt
  }
  st <- L$cache$state
  s <- read_json_safe(file.path(L$run_dir, "status.json"))
  live <- if (!is.null(s$studies)) stats::setNames(lapply(s$studies, `[[`, "status"), vapply(s$studies, function(x) x$study_id %||% "", ""))
  ended <- isTRUE(s$phase %in% c("done", "stopped", "failed")) || !is.null(st$finished)
  version <- paste(mt, paste(unlist(live), collapse = ","), ended, sep = "|")
  if (!identical(L$cache$version, version)) {
    L$cache$version <- version
    L$cache$res <- list(version = version, final = ended && !is.null(st$finished), html = results_html(st, live = live, ended = ended))
  }
  L$cache$res
}

live_page_html <- function(L) {
  run_id <- basename(L$run_dir)
  user <- Sys.getenv("USER", Sys.getenv("USERNAME", ""))
  paste0(
    "<!DOCTYPE html>\n<html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    "<title>Lumen import tests \u2014 ", h_esc(run_id), "</title><style>", results_css(), dashboard_css(),
    " .live-note { color: #6c757d; font-size: 13px; margin: 4px 0 0; } .live-note.off { color: #842029; } .live-note a { color: #1f4e9e; }",
    " .live-dot { display: inline-block; width: 8px; height: 8px; border-radius: 50%; background: #2e7d32; margin-right: 6px; vertical-align: 1px; animation: pulse 1.2s ease-in-out infinite alternate; }",
    " .live-note.ended .live-dot, .live-note.off .live-dot { animation: none; background: #adb5bd; }",
    "</style></head><body><div class=\"dash lit\">",
    "<div class=\"top\"><div><h1>Lumen import tests</h1>",
    "<p class=\"lit-sub\">", h_esc(paste(c(if (nzchar(user)) user, format(Sys.Date()), paste("run", run_id)), collapse = " \u00b7 ")), "</p>",
    "<p class=\"lit-sub\">SAS and parquet study files through the story: HTML, Quarto and Shiny. Passive: nothing is corrected.</p>",
    "<p id=\"live-note\" class=\"live-note\"><span class=\"live-dot\"></span>Live: this page updates by itself.</p></div></div>",
    "<div id=\"live-progress\"></div><div id=\"live-results\"></div></div>",
    "<script>", results_js(), "</script>",
    "<script>", live_js(normalizePath(L$run_dir, winslash = "/", mustWork = FALSE)), "</script></body></html>\n"
  )
}

live_js <- function(run_dir) {
  paste0("var LIVE_RUN_DIR = ", jsonlite::toJSON(run_dir, auto_unbox = TRUE), ";\n", "
(function () {
  var page = Math.random().toString(36).slice(2, 10);
  var version = '', finalShown = false, misses = 0, lastProgress = '';
  var note = document.getElementById('live-note');
  var prog = document.getElementById('live-progress');
  var res = document.getElementById('live-results');
  function setNote(cls, html) { note.className = 'live-note ' + cls; note.innerHTML = '<span class=\"live-dot\"></span>' + html; }
  function getJSON(url) {
    return fetch(url, { cache: 'no-store' }).then(function (r) { if (!r.ok) throw new Error('HTTP ' + r.status); return r.json(); });
  }
  function swapResults(html) {
    var x = window.scrollX, y = window.scrollY;
    res.innerHTML = html;
    if (window.litInit) window.litInit();
    window.scrollTo(x, y);
  }
  function tick() {
    getJSON('api/live?page=' + page + '&have=' + encodeURIComponent(version)).then(function (d) {
      misses = 0;
      if (d.progress !== lastProgress) { prog.innerHTML = d.progress; lastProgress = d.progress; }
      if (d.results != null) { swapResults(d.results); version = d.version; }
      if (d.final) {
        finalShown = true;
        setNote('ended', 'The run has ended: these are its final results (this page no longer updates). The report is in <code>' +
          LIVE_RUN_DIR.replace(/&/g, '&amp;').replace(/</g, '&lt;') + '</code> (report.html, report.md, findings.csv).');
        return;
      }
      setNote('', 'Live: this page updates by itself.');
      setTimeout(tick, 1000);
    }).catch(function () {
      misses++;
      if (finalShown) return;
      if (misses >= 4) setNote('off', 'The run is not answering: it is busy (this page carries on when it answers) or it has stopped. The report is in <code>' +
        LIVE_RUN_DIR.replace(/&/g, '&amp;').replace(/</g, '&lt;') + '</code>.');
      setTimeout(tick, misses > 30 ? 5000 : 1500);
    });
  }
  tick();
})();
")
}
