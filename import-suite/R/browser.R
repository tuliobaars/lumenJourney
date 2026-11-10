# Browser checks: load a story page in headless Chrome/Chromium and run the
# in-page probe (browser/run.js). Three interchangeable drivers:
#   chromote    R package 'chromote' + Chrome           (full: probe, upload, folder)
#   playwright  python3 + 'playwright'                  (full: probe, upload, folder)
#   chrome      a Chrome/Chromium binary only            (probe of HTML files; no uploads)
# `backend = "auto"` picks the first available in that order.

suite_dir <- function() getOption("lumen.suite.dir", ".")

browser_asset <- function(name) {
  paste(readLines(file.path(suite_dir(), "browser", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

find_chrome <- function(chrome = NULL) {
  cands <- c(chrome, Sys.getenv("LUMEN_SUITE_CHROME"), Sys.getenv("CHROMOTE_CHROME"),
             unname(Sys.which(c("google-chrome", "google-chrome-stable", "chromium", "chromium-browser", "chrome", "msedge"))),
             "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
             "/Applications/Chromium.app/Contents/MacOS/Chromium",
             "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge",
             "C:/Program Files/Google/Chrome/Application/chrome.exe",
             "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
             "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe")
  cands <- cands[nzchar(cands)]
  hit <- cands[file.exists(cands)]
  if (length(hit)) normalizePath(hit[1], winslash = "/") else NULL
}

find_python_playwright <- function(python = NULL) {
  cands <- unique(c(python, Sys.getenv("LUMEN_SUITE_PYTHON"), unname(Sys.which(c("python3", "python")))))
  cands <- cands[nzchar(cands)]
  # macOS: /usr/bin/python3 is a stub that opens the "install developer tools" dialog when they are missing
  if (identical(os_name(), "macOS") && !dir.exists("/Library/Developer/CommandLineTools") && !dir.exists("/Applications/Xcode.app")) {
    cands <- setdiff(cands, "/usr/bin/python3")
  }
  for (p in cands) {
    ok <- tryCatch(suppressWarnings(system2(p, c("-c", shQuote("import playwright")), stdout = FALSE, stderr = FALSE)) == 0,
                   error = function(e) FALSE)
    if (isTRUE(ok)) return(p)
  }
  NULL
}

browser_default_args <- function() {
  # Chrome's sandbox usually cannot start inside containers / CI runners
  if (.Platform$OS.type == "unix" && Sys.info()[["sysname"]] == "Linux") c("--no-sandbox", "--disable-dev-shm-usage") else character(0)
}

#' Pick the browser driver
detect_browser <- function(backend = "auto", chrome = NULL, python = NULL) {
  backend <- match.arg(backend, c("auto", "chromote", "playwright", "chrome", "none"))
  chrome_path <- find_chrome(chrome)
  out <- function(b, note = NULL) list(backend = b, chrome = chrome_path, python = if (b == "playwright") find_python_playwright(python), note = note)
  if (backend == "none") return(out("none", "browser checks switched off"))
  try_chromote <- function() has_pkg("chromote") && !is.null(tryCatch(chromote::find_chrome(), error = function(e) chrome_path))
  if (backend %in% c("auto", "chromote") && try_chromote()) return(out("chromote"))
  if (backend == "chromote") return(out("none", "chromote requested but the 'chromote' package or Chrome is missing"))
  if (backend %in% c("auto", "playwright") && !is.null(find_python_playwright(python))) return(out("playwright"))
  if (backend == "playwright") return(out("none", "playwright requested but python3 with the 'playwright' module was not found"))
  if (backend %in% c("auto", "chrome") && !is.null(chrome_path)) return(out("chrome", "plain headless Chrome only: partial probe of the HTML and Quarto pages (fewer views draw than with chromote or playwright; no Shiny page, upload or folder checks)"))
  out("none", "no browser driver found (install the R package 'chromote' with Google Chrome, or python3 + playwright)")
}

file_url <- function(path) {
  p <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (!startsWith(p, "/")) p <- paste0("/", p)
  paste0("file://", utils::URLencode(p))
}

probe_opts <- function(mode = c("full", "quick", "load", "scroll")) {
  mode <- match.arg(mode)
  # quick: one scroll, no decorative animations (prefers-reduced-motion), to keep the check short
  list(interact = switch(mode, full = TRUE, quick = TRUE, load = FALSE, scroll = "scroll"), rescroll = mode == "full",
       reduced_motion = mode != "full", readyTimeout = 60000)
}

# ---- persistent browser client (one per worker) ------------------------------------------------------------

#' Start a browser client: Playwright keeps one Chromium open for all probes of the worker
browser_client_start <- function(browser, workdir = tempdir()) {
  bc <- new.env(parent = emptyenv())
  bc$backend <- browser$backend %||% "none"
  bc$browser <- browser
  bc$workdir <- workdir
  bc$n <- 0L
  if (bc$backend == "playwright") bc_playwright_start(bc, wait = FALSE)
  bc
}

bc_playwright_start <- function(bc, wait = TRUE) {
  cfg <- list(chromium = bc$browser$chrome, args = browser_default_args(), init_js = browser_asset("init.js"), run_js = browser_asset("run.js"))
  bc$cfg_file <- tempfile("probe-cfg-", tmpdir = bc$workdir, fileext = ".json")
  writeLines(jsonlite::toJSON(cfg, auto_unbox = TRUE, null = "null"), bc$cfg_file, useBytes = TRUE)
  bc$log <- tempfile("probe-server-", tmpdir = bc$workdir, fileext = ".log")
  bc$proc <- processx::process$new(bc$browser$python, c(file.path(suite_dir(), "browser", "probe_server.py"), bc$cfg_file),
                                   stdin = "|", stdout = "|", stderr = bc$log, cleanup = TRUE, cleanup_tree = TRUE, supervise = TRUE)
  bc$ready <- FALSE
  if (wait) bc_playwright_wait(bc)
  invisible(bc)
}

# the browser starts in the background; the first probe waits for it
bc_playwright_wait <- function(bc) {
  if (isTRUE(bc$ready) || is.null(bc$proc)) return(invisible(bc))
  line <- bc_read_line(bc, "^(READY|FATAL)", 90)
  bc$ready <- !is.null(line) && startsWith(line, "READY")
  if (!bc$ready) {
    bc$error <- paste("Playwright browser did not start:", line %||% paste(utils::tail(readLines(bc$log, warn = FALSE), 5), collapse = " | "))
    try(bc$proc$kill(), silent = TRUE)
    bc$proc <- NULL
  }
  invisible(bc)
}

bc_read_line <- function(bc, pattern, timeout) {
  t0 <- Sys.time()
  bc$buf <- bc$buf %||% character(0)
  repeat {
    hit <- grep(pattern, bc$buf)
    if (length(hit)) {
      line <- bc$buf[hit[1]]
      bc$buf <- bc$buf[-seq_len(hit[1])]
      return(line)
    }
    if (!bc$proc$is_alive() && !length(bc$proc$read_output_lines())) return(NULL)
    left <- timeout - as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (left <= 0) return(NULL)
    bc$proc$poll_io(as.integer(min(left, 1) * 1000))
    bc$buf <- c(bc$buf, bc$proc$read_output_lines())
  }
}

browser_client_stop <- function(bc) {
  if (!is.null(bc$proc) && bc$proc$is_alive()) {
    try(bc$proc$write_input("QUIT\n"), silent = TRUE)
    Sys.sleep(0.2)
    try(bc$proc$kill(), silent = TRUE)
  }
  invisible(NULL)
}

#' Probe a page (file or URL) with the worker's browser
#' @param mode "full" (scroll, reader interactions, scroll again with a filter), "quick" (no second scroll),
#'   "load" (page becomes ready, no errors) or "scroll"
browser_client_probe <- function(bc, target, mode = "full", upload_files = NULL, folder_path = NULL, return_payload = FALSE,
                                 timeout = 180, width = if (mode == "full") 1440 else 1280, height = if (mode == "full") 900 else 800,
                                 password = NULL, reply_timeout = min(timeout, 60)) {
  if (is.null(bc) || bc$backend == "none") return(list(ok = FALSE, skipped = TRUE, harness_error = bc$browser$note %||% "no browser"))
  url <- if (grepl("^https?://", target)) target else file_url(target)
  opts <- probe_opts(mode)
  opts$password <- password        # a locked page is opened with it (after checking a wrong one is refused)
  opts$lockTimeout <- 30000
  res <- tryCatch(
    switch(bc$backend,
      playwright = bc_playwright_probe(bc, url, opts, upload_files, folder_path, return_payload, timeout, width, height, reply_timeout),
      chromote = probe_chromote(url, bc$browser, opts, upload_files, folder_path, width, height, timeout, return_payload, reply_timeout),
      chrome = probe_chrome_cli(target, bc$browser, opts, width, height, timeout, bc$workdir)
    ),
    error = function(e) list(ok = FALSE, harness_error = paste("browser driver failed:", conditionMessage(e)))
  )
  res$backend <- bc$backend
  res
}

bc_playwright_probe <- function(bc, url, opts, upload_files, folder_path, return_payload, timeout, width, height, reply_timeout = timeout) {
  if (is.null(bc$proc) || !bc$proc$is_alive()) bc_playwright_start(bc)
  bc_playwright_wait(bc)
  if (is.null(bc$proc)) return(list(ok = FALSE, harness_error = bc$error))
  bc$n <- bc$n + 1L
  id <- sprintf("j%d", bc$n)
  out <- tempfile("probe-res-", tmpdir = bc$workdir, fileext = ".json")
  on.exit(unlink(out), add = TRUE)
  job <- list(id = id, url = url, width = width, height = height, timeout_ms = timeout * 1000, reply_timeout_ms = reply_timeout * 1000, opts = opts,
              opts_after = utils::modifyList(opts, list(interact = "scroll")),
              upload_files = if (length(upload_files)) as.list(normalizePath(upload_files, winslash = "/")),
              folder_path = folder_path, return_payload = return_payload, out = out,
              reduced_motion = isTRUE(opts$reduced_motion))
  bc$proc$write_input(paste0(jsonlite::toJSON(job, auto_unbox = TRUE, null = "null"), "\n"))
  # the whole job: the page and its probe, then at most two replies (upload, folder) and their probes
  line <- bc_read_line(bc, sprintf("^(DONE|FAIL) %s$", id), timeout + 2 * reply_timeout + 60)
  if (is.null(line) || !file.exists(out)) {
    try(bc$proc$kill(), silent = TRUE)
    bc$proc <- NULL
    return(list(ok = FALSE, harness_error = "the browser did not answer in time (restarted)"))
  }
  res <- jsonlite::fromJSON(out, simplifyVector = TRUE, simplifyDataFrame = FALSE)
  res$ok <- isTRUE(res$ok)
  res
}

probe_chromote <- function(url, browser, opts, upload_files, folder_path, width, height, timeout, return_payload = FALSE, reply_timeout = timeout) {
  if (!nzchar(Sys.getenv("CHROMOTE_CHROME")) && !is.null(browser$chrome)) Sys.setenv(CHROMOTE_CHROME = browser$chrome)
  if (identical(os_name(), "Linux")) try({   # Chrome's sandbox does not start in containers / CI
    a <- chromote::get_chrome_args()
    if (!"--no-sandbox" %in% a) chromote::set_chrome_args(c(a, "--no-sandbox"))
  }, silent = TRUE)
  # Chrome gets more than chromote's default 10 s to start (busy computer, several workers starting it at once),
  # and one more try
  if (is.null(getOption("chromote.timeout")) || getOption("chromote.timeout") < 60) options(chromote.timeout = 60)
  b <- tryCatch(chromote::ChromoteSession$new(width = width, height = height), error = function(e) {
    Sys.sleep(2)
    try(chromote::set_default_chromote_object(chromote::Chromote$new()), silent = TRUE)
    chromote::ChromoteSession$new(width = width, height = height)
  })
  on.exit(try(b$close(), silent = TRUE), add = TRUE)
  ev <- function(expr, await = FALSE) {
    r <- b$Runtime$evaluate(expression = expr, awaitPromise = await, returnByValue = TRUE, timeout_ = timeout)
    if (!is.null(r$exceptionDetails)) stop("page evaluation failed: ", r$exceptionDetails$text %||% "exception")
    r$result$value
  }
  b$Page$addScriptToEvaluateOnNewDocument(source = browser_asset("init.js"))
  t0 <- Sys.time()
  b$Page$navigate(url = url, timeout_ = timeout)
  # wait for the page with a time limit (chromote's wait for an event has none)
  repeat {
    rs <- tryCatch(ev("document.readyState"), error = function(e) NA)
    if (identical(rs, "complete")) break
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) stop(sprintf("the page did not load within %d s", timeout))
    Sys.sleep(0.1)
  }
  load_s <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  page_json <- if (return_payload) ev("(document.getElementById('lumen-story-data') || {}).textContent || null")
  ev(paste0(browser_asset("run.js"), "\n;true")) # defines the probe; return a plain value, not a function
  run <- function(o = opts) ev(sprintf("window.__lumenProbeRun(%s)", jsonlite::toJSON(o, auto_unbox = TRUE)), await = TRUE)
  after <- utils::modifyList(opts, list(interact = "scroll"))
  res <- list(ok = TRUE, harness_error = NULL, load_s = load_s, page_json = page_json, main = run())
  if (return_payload) res$auth_json <- ev("window.__lumenProbeAuthJson ? window.__lumenProbeAuthJson() : null")
  locked_out <- !is.null(res$main$lock) && !isTRUE(res$main$lock$unlocked)
  wait_msg <- function(n0) {
    t0 <- Sys.time()
    while (as.numeric(difftime(Sys.time(), t0, units = "secs")) < reply_timeout) {
      if (ev("window.__lumenProbeReplyCount()") > n0) return(ev("window.__lumenProbeLastMsg()"))
      Sys.sleep(0.25)
    }
    NULL
  }
  if (locked_out) {
    if (length(upload_files)) res$upload_error <- "not tried: the page stayed locked"
    if (!is.null(folder_path)) res$folder_error <- "not tried: the page stayed locked"
    return(res)
  }
  if (length(upload_files)) {
    n0 <- ev("window.__lumenProbeReplyCount()")
    t1 <- Sys.time()
    doc <- b$DOM$getDocument()
    node <- b$DOM$querySelector(nodeId = doc$root$nodeId, selector = "#lumen_story_files")
    b$DOM$setFileInputFiles(files = as.list(normalizePath(upload_files)), nodeId = node$nodeId)
    res$upload_msg <- wait_msg(n0)
    if (is.null(res$upload_msg)) res$upload_error <- sprintf("no reply from the app within %d s", reply_timeout)
    res$upload_s <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
    Sys.sleep(1.5)
    res$after_upload <- run(after)
  }
  if (!is.null(folder_path)) {
    n0 <- ev("window.__lumenProbeReplyCount()")
    t1 <- Sys.time()
    ev(sprintf("window.Shiny.setInputValue('lumen_story_request', {action: 'folder', path: %s, nonce: String(Date.now())}, {priority: 'event'})",
               jsonlite::toJSON(folder_path, auto_unbox = TRUE)))
    res$folder_msg <- wait_msg(n0)
    if (is.null(res$folder_msg)) res$folder_error <- sprintf("no reply from the app within %d s", reply_timeout)
    res$folder_s <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
    Sys.sleep(1.5)
    res$after_folder <- run(after)
  }
  res
}

# Plain headless Chrome: an instrumented copy of the page runs the probe on load
# and writes its result into the DOM, which Chrome prints with --dump-dom. A very
# tall window keeps every chapter in view, so all views draw.
probe_chrome_cli <- function(target, browser, opts, width, height, timeout, workdir) {
  if (grepl("^https?://", target)) {
    return(list(ok = FALSE, skipped = TRUE, harness_error = "plain headless Chrome cannot probe live Shiny pages (needs chromote or playwright)"))
  }
  html <- paste(readLines(target, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  boot <- paste0(
    "window.addEventListener('load', function () { setTimeout(function () {",
    " window.__lumenProbeRun(", jsonlite::toJSON(utils::modifyList(opts, list(scrollPause = 20, pause = 60)), auto_unbox = TRUE), ").then(function (r) {",
    " var pre = document.createElement('pre'); pre.id = '__lp_result'; pre.textContent = JSON.stringify(r); document.body.appendChild(pre); }); }, 300); });")
  inject <- paste0("<script>", browser_asset("init.js"), "</script><script>", browser_asset("run.js"), "</script><script>", boot, "</script>")
  html2 <- if (grepl("<head[^>]*>", html)) sub("(<head[^>]*>)", paste0("\\1", gsub("\\\\", "\\\\\\\\", inject)), html) else paste0(inject, html)
  copy <- file.path(dirname(target), paste0(".probe-", basename(target)))
  writeLines(html2, copy, useBytes = TRUE)
  on.exit(unlink(copy), add = TRUE)
  args <- c("--headless", "--disable-gpu", browser_default_args(), sprintf("--window-size=%d,%d", width, height),
            "--virtual-time-budget=120000", "--dump-dom", shQuote(file_url(copy)))
  err <- tempfile("chrome-err-", tmpdir = workdir)
  on.exit(unlink(err), add = TRUE)
  out <- suppressWarnings(system2(browser$chrome, args, stdout = TRUE, stderr = err, timeout = timeout))
  dom <- paste(out, collapse = "\n")
  m <- regmatches(dom, regexpr("<pre id=\"__lp_result\">.*?</pre>", dom, perl = TRUE))
  if (!length(m)) {
    return(list(ok = FALSE, harness_error = "headless Chrome returned no probe result (page did not finish within the time budget?)"))
  }
  txt <- sub("^<pre id=\"__lp_result\">", "", sub("</pre>$", "", m))
  txt <- gsub("&lt;", "<", gsub("&gt;", ">", gsub("&quot;", "\"", gsub("&#39;", "'", txt, fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
  txt <- gsub("&amp;", "&", txt, fixed = TRUE)
  list(ok = TRUE, harness_error = NULL, main = jsonlite::fromJSON(txt, simplifyVector = TRUE, simplifyDataFrame = FALSE))
}
