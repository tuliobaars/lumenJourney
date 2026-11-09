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

#' Run the probe on a page
#' @param target file path or http URL
#' @return list(ok, harness_error, backend, main, upload_msg, after_upload, folder_msg, after_folder, ...)
browser_probe <- function(target, browser, upload_files = NULL, folder_path = NULL, width = 1440, height = 900,
                          timeout = 180, workdir = tempdir(), interact = TRUE, return_payload = FALSE) {
  if (is.null(browser) || browser$backend == "none") return(list(ok = FALSE, skipped = TRUE, harness_error = browser$note %||% "no browser"))
  url <- if (grepl("^https?://", target)) target else file_url(target)
  opts <- list(interact = interact, pause = 200, scrollPause = 80, readyTimeout = 60000)
  res <- tryCatch(
    switch(browser$backend,
      playwright = probe_playwright(url, browser, opts, upload_files, folder_path, width, height, timeout, workdir, return_payload),
      chromote = probe_chromote(url, browser, opts, upload_files, folder_path, width, height, timeout, return_payload),
      chrome = probe_chrome_cli(target, browser, opts, width, height, timeout, workdir)
    ),
    error = function(e) list(ok = FALSE, harness_error = paste("browser driver failed:", conditionMessage(e)))
  )
  res$backend <- browser$backend
  res
}

probe_playwright <- function(url, browser, opts, upload_files, folder_path, width, height, timeout, workdir, return_payload = FALSE) {
  job <- list(
    url = url, init_js = browser_asset("init.js"), run_js = browser_asset("run.js"),
    width = width, height = height, timeout_ms = timeout * 1000, opts = opts,
    opts_after = utils::modifyList(opts, list(interact = "scroll")),
    chromium = browser$chrome, args = browser_default_args(),
    upload_files = if (length(upload_files)) as.list(normalizePath(upload_files, winslash = "/")),
    folder_path = folder_path, return_payload = return_payload,
    out = file.path(workdir, sprintf("probe-%s.json", basename(tempfile("")))))
  jf <- tempfile("probe-job-", tmpdir = workdir, fileext = ".json")
  writeLines(jsonlite::toJSON(job, auto_unbox = TRUE, null = "null"), jf, useBytes = TRUE)
  on.exit(unlink(c(jf, job$out)), add = TRUE)
  script <- file.path(suite_dir(), "browser", "probe_playwright.py")
  log <- tempfile("probe-log-", tmpdir = workdir)
  on.exit(unlink(log), add = TRUE)
  status <- suppressWarnings(system2(browser$python, c(shQuote(script), shQuote(jf)), stdout = log, stderr = log,
                                     timeout = timeout * 3 + 60))
  if (!file.exists(job$out)) {
    txt <- if (file.exists(log)) paste(utils::tail(readLines(log, warn = FALSE), 20), collapse = "\n") else ""
    return(list(ok = FALSE, harness_error = sprintf("playwright driver produced no result (exit %s): %s", status, txt)))
  }
  res <- jsonlite::fromJSON(job$out, simplifyVector = TRUE, simplifyDataFrame = FALSE)
  res$ok <- isTRUE(res$ok)
  res
}

probe_chromote <- function(url, browser, opts, upload_files, folder_path, width, height, timeout, return_payload = FALSE) {
  if (!nzchar(Sys.getenv("CHROMOTE_CHROME")) && !is.null(browser$chrome)) Sys.setenv(CHROMOTE_CHROME = browser$chrome)
  b <- chromote::ChromoteSession$new(width = width, height = height)
  on.exit(try(b$close(), silent = TRUE), add = TRUE)
  ev <- function(expr, await = FALSE) {
    r <- b$Runtime$evaluate(expression = expr, awaitPromise = await, returnByValue = TRUE, timeout_ = timeout)
    if (!is.null(r$exceptionDetails)) stop("page evaluation failed: ", r$exceptionDetails$text %||% "exception")
    r$result$value
  }
  b$Page$addScriptToEvaluateOnNewDocument(source = browser_asset("init.js"))
  loaded <- b$Page$loadEventFired(wait_ = FALSE, timeout_ = timeout)
  t0 <- Sys.time()
  b$Page$navigate(url = url, timeout_ = timeout)
  b$wait_for(loaded)
  load_s <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  page_json <- if (return_payload) ev("(document.getElementById('lumen-story-data') || {}).textContent || null")
  ev(paste0(browser_asset("run.js"), "\n;true")) # defines the probe; return a plain value, not a function
  run <- function(o = opts) ev(sprintf("window.__lumenProbeRun(%s)", jsonlite::toJSON(o, auto_unbox = TRUE)), await = TRUE)
  after <- utils::modifyList(opts, list(interact = "scroll"))
  res <- list(ok = TRUE, harness_error = NULL, load_s = load_s, page_json = page_json, main = run())
  wait_msg <- function(n0) {
    t0 <- Sys.time()
    while (as.numeric(difftime(Sys.time(), t0, units = "secs")) < timeout) {
      if (ev("(window.__lp && window.__lp.msgs.length) || 0") > n0) return(ev("window.__lumenProbeLastMsg()"))
      Sys.sleep(0.25)
    }
    NULL
  }
  if (length(upload_files)) {
    n0 <- ev("(window.__lp && window.__lp.msgs.length) || 0")
    t1 <- Sys.time()
    doc <- b$DOM$getDocument()
    node <- b$DOM$querySelector(nodeId = doc$root$nodeId, selector = "#lumen_story_files")
    b$DOM$setFileInputFiles(files = as.list(normalizePath(upload_files)), nodeId = node$nodeId)
    res$upload_msg <- wait_msg(n0)
    if (is.null(res$upload_msg)) res$upload_error <- sprintf("no reply from the app within %d s", timeout)
    res$upload_s <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
    Sys.sleep(1.5)
    res$after_upload <- run(after)
  }
  if (!is.null(folder_path)) {
    n0 <- ev("(window.__lp && window.__lp.msgs.length) || 0")
    t1 <- Sys.time()
    ev(sprintf("window.Shiny.setInputValue('lumen_story_request', {action: 'folder', path: %s, nonce: String(Date.now())}, {priority: 'event'})",
               jsonlite::toJSON(folder_path, auto_unbox = TRUE)))
    res$folder_msg <- wait_msg(n0)
    if (is.null(res$folder_msg)) res$folder_error <- sprintf("no reply from the app within %d s", timeout)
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
