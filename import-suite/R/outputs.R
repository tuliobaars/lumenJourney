# The three story outputs, run the way a user runs them, each in a fresh R
# process (isolation; memory is released after every run):
#   html    lumen::export_story_html(file, data_dir = <folder>)
#   quarto  lumen::story_quarto() template, rendered with the Quarto CLI and
#           -P data_dir:<folder> (fallback: rmarkdown + pandoc emulation)
#   shiny   lumen::run_story(data_dir = <folder>) served on localhost: page
#           load, upload of the files and "load a folder" through the page
#           (browser), plus the same requests through shiny::testServer()

# ---- subprocess task (self-contained: it is serialised to a fresh R session) --------------------------
lumen_task <- function(task, args, libs) {
  .libPaths(unique(c(libs, .libPaths())))
  warnings <- character(0)
  messages <- character(0)
  t0 <- Sys.time()
  value <- tryCatch(
    withCallingHandlers(
      switch(task,
        config = list(
          subject_vars = unique(c(lumen::story_subject_vars(), eval(formals(lumen::story_data)$filter_vars),
                                  eval(formals(lumen::story_data)$subgroup_vars))),
          version = as.character(utils::packageVersion("lumen")),
          path = find.package("lumen"),
          js = system.file("story", "lumen-story.js", package = "lumen"),
          packages = vapply(c("arrow", "haven", "shiny", "jsonlite", "htmltools", "knitr", "rmarkdown"), function(p) {
            tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)
          }, ""),
          r = R.version.string
        ),
        html = {
          lumen::export_story_html(args$file, data_dir = args$data_dir, open = FALSE)
          args$file
        },
        quarto_template = lumen::story_quarto(args$dir, overwrite = TRUE),
        quarto_rmarkdown = {
          rmd <- sub("\\.qmd$", ".Rmd", args$qmd)
          file.copy(args$qmd, rmd, overwrite = TRUE)
          fmt <- rmarkdown::html_document(self_contained = TRUE, theme = NULL, highlight = NULL, mathjax = NULL)
          fmt$knitr$opts_chunk <- list(echo = FALSE, warning = FALSE, message = FALSE)
          rmarkdown::render(rmd, output_format = fmt, output_file = basename(args$out), output_dir = dirname(args$out),
                            params = list(data_dir = args$data_dir), quiet = TRUE, envir = new.env())
        },
        shiny_server = {
          app <- lumen::run_story(data_dir = args$data_dir, data_root = args$data_root)
          box <- new.env()
          box$msgs <- list()
          shiny::testServer(app, {
            unlockBinding("sendCustomMessage", session)
            session$sendCustomMessage <- function(type, message) {
              box$msgs[[length(box$msgs) + 1L]] <- list(type = type, ok = isTRUE(message$ok), message = message$message,
                                                         json = message$json, at = Sys.time())
            }
            t1 <- Sys.time()
            if (length(args$files)) {
              session$setInputs(lumen_story_files = data.frame(name = basename(args$files), size = file.size(args$files),
                                                               type = "", datapath = args$files, stringsAsFactors = FALSE))
            }
            box$upload_s <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
            t1 <- Sys.time()
            session$setInputs(lumen_story_request = list(action = "folder", path = args$data_dir, nonce = "suite-folder"))
            box$folder_s <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
          })
          list(msgs = box$msgs, upload_s = box$upload_s, folder_s = box$folder_s)
        },
        stop("unknown task ", task)
      ),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        messages <<- c(messages, sub("\n$", "", conditionMessage(m)))
        invokeRestart("muffleMessage")
      }
    ),
    error = function(e) structure(list(msg = conditionMessage(e)), class = "task_error")
  )
  list(value = if (!inherits(value, "task_error")) value, error = if (inherits(value, "task_error")) value$msg,
       warnings = unique(warnings), messages = messages, seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

run_lumen_task <- function(task, args, env, timeout = 600) {
  t0 <- Sys.time()
  res <- tryCatch(
    callr::r(lumen_task, args = list(task = task, args = args, libs = env$libs), libpath = env$libs,
             user_profile = FALSE, timeout = timeout, show = FALSE, spinner = FALSE),
    error = function(e) {
      timed_out <- inherits(e, "callr_timeout_error") || grepl("timed out|timeout", conditionMessage(e), ignore.case = TRUE)
      list(value = NULL, error = if (timed_out) sprintf("timed out after %d s", timeout) else paste("R process failed:", conditionMessage(e)),
           timeout = timed_out, warnings = character(0), messages = character(0))
    }
  )
  res$seconds <- res$seconds %||% as.numeric(difftime(Sys.time(), t0, units = "secs"))
  res
}

# ---- shared result helpers -------------------------------------------------------------------------------

output_result <- function(output) {
  list(output = output, status = "ok", seconds = NA_real_, error = NULL, warnings = character(0), messages = character(0),
       file = NULL, bytes = NA_real_, payload = NULL, payload_bytes = NA_real_, browser = NULL, notes = character(0),
       findings = new_findings(), sub = list())
}

run_findings <- function(res, output, perf_limit = 120) {
  C <- collector(output)
  if (!is.null(res$error)) C$add("ERROR", if (isTRUE(res$timeout)) "RUN-TIMEOUT" else "RUN-ERROR", sprintf("The %s output failed: %s", output, res$error))
  for (w in utils::head(unique(res$warnings), 8)) C$add("WARNING", "RUN-WARNING", sprintf("R warning while building the %s output: %s", output, w))
  if (length(res$warnings) > 8) C$add("WARNING", "RUN-WARNING", sprintf("... and %d more R warnings", length(res$warnings) - 8))
  if (isTRUE(res$seconds > perf_limit)) C$add("ATTENTION", "PERF-SLOW", sprintf("The %s output took %s.", output, fmt_secs(res$seconds)))
  C$get()
}

payload_findings <- function(json, output, size_limit_mb = 50) {
  C <- collector(output)
  if (is.null(json)) {
    C$add("ERROR", "PAYLOAD-MISSING", sprintf("No story data found in the %s output.", output))
    return(list(findings = C$get(), payload = NULL))
  }
  p <- parse_payload(json)
  if (inherits(p, "payload_error")) {
    C$add("ERROR", "PAYLOAD-JSON", sprintf("The story data in the %s output is not valid JSON: %s", output, p$error))
    return(list(findings = C$get(), payload = NULL))
  }
  mb <- nchar(json, type = "bytes") / 1024^2
  if (mb > size_limit_mb) C$add("ATTENTION", "SIZE-LARGE", sprintf("The story data is %.1f MB.", mb))
  list(findings = C$get(), payload = p, bytes = nchar(json, type = "bytes"))
}

browser_findings <- function(pr, output, payload = NULL, phase = "main") {
  C <- collector(output)
  if (is.null(pr)) return(C$get())
  m <- pr[[phase]]
  if (is.null(m)) return(C$get())
  errs <- unique(c(unlist(if (phase == "main") m$all_errors else m$errors),
                   if (phase == "main") unlist(pr$pageerrors)))
  errs <- errs[!is.na(errs) & nzchar(errs)]
  if (!isTRUE(m$ready)) {
    C$add("ERROR", "STORY-NOT-READY", "The story page did not finish loading in the browser.",
          if (!is.null(m$fatal)) m$fatal)
  }
  if (!is.null(m$fatal) && nzchar(m$fatal %||% "")) C$add("ERROR", "STORY-FATAL", "The story could not start.", m$fatal)
  for (e in utils::head(errs, 8)) C$add("ERROR", "JS-ERROR", "JavaScript error in the browser.", e)
  if (length(errs) > 8) C$add("ERROR", "JS-ERROR", sprintf("... and %d more JavaScript errors.", length(errs) - 8))
  for (d in utils::head(unique(unlist(m$draw_errors)), 8)) C$add("ERROR", "VIEW-ERROR", "A chart could not be drawn.", d)
  warns <- unique(unlist(m$warnings))
  for (w in utils::head(warns, 5)) C$add("WARNING", "JS-WARNING", "Browser console warning.", w)
  for (s in Filter(function(s) !isTRUE(s$ok), m$steps %||% list())) {
    C$add("WARNING", "PROBE-STEP", sprintf("Reader interaction failed: %s.", s$step), s$note)
  }
  for (s in Filter(function(s) isTRUE(s$new_errors > 0) && isTRUE(s$ok), m$steps %||% list())) {
    C$add("INFO", "PROBE-STEP-ERRORS", sprintf("JavaScript errors appeared during: %s.", s$step))
  }
  if (!is.null(payload) && isTRUE(m$ready)) {
    secs <- unlist(m$sections)
    want <- c(
      "ls-efficacy" = length(payload_list(payload$tte)) + length(payload_list(payload$rsp)) + length(payload_list(payload$qs)) > 0,
      "ls-safety" = !is.null(payload$ae) || length(payload_list(payload$meas)) > 0,
      "ls-population" = TRUE, "ls-explore" = TRUE
    )
    for (s in names(want)[want]) if (!s %in% secs) C$add("WARNING", "SECTION-MISSING", sprintf("Chapter %s is missing although the data supports it.", s))
  }
  C$get()
}

# ---- html -----------------------------------------------------------------------------------------------

run_output_html <- function(data_dir, out_dir, env, opts) {
  r <- output_result("html")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  file <- file.path(out_dir, "story.html")
  res <- run_lumen_task("html", list(file = file, data_dir = data_dir), env, opts$timeout)
  r[c("seconds", "error", "warnings", "messages")] <- res[c("seconds", "error", "warnings", "messages")]
  r$findings <- run_findings(res, "html", opts$perf_limit)
  if (is.null(res$error) && file.exists(file)) {
    r$file <- file
    r$bytes <- file.size(file)
    pf <- payload_findings(extract_payload_json(read_text_file(file)), "html")
    r$payload <- pf$payload
    r$payload_bytes <- pf$bytes %||% NA_real_
    r$findings <- rbind(r$findings, pf$findings)
    if (!is.null(r$payload) && env$browser$backend != "none") {
      r$browser <- browser_probe(file, env$browser, timeout = opts$browser_timeout, workdir = out_dir)
      r$findings <- rbind(r$findings, probe_harness(r$browser, "html"), browser_findings(r$browser, "html", r$payload))
    }
  }
  r$status <- status_of(r)
  r
}

probe_harness <- function(pr, output) {
  C <- collector(output)
  if (!is.null(pr) && !isTRUE(pr$ok) && !isTRUE(pr$skipped)) C$add("HARNESS", "BROWSER-DRIVER", "A browser check did not run.", pr$harness_error)
  C$get()
}

status_of <- function(r) {
  f <- r$findings
  if (!is.null(r$error)) return("failed")
  if (any(f$severity == "ERROR")) return("errors")
  if (any(f$severity == "WARNING")) return("warnings")
  if (any(f$severity == "ATTENTION")) return("attention")
  "ok"
}

# ---- quarto ----------------------------------------------------------------------------------------------

find_quarto <- function(quarto_bin = NULL) {
  cands <- c(quarto_bin, Sys.getenv("LUMEN_SUITE_QUARTO"), Sys.getenv("QUARTO_PATH"), unname(Sys.which("quarto")),
             "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
             "/Applications/RStudio.app/Contents/MacOS/quarto/bin/quarto",
             "/Applications/quarto/bin/quarto", "/opt/quarto/bin/quarto", "/usr/local/bin/quarto",
             "/usr/lib/rstudio/resources/app/bin/quarto/bin/quarto", "/usr/lib/rstudio-server/bin/quarto/bin/quarto",
             "C:/Program Files/Quarto/bin/quarto.exe", "C:/Program Files/RStudio/resources/app/bin/quarto/bin/quarto.exe")
  cands <- cands[nzchar(cands)]
  hit <- cands[file.exists(cands)]
  if (length(hit)) normalizePath(hit[1], winslash = "/") else NULL
}

detect_quarto <- function(mode = "auto", quarto_bin = NULL) {
  mode <- match.arg(mode, c("auto", "cli", "rmarkdown", "none"))
  if (mode == "none") return(list(mode = "none", note = "Quarto output switched off"))
  q <- find_quarto(quarto_bin)
  if (mode %in% c("auto", "cli") && !is.null(q)) {
    v <- tryCatch(system2(q, "--version", stdout = TRUE, stderr = TRUE)[1], error = function(e) NA_character_)
    return(list(mode = "cli", bin = q, version = v))
  }
  if (mode == "cli") return(list(mode = "none", note = "Quarto CLI requested but not found (set --quarto-bin=)"))
  if (has_pkg("rmarkdown") && isTRUE(tryCatch(rmarkdown::pandoc_available(), error = function(e) FALSE))) {
    return(list(mode = "rmarkdown", version = paste("pandoc", as.character(rmarkdown::pandoc_version())),
                note = "Quarto CLI not found: the Quarto template is rendered with rmarkdown + pandoc instead (same R chunks, not Quarto's HTML pipeline)"))
  }
  list(mode = "none", note = "neither the Quarto CLI nor rmarkdown + pandoc is available: Quarto output skipped")
}

run_output_quarto <- function(data_dir, out_dir, env, opts) {
  r <- output_result("quarto")
  q <- env$quarto
  if (q$mode == "none") {
    r$status <- "skipped"
    r$notes <- q$note
    return(r)
  }
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  tpl <- run_lumen_task("quarto_template", list(dir = out_dir), env, opts$timeout)
  if (!is.null(tpl$error)) {
    r$error <- paste("story_quarto():", tpl$error)
    r$findings <- run_findings(tpl, "quarto")
    r$status <- "failed"
    return(r)
  }
  qmd <- file.path(out_dir, "lumen-story.qmd")
  html <- file.path(out_dir, "lumen-story.html")
  t0 <- Sys.time()
  if (q$mode == "cli") {
    pf <- file.path(out_dir, "params.yml")
    writeLines(sprintf("data_dir: \"%s\"", gsub("\\\\", "/", normalizePath(data_dir, winslash = "/"))), pf)
    log_out <- file.path(out_dir, "quarto-stdout.txt"); log_err <- file.path(out_dir, "quarto-stderr.txt")
    old <- Sys.getenv(c("R_LIBS", "QUARTO_R"), unset = NA)
    Sys.setenv(R_LIBS = paste(env$libs, collapse = .Platform$path.sep), QUARTO_R = R.home("bin"))
    on.exit({
      for (k in names(old)) if (is.na(old[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, stats::setNames(list(old[[k]]), k))
    }, add = TRUE)
    status <- suppressWarnings(system2(q$bin, c("render", shQuote(qmd), "--execute-params", shQuote(pf)),
                                       stdout = log_out, stderr = log_err, timeout = opts$timeout))
    r$seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    err_txt <- if (file.exists(log_err)) readLines(log_err, warn = FALSE) else character(0)
    if (!identical(as.integer(status), 0L) || !file.exists(html)) {
      r$error <- sprintf("quarto render exited with status %s: %s", status,
                         paste(utils::tail(err_txt[nzchar(trimws(err_txt))], 12), collapse = " | "))
    }
    warn_lines <- unique(trimws(grep("^\\s*(WARN|WARNING|Warning)", err_txt, value = TRUE)))
    r$warnings <- warn_lines
    r$messages <- utils::tail(err_txt, 30)
  } else {
    res <- run_lumen_task("quarto_rmarkdown", list(qmd = qmd, out = html, data_dir = data_dir), env, opts$timeout)
    r[c("seconds", "error", "warnings", "messages")] <- res[c("seconds", "error", "warnings", "messages")]
    r$notes <- q$note
  }
  r$findings <- run_findings(r, "quarto", opts$perf_limit)
  if (is.null(r$error) && file.exists(html)) {
    r$file <- html
    r$bytes <- file.size(html)
    pf <- payload_findings(extract_payload_json(read_text_file(html)), "quarto")
    r$payload <- pf$payload
    r$payload_bytes <- pf$bytes %||% NA_real_
    r$findings <- rbind(r$findings, pf$findings)
    if (!is.null(r$payload) && env$browser$backend != "none") {
      r$browser <- browser_probe(html, env$browser, timeout = opts$browser_timeout, workdir = out_dir)
      r$findings <- rbind(r$findings, probe_harness(r$browser, "quarto"), browser_findings(r$browser, "quarto", r$payload))
    }
  }
  r$status <- status_of(r)
  r
}

# ---- shiny -----------------------------------------------------------------------------------------------

shiny_app_process <- function(libs, data_dir, port, max_mb) {
  .libPaths(unique(c(libs, .libPaths())))
  # the app as users get it: lumen's own upload limit unless the suite is told otherwise
  app <- if (is.null(max_mb)) lumen::run_story(data_dir = data_dir) else lumen::run_story(data_dir = data_dir, max_upload_mb = max_mb)
  shiny::runApp(app, port = port, host = "127.0.0.1", launch.browser = FALSE, quiet = FALSE)
}

shiny_log_findings <- function(lines, output) {
  C <- collector(output)
  w <- unique(trimws(grep("^\\s*(Warning|Error)", lines, value = TRUE)))
  w <- w[!grepl("^Warning: (Navigation|package)", w)]
  for (x in utils::head(w, 8)) C$add(if (grepl("^Error", x)) "ERROR" else "WARNING", "SHINY-LOG", "Message in the Shiny app log.", x)
  C$get()
}

reply_findings <- function(msg, output, what, err = NULL, seconds = NA_real_, perf_limit = 120) {
  C <- collector(output)
  if (is.null(msg)) {
    C$add("ERROR", "SHINY-NO-REPLY", sprintf("%s: the app did not answer.", what), err)
    return(list(findings = C$get(), payload = NULL))
  }
  if (!isTRUE(msg$ok)) {
    C$add("ERROR", "SHINY-REQUEST-FAILED", sprintf("%s failed in the app.", what), msg$message %||% "no message")
    return(list(findings = C$get(), payload = NULL))
  }
  if (isTRUE(seconds > perf_limit)) C$add("ATTENTION", "PERF-SLOW", sprintf("%s took %s.", what, fmt_secs(seconds)))
  pf <- payload_findings(msg$json, output)
  dd <- pf$payload$meta$data_dir %||% ""
  if (grepl("^lumen-upload-", dd)) {
    C$add("ATTENTION", "UPLOAD-NAME", "After an upload the story names the study after a temporary folder instead of the study.",
          sprintf("meta$data_dir = '%s', shown in the Study setup panel and the 'Loaded ...' message", dd))
  }
  list(findings = rbind(C$get(), pf$findings), payload = pf$payload, bytes = pf$bytes)
}

run_output_shiny <- function(data_dir, out_dir, env, opts, files) {
  r <- output_result("shiny")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  t_all <- Sys.time()
  browser_upload_done <- FALSE
  # 1. live app: page load, then upload and folder through the page
  port <- free_port()
  url <- sprintf("http://127.0.0.1:%d/", port)
  log_out <- file.path(out_dir, "shiny-stdout.txt"); log_err <- file.path(out_dir, "shiny-stderr.txt")
  proc <- tryCatch(callr::r_bg(shiny_app_process, args = list(libs = env$libs, data_dir = data_dir, port = port, max_mb = opts$max_upload_mb),
                               libpath = env$libs, user_profile = FALSE, stdout = log_out, stderr = log_err, supervise = TRUE),
                   error = function(e) e)
  if (inherits(proc, "error")) {
    r$error <- paste("could not start the app:", conditionMessage(proc))
  } else {
    on.exit(try(proc$kill(), silent = TRUE), add = TRUE)
    up <- FALSE
    t0 <- Sys.time()
    while (as.numeric(difftime(Sys.time(), t0, units = "secs")) < opts$startup_timeout) {
      if (!proc$is_alive()) break
      if (!is.null(http_get(paste0(url, "shared/shiny.min.js"), timeout = 5)) || !is.null(http_get(paste0(url, "shared/shiny.js"), timeout = 5))) { up <- TRUE; break }
      Sys.sleep(0.5)
    }
    if (!up) {
      r$error <- sprintf("the app did not start within %d s%s", opts$startup_timeout, if (!proc$is_alive()) " (process exited)" else "")
    } else {
      ui <- output_result("shiny-ui")
      full_browser <- env$browser$backend %in% c("chromote", "playwright")
      pr <- NULL
      page_json <- NULL
      if (full_browser) {
        # the browser opens the page (the app builds the story for it), uploads the files and loads the folder
        pr <- browser_probe(url, env$browser, upload_files = if (isTRUE(opts$shiny_upload)) files,
                            folder_path = if (isTRUE(opts$shiny_folder)) data_dir, timeout = opts$browser_timeout,
                            workdir = out_dir, return_payload = TRUE)
        ui$browser <- pr
        ui$findings <- probe_harness(pr, "shiny-ui")
        if (isTRUE(pr$ok)) { page_json <- pr$page_json; ui$seconds <- pr$load_s %||% NA_real_ }
      }
      if (is.null(page_json)) {
        t1 <- Sys.time()
        page_json <- extract_payload_json(http_get(url, timeout = opts$timeout))
        ui$seconds <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
        if (!full_browser) ui$notes <- c(ui$notes, "page not probed in a browser (needs chromote or playwright)")
      }
      pf <- payload_findings(page_json, "shiny-ui")
      ui$payload <- pf$payload
      ui$payload_bytes <- pf$bytes %||% NA_real_
      ui$findings <- rbind(ui$findings, pf$findings)
      if (isTRUE(ui$seconds > opts$perf_limit)) {
        C <- collector("shiny-ui")
        C$add("ATTENTION", "PERF-SLOW", sprintf("Opening the story page took %s (the app reads the study on every page load).", fmt_secs(ui$seconds)))
        ui$findings <- rbind(ui$findings, C$get())
      }
      if (!is.null(ui$payload) && isTRUE(pr$ok)) {
        ui$findings <- rbind(ui$findings, browser_findings(pr, "shiny-ui", ui$payload))
        if (isTRUE(opts$shiny_upload) && length(files)) {
          u <- output_result("shiny-upload")
          u$seconds <- pr$upload_s %||% NA_real_
          rf <- reply_findings(pr$upload_msg, "shiny-upload", "Uploading the files through the page", pr$upload_error, u$seconds, opts$perf_limit)
          u$payload <- rf$payload
          u$payload_bytes <- rf$bytes %||% NA_real_
          u$findings <- rbind(rf$findings, if (!is.null(rf$payload)) browser_findings(pr, "shiny-upload", rf$payload, "after_upload"))
          u$status <- status_of(u)
          r$sub[["shiny-upload"]] <- u
          browser_upload_done <- !is.null(rf$payload)
        }
        if (isTRUE(opts$shiny_folder)) {
          f <- output_result("shiny-folder")
          f$seconds <- pr$folder_s %||% NA_real_
          rf <- reply_findings(pr$folder_msg, "shiny-folder", "Loading the folder from the page", pr$folder_error, f$seconds, opts$perf_limit)
          f$payload <- rf$payload
          f$payload_bytes <- rf$bytes %||% NA_real_
          f$findings <- rbind(rf$findings, if (!is.null(rf$payload)) browser_findings(pr, "shiny-folder", rf$payload, "after_folder"))
          f$status <- status_of(f)
          r$sub[["shiny-folder"]] <- f
        }
      }
      ui$status <- status_of(ui)
      r$sub <- c(list(`shiny-ui` = ui), r$sub)
    }
    try(proc$kill(), silent = TRUE)
    Sys.sleep(0.3)
    lines <- c(if (file.exists(log_err)) readLines(log_err, warn = FALSE), if (file.exists(log_out)) readLines(log_out, warn = FALSE))
    r$messages <- utils::tail(lines, 40)
    r$findings <- rbind(r$findings, shiny_log_findings(lines, "shiny"))
  }
  if (!is.null(r$error)) r$findings <- rbind(r$findings, run_findings(r, "shiny"))
  # 2. server logic without a browser: upload (unless the browser already uploaded) + folder with
  #    data_root = the study folder's parent (the configuration for apps on a server)
  if (isTRUE(opts$shiny_server)) {
    files_srv <- if (browser_upload_done) character(0) else files
    res <- run_lumen_task("shiny_server", list(data_dir = data_dir, data_root = dirname(data_dir), files = files_srv), env, opts$timeout)
    s <- output_result("shiny-server")
    s[c("seconds", "error", "warnings", "messages")] <- res[c("seconds", "error", "warnings", "messages")]
    s$findings <- run_findings(res, "shiny-server", opts$perf_limit)
    if (is.null(res$error)) {
      msgs <- res$value$msgs
      if (length(files_srv)) {
        rf <- reply_findings(if (length(msgs) >= 1) msgs[[1]], "shiny-server", "Upload (server test)", seconds = res$value$upload_s, perf_limit = opts$perf_limit)
        s$findings <- rbind(s$findings, rf$findings)
        s$payload <- rf$payload
        s$payload_bytes <- rf$bytes %||% NA_real_
      }
      rf2 <- reply_findings(if (length(files_srv)) { if (length(msgs) >= 2) msgs[[2]] } else if (length(msgs)) msgs[[1]], "shiny-server",
                            "Folder load (server test, data_root)", seconds = res$value$folder_s, perf_limit = opts$perf_limit)
      s$findings <- rbind(s$findings, rf2$findings)
      if (is.null(s$payload)) {
        s$payload <- rf2$payload
        s$payload_bytes <- rf2$bytes %||% NA_real_
      } else s$payload_folder <- rf2$payload
      s$notes <- c(s$notes, if (length(files_srv)) "upload + folder (data_root)" else "folder (data_root); upload covered by the browser")
    }
    s$status <- status_of(s)
    r$sub[["shiny-server"]] <- s
  }
  r$seconds <- as.numeric(difftime(Sys.time(), t_all, units = "secs"))
  r$findings <- rbind(r$findings, do.call(rbind, c(list(new_findings()), lapply(r$sub, `[[`, "findings"))))
  r$status <- status_of(r)
  r
}
