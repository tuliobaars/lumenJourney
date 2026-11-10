# The three story outputs, run the way a user runs them. They run inside a
# worker (R/worker.R): an R session that has lumen loaded once, so each call
# costs only lumen's own work.
#   html         lumen::export_story_html(file, data_dir = <folder>)
#   quarto       the lumen::story_quarto() template: its R chunks knitted with the
#                template's parameters (data_dir = <folder>) in the worker, and,
#                for sampled studies (every study in the full profile), a real
#                `quarto render` (fallback: rmarkdown + pandoc)
#   shiny-page   lumen::run_story(data_dir = <folder>): the page the app serves,
#                built by the app's own HTTP handler
#   shiny-upload / shiny-folder   the app's server with shiny::testServer():
#                upload of the files, and "load a folder" (data_root)
#   shiny-live   sampled (every study in the full profile): the app served on
#                localhost, opened in a browser, files uploaded and the folder
#                loaded through the page

# ---- shared result helpers -------------------------------------------------------------------------------

output_result <- function(output) {
  list(output = output, status = "ok", seconds = NA_real_, error = NULL, warnings = character(0), messages = character(0),
       file = NULL, bytes = NA_real_, payload = NULL, json_bytes = NA_real_, browser = NULL, notes = character(0),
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

probe_harness <- function(pr, output) {
  C <- collector(output)
  if (!is.null(pr) && !isTRUE(pr$ok) && !isTRUE(pr$skipped)) C$add("HARNESS", "BROWSER-DRIVER", "A browser check did not run.", pr$harness_error)
  C$get()
}

status_of <- function(r) {
  if (isTRUE(r$skipped)) return("skipped")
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


# ---- in-process outputs (run inside a worker; W = the worker context, see R/worker.R) ------------------------

fill_run <- function(r, res) {
  r$seconds <- res$seconds
  r$error <- res$error
  r$warnings <- res$warnings
  r$messages <- res$messages
  r
}

# a story payload: a parsed list, or NULL (exact names: never a partial match)
payload_of <- function(r) {
  p <- r[["payload", exact = TRUE]]
  if (is.list(p) && !inherits(p, "payload_error")) p else NULL
}

attach_payload <- function(r, json, output) {
  pf <- payload_findings(json, output)
  r["payload"] <- list(pf$payload)
  r$json_bytes <- pf$bytes %||% NA_real_
  r$findings <- rbind(r$findings, pf$findings)
  r
}

out_html <- function(W, data_dir, out_dir) {
  r <- output_result("html")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  file <- file.path(out_dir, "story.html")
  res <- capture_conditions(lumen::export_story_html(file, data_dir = data_dir, open = FALSE))
  r <- fill_run(r, res)
  r$findings <- run_findings(res, "html", W$cfg$perf_limit)
  if (is.null(res$error) && file.exists(file)) {
    r$file <- file
    r$bytes <- file.size(file)
    r <- attach_payload(r, extract_payload_json(read_text_file(file)), "html")
  }
  r
}

# the template's parameters as Quarto passes them: YAML defaults + data_dir
quarto_params <- function(qmd, data_dir) {
  p <- rmarkdown::yaml_front_matter(qmd)$params %||% list()
  utils::modifyList(p, list(data_dir = normalizePath(data_dir, winslash = "/")))
}

out_quarto_knit <- function(W, data_dir, out_dir) {
  r <- output_result("quarto")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  tpl <- capture_conditions(lumen::story_quarto(out_dir, overwrite = TRUE))
  if (!is.null(tpl$error)) {
    r$error <- paste("story_quarto():", tpl$error)
    r$findings <- run_findings(r, "quarto")
    return(r)
  }
  qmd <- tpl$value
  md <- file.path(out_dir, "lumen-story.md")
  env <- new.env(parent = globalenv())
  res <- capture_conditions({
    env$params <- quarto_params(qmd, data_dir)
    knitr::knit(qmd, output = md, envir = env, quiet = TRUE)
  })
  r <- fill_run(r, res)
  r$notes <- "template knitted in the worker with its parameters (the R side of the Quarto output)"
  r$findings <- run_findings(res, "quarto", W$cfg$perf_limit)
  if (is.null(res$error) && file.exists(md)) r <- attach_payload(r, extract_payload_json(read_text_file(md)), "quarto")
  r
}

out_quarto_cli <- function(W, data_dir, out_dir) {
  r <- output_result("quarto-cli")
  q <- W$quarto
  if (q$mode == "none") {
    r$notes <- q$note
    r$skipped <- TRUE
    return(r)
  }
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  tpl <- capture_conditions(lumen::story_quarto(out_dir, overwrite = TRUE))
  if (!is.null(tpl$error)) {
    r$error <- paste("story_quarto():", tpl$error)
    r$findings <- run_findings(r, "quarto-cli")
    return(r)
  }
  qmd <- tpl$value
  html <- file.path(out_dir, "lumen-story.html")
  t0 <- Sys.time()
  if (q$mode == "cli") {
    pf <- file.path(out_dir, "params.yml")
    writeLines(sprintf("data_dir: \"%s\"", normalizePath(data_dir, winslash = "/")), pf)
    log_out <- file.path(out_dir, "quarto-stdout.txt")
    log_err <- file.path(out_dir, "quarto-stderr.txt")
    old <- Sys.getenv(c("R_LIBS", "QUARTO_R"), unset = NA)
    Sys.setenv(R_LIBS = paste(W$libs, collapse = .Platform$path.sep), QUARTO_R = R.home("bin"))
    on.exit(for (k in names(old)) if (is.na(old[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, stats::setNames(list(old[[k]]), k)), add = TRUE)
    status <- suppressWarnings(system2(q$bin, c("render", shQuote(qmd), "--execute-params", shQuote(pf)),
                                       stdout = log_out, stderr = log_err, timeout = W$cfg$timeout))
    r$seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    err_txt <- if (file.exists(log_err)) readLines(log_err, warn = FALSE) else character(0)
    if (!identical(as.integer(status), 0L) || !file.exists(html)) {
      r$error <- sprintf("quarto render exited with status %s: %s", status, paste(utils::tail(err_txt[nzchar(trimws(err_txt))], 12), collapse = " | "))
    }
    r$warnings <- unique(trimws(grep("^\\s*(WARN|WARNING|Warning)", err_txt, value = TRUE)))
    r$notes <- sprintf("quarto render (%s)", q$version %||% "Quarto CLI")
  } else {
    res <- capture_conditions({
      rmd <- sub("\\.qmd$", ".Rmd", qmd)
      file.copy(qmd, rmd, overwrite = TRUE)
      fmt <- rmarkdown::html_document(self_contained = TRUE, theme = NULL, highlight = NULL, mathjax = NULL)
      fmt$knitr$opts_chunk <- list(echo = FALSE, warning = FALSE, message = FALSE)
      rmarkdown::render(rmd, output_format = fmt, output_file = basename(html), output_dir = out_dir,
                        params = list(data_dir = normalizePath(data_dir, winslash = "/")), quiet = TRUE, envir = new.env(parent = globalenv()))
    })
    r <- fill_run(r, res)
    r$notes <- q$note
  }
  r$findings <- run_findings(r, "quarto-cli", W$cfg$perf_limit)
  if (is.null(r$error) && file.exists(html)) {
    r$file <- html
    r$bytes <- file.size(html)
    r <- attach_payload(r, extract_payload_json(read_text_file(html)), "quarto-cli")
  }
  r
}

# The page the Shiny app serves, built by its own HTTP handler (no server needed)
out_shiny_page <- function(W, data_dir) {
  r <- output_result("shiny-page")
  req <- list2env(list(REQUEST_METHOD = "GET", PATH_INFO = "/", QUERY_STRING = "", HTTP_HOST = "127.0.0.1:8765",
                       SERVER_NAME = "127.0.0.1", SERVER_PORT = "8765", SCRIPT_NAME = "", rook.url_scheme = "http",
                       HTTP_ACCEPT = "text/html,application/xhtml+xml", HTTP_ACCEPT_LANGUAGE = "en", HTTP_ACCEPT_ENCODING = "identity",
                       HTTP_USER_AGENT = "Mozilla/5.0 (lumen-import-suite)", HTTP_CONNECTION = "keep-alive", REMOTE_ADDR = "127.0.0.1",
                       HEADERS = list(host = "127.0.0.1:8765", accept = "text/html", `user-agent` = "Mozilla/5.0 (lumen-import-suite)")))
  holder <- new.env()
  res <- capture_conditions({
    holder$app <- lumen::run_story(data_dir = data_dir)
    holder$app$httpHandler(req)
  })
  r <- fill_run(r, res)
  if (is.null(res$error) && is.null(res$value)) r$error <- "the app's HTTP handler returned nothing for GET /"
  if (is.null(r$error) && !identical(as.integer(res$value$status), 200L)) {
    body <- res$value$content
    if (is.raw(body)) body <- rawToChar(body)
    r$error <- sprintf("the app answered HTTP %s: %s", res$value$status, substr(paste(as.character(body), collapse = " "), 1, 200))
  }
  json <- NULL
  if (is.null(r$error)) {
    content <- res$value$content
    if (is.raw(content)) content <- rawToChar(content)
    content <- paste(as.character(content), collapse = "")
    Encoding(content) <- "UTF-8"
    json <- extract_payload_json(content)
    if (is.null(json)) r$error <- sprintf("the page from the app's HTTP handler has no story data (%d characters)", nchar(content))
  }
  # If shiny's HTTP handler gives no story (its internals change between versions), build the page from the
  # app's own UI function, the one run_story() serves, and say which way was used.
  if (is.null(json)) {
    via <- capture_conditions({
      app <- holder$app %||% lumen::run_story(data_dir = data_dir)
      ui <- environment(app$httpHandler)$ui
      if (!is.function(ui)) stop("the app object has no UI function")
      html <- htmltools::renderTags(if (length(formals(ui))) ui(req) else ui())$html
      extract_payload_json(as.character(html))
    })
    if (!is.null(via$value)) {
      r$notes <- c(r$notes, paste("built from the app's UI function; shiny's HTTP handler gave:", r$error %||% "no page"))
      r$error <- NULL
      json <- via$value
    } else if (is.null(r$error)) {
      r$error <- via$error %||% "no story data in the page"
    }
  }
  r$findings <- run_findings(r, "shiny-page", W$cfg$perf_limit)
  if (!is.null(json)) r <- attach_payload(r, json, "shiny-page")
  r
}

# The session lumen's server gets in the tests: the messages it sends are recorded, the page's address
# is localhost, and everything else (userData, onSessionEnded, ...) is shiny's own test session.
stand_in_session <- function(session, record) {
  s <- new.env(parent = emptyenv())
  s$sendCustomMessage <- record
  s$clientData <- list(url_hostname = "127.0.0.1", url_port = "8765", url_protocol = "http:", url_pathname = "/", url_search = "")
  for (nm in setdiff(ls(session), ls(s))) local({
    k <- nm
    makeActiveBinding(k, function(v) {
      if (missing(v)) return(get(k, envir = session))
      # `session$userData$x <- 1` writes userData back: same object, nothing to do; otherwise pass it on
      if (!identical(v, get(k, envir = session))) try(assign(k, v, envir = session), silent = TRUE)
      invisible(v)
    }, s)
  })
  class(s) <- c("suite_session", "environment")
  s
}

# The app's server: the files uploaded, then the folder loaded (data_root = its parent).
# lumen's server function runs under shiny::testServer() with a stand-in session that provides the two
# things it uses (clientData$url_hostname, sendCustomMessage), so the test only relies on shiny's public
# API and works whatever shiny's internal mock session looks like (it changed between shiny versions).
# Locked apps (the page holds a stand-in, lock$server): before the password an upload (and a folder load)
# must be refused, then a wrong password must be refused, then the right one must send the study (the
# page's real data); the upload and the folder load follow.
out_shiny_server <- function(W, data_dir, files, folder = TRUE, locked = FALSE) {
  up <- output_result("shiny-upload")
  fo <- output_result("shiny-folder")
  pg <- NULL
  box <- new.env()
  box$msgs <- list()
  record <- function(type, message) {
    box$msgs[[length(box$msgs) + 1L]] <- list(type = type, ok = isTRUE(message$ok), message = message$message, json = message$json,
                                              nonce = message$nonce)
    invisible(NULL)
  }
  # the replies to one input (any message type: lumen's names may change)
  send <- function(session, ...) {
    n0 <- length(box$msgs)
    t1 <- Sys.time()
    session$setInputs(...)
    list(msgs = if (length(box$msgs) > n0) box$msgs[(n0 + 1L):length(box$msgs)] else list(),
         seconds = as.numeric(difftime(Sys.time(), t1, units = "secs")))
  }
  upload_input <- data.frame(name = basename(files), size = file.size(files), type = "", datapath = files, stringsAsFactors = FALSE)
  pw <- W$lock$app %||% W$lock$story
  res <- capture_conditions({
    app <- lumen::run_story(data_dir = data_dir, data_root = dirname(data_dir))
    lumen_server <- app$serverFuncSource()
    if (!is.function(lumen_server)) stop("run_story() returned no server function")
    shiny::testServer(function(input, output, session) {
      lumen_server(input, output, stand_in_session(session, record))
    }, {
      if (locked) {
        box$pre_upload <- send(session, lumen_story_files = upload_input)
        if (folder) box$pre_folder <- send(session, lumen_story_request = list(action = "folder", path = data_dir, nonce = "suite-folder-0"))
        if (!is.null(pw) && nzchar(pw)) {
          box$wrong <- send(session, lumen_story_auth = list(password = paste0("suite-wrong-", sample.int(1e6, 1)), nonce = "suite-auth-0"))
          box$auth <- send(session, lumen_story_auth = list(password = pw, nonce = "suite-auth-1"))
        }
      }
      if (!locked || isTRUE(box$auth$msgs[[length(box$auth$msgs)]]$ok)) {
        box$upload <- send(session, lumen_story_files = upload_input)
        if (folder) box$folder <- send(session, lumen_story_request = list(action = "folder", path = data_dir, nonce = "suite-folder"))
      }
    })
  })
  if (!is.null(res$error)) {
    up <- fill_run(up, res)
    up$findings <- run_findings(res, "shiny-upload")
    return(list(upload = up, folder = if (folder) fo))
  }
  last <- function(x) if (length(x$msgs)) x$msgs[[length(x$msgs)]]
  lockf <- new_findings()
  extra <- new_findings()
  if (locked) {
    C <- collector("shiny-page")
    pre <- last(box$pre_upload)
    if (isTRUE(pre$ok) && !is.null(pre$json)) C$add("ERROR", "LOCK-BYPASS", "Files could be uploaded to the locked app without the password: the study was sent back.")
    pf <- last(box$pre_folder)
    if (isTRUE(pf$ok) && !is.null(pf$json)) C$add("ERROR", "LOCK-BYPASS", "A folder could be loaded in the locked app without the password: the study was sent back.")
    if (is.null(pw) || !nzchar(pw)) {
      C$add("HARNESS", "LOCK-NO-PASSWORD", "The app is locked and the suite has no password (--password=): upload and folder load not checked.")
    } else {
      wr <- last(box$wrong)
      if (isTRUE(wr$ok)) C$add("ERROR", "LOCK-WRONG-ACCEPTED", "The locked app accepted a wrong password and sent the study.")
      else if (is.null(wr)) C$add("WARNING", "LOCK-WRONG-SILENT", "The locked app did not answer a wrong password.")
      au <- last(box$auth)
      if (is.null(au)) C$add("ERROR", "LOCK-UNLOCK", "The locked app did not answer the password.")
      else if (!isTRUE(au$ok)) C$add("ERROR", "LOCK-UNLOCK", "The locked app refused the password.", au$message)
      else {
        pf2 <- payload_findings(au$json, "shiny-page")
        extra <- pf2$findings
        pg <- list(payload = pf2$payload, bytes = pf2$bytes, seconds = box$auth$seconds)
      }
    }
    lockf <- rbind(C$get(), extra)
  }
  up$warnings <- fo$warnings <- res$warnings
  up$seconds <- box$upload$seconds %||% NA_real_
  fo$seconds <- box$folder$seconds %||% NA_real_
  if (is.null(box$upload)) {
    up$notes <- "not run: the app stayed locked"
    up$skipped <- TRUE
    if (folder) { fo$notes <- up$notes; fo$skipped <- TRUE }
    return(list(upload = up, folder = if (folder) fo, page = pg, lock = lockf))
  }
  rf <- reply_findings(last(box$upload), "shiny-upload", "Upload of the files (app server)",
                       seconds = up$seconds, perf_limit = W$cfg$perf_limit)
  up$findings <- rbind(run_findings(list(warnings = res$warnings), "shiny-upload"), rf$findings)
  up["payload"] <- list(rf$payload)
  up$json_bytes <- rf$bytes %||% NA_real_
  if (!folder) return(list(upload = up, page = pg, lock = lockf))
  rf <- reply_findings(last(box$folder), "shiny-folder", "Loading the folder (app server, data_root)",
                       seconds = fo$seconds, perf_limit = W$cfg$perf_limit)
  fo$findings <- rf$findings
  fo["payload"] <- list(rf$payload)
  fo$json_bytes <- rf$bytes %||% NA_real_
  list(upload = up, folder = fo, page = pg, lock = lockf)
}

# The app served on localhost and used through a browser: page, upload, folder
out_shiny_live <- function(W, data_dir, out_dir, files) {
  r <- output_result("shiny-live")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  if (!W$bc$backend %in% c("chromote", "playwright")) {
    r$notes <- "not run: needs chromote or playwright"
    r$skipped <- TRUE
    return(r)
  }
  t_all <- Sys.time()
  port <- free_port()
  url <- sprintf("http://127.0.0.1:%d/", port)
  log_out <- file.path(out_dir, "shiny-stdout.txt")
  log_err <- file.path(out_dir, "shiny-stderr.txt")
  proc <- tryCatch(callr::r_bg(shiny_app_process, args = list(libs = W$libs, data_dir = data_dir, port = port, max_mb = W$cfg$max_upload_mb),
                               libpath = W$libs, user_profile = FALSE, stdout = log_out, stderr = log_err, supervise = TRUE),
                   error = function(e) e)
  if (inherits(proc, "error")) {
    r$error <- paste("could not start the app:", conditionMessage(proc))
    r$findings <- run_findings(r, "shiny-live")
    return(r)
  }
  on.exit(try(proc$kill(), silent = TRUE), add = TRUE)
  up <- FALSE
  t0 <- Sys.time()
  while (as.numeric(difftime(Sys.time(), t0, units = "secs")) < W$cfg$startup_timeout) {
    if (!proc$is_alive()) break
    if (!is.null(http_get(paste0(url, "shared/shiny.min.js"), timeout = 5)) || !is.null(http_get(paste0(url, "shared/shiny.js"), timeout = 5))) {
      up <- TRUE
      break
    }
    Sys.sleep(0.2)
  }
  if (!up) {
    r$error <- sprintf("the app did not start within %d s%s", W$cfg$startup_timeout, if (!proc$is_alive()) " (process exited)" else "")
  } else {
    # replies and the page get bounded waits, so a page that never answers cannot use up the study's time
    pr <- browser_client_probe(W$bc, url, W$cfg$probe_mode, upload_files = files, folder_path = data_dir, return_payload = TRUE,
                               timeout = min(W$cfg$browser_timeout, 120), reply_timeout = min(W$cfg$browser_timeout, 60),
                               password = W$lock$app %||% W$lock$story)
    r$browser <- pr
    r$findings <- probe_harness(pr, "shiny-live")
    if (isTRUE(pr$ok)) {
      r$seconds <- pr$load_s %||% NA_real_
      r <- attach_payload(r, pr$page_json, "shiny-live")
      # a locked page holds a stand-in; the study comes from the server once the password is entered
      standin <- payload_of(r)
      if (isTRUE(standin$meta$lock$server)) {
        r$findings <- rbind(r$findings, check_lock(standin, "shiny-live", W$lock, W$real_ids, pr$page_json))
        r["payload"] <- list(NULL)
        if (!is.null(pr$auth_json)) r <- attach_payload(r, pr$auth_json, "shiny-live")
        r$notes <- c(r$notes, "locked page: the study was sent by the app after the password")
      }
      r$findings <- rbind(r$findings, lock_browser_findings(pr$main$lock, "shiny-live"))
      if (!is.null(payload_of(r))) r$findings <- rbind(r$findings, browser_findings(pr, "shiny-live", payload_of(r)))
      for (kind in c("upload", "folder")) {
        what <- if (kind == "upload") "Uploading the files through the page" else "Loading the folder from the page"
        rf <- reply_findings(pr[[paste0(kind, "_msg")]], "shiny-live", what, pr[[paste0(kind, "_error")]], pr[[paste0(kind, "_s")]] %||% NA,
                             W$cfg$perf_limit)
        r$findings <- rbind(r$findings, rf$findings,
                            if (!is.null(rf$payload)) browser_findings(pr, "shiny-live", rf$payload, paste0("after_", kind)))
        r$live[[kind]] <- rf$payload
      }
    }
  }
  try(proc$kill(), silent = TRUE)
  lines <- c(if (file.exists(log_err)) readLines(log_err, warn = FALSE), if (file.exists(log_out)) readLines(log_out, warn = FALSE))
  r$findings <- rbind(r$findings, shiny_log_findings(lines, "shiny-live"), if (!is.null(r$error)) run_findings(r, "shiny-live"))
  r$seconds <- as.numeric(difftime(Sys.time(), t_all, units = "secs"))
  r
}
