# Worker: an R session started once per run (several run in parallel, see
# R/scheduler.R). It loads the suite, lumen and a browser once, then runs whole
# studies: generate the data, then for each format write the files, run every
# output, check the pages in the browser, check the data, delete the files.
# It writes its current step to status/worker-<id>.json for the dashboard.

worker_init <- function(ctx) {
  t0 <- Sys.time()
  .libPaths(unique(c(ctx$libs, .libPaths())))
  options(lumen.suite.dir = ctx$suite_dir, warn = 1)
  for (f in ctx$files) sys.source(file.path(ctx$suite_dir, "R", f), envir = globalenv())
  suite_platform_setup()
  if (ctx$id > 0 && identical(ctx$cfg$fault, "boot")) stop("simulated start-up failure (--fault=boot)")
  if (ctx$id > 0 && identical(ctx$cfg$fault, "hang")) Sys.sleep(3600)
  suppressPackageStartupMessages({
    loadNamespace("lumen")
    for (p in c("haven", "arrow", "jsonlite", "knitr", "rmarkdown", "shiny")) loadNamespace(p)
  })
  W <- new.env(parent = emptyenv())
  W$id <- ctx$id
  W$libs <- ctx$libs
  W$run_dir <- ctx$run_dir
  W$cfg <- ctx$cfg
  W$quarto <- ctx$quarto
  W$status_file <- file.path(ctx$run_dir, "status", sprintf("worker-%d.json", ctx$id))
  W$tmp <- file.path(tempdir(), "suite")
  dir.create(W$tmp, showWarnings = FALSE, recursive = TRUE)
  js <- paste(readLines(system.file("story", "lumen-story.js", package = "lumen"), warn = FALSE), collapse = "\n")
  block <- regmatches(js, regexpr("var COUNTRIES = \\{[^}]*\\}", js))
  W$lock <- lock_config(ctx$cfg$password %||% "auto")
  W$env_cfg <- list(
    lock = W$lock,
    subject_vars = unique(c(lumen::story_subject_vars(), eval(formals(lumen::story_data)$filter_vars),
                            eval(formals(lumen::story_data)$subgroup_vars))),
    js_countries = regmatches(block, gregexpr("[A-Z]{3}(?=: \\[)", block, perl = TRUE))[[1]]
  )
  worker_status(W, "starting the browser")
  W$bc <- browser_client_start(ctx$browser, W$tmp)
  assign(".W", W, envir = globalenv())
  worker_status(W, "ready")
  list(
    ok = TRUE, seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")), env_cfg = W$env_cfg,
    browser_error = W$bc$error, r = R.version.string, lumen = as.character(utils::packageVersion("lumen")),
    packages = vapply(c("arrow", "haven", "shiny", "jsonlite", "knitr", "rmarkdown"), function(p) as.character(utils::packageVersion(p)), "")
  )
}

worker_stop <- function() {
  W <- get0(".W", envir = globalenv())
  if (!is.null(W$bc)) browser_client_stop(W$bc)
  invisible(TRUE)
}

worker_status <- function(W, step, study = NULL, format = NULL) {
  W$last_step <- step
  x <- list(worker = W$id, step = step, study_id = study$study_id, study_name = study$study_name, format = format,
            since = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3"), pid = Sys.getpid())
  tmp <- paste0(W$status_file, ".tmp")
  dir.create(dirname(tmp), showWarnings = FALSE, recursive = TRUE)
  writeLines(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"), tmp)
  file.rename(tmp, W$status_file)
  if (is.function(W$on_status)) W$on_status()
  invisible(NULL)
}

payload_key <- function(p, kind) paste(kind, rlang::hash(normalise_payload(p)))

rename_output <- function(f, output) {
  if (nrow(f)) f$output <- output
  f
}

#' Run one study (every format) in this worker. Any error of the suite itself is caught here and
#' reported on the study (what it was doing, the error, the R calls), keeping the formats already done.
worker_run_study <- function(task) {
  W <- get(".W", envir = globalenv())
  acc <- new.env()
  acc$st <- list(spec = task$spec, formats = list(), worker = W$id)
  acc$t0 <- Sys.time()
  calls <- NULL
  res <- tryCatch(withCallingHandlers(worker_run_study_impl(task, acc), error = function(e) calls <<- sys.calls()),
                  error = function(e) e)
  if (!inherits(res, "error")) return(res)
  st <- acc$st
  C <- collector(acc$fmt %||% "worker")
  C$add("HARNESS", "WORKER-ERROR", sprintf("The suite failed while '%s': %s", W$last_step %||% "running the study", conditionMessage(res)),
        format_calls(calls))
  if (!is.null(acc$fmt)) {
    done <- acc$res %||% list()
    kept <- tryCatch(do.call(rbind, c(list(new_findings()), lapply(done, `[[`, "findings"))), error = function(e) new_findings())
    outs <- tryCatch(lapply(done, summarise_output), error = function(e) list())
    st$formats[[acc$fmt]] <- list(outputs = outs, findings = rbind(kept, C$get()), done = TRUE, error = conditionMessage(res))
  } else {
    st$gen_findings <- rbind(st$gen_findings, C$get())
  }
  st$done <- TRUE
  st$seconds <- as.numeric(difftime(Sys.time(), acc$t0, units = "secs"))
  unlink(file.path(W$run_dir, "work", task$spec$study_id), recursive = TRUE)
  worker_status(W, "idle")
  st
}

# the R calls that led to an error, innermost last (for the report)
format_calls <- function(calls) {
  if (!length(calls)) return(NA_character_)
  txt <- vapply(calls, function(x) substr(gsub("\\s+", " ", paste(deparse(x, nlines = 1L), collapse = " ")), 1, 90), "")
  txt <- txt[!grepl("^(base::|withCallingHandlers|tryCatch|tryCatchList|tryCatchOne|doTryCatch|withOneRestart|withRestarts|\\.handleSimpleError|h\\(|stop\\(|function\\(|FUN\\()", txt)]
  paste("R calls:", paste(utils::tail(txt, 8), collapse = " \u2192 "))
}

worker_run_study_impl <- function(task, acc) {
  W <- get(".W", envir = globalenv())
  spec <- task$spec
  sid <- spec$study_id
  cfg <- W$cfg
  t_study <- Sys.time()
  st <- acc$st
  worker_status(W, "generating the datasets", spec)
  t0 <- Sys.time()
  gen <- tryCatch(generate_study(spec, cfg$max_patients), error = function(e) e)
  st$gen_seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (inherits(gen, "error")) {
    C <- collector("generate")
    C$add("HARNESS", "GENERATE-ERROR", sprintf("The data generator failed for this study: %s", conditionMessage(gen)))
    st$gen_findings <- C$get()
    st$done <- TRUE
    worker_status(W, "idle")
    return(st)
  }
  st$N <- gen$truth$N
  st$notes <- gen$truth$notes
  acc$st <- st
  st$datasets <- data.frame(dataset = names(gen$datasets), rows = vapply(gen$datasets, nrow, 1L),
                            cols = vapply(gen$datasets, ncol, 1L), stringsAsFactors = FALSE)
  W$real_ids <- as.character(gen$datasets$ADSL$USUBJID %||% character(0))
  work <- file.path(W$run_dir, "work", sid)
  probe_cache <- list()
  payloads <- list()
  harness <- character(0)
  for (fmt in task$formats) {
    acc$fmt <- fmt
    t_fmt <- Sys.time()
    fs <- list(outputs = list(), findings = new_findings())
    data_dir <- file.path(work, fmt, "data")
    out_dir <- file.path(work, fmt, "outputs")
    worker_status(W, sprintf("writing the .%s files", fmt), spec, fmt)
    w <- tryCatch(write_study_files(gen$datasets, data_dir, fmt, spec, gen$truth), error = function(e) e)
    if (inherits(w, "error")) {
      fs$error <- conditionMessage(w)
      C <- collector("write")
      C$add("HARNESS", "WRITE-ERROR", sprintf("The %s files could not be written: %s", fmt, conditionMessage(w)))
      fs$findings <- C$get()
    } else {
      fs$write <- w[c("manifest", "extras")]
      harness <- c(harness, w$harness_notes[!grepl("write_sas\\(\\)` was deprecated|write_xpt", w$harness_notes)])
      files <- list.files(data_dir, pattern = sprintf("\\.%s$", fmt), ignore.case = TRUE, full.names = TRUE)
      res <- list()
      timing <- c(write = sum(w$manifest$seconds))
      tick <- Sys.time()
      lap <- function(name) {
        timing[[name]] <<- as.numeric(difftime(Sys.time(), tick, units = "secs"))
        tick <<- Sys.time()
      }
      locked <- FALSE
      step <- function(label) {
        acc$res <- res  # outputs done so far, kept in the report if the suite itself fails later
        worker_status(W, label, spec, fmt)
      }
      if ("html" %in% cfg$outputs) { step("HTML output"); res$html <- out_html(W, data_dir, file.path(out_dir, "html")) }
      if (identical(cfg$fault, "study") && fmt == "parquet") stop("simulated failure inside a study (--fault=study)")
      if (identical(cfg$fault, "stuck") && fmt == "parquet") Sys.sleep(3600)
      if ("quarto" %in% cfg$outputs) {
        step("Quarto output (template)")
        res$quarto <- out_quarto_knit(W, data_dir, file.path(out_dir, "quarto"))
        if (fmt %in% task$quarto_cli) { step("Quarto output (render)"); res[["quarto-cli"]] <- out_quarto_cli(W, data_dir, file.path(out_dir, "quarto-cli")) }
      }
      if ("shiny" %in% cfg$outputs) {
        step("Shiny app: page")
        res[["shiny-page"]] <- out_shiny_page(W, data_dir)
        # a locked app serves a stand-in page (lock$server): the study must not be in it; the server sends it
        # after the password (checked in out_shiny_server)
        standin <- payload_of(res[["shiny-page"]])
        locked <- isTRUE(standin$meta$lock$server)
        if (locked) {
          res[["shiny-page"]]$findings <- rbind(res[["shiny-page"]]$findings, check_lock(standin, "shiny-page", W$lock, W$real_ids))
          res[["shiny-page"]]["payload"] <- list(NULL)
          res[["shiny-page"]]$notes <- c(res[["shiny-page"]]$notes, "locked page (stand-in); the study data come from the app after the password")
        }
        # the folder load runs the same build as the page once the path is accepted: every study in the
        # full profile, the sampled ones (with the live app) in the quick profile
        folder <- cfg$shiny_live == "all" || fmt %in% task$shiny_live || cfg$profile == "full"
        step(if (locked) "Shiny app: password, upload and folder" else if (folder) "Shiny app: upload and folder" else "Shiny app: upload")
        sv <- out_shiny_server(W, data_dir, files, folder = folder, locked = locked)
        if (locked) {
          res[["shiny-page"]]$findings <- rbind(res[["shiny-page"]]$findings, sv$lock)
          if (!is.null(sv$page$payload)) res[["shiny-page"]]["payload"] <- list(sv$page$payload)
        }
        res[["shiny-upload"]] <- sv$upload
        if (!is.null(sv$folder)) res[["shiny-folder"]] <- sv$folder
        if (fmt %in% task$shiny_live) { step("Shiny app: live, in the browser"); res[["shiny-live"]] <- out_shiny_live(W, data_dir, file.path(out_dir, "shiny-live"), files) }
      }
      lap("outputs")
      # browser checks of the story pages; the same story (same data, same kind of page) is checked once
      if (W$bc$backend != "none" && !identical(cfg$probe_mode, "none")) {
        for (o in intersect(c("html", "quarto-cli"), names(res))) {
          r <- res[[o]]
          if (is.null(r$file) || is.null(payload_of(r))) next
          step(sprintf("browser check: %s page", if (o == "html") "HTML" else "Quarto"))
          key <- payload_key(payload_of(r), o)
          hit <- probe_cache[[key]]
          if (!is.null(hit)) {
            r$findings <- rbind(r$findings, rename_output(hit$findings, o))
            r$notes <- c(r$notes, sprintf("browser check shared with the %s files (same story)", hit$format))
            r$browser <- hit$summary
          } else {
            pr <- browser_client_probe(W$bc, r$file, cfg$probe_mode, timeout = cfg$browser_timeout, password = W$lock$story)
            bf <- rbind(probe_harness(pr, o), lock_browser_findings(pr$main$lock, o), browser_findings(pr, o, payload_of(r)))
            r$findings <- rbind(r$findings, bf)
            r$browser <- pr
            probe_cache[[key]] <- list(findings = bf, format = fmt, summary = pr)
          }
          res[[o]] <- r
        }
      }
      lap("browser")
      # the lock of the HTML and Quarto pages (salt + hash: the password is checked in the page)
      for (o in intersect(c("html", "quarto", "quarto-cli"), names(res))) {
        if (!is.null(payload_of(res[[o]]))) res[[o]]$findings <- rbind(res[[o]]$findings, check_lock(payload_of(res[[o]]), o, W$lock))
      }
      for (o in names(res)) res[[o]]$status <- status_of(res[[o]])
      # data checks: what the story shows vs the data (on the HTML output), and every output vs it
      step("checking the story data")
      pl <- list()
      for (o in names(res)) {
        if (!is.null(payload_of(res[[o]]))) pl[[o]] <- payload_of(res[[o]])
        live <- res[[o]][["live", exact = TRUE]]
        for (k in names(live)) if (is.list(live[[k]])) pl[[sprintf("%s (%s)", o, k)]] <- live[[k]]
      }
      ref <- if (!is.null(pl$html)) "html" else if (length(pl)) names(pl)[1] else NULL
      data_f <- new_findings()
      guarded <- function(label, expr) {
        tryCatch(expr, error = function(e) {
          C <- collector(sprintf("data (%s)", ref %||% "-"))
          C$add("HARNESS", "CHECK-ERROR", sprintf("The check '%s' could not run: %s", label, conditionMessage(e)))
          C$get()
        })
      }
      if (!is.null(ref)) {
        data_f <- guarded("story data vs source data", check_payload(pl[[ref]], gen, spec, W$env_cfg, output = sprintf("data (%s)", ref), format = fmt))
        data_f <- rbind(data_f, guarded("same story in every output", check_cross_output(pl, ref)))
        payloads[[fmt]] <- pl[[ref]]
      }
      if (!is.null(res$html)) data_f <- rbind(data_f, guarded("datasets read", check_datasets_read(res$html$messages, names(gen$datasets), w$extras)))
      fs$findings <- rbind(do.call(rbind, c(list(new_findings()), lapply(res, `[[`, "findings"))), data_f)
      fs$outputs <- lapply(res, summarise_output)
      fs$locked <- locked || any(vapply(res, function(r) is.list(payload_of(r)) && !is.null(payload_of(r)$meta$lock), logical(1)))
      lap("checks")
      fs$timing <- timing
      fs$seconds <- as.numeric(difftime(Sys.time(), t_fmt, units = "secs"))
      keep_out <- cfg$keep_outputs == "all" || (cfg$keep_outputs == "failed" && any(fs$findings$severity == "ERROR"))
      if (!keep_out) unlink(out_dir, recursive = TRUE)
      if (!isTRUE(cfg$keep_data)) unlink(data_dir, recursive = TRUE)
      rm(res, pl)
    }
    # uploads are copied by lumen into the session's temp folder: remove them (harness housekeeping)
    unlink(list.files(tempdir(), pattern = "^lumen-upload-", full.names = TRUE), recursive = TRUE)
    fs$done <- TRUE
    st$formats[[fmt]] <- fs
    acc$st <- st
    acc$fmt <- NULL
    acc$res <- NULL
    # what is done so far, for the scheduler if this study is stopped for taking too long
    try(saveRDS(st, file.path(W$run_dir, "status", sprintf("partial-%s.rds", sid)), compress = FALSE), silent = TRUE)
  }
  if (all(suite_formats() %in% names(payloads))) {
    st$cross <- tryCatch(check_cross_format(payloads[["sas7bdat"]], payloads[["parquet"]]), error = function(e) {
      C <- collector("cross-format")
      C$add("HARNESS", "CHECK-ERROR", paste("The SAS vs parquet comparison could not run:", conditionMessage(e)))
      C$get()
    })
  }
  if (!isTRUE(cfg$keep_data) && dir.exists(work) && !length(list.files(work, recursive = TRUE))) unlink(work, recursive = TRUE)
  st$harness <- unique(harness)
  st$done <- TRUE
  st$seconds <- as.numeric(difftime(Sys.time(), t_study, units = "secs"))
  rm(gen, payloads)
  invisible(gc(verbose = FALSE))
  worker_status(W, "idle")
  st
}

summarise_output <- function(r) {
  s <- r[c("output", "status", "seconds", "error", "bytes", "json_bytes", "notes")]
  s$browser <- if (!is.null(r$browser)) list(backend = r$browser$backend, ok = r$browser$ok, ready_ms = r$browser$main$ready_ms,
                                             sections = unlist(r$browser$main$sections), lock = r$browser$main$lock)
  s
}
