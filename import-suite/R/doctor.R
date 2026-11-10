# Doctor: checks, step by step, everything the suite needs on this computer and
# prints a PASS / FAIL report with timings (also saved as results/doctor-<time>.txt).
#   Rscript import-suite/run_suite.R --doctor

run_doctor <- function(lumen = "source", browser = "auto", chrome = NULL, python = NULL, quarto = "auto", quarto_bin = NULL,
                       out_dir = NULL, study = NULL) {
  sdir <- normalizePath(suite_dir(), winslash = "/")
  project <- suite_project(sdir)
  out_dir <- out_dir %||% file.path(sdir, "results")
  run_dir <- file.path(out_dir, paste0("doctor-", format(Sys.time(), "%Y%m%d-%H%M%S")))
  dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)
  lines <- character(0)
  n_fail <- 0L
  say <- function(...) {
    x <- paste0(...)
    lines <<- c(lines, x)
    cat(x, "\n", sep = "")
  }
  check <- function(name, expr, warn_only = FALSE) {
    t0 <- Sys.time()
    res <- tryCatch(withCallingHandlers(force(expr), message = function(m) invokeRestart("muffleMessage")), error = function(e) e)
    secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    ok <- !inherits(res, "error") && !isFALSE(res$ok)
    detail <- if (inherits(res, "error")) conditionMessage(res) else res$detail %||% ""
    tag <- if (ok) "PASS" else if (warn_only) "WARN" else "FAIL"
    if (tag == "FAIL") n_fail <<- n_fail + 1L
    say(sprintf("  [%s] %-44s %7s  %s", tag, name, fmt_secs(secs), gsub("\n", " | ", detail)))
    invisible(if (inherits(res, "error")) NULL else res)
  }

  say("Lumen import suite - doctor (", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ")")
  say("")
  say("System")
  mem <- total_memory_gb()
  say(sprintf("  OS %s %s (%s) | %s | %d cores | %s GB memory | default workers: %d", os_name(), Sys.info()[["release"]], R.version$arch,
              R.version.string, cpu_cores(), if (is.finite(mem)) format(round(mem, 1)) else "?", default_workers()))
  say(sprintf("  RStudio: %s | renv: %s | working folder: %s", if (nzchar(Sys.getenv("RSTUDIO"))) "yes" else "no",
              if (nzchar(Sys.getenv("RENV_PROJECT"))) Sys.getenv("RENV_PROJECT") else "not active", getwd()))
  say(sprintf("  suite: %s%s", sdir, if (grepl(" ", sdir)) " (the path has spaces: supported)" else ""))
  say("  library paths: ", paste(.libPaths(), collapse = " ; "))
  mv <- grep("^Malloc", names(Sys.getenv()), value = TRUE)
  if (length(mv)) say("  note: Malloc* variables still set: ", toString(mv))
  say("")

  say("Packages")
  need <- c("arrow", "haven", "jsonlite", "callr", "processx", "knitr", "rmarkdown", "shiny", "rlang", "htmltools")
  opt <- c("chromote", "quarto")
  vers <- vapply(c(need, opt), function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_), "")
  say("  ", paste(sprintf("%s %s", names(vers), ifelse(is.na(vers), "(missing)", vers)), collapse = ", "))
  check("required packages", list(ok = !anyNA(vers[need]), detail = if (anyNA(vers[need])) paste("missing:", toString(need[is.na(vers[need])])) else "all present"))
  say("")

  say("Suite")
  catalog <- check("study catalog", {
    cat <- read_catalog(file.path(sdir, "catalog", "lumen_study_catalog.parquet"))
    list(ok = nrow(cat) > 0, detail = sprintf("%d studies x %d columns", nrow(cat), ncol(cat)), cat = cat)
  })$cat
  env <- check(sprintf("lumen (%s)", lumen), {
    cfg0 <- list(lumen = lumen, out_dir = out_dir, browser = browser, chrome = chrome, python = python, quarto = quarto,
                 quarto_bin = quarto_bin, outputs = c("html", "quarto", "shiny"), formats = suite_formats())
    e <- utils::capture.output(env <- prepare_environment(cfg0, project, run_dir))
    list(ok = TRUE, detail = paste(env$summary$lumen_note, "|", env$summary$browser_note, "|", env$summary$quarto_note), env = env)
  })$env
  if (is.null(env) || is.null(catalog)) {
    say("")
    say("Stopped: fix the failures above first.")
    return(doctor_end(lines, run_dir, n_fail))
  }
  say("")

  say("Worker (an R session with lumen loaded; the suite runs several in parallel)")
  cfg <- utils::modifyList(suite_defaults(), suite_profiles()$quick)
  cfg <- utils::modifyList(cfg, list(max_patients = 40L, quarto_cli = "none", shiny_live = "none", keep_outputs = "all",
                                     workers = 1L, fail_on = "warning"))
  cfg$probe_mode <- "quick"  # the browser is checked separately below
  w <- new_worker(1L, env, cfg, run_dir)
  wait <- function(rs, timeout) {
    t0 <- Sys.time()
    while (as.numeric(difftime(Sys.time(), t0, units = "secs")) < timeout) {
      st <- rs$poll_process(200)
      if (st == "ready") return(rs$read())
      if (!rs$is_alive()) return(list(code = 501L, message = "the R session exited"))
    }
    list(code = 0L, message = sprintf("no answer after %s", fmt_secs(timeout)))
  }
  started <- check("start an R session", {
    if (identical(w$state, "failed")) stop(w$error)
    m <- wait(w$rs, 180)
    list(ok = identical(m$code, 201L), detail = if (identical(m$code, 201L)) "ready" else callr_message(m))
  })
  booted <- if (!is.null(started)) check("load the suite, lumen and the browser in it", {
    w$rs$call(worker_boot, list(ctx = w$ctx))
    m <- wait(w$rs, 300)
    ok <- identical(m$code, 200L) && is.null(m$error)
    list(ok = ok, detail = if (ok) sprintf("lumen %s, R %s", m$result$lumen, m$result$r) else callr_message(m), lock = m$result$env_cfg$lock)
  })
  if (!is.null(booted)) say("         Password lock: ", lock_note(booted$lock))
  pw <- booted$lock$story
  if (is.null(booted)) {
    say("")
    say("The worker could not start: the suite falls back to running studies in the main R process (slower).")
    try(w$rs$kill(), silent = TRUE)
  } else {
    sid <- study %||% catalog$study_id[which(catalog$uses_ADTTE & catalog$uses_ADRS & catalog$uses_ADLB & catalog$n_arms >= 2)[1]]
    spec <- as.list(catalog[match(sid, catalog$study_id), ])
    res <- check(sprintf("one small study (%s, 40 participants)", sid), {
      w$rs$call(function(task) worker_run_study(task), list(task = list(spec = spec, formats = suite_formats(), quarto_cli = character(0),
                                                                         shiny_live = character(0))))
      m <- wait(w$rs, 300)
      if (!identical(m$code, 200L) || !is.null(m$error)) stop(callr_message(m))
      st <- m$result
      harness <- c(st$gen_findings$message, unlist(lapply(st$formats, function(fs) fs$findings$message[fs$findings$severity == "HARNESS"])))
      list(ok = !length(harness), detail = if (length(harness)) paste(harness, collapse = " | ") else sprintf("%s in %s", study_tests(st)$verdict, fmt_secs(st$seconds)), st = st)
    })
    if (!is.null(res$st)) {
      for (fmt in names(res$st$formats)) {
        fs <- res$st$formats[[fmt]]
        for (o in names(fs$outputs)) {
          x <- fs$outputs[[o]]
          errs <- fs$findings$message[fs$findings$output == o & fs$findings$severity %in% c("ERROR", "HARNESS")]
          say(sprintf("         %-9s %-13s %-9s %7s  %s", fmt, o, x$status, fmt_secs(x$seconds %||% NA), paste(c(x$error, utils::head(errs, 2)), collapse = " | ")))
        }
      }
    }
    html <- list.files(file.path(run_dir, "work"), pattern = "story\\.html$", recursive = TRUE, full.names = TRUE)[1]
    say("")
    say("Browser")
    check(sprintf("browser check (%s)", env$browser$backend), {
      if (env$browser$backend == "none") return(list(ok = FALSE, detail = env$browser$note))
      if (is.na(html)) stop("no story page to check (the study above failed)")
      bc <- browser_client_start(env$browser, run_dir)
      on.exit(browser_client_stop(bc))
      pr <- browser_client_probe(bc, html, "quick", timeout = 120, password = pw)
      if (!isTRUE(pr$ok)) stop(pr$harness_error %||% "failed")
      lk <- pr$main$lock
      list(ok = isTRUE(pr$main$ready) && !length(unlist(pr$main$all_errors)) && (is.null(lk) || isTRUE(lk$unlocked)),
           detail = paste0(sprintf("page ready in %d ms, %d JavaScript errors, %d page elements drawn", pr$main$ready_ms %||% NA, length(unlist(pr$main$all_errors)),
                                   pr$main$nodes %||% NA),
                           if (!is.null(lk)) sprintf("; locked page: wrong password %s, right password %s", lk$wrong %||% "not tried",
                                                     if (isTRUE(lk$unlocked)) "opened it" else paste("did not open it:", lk$message %||% "?"))))
    }, warn_only = TRUE)
    say("")
    say("Quarto")
    check(sprintf("quarto render (%s)", env$quarto$mode), {
      if (env$quarto$mode == "none") return(list(ok = FALSE, detail = env$quarto$note))
      data_dir <- file.path(run_dir, "doctor-data")
      w$rs$run(function(spec, dir) {
        g <- generate_study(spec, 40)
        write_study_files(g$datasets, dir, "parquet", spec, g$truth)
        TRUE
      }, list(spec = spec, dir = data_dir))
      r <- w$rs$run(function(dir, out) {
        r <- out_quarto_cli(get(".W", envir = globalenv()), dir, out)
        list(error = r$error, seconds = r$seconds, has = !is.null(payload_of(r)), notes = r$notes)
      }, list(dir = data_dir, out = file.path(run_dir, "quarto")))
      if (!is.null(r$error)) stop(r$error)
      list(ok = isTRUE(r$has), detail = paste(c(r$notes, sprintf("%s", fmt_secs(r$seconds))), collapse = ", "))
    }, warn_only = TRUE)
    say("")
    say("Shiny")
    check("live app on 127.0.0.1 (page over HTTP)", {
      data_dir <- file.path(run_dir, "doctor-data")
      port <- free_port()
      proc <- callr::r_bg(shiny_app_process, args = list(libs = env$libs, data_dir = data_dir, port = port, max_mb = NULL),
                          libpath = env$libs, user_profile = FALSE, supervise = TRUE,
                          stdout = file.path(run_dir, "shiny.log"), stderr = "2>&1")
      on.exit(try(proc$kill(), silent = TRUE))
      t0 <- Sys.time()
      page <- NULL
      while (is.null(page) && as.numeric(difftime(Sys.time(), t0, units = "secs")) < 120 && proc$is_alive()) {
        Sys.sleep(0.5)
        page <- http_get(sprintf("http://127.0.0.1:%d/", port), timeout = 60)
      }
      if (is.null(page)) stop("no page: ", paste(utils::tail(readLines(file.path(run_dir, "shiny.log"), warn = FALSE), 5), collapse = " | "))
      list(ok = !is.null(extract_payload_json(page)), detail = sprintf("page with the story in %s", fmt_secs(as.numeric(difftime(Sys.time(), t0, units = "secs")))))
    }, warn_only = TRUE)
    check(sprintf("live app in the browser (%s): page, password, upload, folder", env$browser$backend), {
      if (!env$browser$backend %in% c("chromote", "playwright")) return(list(ok = FALSE, detail = "needs chromote or playwright"))
      data_dir <- file.path(run_dir, "doctor-data")
      w$rs$call(function(dir, out) {
        W <- get(".W", envir = globalenv())
        files <- list.files(dir, pattern = "\\.parquet$", full.names = TRUE)
        r <- out_shiny_live(W, dir, out, files)
        f <- r$findings
        list(error = r$error, seconds = r$seconds, has = !is.null(payload_of(r)), lock = r$browser$main$lock,
             problems = f$message[f$severity %in% c("ERROR", "HARNESS")], upload = !is.null(r$live$upload), folder = !is.null(r$live$folder))
      }, list(dir = data_dir, out = file.path(run_dir, "shiny-live")))
      m <- wait(w$rs, 300)
      if (!identical(m$code, 200L) || !is.null(m$error)) stop(callr_message(m))
      r <- m$result
      if (!is.null(r$error)) stop(r$error)
      list(ok = isTRUE(r$has) && isTRUE(r$upload) && isTRUE(r$folder) && !length(r$problems),
           detail = paste(c(sprintf("%s; study shown: %s, upload: %s, folder: %s", fmt_secs(r$seconds), if (isTRUE(r$has)) "yes" else "no",
                                    if (isTRUE(r$upload)) "ok" else "no", if (isTRUE(r$folder)) "ok" else "no"),
                            if (!is.null(r$lock)) sprintf("locked page opened: %s", if (isTRUE(r$lock$unlocked)) "yes" else paste("no,", r$lock$message %||% "")),
                            utils::head(r$problems, 3)), collapse = " | "))
    }, warn_only = TRUE)
    try(w$rs$run(function() worker_stop()), silent = TRUE)
    try(w$rs$close(), silent = TRUE)
  }
  doctor_end(lines, run_dir, n_fail)
}

doctor_end <- function(lines, run_dir, n_fail) {
  lines <- c(lines, "", if (n_fail) sprintf("%d check(s) FAILED: see above.", n_fail) else "Everything needed works.",
             sprintf("Saved: %s", file.path(dirname(run_dir), paste0(basename(run_dir), ".txt"))))
  cat("\n", utils::tail(lines, 2)[1], "\n", sep = "")
  f <- file.path(dirname(run_dir), paste0(basename(run_dir), ".txt"))
  writeLines(lines, f)
  cat("Saved: ", f, "\n", sep = "")
  unlink(run_dir, recursive = TRUE)
  invisible(n_fail == 0)
}
