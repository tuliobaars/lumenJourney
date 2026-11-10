# Scheduler: runs the studies of a draw on a pool of workers (R sessions that
# keep lumen and a browser loaded), in parallel. Keeps status.json up to date
# (progress, time left, what each worker is doing, events, PASS/FAIL per
# study) for the dashboard and saves the state/report after every study.
# A file named STOP in the run folder stops the run (the dashboard's Stop button).

suite_files <- function() {
  c("utils.R", "catalog_references.R", "catalog.R", "vocab.R", "generate.R", "writers.R", "oracle.R", "tests.R",
    "browser.R", "outputs.R", "worker.R", "report.R", "report_html.R", "scheduler.R", "runner.R", "selftest.R", "dashboard.R", "doctor.R", "live.R")
}

# A minimal status.json before the workers start (the dashboard shows it)
write_phase <- function(run_dir, state, phase, text, error = NULL) {
  old <- tryCatch(jsonlite::fromJSON(file.path(run_dir, "status.json"), simplifyVector = TRUE, simplifyDataFrame = FALSE), error = function(e) NULL)
  events <- c(list(list(t = format(Sys.time(), "%H:%M:%S"), text = text, level = if (is.null(error)) "info" else "fail")), old$events %||% list())
  x <- list(run_id = state$run_id, phase = phase, error = error, started = format(state$started, "%Y-%m-%d %H:%M:%S"), updated = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            elapsed_s = round(as.numeric(difftime(Sys.time(), state$started, units = "secs")), 1),
            progress = list(studies_done = 0, studies_total = nrow(state$draw), pct = 0), events = events,
            studies = lapply(seq_len(nrow(state$draw)), function(i) list(order = i, study_id = state$draw$study_id[i], status = "QUEUED")))
  tmp <- file.path(run_dir, "status.json.tmp")
  writeLines(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"), tmp)
  file.rename(tmp, file.path(run_dir, "status.json"))
  suite_log(text)
}

worker_boot <- function(ctx) {
  for (f in ctx$files) sys.source(file.path(ctx$suite_dir, "R", f), envir = globalenv())
  worker_init(ctx)
}

worker_ctx <- function(id, env, cfg, run_dir) {
  list(id = id, suite_dir = normalizePath(suite_dir(), winslash = "/"), files = suite_files(), libs = env$libs,
       run_dir = run_dir, cfg = cfg, quarto = env$quarto, browser = env$browser)
}

# Start a worker's R session without waiting (callr's own start-up limit is 3 s, too short for a busy
# computer); the scheduler polls it: booting -> starting (loading the suite, lumen, the browser) -> idle.
new_worker <- function(id, env, cfg, run_dir, attempt = 1L) {
  w <- list(id = id, task = NULL, since = Sys.time(), attempt = attempt, ctx = worker_ctx(id, env, cfg, run_dir))
  rs <- tryCatch(callr::r_session$new(callr::r_session_options(libpath = env$libs, user_profile = FALSE), wait = FALSE),
                 error = function(e) e)
  if (inherits(rs, "error")) {
    w$state <- "failed"
    w$error <- paste("the R session could not be started:", conditionMessage(rs))
    return(w)
  }
  w$rs <- rs
  w$state <- "booting"
  w
}

# The message of an error returned by a callr session (the original error, not the wrapper)
callr_message <- function(msg) {
  e <- msg$error
  if (is.null(e)) return(msg$message %||% "unknown error")
  inner <- e$parent %||% e
  txt <- conditionMessage(inner)
  call <- tryCatch(deparse1(conditionCall(inner)), error = function(x) "")
  if (nzchar(call) && call != "NULL") txt <- paste0(txt, " [in ", substr(call, 1, 120), "]")
  txt
}

# relative cost of a study, for the time-left estimate
study_cost <- function(spec, cfg, n_formats) {
  n <- min(spec$n_patients, cfg$max_patients)
  n_formats * (3 + n * spec$n_datasets * max(1, spec$n_scheduled_visits) / 2500)
}

run_scheduler <- function(state, catalog, env, cfg, run_dir) {
  sdir <- file.path(run_dir, "status")
  dir.create(sdir, showWarnings = FALSE, recursive = TRUE)
  unlink(list.files(sdir, full.names = TRUE))
  unlink(file.path(run_dir, "STOP"))
  draw <- state$draw
  specs <- lapply(draw$study_id, function(id) as.list(catalog[match(id, catalog$study_id), ]))
  names(specs) <- draw$study_id
  cost <- vapply(seq_len(nrow(draw)), function(i) study_cost(specs[[i]], cfg, length(draw$formats[[i]])), 0)
  names(cost) <- draw$study_id
  queue <- draw$study_id[!vapply(draw$study_id, function(id) isTRUE(state$studies[[id]]$done), logical(1))]
  n_workers <- max(1L, min(as.integer(cfg$workers), length(queue)))
  sampled <- sample_heavy_checks(draw, cfg)
  # longest first (the live app and the Quarto render weigh most): the run ends sooner, without a long
  # study starting last. The report keeps the draw order.
  heavy <- vapply(draw$study_id, function(id) 40 * length(sampled$live[[id]]) + 15 * length(sampled$quarto[[id]]), 0)
  cost <- cost + heavy / 3
  queue <- queue[order(-cost[queue])]
  ev <- new.env()
  ev$events <- list()
  ev$last_write <- Sys.time() - 10
  ev$last_report <- Sys.time()
  ev$tests <- list()
  ev$counts <- c(ERROR = 0, WARNING = 0, ATTENTION = 0)
  for (id in names(state$studies)) if (isTRUE(state$studies[[id]]$done)) {
    ev$tests[[id]] <- study_tests(state$studies[[id]], cfg$fail_on)
  }
  if (length(state$studies)) {
    f0 <- all_findings(state)
    ev$counts[] <- vapply(names(ev$counts), function(k) sum(f0$severity == k), 0)
  }
  log_event <- function(text, level = "info") {
    ev$events <- c(list(list(t = format(Sys.time(), "%H:%M:%S"), text = text, level = level)), utils::head(ev$events, 199))
    suite_log(text)
  }
  t_start <- Sys.time()
  done_time <- 0
  done_cost <- sum(cost[draw$study_id %in% names(Filter(function(s) isTRUE(s$done), state$studies))])
  workers <- list()
  in_process <- identical(as.integer(cfg$workers), 0L)
  if (length(queue) && !in_process) {
    log_event(sprintf("Starting %d workers for %d studies", n_workers, length(queue)))
    for (k in seq_len(n_workers)) workers[[k]] <- new_worker(k, env, cfg, run_dir)
  }
  stopped <- FALSE
  ev$warned <- character(0)

  write_status <- function(phase, force = FALSE, error = NULL) {
    if (!force && as.numeric(difftime(Sys.time(), ev$last_write, units = "secs")) < 0.5) return(invisible())
    ev$last_write <- Sys.time()
    elapsed <- as.numeric(difftime(Sys.time(), t_start, units = "secs"))
    running <- Filter(function(w) !is.null(w$task), workers)
    if (in_process && !is.null(ev$inproc_task)) running <- c(running, list(list(task = ev$inproc_task, since = ev$inproc_since %||% Sys.time())))
    run_cost <- sum(vapply(running, function(w) cost[[w$task]], 0))
    run_done <- sum(vapply(running, function(w) {
      rate <- if (is.numeric(ev$rate) && is.finite(ev$rate)) ev$rate else 1
      min(0.9, as.numeric(difftime(Sys.time(), w$since, units = "secs")) / max(1, cost[[w$task]] * rate))
    }, 0) * vapply(running, function(w) cost[[w$task]], 0))
    total_cost <- sum(cost)
    finished_cost <- sum(cost[names(cost) %in% names(Filter(function(s) isTRUE(s$done), state$studies))])
    rate <- if (done_cost > 0 && done_time > 0) done_time / done_cost else NA_real_
    ev$rate <- rate
    # time left: the queued studies shared by the workers, and each running study's own rest (a study
    # over its estimate gets a bit more), whichever ends later
    eta <- if (is.na(rate)) NA_real_ else {
      rest <- vapply(running, function(w) {
        el <- as.numeric(difftime(Sys.time(), w$since, units = "secs"))
        max(cost[[w$task]] * rate - el, 0.2 * el, 2)
      }, 0)
      queued <- sum(cost[queue]) * rate
      max(0, if (length(rest)) max(rest) else 0, (sum(rest) + queued) / max(1, length(workers)))
    }
    wstat <- lapply(c(workers, if (in_process) list(list(id = 0L, state = ev$inproc_state %||% "busy", task = ev$inproc_task, since = ev$inproc_since %||% Sys.time()))), function(w) {
      f <- file.path(sdir, sprintf("worker-%d.json", w$id))
      s <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(f), error = function(e) NULL)
      since <- if (!is.null(s$since)) as.POSIXct(s$since, format = "%Y-%m-%dT%H:%M:%OS") else NA
      secs <- if (!is.na(since)) as.numeric(difftime(Sys.time(), since, units = "secs")) else NA
      key <- paste(w$id, w$task, s$step, s$format)
      if (!is.null(w$task) && isTRUE(secs > cfg$step_warn) && !key %in% ev$warned) {
        ev$warned <- c(ev$warned, key)
        log_event(sprintf("Worker %d has been on '%s' (%s, %s) for %s", w$id, s$step %||% "?", w$task, s$format %||% "-", fmt_secs(secs)), "warn")
      }
      list(id = w$id, state = w$state, study_id = w$task, study_name = if (!is.null(w$task)) specs[[w$task]]$study_name,
           step = if (!is.null(w$task) || w$state == "starting") s$step %||% w$state
                  else if (w$state == "booting") "starting R" else if (w$state == "failed") paste("could not start:", w$error) else w$state,
           format = s$format,
           step_seconds = if (!is.na(since)) round(as.numeric(difftime(Sys.time(), since, units = "secs")), 1) else NA,
           study_seconds = if (!is.null(w$task)) round(as.numeric(difftime(Sys.time(), w$since, units = "secs")), 1) else NA)
    })
    studies <- lapply(seq_len(nrow(draw)), function(i) {
      id <- draw$study_id[i]
      st <- state$studies[[id]]
      tt <- ev$tests[[id]]
      w <- Filter(function(w) identical(w$task, id), workers)
      list(order = i, study_id = id, study_name = specs[[id]]$study_name, area = specs[[id]]$therapeutic_area,
           status = if (!is.null(tt)) tt$verdict else if (length(w) || identical(ev$inproc_task, id)) "RUNNING" else "QUEUED",
           n_fail = tt$n_fail, n_tests = tt$n_tests, seconds = st$seconds, worker = if (length(w)) w[[1]]$id else st$worker)
    })
    verdicts <- vapply(studies, `[[`, "", "status")
    status <- list(
      run_id = state$run_id, phase = phase, error = error, started = format(state$started, "%Y-%m-%d %H:%M:%S"),
      updated = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed_s = round(elapsed, 1), eta_s = if (is.na(eta)) NULL else round(eta),
      progress = list(studies_done = sum(verdicts %in% c("PASS", "FAIL", "ERROR")), studies_total = nrow(draw),
                      pct = round(100 * min(1, (finished_cost + run_done) / max(total_cost, 1e-9)), 1)),
      counts = list(pass = sum(verdicts == "PASS"), fail = sum(verdicts == "FAIL"), error = sum(verdicts == "ERROR"),
                    running = sum(verdicts == "RUNNING"), queued = sum(verdicts == "QUEUED"),
                    findings_error = ev$counts[["ERROR"]], findings_warning = ev$counts[["WARNING"]],
                    findings_attention = ev$counts[["ATTENTION"]]),
      workers = wstat, studies = studies, events = ev$events,
      config = list(profile = cfg$profile, workers = if (in_process) 0L else length(workers), formats = cfg$formats, outputs = cfg$outputs,
                    max_patients = cfg$max_patients, fail_on = cfg$fail_on, draw = state$draw_note, browser = state$env$browser_note,
                    quarto = state$env$quarto_note)
    )
    tmp <- file.path(run_dir, "status.json.tmp")
    writeLines(jsonlite::toJSON(status, auto_unbox = TRUE, null = "null", na = "null", digits = NA), tmp, useBytes = TRUE)
    file.rename(tmp, file.path(run_dir, "status.json"))
    live_service(0)   # in-process runs: answer the live page between steps
    invisible()
  }

  state$phase <- "running"
  write_status("starting workers", TRUE)
  on.exit({
    for (w in Filter(function(w) !is.null(w$rs), workers)) {
      if (identical(w$state, "idle")) try(w$rs$run(function() worker_stop()), silent = TRUE)
      try(w$rs$close(), silent = TRUE)
    }
  }, add = TRUE)

  restart <- function(k) {
    try(workers[[k]]$rs$kill(), silent = TRUE)
    log_event(sprintf("Restarting worker %d", workers[[k]]$id), "warn")
    workers[[k]] <<- new_worker(workers[[k]]$id, env, cfg, run_dir)
  }
  record <- function(id, st) {
    force(st)   # (it may read the partial results removed below)
    unlink(file.path(sdir, sprintf("partial-%s.rds", id)))
    tt <- study_tests(st, cfg$fail_on)
    st$tests <- tt
    state$studies[[id]] <<- st
    ev$tests[[id]] <- tt
    sev <- c(st$gen_findings$severity, unlist(lapply(st$formats, function(fs) fs$findings$severity)), st$cross$severity)
    for (k in names(ev$counts)) ev$counts[[k]] <- ev$counts[[k]] + sum(sev == k)
    state$harness <<- unique(c(state$harness, st$harness))
    # the state after every study (the dashboard reads it); the Markdown / HTML reports at most every 15 s
    reports <- as.numeric(difftime(Sys.time(), ev$last_report, units = "secs")) > 15
    save_state(state, run_dir, reports = reports)
    if (reports) ev$last_report <- Sys.time()
    i <- match(id, draw$study_id)
    log_event(sprintf("[%d/%d] %s %s \u2014 %s (%d of %d tests failed, %s)", i, nrow(draw), tt$verdict, id, specs[[id]]$study_name,
                      tt$n_fail, tt$n_tests, fmt_secs(st$seconds %||% NA)), if (tt$verdict == "PASS") "pass" else "fail")
    write_status(state$phase %||% "running", TRUE)   # status.json in step with the saved state
  }
  assign_next <- function(k) {
    id <- queue[1]
    queue <<- queue[-1]
    i <- match(id, draw$study_id)
    task <- list(spec = specs[[id]], formats = draw$formats[[i]], quarto_cli = sampled$quarto[[id]], shiny_live = sampled$live[[id]])
    workers[[k]]$rs$call(function(task) worker_run_study(task), list(task = task))
    workers[[k]]$state <<- "busy"
    workers[[k]]$task <<- id
    workers[[k]]$since <<- Sys.time()
    log_event(sprintf("Worker %d: %s \u2014 %s (%s)", workers[[k]]$id, id, specs[[id]]$study_name, paste(task$formats, collapse = " then ")))
  }
  # the time a study may take: study_timeout, plus time for its live Shiny app in the browser and its Quarto
  # render (each has its own bounded waits)
  study_limit <- function(id) cfg$study_timeout + 300 * length(sampled$live[[id]]) + 120 * length(sampled$quarto[[id]])
  harness_study <- function(id, msg) {
    C <- collector("worker")
    C$add("HARNESS", "WORKER-ERROR", msg)
    st <- list(spec = specs[[id]], formats = list(), gen_findings = C$get(), done = TRUE, seconds = NA_real_)
    # keep the formats the worker finished before it was stopped
    pf <- file.path(sdir, sprintf("partial-%s.rds", id))
    part <- if (file.exists(pf)) tryCatch(readRDS(pf), error = function(e) NULL)
    if (is.list(part) && length(part$formats)) {
      st$formats <- part$formats
      st$N <- part$N
      st$notes <- c(part$notes, sprintf("Formats finished before the worker was stopped: %s.", toString(names(part$formats))))
      st$datasets <- part$datasets
    }
    unlink(pf)
    st
  }

  finish_task <- function(k, msg) {
    id <- workers[[k]]$task
    workers[[k]]$task <<- NULL
    ok <- identical(msg$code, 200L) && is.null(msg$error) && is.list(msg$result)
    if (ok) {
      done_time <<- done_time + (msg$result$seconds %||% 0)
      done_cost <<- done_cost + cost[[id]]
      workers[[k]]$state <<- "idle"
      if (length(queue)) assign_next(k)   # keep the worker busy while the result is saved
      record(id, msg$result)
    } else {
      crashed <- !identical(msg$code, 200L) || !workers[[k]]$rs$is_alive()
      record(id, harness_study(id, sprintf("The worker %s on this study: %s", if (crashed) "crashed" else "failed", callr_message(msg))))
      if (crashed) restart(k) else workers[[k]]$state <<- "idle"
    }
  }

  while (length(workers)) {
    if (file.exists(file.path(run_dir, "STOP")) && !stopped) {
      stopped <- TRUE
      queue <- character(0)
      log_event("Stop requested: finishing without the remaining studies", "warn")
      for (k in seq_along(workers)) if (!is.null(workers[[k]]$task)) {
        try(workers[[k]]$rs$kill(), silent = TRUE)
        workers[[k]]$task <- NULL
        workers[[k]]$state <- "stopped"
      }
      break
    }
    for (k in seq_along(workers)) {
      w <- workers[[k]]
      if (w$state %in% c("failed", "stopped")) next
      age <- as.numeric(difftime(Sys.time(), w$since, units = "secs"))
      st <- tryCatch(w$rs$poll_process(0), error = function(e) "dead")
      if (w$state %in% c("booting", "starting")) {
        problem <- NULL
        if (st == "ready") {
          msg <- w$rs$read()
          if (w$state == "booting") {
            if (identical(msg$code, 201L)) {
              w$rs$call(worker_boot, list(ctx = w$ctx))
              workers[[k]]$state <- "starting"
            } else problem <- paste("the R session did not start:", callr_message(msg))
          } else if (identical(msg$code, 200L) && is.null(msg$error)) {
            if (is.null(state$env$worker_cfg)) {
              state$env$worker_cfg <- msg$result$env_cfg
              state$env$r <- msg$result$r
              state$env$pkg_note <- paste(sprintf("%s %s", names(msg$result$packages), msg$result$packages), collapse = ", ")
              state$env$lock_note <- lock_note(msg$result$env_cfg$lock)
              log_event(paste("Password lock:", state$env$lock_note))
            }
            workers[[k]]$state <- "idle"
            log_event(sprintf("Worker %d ready in %s", w$id, fmt_secs(age)))
          } else problem <- paste("loading the suite and lumen failed:", callr_message(msg))
        } else if (st == "dead" || !w$rs$is_alive()) {
          problem <- "the R session exited while starting"
        } else if (age > cfg$worker_start_timeout) {
          problem <- sprintf("not ready after %s (worker_start_timeout)", fmt_secs(age))
        }
        if (!is.null(problem)) {
          try(w$rs$kill(), silent = TRUE)
          if (w$attempt < 3L) {
            log_event(sprintf("Worker %d could not start (%s): trying again", w$id, problem), "warn")
            workers[[k]] <- new_worker(w$id, env, cfg, run_dir, attempt = w$attempt + 1L)
          } else {
            workers[[k]]$state <- "failed"
            workers[[k]]$error <- problem
            ev$worker_error <- problem
            log_event(sprintf("Worker %d could not start: %s", w$id, problem), "fail")
          }
        }
        next
      }
      if (w$state == "busy") {
        timed_out <- as.numeric(difftime(Sys.time(), w$since, units = "secs")) > study_limit(w$task)
        if (st == "ready") {
          finish_task(k, w$rs$read())
          next
        }
        if (timed_out || st == "dead" || !w$rs$is_alive()) {
          id <- w$task
          workers[[k]]$task <- NULL
          record(id, harness_study(id, if (timed_out) sprintf("Timed out after %s (study_timeout, with time for its live app and Quarto render).", fmt_secs(study_limit(id))) else "The worker's R session died."))
          restart(k)
        }
      }
      if (workers[[k]]$state == "idle" && length(queue)) assign_next(k)
    }
    alive <- vapply(workers, function(w) !w$state %in% c("failed", "stopped"), logical(1))
    if (!any(alive)) break                                   # no worker could start: fall back below
    busy <- any(vapply(workers, function(w) w$state %in% c("busy", "starting", "booting"), logical(1)))
    if (!length(queue) && !busy) break
    write_status("running")
    live_service(0.1)   # waits 0.1 s, answering the live page meanwhile
  }
  # workers = 0, or no worker could start: run the remaining studies in this R process, one at a time
  if (length(queue) && !stopped) {
    if (!in_process) {
      log_event(sprintf("No worker could start (%s). Running the studies in this R process, one at a time.", ev$worker_error %||% "unknown"), "warn")
      state$harness <- unique(c(state$harness, paste("Workers could not start:", ev$worker_error %||% "unknown", "- the studies ran in the main R process, one at a time.")))
      in_process <- TRUE
    }
    ctx <- worker_ctx(0L, env, cfg, run_dir)
    ctx$files <- character(0)
    old_libs <- .libPaths()
    init <- tryCatch(worker_init(ctx), error = function(e) e)
    if (inherits(init, "error")) stop("lumen could not be loaded in this R process either: ", conditionMessage(init), call. = FALSE)
    if (is.null(state$env$worker_cfg)) state$env$worker_cfg <- init$env_cfg
    if (is.null(state$env$lock_note)) state$env$lock_note <- lock_note(init$env_cfg$lock)
    W0 <- get(".W", envir = globalenv())
    W0$on_status <- function() write_status("running", TRUE)
    while (length(queue)) {
      if (file.exists(file.path(run_dir, "STOP"))) {
        stopped <- TRUE
        log_event("Stop requested: finishing without the remaining studies", "warn")
        break
      }
      id <- queue[1]
      queue <- queue[-1]
      i <- match(id, draw$study_id)
      ev$inproc_task <- id
      ev$inproc_since <- Sys.time()
      log_event(sprintf("In process: %s \u2014 %s", id, specs[[id]]$study_name))
      res <- tryCatch(worker_run_study(list(spec = specs[[id]], formats = draw$formats[[i]], quarto_cli = sampled$quarto[[id]],
                                            shiny_live = sampled$live[[id]])),
                      error = function(e) harness_study(id, paste("The study failed:", conditionMessage(e))))
      ev$inproc_task <- NULL
      done_time <- done_time + (res$seconds %||% 0)
      done_cost <- done_cost + cost[[id]]
      record(id, res)
      write_status("running", TRUE)
    }
    try(worker_stop(), silent = TRUE)
    .libPaths(old_libs)
  }
  state$stopped <- stopped
  state$phase <- if (stopped) "stopped" else "done"
  state$finished <- Sys.time()
  save_state(state, run_dir)
  write_status(state$phase, TRUE)
  state
}

# Studies that get the heavy checks (real Quarto render, live Shiny app in a browser)
sample_heavy_checks <- function(draw, cfg) {
  pick <- function(mode) {
    out <- stats::setNames(rep(list(character(0)), nrow(draw)), draw$study_id)
    if (mode == "all") {
      for (i in seq_len(nrow(draw))) out[[i]] <- draw$formats[[i]]
    } else if (mode == "sample") {
      # one study per format: the first studies of the draw (different ones when possible)
      used <- character(0)
      for (fmt in cfg$formats) {
        cand <- which(vapply(draw$formats, function(f) fmt %in% f, logical(1)) & !draw$study_id %in% used)
        if (!length(cand)) cand <- which(vapply(draw$formats, function(f) fmt %in% f, logical(1)))
        if (length(cand)) {
          out[[cand[1]]] <- c(out[[cand[1]]], fmt)
          used <- c(used, draw$study_id[cand[1]])
        }
      }
    }
    out
  }
  list(quarto = pick(cfg$quarto_cli), live = pick(cfg$shiny_live))
}
