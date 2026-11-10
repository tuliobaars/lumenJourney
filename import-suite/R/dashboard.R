# Dashboard: a local Shiny app to start runs and follow them (progress, time
# left, what each worker is doing, events) and to read the results as PASS /
# FAIL per study and test. Runs execute in a background R process; the
# dashboard reads their status.json and state.rds. Runs started from the
# command line can be followed too.
#
# Authentication: none for now (agreed for agility). The app listens on
# 127.0.0.1 only, so it is reachable from this computer alone.

run_dashboard <- function(start = NULL, port = NULL, open = TRUE, out_dir = NULL) {
  need_pkgs("shiny", "the dashboard")
  app <- dashboard_app(start = start, out_dir = out_dir)
  suite_log("Dashboard: http://127.0.0.1:", port %||% "<port>", " (no login; this computer only)")
  shiny::runApp(app, host = "127.0.0.1", port = port %||% getOption("shiny.port"), launch.browser = isTRUE(open))
}

dashboard_css <- function() {
  "
body { margin: 0; background: #fff; }
.dash { max-width: 1180px; margin: 0 auto; padding: 30px 28px 80px; }
.dash .top { display: flex; align-items: flex-end; justify-content: space-between; gap: 20px; flex-wrap: wrap; }
.dash .bar { display: flex; gap: 8px; align-items: center; flex-wrap: wrap; margin: 16px 0 4px; }
.dash .btn { border: 1px solid #ced4da; background: #fff; border-radius: 6px; padding: 6px 14px; font: inherit; cursor: pointer; color: #212529; text-decoration: none; }
.dash .btn:hover { background: #f8f9fa; }
.dash .btn.primary { background: #1f4e9e; border-color: #1f4e9e; color: #fff; }
.dash .btn.danger { background: #fff; border-color: #d32f2f; color: #d32f2f; }
.dash select, .dash input[type=text], .dash input[type=number] { font: inherit; border: 1px solid #ced4da; border-radius: 6px; padding: 5px 8px; background: #fff; }
.dash .form-group { margin: 0; }
.dash .newrun { border: 1px solid #dee2e6; border-radius: 10px; padding: 16px 18px; margin: 12px 0; background: #fcfcfd; }
.dash .newrun .grid { display: grid; grid-template-columns: repeat(4, minmax(160px, 1fr)); gap: 12px 18px; }
.dash .newrun label { font-size: 13px; color: #495057; font-weight: 600; }
.dash .newrun .wide { grid-column: span 2; }
.dash .newrun .checkbox, .dash .newrun .checkbox-inline { font-weight: 400; }
.dash .newrun .shiny-input-container { width: 100% !important; }
.dash .bar .form-group { margin: 0; }
.dash .progress-card { border: 1px solid #dee2e6; border-radius: 10px; padding: 18px 20px; margin: 16px 0 10px; }
.dash .pline { display: flex; justify-content: space-between; align-items: baseline; gap: 16px; flex-wrap: wrap; }
.dash .pline .big { font-size: 22px; font-weight: 300; }
.dash .pline .eta { color: #495057; }
.dash .pbar { height: 14px; background: #e9ecef; border-radius: 7px; overflow: hidden; margin: 10px 0 6px; }
.dash .pbar > div { height: 100%; background: linear-gradient(90deg, #1f4e9e, #2e7d32); transition: width .5s; }
.dash .pbar.done > div { background: #2e7d32; }
.dash .pbar.stopped > div { background: #adb5bd; }
.dash .pbar.failed > div { background: #d32f2f; }
.dash .strip { display: flex; flex-wrap: wrap; gap: 4px; margin: 12px 0 4px; }
.dash .strip span { width: 22px; height: 22px; border-radius: 4px; background: #dee2e6; display: inline-block; }
.dash .strip span.PASS { background: #2e7d32; }
.dash .strip span.FAIL, .dash .strip span.ERROR { background: #d32f2f; }
.dash .strip span.RUNNING { background: #1565c0; animation: pulse 1s ease-in-out infinite alternate; }
@keyframes pulse { from { opacity: .45; } to { opacity: 1; } }
.dash .cols { display: grid; grid-template-columns: 1.1fr .9fr; gap: 18px; margin-top: 12px; }
.dash h3 { font-weight: 600; font-size: 14px; text-transform: uppercase; letter-spacing: .6px; color: #6c757d; margin: 6px 0 8px; }
.dash .worker { display: grid; grid-template-columns: 74px 1fr auto; gap: 10px; align-items: center; padding: 7px 0; border-bottom: 1px solid #f1f3f5; font-size: 14px; }
.dash .worker .w { color: #6c757d; font-size: 12.5px; }
.dash .worker .what b { color: #1f4e9e; font-weight: 600; }
.dash .worker .what small { display: block; color: #495057; }
.dash .worker .t { color: #6c757d; font-variant-numeric: tabular-nums; font-size: 12.5px; }
.dash .spin { display: inline-block; width: 10px; height: 10px; border: 2px solid #1565c0; border-right-color: transparent; border-radius: 50%; animation: rot .8s linear infinite; margin-right: 6px; vertical-align: -1px; }
.dash .idle .spin { display: none; }
@keyframes rot { to { transform: rotate(360deg); } }
.dash .log { max-height: 250px; overflow: auto; font-size: 13px; font-family: 'SFMono-Regular', Menlo, Consolas, monospace; }
.dash .log div { padding: 2px 0; color: #495057; }
.dash .log .pass { color: #2e7d32; }
.dash .log .fail { color: #d32f2f; }
.dash .log .warn { color: #b26a00; }
.dash .log .t { color: #adb5bd; margin-right: 8px; }
.dash .banner { border: 1px solid #f5c2c7; background: #fff5f5; color: #842029; border-radius: 10px; padding: 12px 16px; margin: 12px 0; }
.dash .banner b { display: block; margin-bottom: 4px; }
.dash .strip span.NOT { background: #fff; border: 1px dashed #adb5bd; }
.dash .console { white-space: pre-wrap; font-family: monospace; font-size: 12px; background: #fff5f5; border: 1px solid #f5c2c7; border-radius: 8px; padding: 10px; color: #842029; }
@media (max-width: 860px) { .dash .cols { grid-template-columns: 1fr; } .dash .newrun .grid { grid-template-columns: 1fr 1fr; } }
"
}

list_runs <- function(out_dir) {
  if (!dir.exists(out_dir)) return(character(0))
  d <- list.dirs(out_dir, recursive = FALSE, full.names = FALSE)
  d <- d[file.exists(file.path(out_dir, d, "state.rds")) | file.exists(file.path(out_dir, d, "status.json"))]
  d[order(file.mtime(file.path(out_dir, d)), decreasing = TRUE)]
}

read_json_safe <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch(jsonlite::fromJSON(path, simplifyVector = TRUE, simplifyDataFrame = FALSE), error = function(e) NULL)
}

read_rds_safe <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) NULL)
}

fmt_clock <- function(s) {
  if (is.null(s) || is.na(s)) return(NA_character_)
  s <- round(as.numeric(s))
  if (s < 60) sprintf("%d s", s) else if (s < 3600) sprintf("%d min %02d s", s %/% 60, s %% 60) else sprintf("%d h %02d min", s %/% 3600, (s %% 3600) %/% 60)
}

# Start a run in a background R process; returns the run id
start_background_run <- function(args, out_dir) {
  run_id <- args$run_id %||% format(Sys.time(), "%Y%m%d-%H%M%S")
  args$run_id <- run_id
  args$out_dir <- out_dir
  args$live <- FALSE   # the dashboard shows the run (no separate live page)
  run_dir <- file.path(out_dir, run_id)
  dir.create(run_dir, showWarnings = FALSE, recursive = TRUE)
  writeLines(jsonlite::toJSON(list(run_id = run_id, phase = "preparing", updated = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                                   events = list(list(t = format(Sys.time(), "%H:%M:%S"), text = "Starting the run", level = "info"))),
                              auto_unbox = TRUE), file.path(run_dir, "status.json"))
  proc <- callr::r_bg(function(suite_dir, args) {
    options(lumen.suite.dir = suite_dir)
    sys.source(file.path(suite_dir, "suite.R"), envir = globalenv(), chdir = TRUE)
    options(lumen.suite.dir = suite_dir)
    do.call(run_import_suite, args)
    invisible(TRUE)
  }, args = list(suite_dir = normalizePath(suite_dir(), winslash = "/"), args = args), libpath = .libPaths(),
  stdout = file.path(run_dir, "console.log"), stderr = "2>&1", supervise = TRUE, user_profile = FALSE)
  list(run_id = run_id, proc = proc)
}

dashboard_app <- function(start = NULL, out_dir = NULL) {
  out_dir <- out_dir %||% file.path(normalizePath(suite_dir(), winslash = "/"), "results")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  catalog_cols <- tryCatch(names(arrow::read_parquet(file.path(suite_dir(), "catalog", "lumen_study_catalog.parquet"), as_data_frame = FALSE)),
                           error = function(e) character(0))
  procs <- new.env()
  if (!is.null(start)) {
    s <- start_background_run(start, out_dir)
    procs[[s$run_id]] <- s$proc
    first_run <- s$run_id
  } else first_run <- list_runs(out_dir)[1]
  user <- Sys.getenv("USER", Sys.getenv("USERNAME", ""))

  ui <- shiny::fluidPage(
    title = "Lumen import tests",
    shiny::tags$head(shiny::tags$style(shiny::HTML(paste(results_css(), dashboard_css()))),
                     shiny::tags$script(shiny::HTML(results_js())),
                     shiny::tags$script(shiny::HTML("$(document).on('shiny:value', function (e) { if (e.name === 'results') setTimeout(function () { window.litInit && window.litInit(); }, 0); });"))),
    shiny::div(class = "dash lit",
      shiny::div(class = "top",
        shiny::div(shiny::h1("Lumen import tests"),
                   shiny::p(class = "lit-sub", paste(c(if (nzchar(user)) user, format(Sys.Date())), collapse = " \u00b7 ")),
                   shiny::p(class = "lit-sub", "SAS and parquet study files through the story: HTML, Quarto and Shiny. Passive: nothing is corrected.")),
        shiny::div(class = "bar",
          shiny::selectInput("run", NULL, choices = list_runs(out_dir), selected = first_run, width = "210px"),
          shiny::actionButton("new", "New run", class = "btn primary"),
          shiny::uiOutput("run_buttons", inline = TRUE))
      ),
      shiny::uiOutput("newrun"),
      shiny::uiOutput("progress"),
      shiny::uiOutput("results")
    )
  )

  server <- function(input, output, session) {
    show_form <- shiny::reactiveVal(is.null(first_run) || is.na(first_run))
    shiny::observeEvent(input$new, show_form(!show_form()))
    run_dir <- shiny::reactive({
      shiny::req(input$run)
      file.path(out_dir, input$run)
    })
    status <- shiny::reactivePoll(1000, session,
      checkFunc = function() { f <- file.path(run_dir(), "status.json"); if (file.exists(f)) file.mtime(f) else 0 },
      valueFunc = function() read_json_safe(file.path(run_dir(), "status.json")))
    state <- shiny::reactivePoll(3000, session,
      checkFunc = function() { f <- file.path(run_dir(), "state.rds"); if (file.exists(f)) file.mtime(f) else 0 },
      valueFunc = function() read_rds_safe(file.path(run_dir(), "state.rds")))
    # refresh the run list now and then (runs started from the command line or another window). While the
    # newest run is shown, a run that starts is followed automatically; a run picked by hand stays shown.
    session$userData$newest <- first_run
    shiny::observe({
      shiny::invalidateLater(3000)
      runs <- list_runs(out_dir)
      old <- shiny::isolate(session$userData$runs)
      if (!identical(runs, old)) {
        session$userData$runs <- runs
        cur <- shiny::isolate(input$run)
        new <- if (is.null(old)) character(0) else setdiff(runs, old)
        following <- is.null(cur) || !nzchar(cur) || identical(cur, session$userData$newest)
        sel <- if (following && length(new)) new[1] else if (!is.null(cur) && cur %in% runs) cur else runs[1]
        if (length(new)) session$userData$newest <- new[1]
        shiny::updateSelectInput(session, "run", choices = runs, selected = sel)
      }
    })

    running <- shiny::reactive({
      s <- status()
      !is.null(s) && s$phase %in% c("preparing", "installing lumen", "starting workers", "running")
    })

    output$run_buttons <- shiny::renderUI({
      rd <- run_dir()
      shiny::tagList(
        if (running()) shiny::actionButton("stop", "Stop", class = "btn danger"),
        if (!running() && file.exists(file.path(rd, "state.rds"))) shiny::actionButton("rerun", "Re-run this draw", class = "btn"),
        if (!running() && file.exists(file.path(rd, "state.rds"))) shiny::actionButton("rerun_failed", "Re-run failed", class = "btn"),
        if (file.exists(file.path(rd, "report.html"))) shiny::downloadButton("dl_html", "report.html", class = "btn"),
        if (file.exists(file.path(rd, "report.md"))) shiny::downloadButton("dl_md", "report.md", class = "btn"),
        if (file.exists(file.path(rd, "findings.csv"))) shiny::downloadButton("dl_csv", "findings.csv", class = "btn")
      )
    })
    for (f in c("html", "md", "csv")) local({
      ext <- f
      name <- c(html = "report.html", md = "report.md", csv = "findings.csv")[[ext]]
      output[[paste0("dl_", ext)]] <- shiny::downloadHandler(filename = function() paste0(input$run, "-", name),
                                                             content = function(file) file.copy(file.path(run_dir(), name), file))
    })
    shiny::observeEvent(input$stop, {
      writeLines("stop", file.path(run_dir(), "STOP"))
      shiny::showNotification("Stopping after the studies in progress\u2026", type = "warning")
    })
    launch <- function(args) {
      s <- start_background_run(args, out_dir)
      procs[[s$run_id]] <- s$proc
      session$userData$newest <- s$run_id
      runs <- list_runs(out_dir)
      shiny::updateSelectInput(session, "run", choices = unique(c(s$run_id, runs)), selected = s$run_id)
      show_form(FALSE)
    }
    shiny::observeEvent(input$rerun, launch(list(rerun = input$run)))
    shiny::observeEvent(input$rerun_failed, launch(list(rerun_failed = input$run)))

    output$newrun <- shiny::renderUI({
      if (!show_form()) return(NULL)
      d <- suite_defaults()
      shiny::div(class = "newrun",
        shiny::div(class = "grid",
          shiny::numericInput("n", "Studies to draw", 30, min = 1, max = 1000),
          shiny::textInput("seed", "Draw seed (empty: new draw)", ""),
          shiny::selectInput("profile", "Profile", c("quick (about 2 min)" = "quick", "full (every check, slow)" = "full")),
          shiny::numericInput("workers", "Parallel workers", default_workers(), min = 1, max = 32),
          shiny::checkboxGroupInput("formats", "Formats", c(".sas7bdat" = "sas7bdat", ".parquet" = "parquet"), d$formats, inline = TRUE),
          shiny::checkboxGroupInput("outputs", "Outputs", c(HTML = "html", Quarto = "quarto", Shiny = "shiny"), d$outputs, inline = TRUE),
          shiny::selectInput("plan", "Formats per study", c("every study in both (SAS, then parquet)" = "both", "half SAS, half parquet" = "split")),
          shiny::selectInput("fail_on", "A test fails on", c("errors and warnings" = "warning", "errors only" = "error", "also attention points" = "attention")),
          shiny::div(class = "wide", shiny::textInput("where", "Filter the catalog (R expression, optional)", "",
                                                      placeholder = "therapeutic_area == 'Oncology' & n_arms >= 3")),
          shiny::selectInput("stratify", "Spread the draw over", c("(no)" = "", catalog_cols[!grepl("^(pct_|age_|conv_|uses_|n_|race_|geo_|sex_|flag_)", catalog_cols)])),
          shiny::textInput("max_patients", "Participants per study (empty: profile)", "")
        ),
        shiny::div(style = "margin-top:12px", shiny::actionButton("go", "Start the run", class = "btn primary"))
      )
    })
    shiny::observeEvent(input$go, {
      args <- list(n = input$n, profile = input$profile, workers = input$workers, formats = input$formats, outputs = input$outputs,
                   plan = input$plan, fail_on = input$fail_on)
      if (nzchar(input$seed)) args$seed <- as.numeric(input$seed)
      if (nzchar(trimws(input$where))) args$where <- input$where
      if (nzchar(input$stratify)) args$stratify <- input$stratify
      if (nzchar(input$max_patients)) args$max_patients <- as.numeric(input$max_patients)
      if (!length(args$formats) || !length(args$outputs)) {
        shiny::showNotification("Choose at least one format and one output.", type = "error")
        return()
      }
      launch(args)
    })

    output$progress <- shiny::renderUI({
      s <- status()
      if (is.null(s)) return(NULL)
      proc <- procs[[input$run]]
      progress_ui(s, run_dir(), proc_dead = !is.null(proc) && !proc$is_alive())
    })

    live <- shiny::reactive({
      s <- status()
      if (is.null(s$studies)) return(NULL)
      stats::setNames(lapply(s$studies, `[[`, "status"), vapply(s$studies, `[[`, "", "study_id"))
    })
    live_key <- shiny::reactive(paste(unlist(live()), collapse = ","))
    output$results <- shiny::renderUI({
      st <- state()
      if (is.null(st)) return(NULL)
      live_key()
      s <- shiny::isolate(status())
      ended <- isTRUE(s$phase %in% c("done", "stopped", "failed")) || !is.null(st$finished)
      shiny::HTML(results_html(st, live = shiny::isolate(live()), ended = ended))
    })
  }
  shiny::shinyApp(ui, server)
}

# The progress card (phase, bar, counts, strip of studies, workers, activity) from a run's status.json:
# used by the dashboard and by the live page of console runs.
progress_ui <- function(s, run_dir, proc_dead = FALSE) {
  phase <- s$phase %||% "?"
  p <- s$progress %||% list(pct = 0, studies_done = 0, studies_total = NA)
  cnt <- s$counts %||% list()
  done <- phase %in% c("done", "stopped", "failed")
  eta <- if (done) NULL else if (!is.null(s$eta_s)) paste("about", fmt_clock(s$eta_s), "left") else if (phase == "running") "estimating the time left\u2026" else NULL
  head <- if (done) sprintf("%s after %s", switch(phase, stopped = "Stopped", failed = "Failed", "Finished"), fmt_clock(s$elapsed_s %||% 0))
          else sprintf("%s \u00b7 %s elapsed", switch(phase, preparing = "Preparing", `starting workers` = "Starting the workers", running = "Running", phase),
                       fmt_clock(s$elapsed_s %||% 0) %||% "0 s")
  strip <- if (length(s$studies)) shiny::div(class = "strip", lapply(s$studies, function(x) {
    st <- if (done && x$status == "QUEUED") "NOT" else x$status
    shiny::tags$span(class = st, title = sprintf("%s \u2014 %s: %s", x$study_id, x$study_name %||% "", if (st == "NOT") "not run" else x$status))
  }))
  fails <- Filter(function(e) identical(e$level, "fail") && !grepl("^\\[", e$text %||% ""), s$events %||% list())
  banner <- if (!is.null(s$error) || length(fails) || phase == "failed") {
    cl <- file.path(run_dir, "console.log")
    tail_txt <- if (phase == "failed" && file.exists(cl)) utils::tail(readLines(cl, warn = FALSE), 15)
    shiny::div(class = "banner",
      shiny::tags$b(if (phase == "failed") "The run failed" else "Problems while running"),
      if (!is.null(s$error)) shiny::div(s$error),
      lapply(utils::head(fails, 6), function(e) shiny::div(paste(e$t, e$text))),
      if (length(tail_txt)) shiny::div(class = "console", style = "margin-top:8px", paste(tail_txt, collapse = "\n")))
  }
  workers <- lapply(s$workers %||% list(), function(w) {
    busy <- !is.null(w$study_id)
    shiny::div(class = paste("worker", if (!busy) "idle"),
      shiny::span(class = "w", paste("Worker", w$id)),
      shiny::div(class = "what", if (busy) shiny::tagList(shiny::span(class = "spin"), shiny::tags$b(w$study_id), " ", w$study_name %||% "",
                                                           shiny::tags$small(paste(c(w$format, w$step), collapse = " \u00b7 ")))
                                  else shiny::span(class = if (identical(w$state, "failed")) "lit-muted" else "lit-muted",
                                                   style = if (identical(w$state, "failed")) "color:#842029",
                                                   if (identical(w$state, "booting")) shiny::tagList(shiny::span(class = "spin"), "starting R")
                                                   else if (identical(w$state, "starting")) shiny::tagList(shiny::span(class = "spin"), w$step %||% "loading lumen")
                                                   else w$step %||% "idle")),
      shiny::span(class = "t", if (busy && !is.null(w$step_seconds)) paste0(w$step_seconds, " s") else ""))
  })
  log <- lapply(utils::head(s$events %||% list(), 60), function(e) shiny::div(class = e$level %||% "info", shiny::span(class = "t", e$t), e$text))
  console <- NULL
  if (!done && !is.null(s$updated)) {
    age <- as.numeric(difftime(Sys.time(), as.POSIXct(s$updated), units = "secs"))
    cl <- file.path(run_dir, "console.log")
    if (isTRUE(proc_dead) || (age > 60 && file.exists(cl))) {
      txt <- if (file.exists(cl)) utils::tail(readLines(cl, warn = FALSE), 25) else character(0)
      console <- shiny::div(shiny::h3("The run stopped unexpectedly"), shiny::div(class = "console", paste(txt, collapse = "\n")))
    }
  }
  shiny::div(class = "progress-card",
    shiny::div(class = "pline", shiny::span(class = "big", head),
               shiny::span(class = "eta", paste(c(eta, sprintf("%s of %s studies", p$studies_done %||% 0, p$studies_total %||% "?")), collapse = " \u00b7 "))),
    shiny::div(class = paste("pbar", switch(phase, done = "done", stopped = "stopped", failed = "failed", "")),
               shiny::div(style = sprintf("width:%s%%", if (phase == "done") 100 else p$pct %||% 0))),
    shiny::div(class = "lit-kpis",
      shiny::div(class = "lit-kpi", shiny::tags$b(style = "color:#2e7d32", cnt$pass %||% 0), shiny::span("passed")),
      shiny::div(class = "lit-kpi", shiny::tags$b(style = "color:#d32f2f", (cnt$fail %||% 0) + (cnt$error %||% 0)), shiny::span("failed")),
      shiny::div(class = "lit-kpi", shiny::tags$b(cnt$running %||% 0), shiny::span("running")),
      shiny::div(class = "lit-kpi", shiny::tags$b(cnt$queued %||% 0), shiny::span("waiting")),
      shiny::div(class = "lit-kpi", shiny::tags$b(sprintf("%s / %s / %s", cnt$findings_error %||% 0, cnt$findings_warning %||% 0, cnt$findings_attention %||% 0)),
                 shiny::span("errors / warnings / attention points"))),
    banner, strip, console,
    if (!done) shiny::div(class = "cols",
      shiny::div(shiny::h3("What each worker is doing"), workers),
      shiny::div(shiny::h3("Activity"), shiny::div(class = "log", log)))
  )
}
