# Orchestrator: catalog -> draw -> studies run in parallel on a pool of workers
# (R/scheduler.R, R/worker.R): generate, write SAS, run the outputs, check, write
# parquet, run, check, compare formats, delete the data. The report, the
# PASS/FAIL page and the state are saved after every study.

# Profiles: `quick` (default, about two minutes for 30 studies) and `full`
# (every heavy check on every study). Any setting can be overridden.
suite_profiles <- function() {
  list(
    quick = list(max_patients = 150L, quarto_cli = "sample", shiny_live = "sample", probe_mode = "quick", study_timeout = 300L),
    full = list(max_patients = 2000L, quarto_cli = "all", shiny_live = "all", probe_mode = "full", study_timeout = 3600L)
  )
}

# one worker per core, limited by memory (a worker = R + lumen + a headless browser, about 1.2 GB; keep
# 40% of the memory free) and at most 8: an 8 GB laptop gets 4 workers, 16 GB gets 8
default_workers <- function() {
  cores <- cpu_cores()
  mem <- total_memory_gb()
  by_mem <- if (is.finite(mem)) floor(mem * 0.6 / 1.2) else cores
  max(1L, as.integer(min(cores, by_mem, 8L)))
}

suite_defaults <- function() {
  list(
    n = 30L, seed = NULL, studies = NULL, where = NULL, stratify = NULL,
    formats = c("sas7bdat", "parquet"), plan = "both",
    outputs = c("html", "quarto", "shiny"),
    profile = "quick", workers = NULL,
    max_patients = NULL, quarto_cli = NULL, shiny_live = NULL, probe_mode = NULL, study_timeout = NULL,
    fail_on = "warning",
    catalog = NULL, rebuild_catalog = FALSE, catalog_size = 1000L, catalog_seed = 20250611L,
    out_dir = NULL, run_id = NULL, resume = NULL, rerun = NULL, rerun_failed = NULL,
    keep_data = FALSE, keep_outputs = "failed",
    browser = "auto", chrome = NULL, python = NULL,
    quarto = "auto", quarto_bin = NULL,
    lumen = "source",
    timeout = 900L, startup_timeout = 120L, browser_timeout = 180L, perf_limit = 120, max_upload_mb = NULL,
    worker_start_timeout = 180L, step_warn = 90L,
    password = "auto",   # password of locked stories: "auto" (lumen's default), a text, or "none"
    live = TRUE, live_open = TRUE, live_port = NULL,   # live page of the run (console runs)
    fault = NULL, # internal: simulate failures to test the suite itself ("boot", "hang", "study")
    dry_run = FALSE
  )
}

#' Run the import stress test
#'
#' @param n number of studies to draw (default 30)
#' @param seed draw seed (NULL: a new random draw, printed and stored in the report)
#' @param studies explicit study IDs (skips the draw), e.g. c("LMS-0001", "LMS-0420")
#' @param where R expression filtering the catalog before the draw, e.g. "therapeutic_area == 'Oncology' & n_patients < 1000"
#' @param stratify catalog column to spread the draw over (proportional, at least one per group when n allows)
#' @param formats file formats ("sas7bdat", "parquet")
#' @param plan "both" (every study: SAS first, then parquet) or "split" (half of the studies SAS, half parquet)
#' @param outputs story outputs to run ("html", "quarto", "shiny")
#' @param profile "quick" (default: 150 participants, heavy checks on a sample) or "full"
#' @param workers parallel workers (default: CPU cores, limited by memory, at most 8); 0 runs every study in this R process
#' @param max_patients cap on generated participants per study (Inf: as specified); default from the profile
#' @param quarto_cli,shiny_live "all", "sample" (one study per format) or "none": real Quarto renders and live Shiny apps in a browser
#' @param probe_mode browser check of each story page: "full", "quick", "load" or "none"
#' @param fail_on a test FAILs on "error", "warning" (default) or "attention" findings
#' @param resume run ID to continue (skips what is done); rerun: run ID whose draw is repeated in a new run;
#'   rerun_failed: run ID whose studies with errors or warnings are repeated
#' @param keep_data keep the generated files after each study (default: deleted to free space)
#' @param keep_outputs "failed" (keep story files of steps with errors), "all" or "none"
#' @param browser "auto", "chromote", "playwright", "chrome" or "none"
#' @param quarto "auto", "cli", "rmarkdown" or "none"
#' @param lumen "source" (install this project's source into a private library) or "installed"
#' @param live open a live page of the run in the browser (updates by itself); live_open = FALSE only serves it
#'   (the address is printed), live_port = a fixed port
run_import_suite <- function(...) {
  cfg <- utils::modifyList(suite_defaults(), list(...))
  cfg$profile <- match.arg(cfg$profile, names(suite_profiles()))
  prof <- suite_profiles()[[cfg$profile]]
  for (k in names(prof)) if (is.null(cfg[[k]])) cfg[[k]] <- prof[[k]]
  cfg$workers <- cfg$workers %||% default_workers()
  cfg$fail_on <- match.arg(cfg$fail_on, c("error", "warning", "attention"))
  cfg$probe_mode <- match.arg(cfg$probe_mode, c("full", "quick", "load", "none"))
  for (k in c("quarto_cli", "shiny_live")) cfg[[k]] <- match.arg(cfg[[k]], c("all", "sample", "none"))
  sdir <- normalizePath(suite_dir(), winslash = "/", mustWork = TRUE)
  project <- suite_project(sdir)
  cfg$out_dir <- cfg$out_dir %||% file.path(sdir, "results")
  cfg$catalog <- cfg$catalog %||% file.path(sdir, "catalog", "lumen_study_catalog.parquet")
  cfg$outputs <- match.arg(cfg$outputs, c("html", "quarto", "shiny"), several.ok = TRUE)
  cfg$formats <- match.arg(cfg$formats, suite_formats(), several.ok = TRUE)
  cfg$plan <- match.arg(cfg$plan, c("both", "split"))
  cfg$keep_outputs <- match.arg(cfg$keep_outputs, c("failed", "all", "none"))
  need_pkgs(c("arrow", "haven", "jsonlite", "callr", "processx", "knitr", "rmarkdown", "shiny"))

  # ---- catalog ---------------------------------------------------------------------------------------
  if (isTRUE(cfg$rebuild_catalog) || !file.exists(cfg$catalog)) {
    suite_log(sprintf("Building the study catalog (%s studies, seed %s) ...", fmt_int(cfg$catalog_size), cfg$catalog_seed))
    catalog <- build_study_catalog(cfg$catalog_size, cfg$catalog_seed)
    write_catalog(catalog, dirname(cfg$catalog))
    suite_log("Catalog written: ", cfg$catalog)
  }
  catalog <- read_catalog(cfg$catalog)

  # ---- state: new run, resume or re-run ----------------------------------------------------------------
  state <- NULL
  if (!is.null(cfg$resume)) {
    sf <- file.path(cfg$out_dir, cfg$resume, "state.rds")
    if (!file.exists(sf)) stop("No run to resume: ", sf, call. = FALSE)
    state <- readRDS(sf)
    keep <- c("resume", "timeout", "browser", "chrome", "python", "quarto", "quarto_bin", "keep_data", "keep_outputs", "live", "live_open", "live_port")
    state$config[keep] <- cfg[keep]
    cfg <- state$config
    suite_log("Resuming run ", state$run_id)
  } else {
    draw <- make_draw(catalog, cfg)
    run_id <- cfg$run_id %||% format(Sys.time(), "%Y%m%d-%H%M%S")
    info <- catalog[match(draw$draw$study_id, catalog$study_id), c("study_name", "based_on", "therapeutic_area", "phase", "n_patients", "n_arms")]
    info <- info[, setdiff(names(info), names(draw$draw)), drop = FALSE]
    if (ncol(info)) draw$draw <- cbind(draw$draw, info)
    state <- list(run_id = run_id, config = cfg, started = Sys.time(), finished = NULL, catalog_n = nrow(catalog),
                  draw = draw$draw, draw_note = draw$note, format_note = draw$format_note, studies = list(), harness = character(0))
    state$rerun_cmd <- sprintf("Rscript import-suite/run_suite.R --rerun=%s", run_id)
  }
  run_dir <- file.path(cfg$out_dir, state$run_id)
  dir.create(run_dir, showWarnings = FALSE, recursive = TRUE)
  suite_log(sprintf("Run %s: %d studies -> %s", state$run_id, nrow(state$draw), run_dir))
  print_draw(state$draw, catalog)
  if (isTRUE(cfg$dry_run)) {
    utils::write.csv(draw_table(state$draw, catalog), file.path(run_dir, "draw.csv"), row.names = FALSE)
    suite_log("Dry run: draw written to ", file.path(run_dir, "draw.csv"))
    return(invisible(state))
  }

  # ---- the live page (console runs): serves the progress and results while the run goes on -------------
  if (isTRUE(cfg$live)) {
    write_phase(run_dir, state, "preparing", "Preparing the run")
    save_state(state, run_dir, reports = FALSE)
    live_start(run_dir, port = cfg$live_port, open = !identical(cfg$live_open, FALSE))
    on.exit(live_stop(), add = TRUE)
  }

  # ---- environment and the run (a failure is written to status.json for the dashboard) ------------------
  state <- tryCatch({
    # ---- environment -------------------------------------------------------------------------------------
    write_phase(run_dir, state, "preparing", "Preparing: lumen from the project source, Quarto, browser")
    env <- prepare_environment(cfg, project, run_dir)
    state$env <- env$summary
    state$harness <- unique(c(state$harness, env$harness))
    utils::write.csv(draw_table(state$draw, catalog), file.path(run_dir, "draw.csv"), row.names = FALSE)
    save_state(state, run_dir)

    suite_log(sprintf("Profile %s: %d workers, %s participants per study at most, Quarto render: %s, live Shiny app: %s, browser check: %s",
                      cfg$profile, cfg$workers, fmt_int(cfg$max_patients), cfg$quarto_cli, cfg$shiny_live, cfg$probe_mode))
    if (cfg$probe_mode == "none") env$browser <- list(backend = "none", note = "browser checks switched off (probe_mode = none)")
    state <- run_scheduler(state, catalog, env, cfg, run_dir)
    f <- all_findings(state)
    verdicts <- vapply(state$studies, function(st) study_tests(st, cfg$fail_on)$verdict %||% "?", "")
    suite_log(sprintf("%s in %s: %d PASS, %d FAIL, %d could not be tested (%d errors, %d warnings, %d attention points). Report: %s",
                      if (isTRUE(state$stopped)) "Stopped" else "Done", fmt_secs(as.numeric(difftime(state$finished, state$started, units = "secs"))),
                      sum(verdicts == "PASS"), sum(verdicts == "FAIL"), sum(verdicts == "ERROR"), sum(f$severity == "ERROR"), sum(f$severity == "WARNING"),
                      sum(f$severity == "ATTENTION"), file.path(run_dir, "report.html")))
    state
  }, error = function(e) {
    msg <- conditionMessage(e)
    state$phase <- "failed"
    state$error <- msg
    state$finished <- Sys.time()
    try(save_state(state, run_dir), silent = TRUE)
    write_phase(run_dir, state, "failed", paste("The run failed:", msg), error = msg)
    stop(e)
  })
  invisible(state)
}

save_state <- function(state, run_dir, reports = TRUE) {
  tmp <- file.path(run_dir, "state.rds.tmp")
  saveRDS(state, tmp, compress = FALSE)
  file.rename(tmp, file.path(run_dir, "state.rds"))
  if (!reports) return(invisible())
  writeLines(enc2utf8(render_report(state)), file.path(run_dir, "report.md"), useBytes = TRUE)
  writeLines(enc2utf8(render_report_html(state)), file.path(run_dir, "report.html"), useBytes = TRUE)
  write_findings_csv(state, file.path(run_dir, "findings.csv"))
}

# ---- draw ------------------------------------------------------------------------------------------------
make_draw <- function(catalog, cfg) {
  prev <- cfg$rerun %||% cfg$rerun_failed
  if (!is.null(prev)) {
    sf <- file.path(cfg$out_dir, prev, "state.rds")
    if (!file.exists(sf)) stop("No previous run: ", sf, call. = FALSE)
    old <- readRDS(sf)
    d <- old$draw
    note <- sprintf("same draw as run %s", prev)
    if (!is.null(cfg$rerun_failed)) {
      f <- all_findings(old)
      bad <- unique(f$study_id[f$severity %in% c("ERROR", "WARNING")])
      d <- d[d$study_id %in% bad, , drop = FALSE]
      note <- sprintf("studies with errors or warnings in run %s", prev)
    }
    return(list(draw = d, note = note, format_note = old$format_note))
  }
  pool <- catalog
  filt <- NULL
  if (!is.null(cfg$where) && nzchar(cfg$where)) {
    keep <- eval(parse(text = cfg$where), envir = catalog, enclos = baseenv())
    pool <- catalog[which(keep), , drop = FALSE]
    filt <- sprintf("filter `%s`: %d match", cfg$where, nrow(pool))
    if (!nrow(pool)) stop("No study matches --where=", cfg$where, call. = FALSE)
  }
  seed <- cfg$seed
  if (!is.null(cfg$studies)) {
    ids <- cfg$studies
    miss <- setdiff(ids, catalog$study_id)
    if (length(miss)) stop("Unknown study IDs: ", toString(miss), call. = FALSE)
    note <- "studies chosen by ID"
  } else {
    if (is.null(seed) || is.na(seed)) seed <- sample.int(.Machine$integer.max, 1)
    n <- min(cfg$n, nrow(pool))
    ids <- with_seed(seed, {
      if (!is.null(cfg$stratify)) {
        g <- as.character(pool[[cfg$stratify]])
        k <- allocate(table(g), n)
        if (n >= length(k)) k[] <- pmax(1L, k)
        while (sum(k) > n) { j <- which.max(k); k[j] <- k[j] - 1L }
        unlist(lapply(names(k), function(s) { x <- pool$study_id[g == s]; x[sample.int(length(x), min(k[[s]], length(x)))] }))
      } else pool$study_id[sample.int(nrow(pool), n)]
    })
    ids <- with_seed(seed + 1L, sample(ids))
    note <- sprintf("random draw, seed %s%s%s", seed, if (!is.null(cfg$stratify)) sprintf(", stratified by %s", cfg$stratify) else "",
                    if (!is.null(filt)) paste(",", filt) else "")
  }
  formats <- if (cfg$plan == "both" || length(cfg$formats) == 1) {
    rep(list(cfg$formats), length(ids))
  } else {
    fm <- with_seed((seed %||% 1L) + 2L, sample(rep(cfg$formats, length.out = length(ids))))
    as.list(fm)
  }
  format_note <- if (cfg$plan == "both") sprintf("every study in %s (in that order)", paste(cfg$formats, collapse = " then "))
                 else sprintf("split: each study in one format (%s)", paste(sprintf("%s %d", names(table(unlist(formats))), table(unlist(formats))), collapse = ", "))
  list(draw = data.frame(order = seq_along(ids), study_id = ids, formats = I(formats), stringsAsFactors = FALSE),
       note = note, format_note = format_note, seed = seed)
}

draw_table <- function(draw, catalog) {
  sp <- catalog[match(draw$study_id, catalog$study_id), c("study_id", "study_name", "based_on", "therapeutic_area", "phase", "design",
                                                           "n_arms", "n_patients", "primary_endpoint", "datasets_used", "diversity_score")]
  cbind(order = draw$order, sp, formats = vapply(draw$formats, paste, "", collapse = "+"))
}

print_draw <- function(draw, catalog) {
  t <- draw_table(draw, catalog)
  for (k in seq_len(nrow(t))) {
    suite_log(sprintf("%3d. %s  %-38s %-22s ph %-4s %d arms  N=%-6s %s", t$order[k], t$study_id[k], substr(t$based_on[k], 1, 38),
                      substr(t$therapeutic_area[k], 1, 22), t$phase[k], t$n_arms[k], fmt_int(t$n_patients[k]), t$formats[k]), .indent = 1)
  }
}

# ---- environment --------------------------------------------------------------------------------------------
prepare_environment <- function(cfg, project, run_dir) {
  harness <- character(0)
  libs <- .libPaths()
  lumen_note <- NULL
  if (identical(cfg$lumen, "source")) {
    lib <- install_lumen_source(project, file.path(cfg$out_dir, ".lib"))
    libs <- unique(c(lib$lib, .libPaths()))
    lumen_note <- sprintf("%s, installed from the project source (%s)%s", lib$version, project, if (lib$reused) ", cached build" else "")
  } else {
    if (!has_pkg("lumen")) stop("lumen is not installed (use --lumen=source)", call. = FALSE)
    lumen_note <- sprintf("%s, installed package (%s)", as.character(utils::packageVersion("lumen")), find.package("lumen"))
    harness <- c(harness, "lumen = installed: the installed package is tested, which may differ from the project source.")
  }
  env <- list(libs = libs)
  env$browser <- detect_browser(cfg$browser, cfg$chrome, cfg$python)
  if (env$browser$backend == "none") harness <- c(harness, paste("Browser checks did not run:", env$browser$note))
  else if (!is.null(env$browser$note)) harness <- c(harness, env$browser$note)
  env$quarto <- if ("quarto" %in% cfg$outputs) detect_quarto(cfg$quarto, cfg$quarto_bin) else list(mode = "none", note = "not requested")
  if (!is.null(env$quarto$note) && "quarto" %in% cfg$outputs) harness <- c(harness, env$quarto$note)
  if ("sas7bdat" %in% cfg$formats) {
    harness <- c(harness, paste("SAS files are written with haven::write_sas() (deprecated by haven; SAS itself may not open them).",
                                "They test lumen's reader (haven::read_sas) on real sas7bdat structure, not files produced by SAS software.",
                                "Factors are written as text, as SAS would (haven would otherwise store their integer codes)."))
  }
  env$summary <- list(
    lumen_note = lumen_note, r = R.version.string, pkg_note = "",
    quarto_note = switch(env$quarto$mode, cli = sprintf("Quarto CLI %s (%s)", env$quarto$version, env$quarto$bin),
                         rmarkdown = sprintf("emulated with rmarkdown (%s): Quarto CLI not found", env$quarto$version), env$quarto$note),
    browser_note = switch(env$browser$backend, none = paste("none \u2014", env$browser$note),
                          sprintf("%s%s", env$browser$backend, if (!is.null(env$browser$chrome)) sprintf(" (%s)", env$browser$chrome) else ""))
  )
  env$harness <- harness
  suite_log("lumen: ", lumen_note)
  suite_log("Quarto: ", env$summary$quarto_note)
  suite_log("Browser: ", env$summary$browser_note)
  env
}

install_lumen_source <- function(project, lib_root) {
  files <- c(list.files(file.path(project, "R"), full.names = TRUE, recursive = TRUE),
             list.files(file.path(project, "inst"), full.names = TRUE, recursive = TRUE),
             file.path(project, c("DESCRIPTION", "NAMESPACE")))
  files <- files[!grepl("\\.DS_Store$", files)]
  hash <- substr(tools::md5sum(files_hash_file(files)), 1, 12)
  lib <- file.path(lib_root, hash)
  version <- read.dcf(file.path(project, "DESCRIPTION"), fields = "Version")[1, 1]
  if (file.exists(file.path(lib, "lumen", "DESCRIPTION"))) return(list(lib = normalizePath(lib, winslash = "/"), version = version, reused = TRUE))
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  suite_log("Installing lumen from source into ", lib, " ...")
  log <- file.path(lib_root, paste0("install-", hash, ".log"))
  rbin <- file.path(R.home("bin"), "R")
  # run in the background and wait (the live page keeps answering meanwhile)
  px <- processx::process$new(rbin, c("CMD", "INSTALL", "--no-docs", "--no-html", "--no-multiarch", "-l", lib, project),
                              stdout = log, stderr = "2>&1", env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
  while (px$is_alive()) live_service(0.2)
  status <- px$get_exit_status()
  if (!identical(as.integer(status), 0L)) {
    unlink(lib, recursive = TRUE)
    stop("Installing lumen from source failed (see ", log, "):\n", paste(utils::tail(readLines(log, warn = FALSE), 15), collapse = "\n"), call. = FALSE)
  }
  list(lib = normalizePath(lib, winslash = "/"), version = version, reused = FALSE)
}

# md5 of the contents of several files, the R version, the platform and the library paths
# (a build is only reused by the same R on the same machine setup)
files_hash_file <- function(files) {
  h <- tools::md5sum(files)
  tmp <- tempfile()
  writeLines(c(paste(basename(files), h), R.version.string, R.version$platform, .libPaths()), tmp)
  tmp
}

