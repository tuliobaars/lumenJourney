# Orchestrator: catalog -> draw -> for each study: generate, write SAS, run the
# three outputs, check, write parquet, run, check, compare formats, delete the
# data -> next study. The report and the state are saved after every step.

suite_defaults <- function() {
  list(
    n = 30L, seed = NULL, studies = NULL, where = NULL, stratify = NULL,
    formats = c("sas7bdat", "parquet"), plan = "both",
    outputs = c("html", "quarto", "shiny"),
    max_patients = 2000L,
    catalog = NULL, rebuild_catalog = FALSE, catalog_size = 1000L, catalog_seed = 20250611L,
    out_dir = NULL, run_id = NULL, resume = NULL, rerun = NULL, rerun_failed = NULL,
    keep_data = FALSE, keep_outputs = "failed",
    browser = "auto", chrome = NULL, python = NULL,
    quarto = "auto", quarto_bin = NULL,
    lumen = "source",
    timeout = 900L, startup_timeout = 300L, browser_timeout = 240L, perf_limit = 120,
    shiny_upload = TRUE, shiny_folder = TRUE, shiny_server = TRUE, max_upload_mb = NULL,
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
#' @param max_patients cap on generated participants per study (Inf: as specified)
#' @param resume run ID to continue (skips what is done); rerun: run ID whose draw is repeated in a new run;
#'   rerun_failed: run ID whose studies with errors or warnings are repeated
#' @param keep_data keep the generated files after each study (default: deleted to free space)
#' @param keep_outputs "failed" (keep story files of steps with errors), "all" or "none"
#' @param browser "auto", "chromote", "playwright", "chrome" or "none"
#' @param quarto "auto", "cli", "rmarkdown" or "none"
#' @param lumen "source" (install this project's source into a private library) or "installed"
run_import_suite <- function(...) {
  cfg <- utils::modifyList(suite_defaults(), list(...))
  sdir <- normalizePath(suite_dir(), winslash = "/", mustWork = TRUE)
  project <- normalizePath(file.path(sdir, ".."), winslash = "/")
  cfg$out_dir <- cfg$out_dir %||% file.path(sdir, "results")
  cfg$catalog <- cfg$catalog %||% file.path(sdir, "catalog", "lumen_study_catalog.parquet")
  cfg$outputs <- match.arg(cfg$outputs, c("html", "quarto", "shiny"), several.ok = TRUE)
  cfg$formats <- match.arg(cfg$formats, suite_formats(), several.ok = TRUE)
  cfg$plan <- match.arg(cfg$plan, c("both", "split"))
  cfg$keep_outputs <- match.arg(cfg$keep_outputs, c("failed", "all", "none"))
  need_pkgs(c("arrow", "haven", "jsonlite", "callr"))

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
    keep <- c("resume", "timeout", "browser", "chrome", "python", "quarto", "quarto_bin", "keep_data", "keep_outputs")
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

  # ---- environment -------------------------------------------------------------------------------------
  env <- prepare_environment(cfg, project, run_dir)
  state$env <- env$summary
  state$harness <- unique(c(state$harness, env$harness))
  utils::write.csv(draw_table(state$draw, catalog), file.path(run_dir, "draw.csv"), row.names = FALSE)
  save_state(state, run_dir)

  opts <- cfg[c("timeout", "startup_timeout", "browser_timeout", "perf_limit", "shiny_upload", "shiny_folder", "shiny_server", "max_upload_mb")]
  for (i in seq_len(nrow(state$draw))) {
    sid <- state$draw$study_id[i]
    if (isTRUE(state$studies[[sid]]$done)) next
    spec <- as.list(catalog[match(sid, catalog$study_id), ])
    suite_log(sprintf("[%d/%d] %s \u2014 %s (%s, phase %s, %s planned)", i, nrow(state$draw), sid, spec$study_name,
                      spec$therapeutic_area, spec$phase, fmt_int(spec$n_patients)))
    state <- run_one_study(state, spec, state$draw$formats[[i]], env, opts, run_dir)
    save_state(state, run_dir)
  }
  state$finished <- Sys.time()
  save_state(state, run_dir)
  f <- all_findings(state)
  suite_log(sprintf("Done: %d errors, %d warnings, %d attention points. Report: %s", sum(f$severity == "ERROR"),
                    sum(f$severity == "WARNING"), sum(f$severity == "ATTENTION"), file.path(run_dir, "report.md")))
  invisible(state)
}

save_state <- function(state, run_dir) {
  saveRDS(state, file.path(run_dir, "state.rds"))
  writeLines(enc2utf8(render_report(state)), file.path(run_dir, "report.md"), useBytes = TRUE)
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
  cf <- run_lumen_task("config", list(), env, 300)
  if (!is.null(cf$error)) stop("lumen could not be loaded in a fresh R process: ", cf$error, call. = FALSE)
  js <- paste(readLines(cf$value$js, warn = FALSE), collapse = "\n")
  block <- regmatches(js, regexpr("var COUNTRIES = \\{[^}]*\\}", js))
  env$cfg <- list(subject_vars = cf$value$subject_vars,
                  js_countries = regmatches(block, gregexpr("[A-Z]{3}(?=: \\[)", block, perl = TRUE))[[1]])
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
  pk <- cf$value$packages
  env$summary <- list(
    lumen_note = lumen_note, r = cf$value$r,
    pkg_note = paste(sprintf("%s %s", names(pk), pk), collapse = ", "),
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
  status <- system2(rbin, c("CMD", "INSTALL", "--no-docs", "--no-html", "--no-multiarch", "-l", shQuote(lib), shQuote(project)),
                    stdout = log, stderr = log, env = paste0("R_LIBS=", shQuote(paste(.libPaths(), collapse = .Platform$path.sep))))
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

# ---- one study -----------------------------------------------------------------------------------------------
run_one_study <- function(state, spec, formats, env, opts, run_dir) {
  sid <- spec$study_id
  cfg <- state$config
  st <- state$studies[[sid]] %||% list(spec = spec, formats = list())
  work <- file.path(run_dir, "work", sid)
  t0 <- Sys.time()
  gen <- tryCatch(generate_study(spec, cfg$max_patients), error = function(e) e)
  st$gen_seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (inherits(gen, "error")) {
    C <- collector("generate")
    C$add("HARNESS", "GENERATE-ERROR", sprintf("The data generator failed for this study: %s", conditionMessage(gen)))
    st$gen_findings <- C$get()
    st$done <- TRUE
    state$studies[[sid]] <- st
    suite_log("generator failed: ", conditionMessage(gen), .indent = 1)
    return(state)
  }
  st$N <- gen$truth$N
  st$notes <- gen$truth$notes
  st$datasets <- data.frame(dataset = names(gen$datasets), rows = vapply(gen$datasets, nrow, 1L), cols = vapply(gen$datasets, ncol, 1L),
                            stringsAsFactors = FALSE)
  suite_log(sprintf("generated %s datasets for %s participants in %s", length(gen$datasets), fmt_int(gen$truth$N), fmt_secs(st$gen_seconds)), .indent = 1)
  state$studies[[sid]] <- st
  payloads <- list()
  for (fmt in formats) {
    if (isTRUE(st$formats[[fmt]]$done)) { payloads[[fmt]] <- NULL; next }
    fs <- list(outputs = list(), findings = new_findings())
    data_dir <- file.path(work, fmt, "data")
    out_dir <- file.path(work, fmt, "outputs")
    w <- tryCatch(write_study_files(gen$datasets, data_dir, fmt, spec, gen$truth), error = function(e) e)
    if (inherits(w, "error")) {
      fs$error <- conditionMessage(w)
      C <- collector("write")
      C$add("HARNESS", "WRITE-ERROR", sprintf("The %s files could not be written: %s", fmt, conditionMessage(w)))
      fs$findings <- C$get()
    } else {
      fs$write <- w[c("manifest", "extras")]
      notes <- w$harness_notes[!grepl("write_sas\\(\\)` was deprecated|write_xpt", w$harness_notes)] # already explained
      state$harness <- unique(c(state$harness, if (length(notes)) paste("While writing files:", notes)))
      suite_log(sprintf("%s: %d files, %s", fmt, nrow(w$manifest), fmt_bytes(sum(w$manifest$bytes))), .indent = 1)
      files <- list.files(data_dir, pattern = sprintf("\\.%s$", fmt), ignore.case = TRUE, full.names = TRUE)
      results <- list()
      if ("html" %in% cfg$outputs) results$html <- run_output_html(data_dir, file.path(out_dir, "html"), env, opts)
      if ("quarto" %in% cfg$outputs) results$quarto <- run_output_quarto(data_dir, file.path(out_dir, "quarto"), env, opts)
      if ("shiny" %in% cfg$outputs) results$shiny <- run_output_shiny(data_dir, file.path(out_dir, "shiny"), env, opts, files)
      # payloads of every output and sub-output
      pl <- list()
      for (o in names(results)) {
        if (!is.null(results[[o]]$payload)) pl[[o]] <- results[[o]]$payload
        for (so in names(results[[o]]$sub)) {
          s <- results[[o]]$sub[[so]]
          if (!is.null(s$payload)) pl[[so]] <- s$payload
          if (!is.null(s$payload_folder)) pl[[paste0(so, " (folder)")]] <- s$payload_folder
        }
      }
      ref <- if (!is.null(pl$html)) "html" else if (length(pl)) names(pl)[1] else NULL
      data_f <- new_findings()
      if (!is.null(ref)) {
        data_f <- check_payload(pl[[ref]], gen, spec, env$cfg, output = sprintf("data (%s)", ref), format = fmt)
        data_f <- rbind(data_f, check_cross_output(pl, ref))
        payloads[[fmt]] <- pl[[ref]]
      }
      if (!is.null(results$html)) {
        data_f <- rbind(data_f, check_datasets_read(results$html$messages, names(gen$datasets), w$extras))
      }
      run_f <- do.call(rbind, c(list(new_findings()), lapply(results, `[[`, "findings")))
      fs$findings <- rbind(run_f, data_f)
      fs$outputs <- lapply(results, summarise_output)
      for (o in names(results)) {
        suite_log(sprintf("%-7s %-12s %s", o, results[[o]]$status, fmt_secs(results[[o]]$seconds %||% NA)), .indent = 2)
      }
      ff <- fs$findings
      suite_log(sprintf("%s: %d errors, %d warnings, %d attention points", fmt, sum(ff$severity == "ERROR"), sum(ff$severity == "WARNING"),
                        sum(ff$severity == "ATTENTION")), .indent = 1)
      keep_out <- cfg$keep_outputs == "all" || (cfg$keep_outputs == "failed" && any(ff$severity == "ERROR"))
      if (!keep_out) unlink(out_dir, recursive = TRUE)
      if (!isTRUE(cfg$keep_data)) unlink(data_dir, recursive = TRUE)
      rm(results, pl)
    }
    fs$done <- TRUE
    st$formats[[fmt]] <- fs
    state$studies[[sid]] <- st
    save_state(state, run_dir)
  }
  if (all(suite_formats() %in% names(payloads))) {
    st$cross <- check_cross_format(payloads[["sas7bdat"]], payloads[["parquet"]])
  }
  st$done <- TRUE
  state$studies[[sid]] <- st
  # free memory before the next study
  if (!isTRUE(cfg$keep_data) && dir.exists(work) && !length(list.files(work, recursive = TRUE))) unlink(work, recursive = TRUE)
  rm(gen, payloads)
  invisible(gc(verbose = FALSE))
  state
}

summarise_output <- function(r) {
  s <- r[c("output", "status", "seconds", "error", "bytes", "payload_bytes", "notes")]
  s$browser <- if (!is.null(r$browser)) list(backend = r$browser$backend, ok = r$browser$ok, ready_ms = r$browser$main$ready_ms,
                                             sections = unlist(r$browser$main$sections))
  s$sub <- lapply(r$sub, function(x) x[c("output", "status", "seconds", "error", "payload_bytes", "notes")])
  s
}
