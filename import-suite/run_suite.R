#!/usr/bin/env Rscript
# Lumen import suite - command line.
#   Rscript import-suite/run_suite.R                      # 30 random studies (new draw), all outputs
#   Rscript import-suite/run_suite.R --help               # every option

usage <- "
Lumen import stress test: draws studies from the 1,000-study catalog, generates their ADaM
datasets, writes them as .sas7bdat and .parquet, runs the story (HTML, Quarto, Shiny) on each
and writes every error, warning and attention point to results/<run>/report.md. Passive: nothing
is corrected.

Usage: Rscript import-suite/run_suite.R [options]

Draw
  --n=30                     number of studies to draw
  --seed=123                 draw seed (default: a new random draw; the seed is printed and kept in the report)
  --studies=LMS-0001,LMS-0420  test these catalog studies (no draw)
  --where=\"EXPR\"             filter the catalog first, e.g. --where=\"therapeutic_area == 'Oncology' & phase == '3'\"
  --stratify=COLUMN          spread the draw over a catalog column, e.g. --stratify=therapeutic_area
  --rerun=RUN_ID             repeat the draw of a previous run (new run folder)
  --rerun-failed=RUN_ID      repeat only the studies of a previous run that had errors or warnings
  --resume=RUN_ID            continue an interrupted run
  --dry-run                  only show (and save) the draw

What to run
  --profile=quick|full       quick (default, ~2 min for 30 studies): 150 participants per study, a real Quarto render and a
                             live Shiny app in a browser for one study per format. full: 2,000 participants, every check on every study
  --workers=4                parallel workers (default: CPU cores, limited by memory, at most 8); 0 = no workers, every study in
                             this R process, one at a time (slow, but the simplest setup)
  --formats=sas7bdat,parquet file formats
  --plan=both|split          both: every study SAS then parquet (default); split: half the studies in each format
  --outputs=html,quarto,shiny
  --max-patients=150         cap on generated participants per study (Inf: the catalog size)
  --quarto-cli=sample|all|none   real `quarto render` of the template (the template is knitted for every study anyway)
  --shiny-live=sample|all|none   live Shiny app opened in a browser, files uploaded and folder loaded through the page
  --probe-mode=quick|full|load|none   browser check of each story page
  --fail-on=warning|error|attention   what makes a test FAIL (default: errors and warnings)

Interface
  (default)                  a live page of the run opens in the browser: progress, what each worker does, PASS / FAIL per
                             study; it updates by itself (no reload) and shows the final results at the end
  --no-live                  no live page (console only)
  --gui                      open the dashboard (start runs, follow them, browse past runs); with other options it also
                             starts that run. No login: both listen on 127.0.0.1 only.
  --port=7777  --no-open     port of the live page or dashboard; do not open a browser window (the address is printed)

Tools
  --browser=auto|chromote|playwright|chrome|none   browser checks (auto: first available)
  --chrome=PATH  --python=PATH
  --quarto=auto|cli|rmarkdown|none   --quarto-bin=PATH
  --lumen=source|installed   source: install this project's code into a private library (default)
  --project=PATH             the lumen project to test (default: the folder above import-suite)
  --password=auto|TEXT|none  password of locked stories (auto: lumen's own default, read from story_data())
  --timeout=900              seconds per output

Catalog and files
  --catalog=PATH             catalog parquet (default import-suite/catalog/lumen_study_catalog.parquet)
  --rebuild-catalog          rebuild it (--catalog-size=1000 --catalog-seed=20250611)
  --catalog-only             build/rebuild the catalog and stop
  --selftest                 check the checks: inject known defects into a real story payload and verify each is caught
  --doctor                   check this computer step by step (packages, lumen, a worker, one small study through every
                             output, browser, Quarto, Shiny) and print a PASS / FAIL report with timings
  --out=DIR                  results folder (default import-suite/results)
  --run-id=ID                name of the run folder
  --keep-data                keep the generated datasets (default: deleted after each study)
  --keep-outputs=failed|all|none   story files to keep (default: only steps with errors)
"

args <- commandArgs(trailingOnly = TRUE)
if (any(args %in% c("-h", "--help"))) { cat(usage); quit(status = 0) }

script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
suite <- if (!is.na(script)) dirname(normalizePath(script)) else normalizePath("import-suite")
sys.source(file.path(suite, "suite.R"), envir = globalenv(), chdir = TRUE)
options(lumen.suite.dir = suite)

opt <- list()
for (a in args) {
  if (!startsWith(a, "--")) stop("Unknown argument: ", a, call. = FALSE)
  kv <- strsplit(sub("^--", "", a), "=", fixed = TRUE)[[1]]
  key <- gsub("-", "_", kv[1])
  val <- if (length(kv) > 1) paste(kv[-1], collapse = "=") else TRUE
  if (startsWith(key, "no_")) { key <- sub("^no_", "", key); val <- FALSE }
  opt[[key]] <- val
}
num <- c("n", "seed", "max_patients", "catalog_size", "catalog_seed", "timeout", "startup_timeout", "browser_timeout", "perf_limit",
         "max_upload_mb", "workers", "study_timeout", "port")
for (k in intersect(names(opt), num)) opt[[k]] <- as.numeric(opt[[k]])
lst <- c("formats", "outputs", "studies")
num <- c(num, "worker_start_timeout", "step_warn")
for (k in intersect(names(opt), lst)) opt[[k]] <- trimws(strsplit(opt[[k]], ",")[[1]])
if (!is.null(opt[["out"]])) { opt[["out_dir"]] <- opt[["out"]]; opt[["out"]] <- NULL }
if (!is.null(opt[["project"]])) {   # test another lumen checkout (default: the folder above import-suite)
  Sys.setenv(LUMEN_SUITE_PROJECT = normalizePath(opt[["project"]], mustWork = TRUE))
  opt[["project"]] <- NULL
}
known <- c(names(suite_defaults()), "catalog_only", "selftest", "gui", "port", "open", "doctor")
bad <- setdiff(names(opt), known)
if (length(bad)) stop("Unknown option(s): ", toString(paste0("--", gsub("_", "-", bad))), " (see --help)", call. = FALSE)

if (isTRUE(opt[["catalog_only"]])) {
  path <- opt[["catalog"]] %||% file.path(suite, "catalog", "lumen_study_catalog.parquet")
  catalog <- build_study_catalog(opt[["catalog_size"]] %||% 1000, opt[["catalog_seed"]] %||% 20250611)
  write_catalog(catalog, dirname(path))
  suite_log(sprintf("Catalog: %s studies x %s columns -> %s", nrow(catalog), ncol(catalog), path))
  quit(status = 0)
}
opt[["catalog_only"]] <- NULL
if (isTRUE(opt[["doctor"]])) {
  ok <- run_doctor(lumen = opt[["lumen"]] %||% "source", browser = opt[["browser"]] %||% "auto", chrome = opt[["chrome"]],
                   python = opt[["python"]], quarto = opt[["quarto"]] %||% "auto", quarto_bin = opt[["quarto_bin"]], out_dir = opt[["out_dir"]],
                   study = opt[["studies"]][1])
  quit(status = if (isTRUE(ok)) 0 else 1)
}
if (isTRUE(opt[["selftest"]])) {
  res <- suite_selftest(study = opt[["studies"]][1], lumen = opt[["lumen"]] %||% "source", out_dir = opt[["out_dir"]])
  quit(status = if (all(res$ok)) 0 else 1)
}
if (isTRUE(opt[["gui"]])) {
  opt[["gui"]] <- NULL
  port <- opt[["port"]]
  open <- !identical(opt[["open"]], FALSE)
  opt[["port"]] <- NULL
  opt[["open"]] <- NULL
  run_dashboard(start = if (length(opt)) opt, port = port, open = open)
} else {
  # console run: the live page (--no-live: none; --no-open: not opened; --port: its port)
  if (!is.null(opt[["port"]])) opt[["live_port"]] <- opt[["port"]]
  if (identical(opt[["open"]], FALSE)) opt[["live_open"]] <- FALSE
  opt[["port"]] <- NULL
  opt[["open"]] <- NULL
  do.call(run_import_suite, opt)
}
