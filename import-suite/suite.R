# Lumen import suite - interactive entry point.
#
# From the project folder (RStudio or R console):
#   source("import-suite/suite.R")
#   run_import_suite()                                  # 30 random studies, SAS then parquet, HTML + Quarto + Shiny (~2 min)
#   run_import_suite(profile = "full")                  # every heavy check on every study, 2,000 participants
#   run_import_suite(rerun = "20250611-101500")          # the same draw again
#   run_dashboard()                                     # the graphic interface (progress, PASS / FAIL)
#
# Command line: Rscript import-suite/run_suite.R --help

local({
  find_dir <- function() {
    for (i in rev(seq_len(sys.nframe()))) {
      f <- sys.frame(i)$ofile
      if (!is.null(f)) return(dirname(normalizePath(f)))
    }
    if (dir.exists("import-suite")) return(normalizePath("import-suite"))
    if (file.exists("suite.R") && dir.exists("R")) return(normalizePath("."))
    stop("Source this file from the project folder: source(\"import-suite/suite.R\")")
  }
  dir <- find_dir()
  options(lumen.suite.dir = dir)
  for (f in c("utils.R", "catalog_references.R", "catalog.R", "vocab.R", "generate.R", "writers.R", "oracle.R", "tests.R",
              "browser.R", "outputs.R", "worker.R", "report.R", "report_html.R", "scheduler.R", "runner.R", "selftest.R", "dashboard.R", "doctor.R", "live.R")) {
    sys.source(file.path(dir, "R", f), envir = globalenv())
  }
  suite_platform_setup()
})
