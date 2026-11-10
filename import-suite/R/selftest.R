# Self-test of the checks ("who tests the tests"): build a real story payload
# with lumen for a small generated study, then inject known defects into a copy
# of it and verify that each defect is caught by the expected check. Also
# verifies that the untouched payload does not raise data-mismatch errors.
#   Rscript import-suite/run_suite.R --selftest

suite_selftest <- function(study = NULL, format = "parquet", lumen = "source", out_dir = NULL) {
  sdir <- normalizePath(suite_dir(), winslash = "/")
  project <- suite_project(sdir)
  out_dir <- out_dir %||% file.path(sdir, "results")
  catalog <- read_catalog(file.path(sdir, "catalog", "lumen_study_catalog.parquet"))
  # a study with every part the checks look at: ADTTE, ADRS, ADAE, ADLB, ...
  if (is.null(study)) {
    ok <- catalog$uses_ADTTE & catalog$uses_ADRS & catalog$uses_ADLB & catalog$uses_ADAE & catalog$n_arms >= 2 &
      catalog$conv_aerel == "Y_N" & catalog$conv_aeser == "Y_N" & catalog$conv_response_coding == "Y_N" &
      catalog$conv_response_records == "primary_visit_only" & catalog$conv_ae_grade %in% c("AETOXGR", "AESEV") &
      catalog$conv_cnsr_type == "numeric" & catalog$conv_factor_columns == "character" & catalog$conv_tte_unit == "DAYS" &
      catalog$conv_itt_flag == "ITTFL" & catalog$conv_saffl == "present"
    study <- catalog$study_id[which(ok)[1]]
  }
  spec <- as.list(catalog[match(study, catalog$study_id), ])
  suite_log("Self-test on ", study, " (", spec$study_name, "), ", format)
  env <- prepare_environment(list(lumen = lumen, out_dir = out_dir, browser = "none", outputs = "html", formats = format), project, out_dir)
  tmp <- tempfile("selftest-")
  # the worker code, run in this session
  info <- worker_init(list(id = 0L, suite_dir = sdir, files = character(0), libs = env$libs, run_dir = tmp,
                           cfg = list(perf_limit = Inf, timeout = 600), quarto = list(mode = "none"), browser = list(backend = "none")))
  W <- get(".W", envir = globalenv())
  gen <- generate_study(spec, 150)
  dir <- file.path(tmp, "data")
  write_study_files(gen$datasets, dir, format, spec, gen$truth)
  res <- out_html(W, dir, file.path(tmp, "out"))
  if (is.null(payload_of(res))) stop("Self-test: lumen produced no payload: ", res$error %||% "unknown")
  p0 <- payload_of(res)
  env$cfg <- info$env_cfg
  base <- check_payload(p0, gen, spec, env$cfg, "selftest", format)
  mismatch_codes <- c("N-SUBJECTS", "SUBJECT-IDS", "ARMS-SET", "ARM-ASSIGNMENT", "POP-SAFETY", "POP-ITT", "VAR-VALUES", "TTE-COUNTS",
                      "TTE-TIMES", "TTE-UNIT", "RSP-COUNTS", "AE-COUNT", "AE-GRADE", "AE-SERIOUS", "AE-RELATED", "AE-TERMS",
                      "MEAS-RECORDS", "MEAS-VALUES")
  results <- list()
  record <- function(name, ok, detail = "") {
    results[[length(results) + 1]] <<- data.frame(check = name, ok = ok, detail = detail, stringsAsFactors = FALSE)
    suite_log(sprintf("%s %s %s", if (ok) "PASS" else "FAIL", name, detail), .indent = 1)
  }
  unexpected <- base[base$code %in% mismatch_codes, , drop = FALSE]
  # on a study with benign conventions, a data-mismatch error here is a lumen bug or a checker bug: look at it
  record("clean payload has no data-mismatch errors", !nrow(unexpected),
         paste(sprintf("%s: %s", unexpected$code, unexpected$message), collapse = " | "))

  mutate <- function(name, code, f) {
    p <- f(p0)
    got <- check_payload(p, gen, spec, env$cfg, "selftest", format)
    record(sprintf("detects: %s", name), code %in% got$code, sprintf("(expects %s)", code))
  }
  mutate("a participant removed", "N-SUBJECTS", function(p) { p$meta$n <- p$meta$n - 1L; p })
  mutate("a participant moved to another arm", "ARM-ASSIGNMENT", function(p) {
    a <- p$subjects$arm; k <- which(!is.na(a))[1]; a[k] <- (a[k] + 1L) %% length(p$arms); p$subjects$arm <- a; p })
  mutate("a renamed treatment group", "ARMS-SET", function(p) { p$arms[1] <- paste(p$arms[1], "(renamed)"); p })
  mutate("safety flag lost", "POP-SAFETY", function(p) { s <- p$subjects$saf; s[which(s == 1)[1]] <- 0L; p$subjects$saf <- s; p })
  mutate("a changed sex", "VAR-VALUES", function(p) {
    v <- p$subjects$vars$SEX; v$values[1] <- (v$values[1] + 1L) %% max(2L, length(v$levels)); p$subjects$vars$SEX <- v; p })
  if (length(payload_list(p0$tte))) {
    mutate("an event turned into a censoring", "TTE-COUNTS", function(p) {
      e <- p$tte[[1]]$event; k <- which(e == 1)[1]; e[k] <- 0L; p$tte[[1]]$event <- e; p })
    mutate("times shifted", "TTE-TIMES", function(p) { p$tte[[1]]$time <- p$tte[[1]]$time + 1; p })
    mutate("time unit misread", "TTE-UNIT", function(p) { p$tte[[1]]$unit <- "MONTHS"; p })
    mutate("endpoint dropped", "TTE-MISSING", function(p) { p$tte <- p$tte[-1]; p })
  }
  if (length(payload_list(p0$rsp))) {
    mutate("a responder lost", "RSP-COUNTS", function(p) {
      r <- p$rsp[[1]]; resp <- which(r$cats[r$values + 1L] %in% r$responders)[1]
      r$values[resp] <- match(setdiff(r$cats, r$responders)[1], r$cats) - 1L; p$rsp[[1]] <- r; p })
    mutate("response endpoint dropped", "RSP-MISSING", function(p) { p$rsp <- p$rsp[-1]; p })
  }
  if (!is.null(p0$ae)) {
    mutate("an adverse event dropped", "AE-COUNT", function(p) { p$ae$subj <- p$ae$subj[-1]; p })
    mutate("an AE grade lost", "AE-GRADE", function(p) { p$ae$grade[1] <- NA; p })
    mutate("a serious AE lost", "AE-SERIOUS", function(p) { k <- which(p$ae$ser == 1)[1]; if (is.na(k)) k <- 1; p$ae$ser[k] <- 1L - p$ae$ser[k]; p })
    mutate("a related AE lost", "AE-RELATED", function(p) { k <- which(p$ae$rel == 1)[1]; if (is.na(k)) k <- 1; p$ae$rel[k] <- 1L - p$ae$rel[k]; p })
  }
  if (length(payload_list(p0$meas))) {
    mutate("a lab value changed", "MEAS-VALUES", function(p) { p$meas[[1]]$aval[1] <- p$meas[[1]]$aval[1] * 3 + 1; p })
    mutate("a lab record dropped", "MEAS-RECORDS", function(p) {
      m <- p$meas[[1]]; for (f in c("subj", "visit", "aval", "chg", "nr")) if (length(m[[f]])) m[[f]] <- m[[f]][-1]; p$meas[[1]] <- m; p })
    mutate("visits reordered", "MEAS-VISIT-ORDER", function(p) {
      m <- p$meas[[1]]; k <- length(m$visits)
      if (k >= 3) { perm <- c(1, k:2); m$visits <- m$visits[perm]; m$visit <- match(seq_len(k), perm)[m$visit + 1L] - 1L; m$base <- if (!is.null(m$base)) match(m$base + 1L, perm) - 1L }
      p$meas[[1]] <- m; p })
  }
  pA <- p0; pB <- p0; pB$arms <- rev(pB$arms)
  co <- check_cross_output(list(html = pA, quarto = pB), "html")
  record("detects: cross-output difference", "CROSS-OUTPUT" %in% co$code)
  cf <- check_cross_format(pA, pB)
  record("detects: cross-format difference", "CROSS-FORMAT-ARMS" %in% cf$code)
  if (length(payload_list(p0$tte))) {
    pC <- p0; e <- pC$tte[[1]]$event; e[which(e == 1)] <- 0L; pC$tte[[1]]$event <- e
    cf2 <- check_cross_format(p0, pC)
    record("detects: format-dependent event counts", "CROSS-FORMAT-NUMBERS" %in% cf2$code)
  }
  # password lock: a page locked with another password, and a locked Shiny page holding the real study
  lc <- list(feature = TRUE, story = "suite-pw", app = "suite-pw", source = "selftest")
  salt <- "0123456789abcdef"
  h <- sha256_hex(paste0(salt, ":suite-pw"))
  if (!is.null(h)) {
    pL <- p0; pL$meta$lock <- list(salt = salt, hash = h)
    cl <- check_lock(pL, "html", lc)
    record("clean lock: no error or warning", !any(cl$severity %in% c("ERROR", "WARNING")))
    pL$meta$lock$hash <- sha256_hex(paste0(salt, ":another"))
    record("detects: page locked with another password", "LOCK-PASSWORD" %in% check_lock(pL, "html", lc)$code)
  }
  pS <- p0; pS$meta$lock <- list(server = TRUE)
  record("detects: locked Shiny page holding the study", "LOCK-LEAK" %in% check_lock(pS, "shiny-page", lc, gen$datasets$ADSL$USUBJID)$code)
  pU <- p0; pU$meta$lock <- NULL
  record("detects: page not locked although a password is set", "LOCK-MISSING" %in% check_lock(pU, "html", lc)$code)
  record("detects: wrong password accepted in the browser", "LOCK-WRONG-ACCEPTED" %in% lock_browser_findings(list(locked = TRUE, wrong = "opened"), "html")$code)
  out <- do.call(rbind, results)
  unlink(tmp, recursive = TRUE)
  suite_log(sprintf("Self-test: %d of %d checks passed", sum(out$ok), nrow(out)))
  invisible(out)
}
