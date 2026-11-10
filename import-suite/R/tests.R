# PASS / FAIL view: every study is a list of named tests (per format, plus
# "SAS vs parquet"). A test FAILs when it has a finding whose severity is in
# `fail_on` (default: ERROR and WARNING); otherwise it PASSes, attention points
# being listed as notes. Tests that do not apply (e.g. response endpoints for a
# study without ADRS) are N/A.

test_catalog <- function() {
  data.frame(
    id = c("html", "quarto", "shiny-page", "shiny-upload", "shiny-folder", "shiny-live", "files", "participants", "populations",
           "characteristics", "tte", "rsp", "ae", "meas", "endpoints", "lock", "cross-output"),
    label = c("HTML output", "Quarto output", "Shiny app: page", "Shiny app: upload", "Shiny app: folder", "Shiny app: live in a browser",
              "Dataset files read", "Participants and treatment groups", "Populations (safety, efficacy)", "Participant characteristics",
              "Time-to-event endpoints", "Response endpoints", "Adverse events", "Labs, vital signs, ECG, questionnaires",
              "Endpoints the story can read", "Password lock", "Same story in every output"),
    stringsAsFactors = FALSE
  )
}

finding_test <- function(code, output) {
  out <- ifelse(output %in% c("quarto", "quarto-cli"), "quarto", output)
  data <- startsWith(output, "data")
  fam <- ifelse(code %in% c("N-SUBJECTS", "SUBJECT-IDS", "ARMS-SET", "ARM-ASSIGNMENT", "ARM-ORDER") | startsWith(code, "REFERENCE-ARM"), "participants",
         ifelse(startsWith(code, "POP-"), "populations",
         ifelse(startsWith(code, "VAR-") | code %in% c("LABELS-LOST", "AGE-UNIT", "AGEGR-DERIVED", "COUNTRY-NAMES"), "characteristics",
         ifelse(startsWith(code, "TTE-") | code %in% c("PRIMARY-ENDPOINT", "HEADLINE-NOT-PRIMARY"), "tte",
         ifelse(startsWith(code, "RSP-") | code == "PRIMARY-RESPONSE", "rsp",
         ifelse(startsWith(code, "AE-"), "ae",
         ifelse(startsWith(code, "MEAS-") | code == "TEXT-UNIT", "meas",
         ifelse(code == "ENDPOINT-NOT-READ", "endpoints",
         ifelse(code %in% c("DATASET-NOT-READ", "EXTRA-DATASETS"), "files", NA_character_)))))))))
  ifelse(startsWith(code, "LOCK-"), "lock", ifelse(code == "CROSS-OUTPUT", "cross-output", ifelse(data, fam, out)))
}

fail_severities <- function(fail_on = "warning") {
  switch(match.arg(fail_on, c("error", "warning", "attention")),
         error = "ERROR", warning = c("ERROR", "WARNING"), attention = c("ERROR", "WARNING", "ATTENTION"))
}

finding_text <- function(f) {
  if (is.null(f) || !nrow(f)) return(character(0))
  sprintf("%s %s: %s%s", f$severity, f$code, f$message, ifelse(is.na(f$detail) | !nzchar(f$detail %||% ""), "", paste0(" \u2014 ", f$detail)))
}

# Tests of one format of one study
format_tests <- function(fs, st, fail_on = "warning") {
  tc <- test_catalog()
  f <- fs$findings %||% new_findings()
  f <- f[f$severity != "HARNESS", , drop = FALSE]
  f$test <- finding_test(f$code, f$output)
  ds <- st$datasets$dataset %||% character(0)
  ran <- names(fs$outputs)
  has_data <- any(c("html", "quarto", "shiny-page") %in% ran) && !is.null(fs$outputs)
  applicable <- c(
    html = "html" %in% ran, quarto = any(c("quarto", "quarto-cli") %in% ran), `shiny-page` = "shiny-page" %in% ran,
    `shiny-upload` = "shiny-upload" %in% ran, `shiny-folder` = "shiny-folder" %in% ran, `shiny-live` = "shiny-live" %in% ran,
    files = has_data, participants = has_data, populations = has_data, characteristics = has_data,
    tte = has_data && "ADTTE" %in% ds, rsp = has_data && "ADRS" %in% ds, ae = has_data && "ADAE" %in% ds,
    meas = has_data && any(c("ADLB", "ADVS", "ADEG", "ADQS") %in% ds), endpoints = has_data, lock = isTRUE(fs$locked),
    `cross-output` = length(ran) > 1
  )
  bad <- fail_severities(fail_on)
  n <- nrow(tc)
  status <- character(n); n_problems <- integer(n); n_notes <- integer(n); secs <- rep(NA_real_, n)
  problems <- vector("list", n); notes <- vector("list", n)
  for (k in seq_len(n)) {
    id <- tc$id[k]
    g <- f[f$test %in% id, , drop = FALSE]
    if (nrow(g) > 1) g <- g[order(match(g$severity, severities())), , drop = FALSE]
    is_bad <- g$severity %in% bad
    # SKIP: the check applies but this profile runs it on sampled studies only
    skipped <- (id %in% c("shiny-folder", "shiny-live") && !applicable[[id]] && "shiny-page" %in% ran) ||
      identical(fs$outputs[[id]]$status, "skipped")
    status[k] <- if (skipped && !nrow(g)) "SKIP" else if (!applicable[[id]] && !nrow(g)) "N/A" else if (any(is_bad)) "FAIL" else "PASS"
    n_problems[k] <- sum(is_bad)
    n_notes[k] <- sum(!is_bad)
    problems[[k]] <- finding_text(g[is_bad, , drop = FALSE])
    notes[[k]] <- finding_text(g[!is_bad, , drop = FALSE])
    outs <- fs$outputs[intersect(if (id == "quarto") c("quarto", "quarto-cli") else id, ran)]
    if (length(outs)) secs[k] <- sum(vapply(outs, function(o) as.numeric(o$seconds %||% 0), 0), na.rm = TRUE)
  }
  data.frame(test_id = tc$id, test = tc$label, status = status, n_problems = n_problems, n_notes = n_notes,
             problems = I(problems), notes = I(notes), seconds = secs, stringsAsFactors = FALSE)
}

#' All tests of a study: list(verdict, formats = list(fmt -> data.frame), cross = data.frame)
study_tests <- function(st, fail_on = "warning") {
  if (is.null(st)) return(NULL)
  if (!is.null(st$tests) && identical(st$tests$fail_on, fail_on)) return(st$tests)   # cached when the study finished
  out <- list(formats = list())
  for (fmt in names(st$formats)) out$formats[[fmt]] <- format_tests(st$formats[[fmt]], st, fail_on)
  bad <- fail_severities(fail_on)
  if (!is.null(st$cross) || length(st$formats) == 2) {
    cf <- st$cross %||% new_findings()
    problems <- cf[cf$severity %in% bad, , drop = FALSE]
    notes <- cf[!cf$severity %in% bad & cf$severity != "HARNESS", , drop = FALSE]
    out$cross <- data.frame(test_id = "cross-format", test = "Same story from SAS and parquet files",
                            status = if (nrow(problems)) "FAIL" else "PASS", n_problems = nrow(problems), n_notes = nrow(notes),
                            problems = I(list(finding_text(problems))), notes = I(list(finding_text(notes))), seconds = NA_real_,
                            stringsAsFactors = FALSE)
  }
  gen <- st$gen_findings
  all_status <- c(unlist(lapply(out$formats, `[[`, "status")), out$cross$status)
  out$harness <- c(finding_text(gen), unlist(lapply(st$formats, function(fs) finding_text(fs$findings[fs$findings$severity == "HARNESS", , drop = FALSE]))))
  # ERROR: the suite itself could not test the study (generator, writer or worker failure)
  harness_codes <- c("GENERATE-ERROR", "WRITE-ERROR", "WORKER-ERROR")
  broken <- any(gen$code %in% harness_codes) || any(vapply(st$formats, function(fs) any(fs$findings$code %in% harness_codes), logical(1)))
  out$verdict <- if (broken) "ERROR" else if (any(all_status == "FAIL")) "FAIL" else "PASS"
  out$n_fail <- sum(all_status == "FAIL")
  out$n_pass <- sum(all_status == "PASS")
  out$n_tests <- sum(!all_status %in% c("N/A", "SKIP"))
  out$fail_on <- fail_on
  out
}
