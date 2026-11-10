# Markdown report + machine-readable findings, rebuilt from the run state after
# every study/format step (an interrupted run still leaves a complete report).

status_icon <- function(s) {
  unname(c(ok = "\u2705 ok", attention = "\U0001F50E attention", warnings = "\u26a0\ufe0f warnings", errors = "\u274c errors",
           failed = "\U0001F4A5 failed", skipped = "\u23ed skipped", pending = "\u2026")[s] %||% s)
}
sev_icon <- function(s) unname(c(ERROR = "\u274c", WARNING = "\u26a0\ufe0f", ATTENTION = "\U0001F50E", INFO = "\u2139\ufe0f", HARNESS = "\U0001F527")[s])

all_findings <- function(state) {
  rows <- list()
  for (sid in names(state$studies)) {
    st <- state$studies[[sid]]
    add <- function(f, fmt) {
      if (is.null(f) || !nrow(f)) return()
      f$study_id <- sid; f$based_on <- st$spec$based_on; f$format <- fmt
      rows[[length(rows) + 1]] <<- f
    }
    add(st$gen_findings, "generate")
    for (fmt in names(st$formats)) add(st$formats[[fmt]]$findings, fmt)
    add(st$cross, "sas7bdat vs parquet")
  }
  if (!length(rows)) return(cbind(new_findings(), study_id = character(0), based_on = character(0), format = character(0)))
  out <- do.call(rbind, rows)
  out[, c("study_id", "based_on", "format", "output", "severity", "code", "message", "detail")]
}

write_findings_csv <- function(state, path) {
  f <- all_findings(state)
  f$run_id <- rep(state$run_id, nrow(f))
  utils::write.csv(f, path, row.names = FALSE, fileEncoding = "UTF-8")
}

fmt_out_cell <- function(fmt_state) {
  if (is.null(fmt_state)) return("\u2026")
  o <- fmt_state$outputs
  if (!length(o)) return(if (!is.null(fmt_state$error)) "\U0001F4A5 files not written" else "\u2026")
  worst <- function(keys) {
    st <- unlist(lapply(o[intersect(keys, names(o))], `[[`, "status"))
    if (!length(st)) return("\u2013")
    order <- c("failed", "errors", "warnings", "attention", "ok", "skipped")
    sub(" .*", "", status_icon(order[min(match(st, order), na.rm = TRUE)]))
  }
  runs <- c(worst("html"), worst(c("quarto", "quarto-cli")), worst(c("shiny-page", "shiny-upload", "shiny-folder", "shiny-live")))
  f <- fmt_state$findings
  f <- f[grepl("^data|^cross-output", f$output), , drop = FALSE]
  data <- if (any(f$severity == "ERROR")) "errors" else if (any(f$severity == "WARNING")) "warnings" else if (any(f$severity == "ATTENTION")) "attention" else "ok"
  paste(paste(runs, collapse = " "), "\u00b7", sub(" .*", "", status_icon(data)))
}

render_report <- function(state) {
  cfg <- state$config
  env <- state$env
  f <- all_findings(state)
  counted <- f[f$severity %in% severities(), , drop = FALSE]
  done <- sum(vapply(state$studies, function(s) isTRUE(s$done), logical(1)))
  L <- character(0)
  add <- function(...) L <<- c(L, ...)
  add(sprintf("# Lumen import stress test \u2014 run `%s`", state$run_id), "",
      "> **Passive run.** The suite generates each study's ADaM datasets, writes them as `.sas7bdat` and `.parquet` files,",
      "> runs the three story outputs on them exactly as a user would and records what happens. Nothing in lumen or in",
      "> the data is corrected.", "")
  add("| | |", "|---|---|",
      sprintf("| Started | %s |", format(state$started, "%Y-%m-%d %H:%M:%S")),
      sprintf("| Status | %s |", if (!is.null(state$finished)) sprintf("finished %s (%s)", format(state$finished, "%Y-%m-%d %H:%M:%S"),
                                                                      fmt_secs(as.numeric(difftime(state$finished, state$started, units = "secs"))))
              else sprintf("in progress: %d of %d studies done", done, nrow(state$draw))),
      sprintf("| Draw | %d studies from a catalog of %s (%s) |", nrow(state$draw), fmt_int(state$catalog_n), state$draw_note),
      sprintf("| Formats | %s |", state$format_note),
      sprintf("| Outputs | %s |", toString(cfg$outputs)),
      sprintf("| lumen | %s |", env$lumen_note),
      sprintf("| R and packages | %s; %s |", env$r, env$pkg_note),
      sprintf("| Quarto | %s |", env$quarto_note),
      sprintf("| Browser checks | %s |", env$browser_note),
      sprintf("| Password lock | %s |", env$lock_note %||% "\u2013"),
      sprintf("| Generated participants | at most %s per study (`--max-patients`) |", fmt_int(cfg$max_patients)),
      sprintf("| Re-run this draw | `%s` |", state$rerun_cmd), "")

  add("## Summary", "")
  tot <- table(factor(counted$severity, levels = severities()))
  add(sprintf("%s **%d errors** \u00b7 %s **%d warnings** \u00b7 %s **%d attention points** \u00b7 %s %d notes",
              sev_icon("ERROR"), tot[["ERROR"]], sev_icon("WARNING"), tot[["WARNING"]], sev_icon("ATTENTION"), tot[["ATTENTION"]],
              sev_icon("INFO"), tot[["INFO"]]), "")
  add("Severities: **ERROR** something failed or the story shows numbers that differ from the data \u00b7 **WARNING** R/JavaScript warnings, or",
      "study content silently missing from the story \u00b7 **ATTENTION** presentation or meaning worth a look (order, labels, units, comparator,",
      "limits) \u00b7 **INFO** context. Payload checks run on the HTML output; the other outputs are compared with it (`CROSS-OUTPUT`).", "")

  add("### Status by study", "",
      "Cells: how each output ran (HTML, Quarto, Shiny incl. page, upload, folder and server tests) \u00b7 then the data the story shows vs the source data. \u2705 ok \u00b7 \U0001F50E attention only \u00b7 \u26a0\ufe0f warnings \u00b7 \u274c errors \u00b7 \U0001F4A5 did not run \u00b7 \u23ed skipped", "")
  rows <- lapply(seq_len(nrow(state$draw)), function(i) {
    sid <- state$draw$study_id[i]
    st <- state$studies[[sid]]
    sp <- st$spec %||% as.list(state$draw[i, intersect(c("based_on", "therapeutic_area", "phase", "n_patients", "n_arms"), names(state$draw)), drop = FALSE])
    cells <- vapply(suite_formats(), function(fmt) {
      if (!fmt %in% state$draw$formats[[i]]) return("\u2013")
      fmt_out_cell(st$formats[[fmt]])
    }, "")
    n <- if (!is.null(st$N)) sprintf("%s / %s", fmt_int(st$N), fmt_int(sp$n_patients)) else fmt_int(sp$n_patients %||% NA)
    cnt <- if (!is.null(st)) {
      ff <- f[f$study_id == sid, , drop = FALSE]
      sprintf("%d / %d / %d", sum(ff$severity == "ERROR"), sum(ff$severity == "WARNING"), sum(ff$severity == "ATTENTION"))
    } else ""
    verdict <- if (isTRUE(st$done)) study_tests(st, state$config$fail_on %||% "warning")$verdict else "\u2026"
    data.frame(`#` = i, Study = sprintf("[%s](#%s)", sid, tolower(sid)), Result = verdict, `Based on` = sp$based_on %||% "", Area = sp$therapeutic_area %||% "",
               Phase = sp$phase %||% "", `N (generated / planned)` = n, Arms = sp$n_arms %||% "",
               sas7bdat = cells[["sas7bdat"]], parquet = cells[["parquet"]], `E / W / A` = cnt, check.names = FALSE, stringsAsFactors = FALSE)
  })
  tab <- do.call(rbind, rows)
  add(md_table_raw(tab), "")

  if (nrow(counted)) {
    add("### Most frequent findings", "")
    key <- paste(counted$severity, counted$code)
    agg <- do.call(rbind, lapply(split(counted, key), function(g) {
      data.frame(Severity = paste(sev_icon(g$severity[1]), g$severity[1]), Code = sprintf("`%s`", g$code[1]),
                 Studies = length(unique(g$study_id)), Formats = toString(sort(unique(g$format))), Occurrences = nrow(g),
                 Example = md_escape(sprintf("%s %s", g$message[1], if (!is.na(g$detail[1])) paste0("(", g$detail[1], ")") else ""), 220),
                 stringsAsFactors = FALSE)
    }))
    agg <- agg[order(match(sub("^\\S+ ", "", agg$Severity), severities()), -agg$Studies, -agg$Occurrences), ]
    add(md_table_raw(agg), "")
  }

  harness <- unique(c(state$harness, f$message[f$severity == "HARNESS"]))
  if (length(harness)) {
    add("### Coverage notes (test harness, not lumen findings)", "")
    for (h in harness) add(paste0("- ", sev_icon("HARNESS"), " ", md_escape(h, 600)))
    hd <- unique(stats::na.omit(f$detail[f$severity == "HARNESS"]))
    for (h in utils::head(hd, 5)) add(paste0("  - ", md_escape(h, 300)))
    add("")
  }

  codes <- unique(f$code[f$severity %in% severities()])
  add("## Studies", "")
  for (i in seq_len(nrow(state$draw))) {
    sid <- state$draw$study_id[i]
    st <- state$studies[[sid]]
    if (is.null(st)) next
    L <- c(L, study_section(i, sid, st, state))
  }
  ref <- check_reference()
  ref <- ref[ref$code %in% codes, , drop = FALSE]
  if (nrow(ref)) {
    L <- c(L, "## Check reference", "",
           "What each code found in this run checks, and where the behaviour comes from in lumen (pointers for the correction phase; nothing was changed).", "",
           md_table_raw(data.frame(Code = sprintf("`%s`", ref$code), Checks = ref$what, `Where to look` = ref$where, check.names = FALSE)), "")
  }
  paste(L, collapse = "\n")
}

check_reference <- function() {
  x <- rbind(
    c("N-SUBJECTS", "participants in the story = ADSL rows", "story_data()"),
    c("ARMS-SET", "treatment groups = ARM and ACTARM values", "story_data(): arms"),
    c("ARM-ASSIGNMENT", "each participant's group = ARM", "story_data(): subjects$arm"),
    c("ARM-ORDER", "groups shown in the design order", "story_levels() (R/story_data.R): factor order, otherwise alphabetical"),
    c("REFERENCE-ARM", "the comparator is the study's control arm", "story_reference_arm(): 'placebo|control|standard of care|soc', otherwise the last arm; option lumen.story_reference_arm"),
    c("REFERENCE-ARM-NOCONTROL", "designs without a control arm", "story_reference_arm(); the front end compares every group with the reference"),
    c("POP-SAFETY", "safety population = SAFFL 'Y'", "story_data(): flag('SAFFL')"),
    c("POP-SAFETY-FLAG", "SAFFL missing", "story_data(): flag() gives everyone 1 when the column is missing"),
    c("POP-ITT", "efficacy population = ITTFL 'Y'", "story_data(): flag('ITTFL')"),
    c("POP-ITT-FLAG", "ITTFL missing while FASFL/MITTFL exist", "story_data(): only ITTFL is used"),
    c("VAR-VALUES", "participant characteristics value by value", "story_subject_columns()"),
    c("VAR-TYPE", "numeric vs categorical", "story_subject_columns()"),
    c("VAR-DROPPED", "a characteristic present in ADSL but absent from the story", "story_subject_columns(): categorical columns with more than 60 values are skipped"),
    c("LABELS-LOST", "variable labels", "story_label(); haven / arrow attribute handling"),
    c("AGE-UNIT", "AGE in months", "story_subject_columns() (no AGEU), story_read_study() (AGEGR1 derived with a 65-year cut-off)"),
    c("AGEGR-DERIVED", "derived age groups for paediatric studies", "story_read_study(): AGEGR1 <65 / >=65 when absent"),
    c("COUNTRY-NAMES", "country codes with a display name", "COUNTRIES in inst/story/lumen-story.js"),
    c("TTE-MISSING", "every ADTTE endpoint is shown", "story_tte()"),
    c("TTE-COUNTS", "participants and events per endpoint", "story_tte(): event = as.numeric(CNSR) == 0 (a factor CNSR gives its level codes 1/2)"),
    c("TTE-TIMES", "times = AVAL", "story_tte()"),
    c("TTE-UNIT", "time unit", "story_tte() (AVALU, default DAYS) and timeScale() in lumen-story.js"),
    c("PRIMARY-ENDPOINT", "headline survival endpoint = the study's primary endpoint", "story_data(primary_endpoint = 'OS') default, then the first code; option lumen.story_primary_endpoint"),
    c("HEADLINE-NOT-PRIMARY", "headline when the primary endpoint is not time-to-event", "story headline chapters in lumen-story.js use time-to-event and response endpoints"),
    c("RSP-MISSING", "every response endpoint is shown", "story_rsp(): one record per participant; responders CR/PR, else exactly 'Y' or 'RESPONDER'"),
    c("RSP-COUNTS", "responders per endpoint", "story_rsp()"),
    c("PRIMARY-RESPONSE", "headline response endpoint = the primary endpoint", "story_data(primary_response = 'BESRSPI') default"),
    c("AE-COUNT", "number of adverse events", "story_ae()"),
    c("AE-SCALE", "grade vs severity scale", "story_ae(): AETOXGR first, then AESEV"),
    c("AE-GRADE", "AE grades / severities", "story_ae(): as.integer(AETOXGR); AESEV MILD/MODERATE/SEVERE"),
    c("AE-SERIOUS", "serious AEs", "story_ae(): AESER equal to 'Y' (after toupper)"),
    c("AE-RELATED", "drug-related AEs", "story_ae(): AEREL equal to 'Y' (after toupper)"),
    c("AE-TERMS", "AE terms", "story_ae(), decode_ae_terms()"),
    c("AE-PRETREATMENT", "AEs before the first dose", "story_ae(): no TRTEMFL filter"),
    c("MEAS-ENDPOINT-MISSING", "continuous endpoints appear in the over-time charts", "story_meas(max_params = 12): the first 12 PARAMCD in sort order unless `params` is given"),
    c("MEAS-TRUNCATED", "parameters not shown", "story_meas(max_params = 12)"),
    c("MEAS-RECORDS", "records per parameter", "story_meas()"),
    c("MEAS-VALUES", "values = AVAL", "story_meas()"),
    c("MEAS-VISIT-ORDER", "chronological visits", "story_visit_order(): median AVISITN, otherwise alphabetical"),
    c("MEAS-BASELINE", "baseline visit recognised", "story_meas(): base = the visit named 'BASELINE'"),
    c("MEAS-VISITS-DROPPED", "scheduled visits shown", "story_skip_visits pattern in R/story_data.R"),
    c("TEXT-UNIT", "units survive the import", "story_meas(): AVALU"),
    c("ENDPOINT-NOT-READ", "endpoints in datasets the story reads", "story_data(): ADTTE, ADRS, ADAE, ADLB, ADVS, ADEG, ADQS only"),
    c("DATASET-NOT-READ", "every dataset file in the folder is read", "story_read_study(): file name pattern"),
    c("EXTRA-DATASETS", "other AD* files in the folder", "story_read_study() reads every ad*.ext file"),
    c("CROSS-OUTPUT", "HTML, Quarto and Shiny show the same data", "story_html(), story_quarto_block(), run_story()"),
    c("CROSS-FORMAT-ARMS", "same groups from SAS and parquet", "story_levels(): factor levels (parquet) vs alphabetical (SAS)"),
    c("CROSS-FORMAT-REFERENCE", "same comparator from SAS and parquet", "story_reference_arm() falls back to the last level"),
    c("CROSS-FORMAT-ORDER", "same category order", "story_levels()"),
    c("CROSS-FORMAT-NUMBERS", "same results from SAS and parquet", "story_read_study() type handling (factors, blanks) and the payload builders"),
    c("CROSS-FORMAT-VALUES", "same participant characteristics", "story_read_study(), story_subject_columns()"),
    c("CROSS-FORMAT-CONTENT", "same payload structure", "payload builders in R/story_data.R"),
    c("UPLOAD-NAME", "name of an uploaded study", "story_upload_dir() (temporary folder) and meta$data_dir in story_data()"),
    c("PERF-SLOW", "time of each step", "run_story(): the ui() function reads the study on every page request"),
    c("SIZE-LARGE", "size of the story data", "story_data() payload (max_params, AEs, measurements)"),
    c("RUN-ERROR", "R errors", "see the message"), c("RUN-WARNING", "R warnings", "see the message"),
    c("JS-ERROR", "JavaScript errors", "inst/story/lumen-story.js"), c("VIEW-ERROR", "charts that could not be drawn", "inst/story/lumen-story.js (reportError)"),
    c("STORY-FATAL", "the story could not start", "inst/story/lumen-story.js (boot)"), c("STORY-NOT-READY", "page never ready", "inst/story/lumen-story.js"),
    c("SECTION-MISSING", "chapters present", "inst/story/lumen-story.js (build* functions)"),
    c("SHINY-REQUEST-FAILED", "upload / folder requests", "run_story() server, story_upload_dir(), story_request_folder()"),
    c("SHINY-NO-REPLY", "upload / folder requests answered", "run_story() server; shiny.maxRequestSize (max_upload_mb)"),
    c("SHINY-LOG", "messages in the app log", "see the message"),
    c("LOCK-PASSWORD", "the HTML / Quarto page is locked with lumen's password (SHA-256 of salt:password)", "story_data(password =): meta$lock"),
    c("LOCK-MISSING", "a page is locked when a password is set", "story_data(password =), run_story(password =)"),
    c("LOCK-LEAK", "the locked Shiny page holds no study data before the password", "run_story(): ui() stand-in when locked"),
    c("LOCK-BYPASS", "upload / folder load refused before the password", "run_story() server: lumen_story_files, lumen_story_request"),
    c("LOCK-WRONG-ACCEPTED", "a wrong password is refused", "run_story() server (lumen_story_auth); submitLock() in lumen-story.js"),
    c("LOCK-WRONG-SILENT", "a wrong password gets an answer", "run_story() server; lockMessage() in lumen-story.js"),
    c("LOCK-UNLOCK", "the right password opens the story", "run_story() server (lumen_story_auth); submitLock(), onShinyAuth() in lumen-story.js"),
    c("LOCK-UNKNOWN", "lock format", "story_data(): meta$lock"),
    c("LOCK-COURTESY", "HTML / Quarto data readable without the password (by design)", "story_data(password =)")
  )
  data.frame(code = x[, 1], what = x[, 2], where = x[, 3], stringsAsFactors = FALSE)
}

md_table_raw <- function(df) {
  if (!nrow(df)) return("_(none)_")
  head <- paste0("| ", paste(names(df), collapse = " | "), " |")
  sep <- paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|")
  body <- apply(df, 1, function(r) paste0("| ", paste(gsub("|", "\\|", gsub("[\r\n]+", " ", r), fixed = TRUE), collapse = " | "), " |"))
  paste(c(head, sep, body), collapse = "\n")
}

study_section <- function(i, sid, st, state) {
  sp <- st$spec
  L <- character(0)
  add <- function(...) L <<- c(L, ...)
  add(sprintf("<a id=\"%s\"></a>", tolower(sid)), sprintf("### %d. %s \u2014 %s", i, sid, sp$study_name), "")
  add(sprintf("%s \u00b7 %s \u00b7 %s \u00b7 phase %s \u00b7 %s, %s, %s control \u00b7 %d arms (%s) \u00b7 %s planned%s \u00b7 %d countries \u00b7 diversity %s (%s)",
              sp$therapeutic_area, sp$sub_area, sp$indication, sp$phase, sp$design, sp$blinding, sp$control_type, sp$n_arms,
              sp$allocation_ratio, fmt_int(sp$n_patients), if (!is.null(st$N)) sprintf(", %s generated", fmt_int(st$N)) else "",
              sp$n_countries, sp$diversity_score, sp$diversity_category), "")
  add(sprintf("- **Arms:** %s%s", md_escape(sp$arm_labels, 500), if (!is.na(sp$control_arm)) sprintf(" (control: %s)", md_escape(sp$control_arm)) else ""))
  add(sprintf("- **Primary endpoint:** %s (%s, %s %s)%s", sp$primary_endpoint, sp$primary_endpoint_type, sp$primary_dataset, sp$primary_paramcd,
              if (nzchar(sp$secondary_endpoints)) sprintf(" \u00b7 **secondary:** %s", md_escape(sp$secondary_endpoints, 400)) else ""))
  add(sprintf("- **Population:** %s, age %s \u00b1 %s (%s\u2013%s), %s%% women, %s%% 65+, race: %s%% White / %s%% Black / %s%% Asian, %s%% Hispanic",
              sp$population_type, sp$age_mean, sp$age_sd, sp$age_min, sp$age_max, round(100 * sp$pct_female), round(100 * sp$pct_age_65_plus),
              round(100 * sp$pct_white), round(100 * sp$pct_black), round(100 * sp$pct_asian), round(100 * sp$pct_hispanic)))
  conv <- sp[grep("^conv_", names(sp))]
  add(sprintf("- **Data conventions:** %s", paste(sprintf("%s=%s", sub("^conv_", "", names(conv)), unlist(conv)), collapse = ", ")))
  if (!is.null(st$datasets)) {
    add(sprintf("- **Datasets generated** (%s): %s", fmt_secs(st$gen_seconds %||% NA),
                paste(sprintf("%s %s\u00d7%s", st$datasets$dataset, fmt_int(st$datasets$rows), st$datasets$cols), collapse = ", ")))
  }
  for (n in st$notes %||% character(0)) add(paste("- _", md_escape(n), "_"))
  add("")
  if (!is.null(st$gen_findings) && nrow(st$gen_findings)) {
    add(finding_lines(st$gen_findings), "")
  }
  for (fmt in names(st$formats)) {
    fs <- st$formats[[fmt]]
    w <- fs$write
    add(sprintf("#### %s%s", fmt, if (!is.null(w)) sprintf(" \u2014 %d files, %s, written in %s%s", nrow(w$manifest), fmt_bytes(sum(w$manifest$bytes)),
                                                              fmt_secs(sum(w$manifest$seconds)),
                                                              if (length(w$extras)) sprintf(" (+ %d other files: %s)", length(w$extras), md_escape(toString(w$extras), 200)) else "") else ""), "")
    if (!is.null(fs$error)) add(sprintf("\U0001F4A5 Files could not be written: %s", md_escape(fs$error)), "")
    if (length(fs$outputs)) {
      rows <- list()
      for (o in names(fs$outputs)) {
        os <- fs$outputs[[o]]
        rows[[length(rows) + 1]] <- data.frame(Output = o, Status = status_icon(os$status), Time = fmt_secs(os$seconds %||% NA),
                                               Size = if (!is.na(os$bytes %||% NA)) fmt_bytes(os$bytes) else "",
                                               Notes = md_escape(paste(c(os$notes, os$error), collapse = "; "), 300), stringsAsFactors = FALSE)
        for (so in names(os$sub)) {
          ss <- os$sub[[so]]
          rows[[length(rows) + 1]] <- data.frame(Output = paste0("\u21b3 ", so), Status = status_icon(ss$status), Time = fmt_secs(ss$seconds %||% NA),
                                                 Size = if (!is.na(ss$json_bytes %||% NA)) paste(fmt_bytes(ss$json_bytes), "data") else "",
                                                 Notes = md_escape(paste(c(ss$notes, ss$error), collapse = "; "), 300), stringsAsFactors = FALSE)
        }
      }
      add(md_table_raw(do.call(rbind, rows)), "")
    }
    if (!is.null(fs$findings) && nrow(fs$findings)) add(finding_lines(fs$findings), "") else if (length(fs$outputs)) add("No findings.", "")
  }
  if (!is.null(st$cross) && nrow(st$cross)) {
    add("#### sas7bdat vs parquet", "", finding_lines(st$cross), "")
  }
  if (!isTRUE(st$done)) add("_(in progress)_", "")
  L
}

finding_lines <- function(f) {
  f <- f[order(match(f$severity, c(severities(), "HARNESS")), f$code), , drop = FALSE]
  # identical findings from several outputs are listed once
  key <- paste(f$severity, f$code, f$message, f$detail)
  outs <- tapply(f$output, key, function(x) toString(unique(x)))
  f <- f[!duplicated(key), , drop = FALSE]
  vapply(seq_len(nrow(f)), function(k) {
    d <- f$detail[k]
    sprintf("- %s **%s** `%s` _(%s)_ %s%s", sev_icon(f$severity[k]), f$severity[k], f$code[k], outs[[key[!duplicated(key)][k]]],
            md_escape(f$message[k], 500), if (!is.na(d) && nzchar(d)) paste0(" \u2014 ", md_escape(d, 500)) else "")
  }, "")
}
