# Study story: the data payload.
#
# story_data() turns the analysis-ready datasets from load_lumen_data() into a
# compact, column-oriented list that the story front end (inst/story/) reads.
# All statistics (Kaplan-Meier, Cox, log-rank, confidence intervals, ...) are
# computed in the browser from this payload, so the Shiny app, the Quarto
# document and the standalone HTML file show identical results.
#
# Layout (0-based integer codes, `null` for missing values):
#   meta      study / source information, configuration, notes
#   arms      treatment arm labels (planned ARM levels, then extra ACTARM levels)
#   subjects  one entry per ADSL row: id, arm, actarm, saf, itt, vars
#   tte       time-to-event endpoints (ADTTE), aligned with subjects
#   rsp       response endpoints with one record per subject (ADRS)
#   ae        adverse events (ADAE), one entry per record
#   meas      labs / vital signs / ECG over time (ADLB, ADVS, ADEG)
#   qs        questionnaires over time (ADQS)

#' Data behind the Lumen study story
#'
#' Builds the payload of the study story ([export_story_html()],
#' [run_story()], [story_quarto()]) from the analysis-ready datasets of
#' [load_lumen_data()]: same data pipeline, cache and data contract as the
#' teal app. The payload is compact and column-oriented; every statistic
#' shown in the story is computed from it in the browser.
#'
#' Populations follow the teal app: efficacy views use the intent-to-treat
#' population (`ITTFL == "Y"`) and the planned arm (`ARM`); safety views use
#' the safety population (`SAFFL == "Y"`) and the actual arm (`ACTARM`).
#'
#' The payload holds the data as they are, plus the study setup
#' ([story_setup()]). With synthetic data the story builds a fictitious study
#' of a disease area from it ([story_profiles()]), in the reader's browser.
#'
#' @param lumen Result of [load_lumen_data()]. If `NULL` (default) it is loaded
#'   with `source`, `synthetic` and `parquet_dir` (or read from `data_dir`).
#' @inheritParams load_lumen_data
#' @param data_dir Folder with your own ADaM datasets, one file per dataset
#'   named after it (`adsl.sas7bdat`, `adae.parquet`, `adtte.xpt`,
#'   `adrs.csv`, ...): parquet, SAS (`.sas7bdat`, `.xpt`) or csv. Only ADSL is
#'   required; the story shows what the other datasets allow. Used instead of
#'   `source` when given.
#' @param title,subtitle Headline and sub-headline of the story. `NULL` uses a
#'   headline built from the study ID.
#' @param notes Optional commentary shown as "Study team note" cards: a named
#'   list of character strings with any of the names `overview`, `journey`,
#'   `population`, `efficacy`, `safety`, `explore`. Blank lines start new
#'   paragraphs.
#' @param reference_arm Comparator arm (an `ARM` value). `NULL` picks the arm
#'   whose name contains "placebo" (or "control"/"standard of care"), otherwise
#'   the last arm.
#' @param primary_endpoint `PARAMCD` of the headline time-to-event endpoint
#'   (falls back to the first available). Disease areas use their own.
#' @param primary_response `PARAMCD` of the headline response endpoint (falls
#'   back to the first one with a single record per subject).
#' @param setup Study setup ([story_setup()]): disease area, patients,
#'   treatment groups, countries, effects, names. Readers can change it in the
#'   story. Default: `"auto"` (oncology for synthetic data, none for real
#'   data).
#' @param theme Colour theme the story opens with: `"dark"` (default),
#'   `"light"` or `"auto"` (follows the reader's system setting). Readers can
#'   switch; their choice is remembered.
#' @param subject_vars ADSL columns exported for filters, subgroups, the
#'   explorer and patient profiles (missing columns are skipped).
#' @param filter_vars,subgroup_vars Columns (from `subject_vars`) offered as
#'   filters and as subgroups of the forest plot.
#' @param params Optional `PARAMCD` values to keep in the over-time charts
#'   (labs, vital signs, ECG, questionnaires), e.g. `c("ALT", "AST", "SYSBP")`.
#'   Datasets containing none of them (and every dataset when `NULL`) keep
#'   their first `max_params` parameters.
#' @param max_params Maximum number of parameters kept per measurement dataset
#'   when `params` is `NULL`. The payload grows with patients x parameters x
#'   visits, so this keeps the story fast and the file small for large studies.
#' @param teal_url Optional link to the full teal app, shown in the footer.
#' @param password Password that readers enter to open the story (default
#'   `"health"`, option `lumen.story_password`); `NULL` or `""` for no
#'   password. The page only holds a salted SHA-256 hash of it. In the HTML
#'   file and the Quarto document the lock is a courtesy (the data are in the
#'   file); [run_story()] checks the password on the server and only then
#'   sends the data.
#' @return A list with `meta`, `arms`, `subjects`, `tte`, `rsp`, `ae`, `meas`
#'   and `qs` (layout: `vignette("story")`), ready for [story_json()].
#' @seealso [export_story_html()], [run_story()], [story_quarto()]
#' @examples
#' \donttest{
#' d <- story_data(source = "bundled")
#' d$meta$n
#' d$arms
#' vapply(d$tte, `[[`, "", "code")
#' }
#' @export
story_data <- function(lumen = NULL,
                       source = getOption("lumen.data_source", "bundled"),
                       synthetic = getOption("lumen.synthetic", list()),
                       parquet_dir = getOption("lumen.parquet_dir", "cache"),
                       title = getOption("lumen.story_title"),
                       subtitle = getOption("lumen.story_subtitle"),
                       notes = getOption("lumen.story_notes", list()),
                       reference_arm = getOption("lumen.story_reference_arm"),
                       primary_endpoint = getOption("lumen.story_primary_endpoint", "OS"),
                       primary_response = getOption("lumen.story_primary_response", "BESRSPI"),
                       setup = getOption("lumen.story_setup", story_setup()),
                       theme = getOption("lumen.story_theme", "dark"),
                       data_dir = NULL,
                       subject_vars = story_subject_vars(),
                       filter_vars = c("SEX", "AGE", "AGEGR1", "RACE", "REGION1", "BMRKR2", "STRATA1", "STRATA2"),
                       subgroup_vars = c("SEX", "AGEGR1", "RACE", "REGION1", "BMRKR2", "STRATA1", "STRATA2"),
                       params = getOption("lumen.story_params"),
                       max_params = 12L,
                       teal_url = getOption("lumen.teal_url"),
                       password = getOption("lumen.story_password", "health")) {
  if (!inherits(setup, "lumen_story_setup")) setup <- do.call(story_setup, as.list(setup))
  lock <- story_lock(password)
  if (is.null(lumen) && isTRUE(setup$source == "simulated") && is.null(data_dir)) {
    d <- story_data_simulated(setup, title, subtitle, notes, theme, teal_url)
    d$meta$lock <- lock
    return(d)
  }
  if (is.null(lumen)) {
    lumen <- if (!is.null(data_dir)) story_read_study(data_dir) else load_lumen_data(source, synthetic, parquet_dir, cache_global = FALSE)
  }
  ds <- lumen$datasets
  adsl <- as.data.frame(ds$ADSL)
  if (!story_has(adsl, c("USUBJID", "ARM"))) {
    stop("[lumen] The story needs ADSL with USUBJID and ARM.", call. = FALSE)
  }
  ids <- as.character(adsl$USUBJID)
  n <- length(ids)

  # Arms: planned levels first, then actual-arm levels not planned (e.g. "Not treated")
  arm_levels <- story_levels(adsl$ARM)
  act_col <- if ("ACTARM" %in% names(adsl)) adsl$ACTARM else adsl$ARM
  arms <- c(arm_levels, setdiff(story_levels(act_col), arm_levels))
  flag <- function(col) {
    if (col %in% names(adsl)) as.integer(story_chr(adsl[[col]]) %in% "Y") else rep(1L, n)
  }

  subject_vars <- unique(c(subject_vars, filter_vars, subgroup_vars))
  vars <- story_subject_columns(adsl, subject_vars)

  tte <- story_tte(ds$ADTTE, ids)
  rsp <- story_rsp(ds$ADRS, ids)
  meas <- c(
    story_meas(ds$ADLB, "Lab", ids, max_params, params),
    story_meas(ds$ADVS, "Vital sign", ids, max_params, params),
    story_meas(ds$ADEG, "ECG", ids, max_params, params)
  )
  qs <- story_meas(ds$ADQS, "Questionnaire", ids, max_params, params)

  config <- lumen$source
  src <- story_or(config$source, "unknown")
  study_id <- story_first(adsl$STUDYID)
  theme <- match.arg(theme, c("dark", "light", "auto"))

  meta <- list(
    schema = 1L,
    title = NULL,
    subtitle = NULL,
    study_id = story_or(study_id, "Study"),
    n = n,
    source = src,
    is_synthetic = src %in% c("bundled", "synthetic"),
    synthetic = if (identical(src, "synthetic")) list(N = config$synthetic$N, seed = config$synthetic$seed),
    parquet_dir = if (identical(src, "parquet")) basename(config$parquet_dir),
    data_dir = if (identical(src, "files")) basename(config$data_dir),
    data_created = story_time(lumen$created),
    generated = story_time(Sys.time()),
    version = as.character(utils::packageVersion("lumen")),
    reference_arm = NULL,
    primary_endpoint = NULL,
    primary_response = NULL,
    filters = I(intersect(filter_vars, names(vars))),
    subgroups = I(intersect(subgroup_vars, names(vars))),
    roles = story_roles(names(vars)),
    notes = story_notes(notes),
    teal_url = story_or(teal_url, NULL),
    theme = theme,
    setup = unclass(setup),
    mode = "html"
  )

  d <- list(
    meta = meta,
    arms = I(arms),
    subjects = list(
      id = I(ids),
      arm = I(match(story_chr(adsl$ARM), arms) - 1L),
      actarm = I(match(story_chr(act_col), arms) - 1L),
      saf = I(flag("SAFFL")),
      itt = I(flag("ITTFL")),
      vars = vars
    ),
    tte = tte,
    rsp = rsp,
    ae = story_ae(ds$ADAE, ids),
    meas = meas,
    qs = qs
  )

  d$meta$reference_arm <- story_reference_arm(arm_levels, reference_arm)
  d$meta$title <- story_or(title, NULL)
  d$meta$subtitle <- story_or(subtitle, NULL)
  d$meta$keep_title <- !is.null(story_or(title, NULL)) # the story keeps it, whatever the disease area
  tte_codes <- vapply(d$tte, `[[`, "", "code")
  d$meta$primary_endpoint <- story_pick(tte_codes, primary_endpoint)
  if (length(tte_codes)) d$tte <- d$tte[order(tte_codes != d$meta$primary_endpoint)]
  d$meta$primary_response <- story_pick(vapply(d$rsp, `[[`, "", "code"), primary_response)
  d$meta$lock <- lock
  d
}

#' Payload without patients: the story simulates them in the browser
#' @noRd
story_data_simulated <- function(setup, title, subtitle, notes, theme, teal_url) {
  list(
    meta = list(
      schema = 1L, title = story_or(title, NULL), subtitle = story_or(subtitle, NULL), keep_title = !is.null(story_or(title, NULL)), study_id = "Study",
      n = 0L, source = "simulated", is_synthetic = TRUE, notes = story_notes(notes),
      teal_url = story_or(teal_url, NULL), theme = match.arg(theme, c("dark", "light", "auto")),
      generated = story_time(Sys.time()), version = as.character(utils::packageVersion("lumen")),
      setup = unclass(setup), mode = "html"
    ),
    arms = I(character(0)),
    subjects = list(id = I(character(0)), arm = I(integer(0)), actarm = I(integer(0)), saf = I(integer(0)), itt = I(integer(0)), vars = list()),
    tte = list(), rsp = list(), ae = NULL, meas = list(), qs = list()
  )
}

# ---- Your own data: a folder of ADaM files ------------------------------------

#' Read a folder of ADaM datasets for the story
#'
#' One file per dataset, named after it (`adsl.sas7bdat`, `adae.parquet`,
#' `adtte_adam.xpt`, `adrs.csv`, ...). Parquet needs 'arrow', SAS files
#' 'haven'. Only ADSL (with USUBJID and ARM) is required: the story shows
#' what the other datasets allow. Lighter than the teal app's data contract on
#' purpose, so that partial studies can be shown.
#' @return A list like [load_lumen_data()] (`datasets`, `meta`, `source`, `created`).
#' @noRd
story_read_study <- function(dir) {
  if (length(dir) != 1 || !dir.exists(dir)) stop("[lumen] Folder not found: ", toString(dir), call. = FALSE)
  files <- list.files(dir, pattern = "\\.(parquet|sas7bdat|xpt|csv)$", ignore.case = TRUE, full.names = TRUE)
  ext <- tolower(tools::file_ext(files))
  name <- toupper(sub("(_adam)?\\.(parquet|sas7bdat|xpt|csv)$", "", basename(files), ignore.case = TRUE))
  keep <- grepl("^AD[A-Z0-9_]+$", name)
  files <- files[keep]
  ext <- ext[keep]
  name <- name[keep]
  if (!length(files)) {
    stop("[lumen] No ADaM files (adsl.sas7bdat, adsl.parquet, adsl.xpt, adsl.csv, ...) in: ", dir, call. = FALSE)
  }
  # one file per dataset: parquet > sas7bdat > xpt > csv
  rank <- match(ext, c("parquet", "sas7bdat", "xpt", "csv"))
  pick <- !duplicated(name[order(rank)])
  files <- files[order(rank)][pick]
  ext <- ext[order(rank)][pick]
  name <- name[order(rank)][pick]
  read <- function(f, e) {
    x <- switch(e,
      parquet = {
        require_arrow()
        arrow::read_parquet(f)
      },
      sas7bdat = ,
      xpt = {
        if (!requireNamespace("haven", quietly = TRUE)) {
          stop("[lumen] Reading SAS files needs the 'haven' package: install.packages(\"haven\")", call. = FALSE)
        }
        y <- if (e == "xpt") haven::read_xpt(f) else haven::read_sas(f)
        haven::zap_formats(haven::zap_widths(haven::zap_labels(y)))
      },
      csv = utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA"))
    )
    as.data.frame(x)
  }
  datasets <- stats::setNames(Map(read, files, ext), name)
  adsl <- datasets$ADSL
  if (is.null(adsl) || !all(c("USUBJID", "ARM") %in% names(adsl))) {
    stop("[lumen] The story needs ADSL with USUBJID and ARM. Found: ", toString(names(datasets)), call. = FALSE)
  }
  if (!"AGEGR1" %in% names(adsl) && is.numeric(adsl$AGE)) {
    adsl$AGEGR1 <- factor(ifelse(adsl$AGE < 65, "<65", ">=65"), levels = c("<65", ">=65"))
    attr(adsl$AGEGR1, "label") <- "Age Group"
  }
  datasets$ADSL <- adsl
  if (!is.null(datasets$ADAE) && "AEDECOD" %in% names(datasets$ADAE)) {
    datasets$ADAE <- suppressWarnings(decode_ae_terms(datasets$ADAE))
  }
  message(sprintf("[lumen] Story data from %s: %s", dir, toString(names(datasets))))
  list(
    datasets = datasets, meta = list(),
    source = list(source = "files", data_dir = normalizePath(dir, winslash = "/")),
    created = Sys.time()
  )
}

#' @rdname story_data
#' @export
story_subject_vars <- function() {
  c(
    "AGE", "AGEGR1", "SEX", "RACE", "ETHNIC", "COUNTRY", "REGION1", "STRATA1", "STRATA2",
    "BMRKR1", "BMRKR2", "EOSSTT", "DCSREAS", "DTHFL", "DTHCAT"
  )
}

#' Serialise the story payload as JSON
#'
#' @param data Payload from [story_data()].
#' @return A `json` string (class from 'jsonlite').
#' @examples
#' \donttest{
#' json <- story_json(story_data(source = "bundled"))
#' substr(json, 1, 80)
#' }
#' @export
story_json <- function(data) {
  jsonlite::toJSON(data, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
}

# ---- Helpers -----------------------------------------------------------------

#' Password lock of the story: a salt and the SHA-256 hash of "salt:password"
#'
#' The page hashes what the reader types the same way and compares.
#' @return `NULL` (no password) or `list(salt, hash)`.
#' @noRd
story_lock <- function(password, salt = NULL) {
  if (is.null(password) || isFALSE(password)) return(NULL)
  if (is.numeric(password)) password <- as.character(password) # e.g. a Quarto parameter 1234
  if (!is.character(password) || length(password) != 1L || is.na(password)) {
    stop("[lumen] password must be a single string (or NULL for no password).", call. = FALSE)
  }
  if (!nzchar(password)) return(NULL)
  if (is.null(salt)) {
    # no use of R's random number generator (it would change the user's random stream)
    salt <- substr(digest::digest(list(Sys.time(), Sys.getpid(), tempfile()), algo = "sha256"), 1L, 16L)
  }
  list(salt = salt, hash = digest::digest(enc2utf8(paste0(salt, ":", password)), algo = "sha256", serialize = FALSE))
}

#' Is `given` (from the page) the password? Compares hashes, not the strings.
#' @noRd
story_password_ok <- function(given, password) {
  if (!is.character(given) || length(given) != 1L || is.na(given) || !nzchar(given)) return(FALSE)
  hash <- function(x) digest::digest(enc2utf8(x), algo = "sha256", serialize = FALSE)
  identical(hash(given), hash(password))
}

#' @noRd
story_or <- function(x, y) {
  if (is.null(x) || !length(x) || all(is.na(x))) y else x
}

#' @noRd
story_has <- function(df, cols) {
  is.data.frame(df) && nrow(df) > 0 && all(cols %in% names(df))
}

#' Character version of a column: blanks become NA
#' @noRd
story_chr <- function(x) {
  x <- as.character(x)
  x[!is.na(x) & trimws(x) == ""] <- NA_character_
  x
}

#' Levels present in a column (factor order kept, otherwise sorted)
#' @noRd
story_levels <- function(x) {
  present <- unique(story_chr(x))
  present <- present[!is.na(present)]
  if (is.factor(x)) {
    c(intersect(levels(x), present), sort(setdiff(present, levels(x))))
  } else {
    sort(present)
  }
}

#' @noRd
story_first <- function(x) {
  x <- story_chr(x)
  x <- x[!is.na(x)]
  if (length(x)) x[[1]] else NA_character_
}

#' @noRd
story_num <- function(x, digits = 4L) {
  x <- suppressWarnings(as.numeric(as.character(x)))
  x[!is.finite(x)] <- NA_real_
  signif(x, digits)
}

#' @noRd
story_label <- function(x, default) {
  lab <- attr(x, "label", exact = TRUE)
  if (is.null(lab) || !length(lab) || is.na(lab[[1]]) || !nzchar(lab[[1]])) default else as.character(lab[[1]])
}

#' @noRd
story_time <- function(x) {
  if (is.null(x) || !inherits(x, "POSIXt")) return(NULL)
  format(x, "%Y-%m-%d %H:%M")
}

#' @noRd
story_pick <- function(available, preferred) {
  if (!length(available)) return(NULL)
  if (!is.null(preferred) && preferred %in% available) preferred else available[[1]]
}

#' Comparator arm: explicit choice, else a placebo/control-like arm, else the last arm
#' @noRd
story_reference_arm <- function(arms, reference_arm = NULL) {
  if (!length(arms)) return(NULL)
  if (!is.null(reference_arm)) {
    if (!reference_arm %in% arms) {
      stop("[lumen] reference_arm '", reference_arm, "' is not an ARM value: ", toString(arms), call. = FALSE)
    }
    return(reference_arm)
  }
  hit <- grep("placebo|control|standard of care|\\bsoc\\b", arms, ignore.case = TRUE, value = TRUE)
  if (length(hit)) hit[[1]] else arms[[length(arms)]]
}

#' @noRd
story_roles <- function(vars) {
  roles <- list(
    age = "AGE", agegr = "AGEGR1", sex = "SEX", race = "RACE", country = "COUNTRY",
    region = "REGION1", status = "EOSSTT", reason = "DCSREAS", death = "DTHFL"
  )
  roles[vapply(roles, function(v) v %in% vars, logical(1))]
}

#' @noRd
story_notes <- function(notes) {
  if (is.null(notes) || !length(notes)) return(stats::setNames(list(), character(0)))
  if (!is.list(notes) || is.null(names(notes)) || any(!nzchar(names(notes)))) {
    stop("[lumen] notes must be a named list, e.g. list(efficacy = \"...\").", call. = FALSE)
  }
  lapply(notes, function(x) paste(as.character(x), collapse = "\n\n"))
}

# ---- Subject-level columns ---------------------------------------------------

#' @noRd
story_subject_columns <- function(adsl, vars) {
  out <- list()
  for (v in intersect(vars, names(adsl))) {
    x <- adsl[[v]]
    label <- story_label(x, v)
    if (is.numeric(x)) {
      if (all(is.na(x))) next
      out[[v]] <- list(label = label, type = "num", values = I(story_num(x)))
    } else {
      lv <- story_levels(x)
      if (!length(lv) || length(lv) > 60) next
      out[[v]] <- list(label = label, type = "cat", levels = I(lv), values = I(match(story_chr(x), lv) - 1L))
    }
  }
  out
}

# ---- Time to event -----------------------------------------------------------

#' @noRd
story_tte <- function(adtte, ids) {
  if (!story_has(adtte, c("USUBJID", "PARAMCD", "AVAL", "CNSR"))) return(list())
  adtte <- as.data.frame(adtte)
  out <- lapply(story_levels(adtte$PARAMCD), function(p) {
    d <- adtte[story_chr(adtte$PARAMCD) %in% p & !is.na(story_num(adtte$AVAL)), , drop = FALSE]
    d <- d[!duplicated(as.character(d$USUBJID)), , drop = FALSE]
    i <- match(as.character(d$USUBJID), ids)
    d <- d[!is.na(i), , drop = FALSE]
    i <- i[!is.na(i)]
    if (!length(i)) return(NULL)
    time <- rep(NA_real_, length(ids))
    time[i] <- round(suppressWarnings(as.numeric(d$AVAL)), 2)
    event <- rep(NA_integer_, length(ids))
    event[i] <- as.integer(suppressWarnings(as.numeric(d$CNSR)) == 0)
    list(
      code = p,
      label = story_or(story_first(d$PARAM), p),
      unit = story_or(story_first(d$AVALU), "DAYS"),
      time = I(time),
      event = I(event)
    )
  })
  Filter(Negate(is.null), out)
}

# ---- Response ----------------------------------------------------------------

#' Response endpoints with a single record per subject (e.g. best overall response)
#' @noRd
story_rsp <- function(adrs, ids) {
  if (!story_has(adrs, c("USUBJID", "PARAMCD", "AVALC"))) return(list())
  adrs <- as.data.frame(adrs)
  known <- c("CR", "PR", "SD", "NON CR/PD", "NON-CR/NON-PD", "PD", "NE", "NA", "MISSING")
  out <- lapply(story_levels(adrs$PARAMCD), function(p) {
    d <- adrs[story_chr(adrs$PARAMCD) %in% p & !is.na(story_chr(adrs$AVALC)), , drop = FALSE]
    if (!nrow(d) || anyDuplicated(as.character(d$USUBJID))) return(NULL)
    i <- match(as.character(d$USUBJID), ids)
    vals <- story_chr(d$AVALC)[!is.na(i)]
    label <- story_or(story_first(d$PARAM), p)
    i <- i[!is.na(i)]
    if (!length(i)) return(NULL)
    cats <- unique(vals)
    cats <- c(intersect(known, cats), sort(setdiff(cats, known)))
    responders <- intersect(cats, c("CR", "PR"))
    if (!length(responders)) responders <- intersect(cats, c("Y", "RESPONDER"))
    if (!length(responders)) return(NULL)
    value <- rep(NA_integer_, length(ids))
    value[i] <- match(vals, cats) - 1L
    list(code = p, label = label, cats = I(cats), responders = I(responders), values = I(value))
  })
  Filter(Negate(is.null), out)
}

# ---- Adverse events ----------------------------------------------------------

#' @noRd
story_ae <- function(adae, ids) {
  if (!story_has(adae, c("USUBJID", "AEDECOD"))) return(NULL)
  adae <- as.data.frame(adae)
  i <- match(as.character(adae$USUBJID), ids)
  adae <- adae[!is.na(i), , drop = FALSE]
  i <- i[!is.na(i)]
  if (!length(i)) return(NULL)
  col <- function(name) if (name %in% names(adae)) adae[[name]]

  term <- story_chr(adae$AEDECOD)
  term[is.na(term)] <- "Uncoded term"
  soc <- story_chr(story_or(col("AEBODSYS"), story_or(col("AESOC"), rep("All adverse events", nrow(adae)))))
  soc[is.na(soc)] <- "Uncoded body system"
  terms <- sort(unique(term))
  socs <- sort(unique(soc))
  # body system of each term: its most frequent one
  term_soc <- vapply(terms, function(t) {
    s <- table(soc[term == t])
    names(s)[which.max(s)]
  }, character(1), USE.NAMES = FALSE)

  # toxicity grade (AETOXGR, 1-5) when available, otherwise severity (AESEV: mild/moderate/severe = 1-3)
  grade_scale <- if (!is.null(col("AETOXGR"))) "toxicity" else if (!is.null(col("AESEV"))) "severity"
  grade <- switch(story_or(grade_scale, "none"),
    toxicity = suppressWarnings(as.integer(as.character(col("AETOXGR")))),
    severity = unname(c(MILD = 1L, MODERATE = 2L, SEVERE = 3L)[toupper(story_chr(col("AESEV")))]),
    NULL
  )
  yes <- function(x) if (!is.null(x)) as.integer(toupper(story_chr(x)) %in% "Y")

  list(
    subj = I(i - 1L),
    term = I(match(term, terms) - 1L),
    soc = I(match(soc, socs) - 1L),
    terms = I(terms),
    socs = I(socs),
    term_soc = I(match(term_soc, socs) - 1L),
    grade = if (!is.null(grade)) I(grade),
    grade_scale = grade_scale,
    ser = if (!is.null(col("AESER"))) I(yes(col("AESER"))),
    rel = if (!is.null(col("AEREL"))) I(yes(col("AEREL"))),
    withdrawn = if (!is.null(col("AEACN"))) I(as.integer(toupper(story_chr(col("AEACN"))) %in% "DRUG WITHDRAWN")),
    day = if (!is.null(col("ASTDY"))) I(story_num(col("ASTDY"), 6L)),
    end = if (!is.null(col("AENDY"))) I(story_num(col("AENDY"), 6L))
  )
}

# ---- Measurements over time --------------------------------------------------

#' Derived / non-scheduled visits left out of the over-time charts
#' @noRd
story_skip_visits <- "POST-BASELINE|UNSCHEDULED|WORST|^LAST|MINIMUM|MAXIMUM|END OF|FOLLOW"

#' Visit order: by median AVISITN when available, else factor order
#' @noRd
story_visit_order <- function(visit, visitn = NULL) {
  lv <- story_levels(visit)
  if (!is.null(visitn) && length(lv) > 1) {
    num <- suppressWarnings(as.numeric(as.character(visitn)))
    med <- vapply(lv, function(l) {
      x <- num[story_chr(visit) %in% l]
      if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE)
    }, numeric(1))
    if (!all(is.na(med))) lv <- lv[order(med, na.last = TRUE)]
  }
  lv
}

#' @noRd
story_meas <- function(df, domain, ids, max_params = 12L, params = NULL) {
  if (!story_has(df, c("USUBJID", "PARAMCD", "AVISIT", "AVAL"))) return(list())
  df <- as.data.frame(df)
  visit <- story_chr(df$AVISIT)
  keep <- !is.na(story_num(df$AVAL)) &
    !is.na(match(as.character(df$USUBJID), ids)) &
    !is.na(visit) &
    !grepl(story_skip_visits, visit, ignore.case = TRUE)
  if ("DTYPE" %in% names(df)) keep <- keep & is.na(story_chr(df$DTYPE))
  if (!any(keep)) return(list())
  df <- df[keep, , drop = FALSE]
  visits <- story_visit_order(df$AVISIT, if ("AVISITN" %in% names(df)) df$AVISITN)
  col <- function(d, name) if (name %in% names(d)) d[[name]]
  nr_codes <- c("LOW LOW" = -1L, "LOW" = -1L, "NORMAL" = 0L, "HIGH" = 1L, "HIGH HIGH" = 1L)

  available <- story_levels(df$PARAMCD)
  # `params` applies to the datasets that contain any of them; others keep their first max_params
  keep_params <- intersect(available, params)
  if (!length(keep_params)) keep_params <- utils::head(available, max_params)
  out <- lapply(keep_params, function(p) {
    d <- df[story_chr(df$PARAMCD) %in% p, , drop = FALSE]
    s <- match(as.character(d$USUBJID), ids)
    v <- story_chr(d$AVISIT)
    first <- !duplicated(paste(s, v, sep = "\r"))
    d <- d[first, , drop = FALSE]
    s <- s[first]
    v <- v[first]
    pv <- visits[visits %in% v]
    if (length(pv) < 1) return(NULL)
    aval <- story_num(d$AVAL)
    chg <- if (!is.null(col(d, "CHG"))) {
      story_num(d$CHG)
    } else if (!is.null(col(d, "BASE"))) {
      story_num(aval - story_num(d$BASE))
    } else {
      rep(NA_real_, nrow(d))
    }
    nr <- if (!is.null(col(d, "ANRIND"))) unname(nr_codes[toupper(story_chr(d$ANRIND))])
    base <- which(toupper(pv) == "BASELINE") - 1L
    med <- function(x) if (!is.null(x) && any(!is.na(story_num(x)))) stats::median(story_num(x), na.rm = TRUE)
    list(
      code = p,
      label = story_or(story_first(col(d, "PARAM")), p),
      unit = story_or(story_first(col(d, "AVALU")), NULL),
      domain = domain,
      visits = I(pv),
      base = if (length(base)) base[[1]],
      subj = I(s - 1L),
      visit = I(match(v, pv) - 1L),
      aval = I(aval),
      chg = I(chg),
      nr = if (!is.null(nr)) I(nr),
      lo = med(col(d, "ANRLO")),
      hi = med(col(d, "ANRHI"))
    )
  })
  Filter(Negate(is.null), out)
}
