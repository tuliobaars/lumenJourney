# Study story: the payload (story_data), its serialisation and the three
# outputs (HTML file, Shiny app, Quarto document).
#
# The payload properties run once per data scenario (see helper-lumen.R). The
# cross-checks recompute, straight from the ADaM data, the counts that the
# story's browser code derives from the payload (subjects per arm, responders,
# events, adverse event incidence), so both always describe the same data.

story_options_unset <- list(
  lumen.story_title = NULL, lumen.story_subtitle = NULL, lumen.story_notes = NULL,
  lumen.story_reference_arm = NULL, lumen.story_primary_endpoint = NULL,
  lumen.story_primary_response = NULL, lumen.story_params = NULL, lumen.teal_url = NULL,
  lumen.story_setup = NULL, lumen.story_theme = NULL, lumen.story_password = NULL
)
story_lumen <- function(sc) {
  out <- scenario(sc)$processed
  list(datasets = out$datasets, meta = out$meta, source = lumen_source_config("bundled"), created = Sys.time())
}
story_payload <- local({
  cache <- new.env()
  function(sc) {
    # the payload holds the data as they are (the story applies the setup in the browser)
    if (is.null(cache[[sc]])) cache[[sc]] <- withr::with_options(story_options_unset, story_data(story_lumen(sc)))
    cache[[sc]]
  }
})
codes_ok <- function(codes, n_levels) all(is.na(codes) | (codes >= 0 & codes < n_levels))

for (sc in lumen_scenarios()) {
  test_that(sprintf("[%s] story payload: one entry per ADSL subject, valid codes", sc), {
    d <- story_payload(sc)
    adsl <- scenario(sc)$processed$datasets$ADSL
    n <- nrow(adsl)
    expect_identical(d$meta$n, n)
    expect_identical(as.character(d$subjects$id), as.character(adsl$USUBJID))
    for (f in c("arm", "actarm", "saf", "itt")) expect_length(d$subjects[[f]], n)
    expect_true(codes_ok(d$subjects$arm, length(d$arms)))
    expect_true(codes_ok(d$subjects$actarm, length(d$arms)))
    expect_identical(as.character(d$arms[unclass(d$subjects$arm) + 1L]), as.character(adsl$ARM))
    expect_true(all(d$subjects$saf %in% 0:1) && all(d$subjects$itt %in% 0:1))
    expect_identical(as.integer(d$subjects$saf), as.integer(as.character(adsl$SAFFL) %in% "Y"))
    expect_true(d$meta$reference_arm %in% d$arms)
    for (v in names(d$subjects$vars)) {
      x <- d$subjects$vars[[v]]
      expect_length(x$values, n)
      if (x$type == "cat") expect_true(codes_ok(x$values, length(x$levels)), info = v)
    }
    expect_true(all(d$meta$filters %in% names(d$subjects$vars)))
    expect_true(all(d$meta$subgroups %in% names(d$subjects$vars)))
  })

  test_that(sprintf("[%s] story payload: endpoints aligned with subjects and matching ADaM", sc), {
    d <- story_payload(sc)
    ds <- scenario(sc)$processed$datasets
    ids <- as.character(ds$ADSL$USUBJID)
    expect_true(length(d$tte) > 0)
    expect_true(d$meta$primary_endpoint %in% vapply(d$tte, `[[`, "", "code"))
    for (p in d$tte) {
      expect_length(p$time, length(ids))
      expect_true(all(p$event %in% c(0L, 1L, NA)), info = p$code)
      adtte <- as.data.frame(ds$ADTTE)
      rec <- adtte[which(adtte$PARAMCD == p$code & adtte$USUBJID %in% ids & !is.na(adtte$AVAL)), ]
      rec <- rec[!duplicated(rec$USUBJID), ]
      expect_identical(sum(!is.na(p$event)), nrow(rec), info = p$code)
      expect_identical(sum(p$event, na.rm = TRUE), sum(rec$CNSR == 0), info = p$code)
    }
    for (p in d$rsp) {
      adrs <- as.data.frame(ds$ADRS)
      rec <- adrs[which(adrs$PARAMCD == p$code & !is.na(adrs$AVALC) & trimws(adrs$AVALC) != ""), ]
      expect_false(anyDuplicated(rec$USUBJID) > 0, info = p$code)
      expect_true(all(p$responders %in% p$cats))
      expect_true(codes_ok(p$values, length(p$cats)))
      resp <- as.character(p$cats)[unclass(p$values) + 1L] %in% p$responders
      direct <- as.character(rec$AVALC[match(ids, rec$USUBJID)]) %in% p$responders
      expect_identical(resp, direct, info = p$code)
    }
  })

  test_that(sprintf("[%s] story payload: adverse event incidence per arm matches ADaM", sc), {
    d <- story_payload(sc)
    ds <- scenario(sc)$processed$datasets
    adsl <- ds$ADSL
    ae <- d$ae
    n <- length(ae$subj)
    for (f in c("term", "soc", "grade", "ser", "rel")) if (!is.null(ae[[f]])) expect_length(ae[[f]], n)
    expect_identical(n, sum(ds$ADAE$USUBJID %in% adsl$USUBJID))
    expect_length(ae$term_soc, length(ae$terms))
    expect_true(codes_ok(ae$term, length(ae$terms)) && codes_ok(ae$soc, length(ae$socs)))
    expect_identical(ae$grade_scale, "toxicity")
    # subjects (safety population) with >= 1 AE, per actual arm: payload vs ADaM
    saf <- as.character(adsl$SAFFL) == "Y"
    with_ae_payload <- seq_along(adsl$USUBJID) %in% (as.integer(ae$subj) + 1L)
    with_ae_adam <- adsl$USUBJID %in% ds$ADAE$USUBJID
    expect_identical(
      table(adsl$ACTARM[saf & with_ae_payload]),
      table(adsl$ACTARM[saf & with_ae_adam])
    )
    # serious AEs by term, as the dot plot counts them (subjects, not events)
    is_ser <- which(ae$ser == 1)
    ser_payload <- unique(data.frame(
      s = as.integer(ae$subj[is_ser]),
      t = as.character(ae$terms)[unclass(ae$term[is_ser]) + 1L]
    ))
    adae <- as.data.frame(ds$ADAE)
    ser_adam <- unique(adae[which(adae$AESER == "Y" & adae$USUBJID %in% adsl$USUBJID), c("USUBJID", "AEDECOD")])
    count_payload <- table(ser_payload$t)
    count_adam <- table(as.character(ser_adam$AEDECOD))
    expect_identical(names(count_payload), names(count_adam))
    expect_identical(as.vector(count_payload), as.vector(count_adam))
  })

  test_that(sprintf("[%s] story payload: measurements are unique per subject x visit, visits ordered", sc), {
    d <- story_payload(sc)
    expect_true(length(d$meas) > 0)
    for (p in c(d$meas, d$qs)) {
      k <- length(p$subj)
      for (f in c("visit", "aval", "chg")) expect_length(p[[f]], k)
      expect_true(codes_ok(p$visit, length(p$visits)), info = p$code)
      expect_false(anyDuplicated(paste(p$subj, p$visit)) > 0, info = p$code)
      expect_false(any(grepl(story_skip_visits, p$visits, ignore.case = TRUE)), info = p$code)
      if (!is.null(p$nr)) expect_true(all(p$nr %in% c(-1L, 0L, 1L, NA)), info = p$code)
    }
    lab_visits <- d$meas[[1]]$visits
    if (all(c("SCREENING", "BASELINE") %in% lab_visits)) {
      expect_lt(match("SCREENING", lab_visits), match("BASELINE", lab_visits))
    }
  })
}

test_that("story_json keeps length-1 vectors as arrays and writes missing values as null", {
  d <- story_payload(lumen_scenarios()[[1]])
  d$arms <- I(d$arms[1])
  back <- jsonlite::fromJSON(as.character(story_json(d)), simplifyVector = FALSE)
  expect_type(back$arms, "list")
  expect_length(back$arms, 1)
  expect_type(back$meta$filters, "list")
  expect_null(back$meta[["title"]]) # [[ ]]: `$` matches names partially
  expect_identical(length(back$subjects$id), d$meta$n)
})

test_that("story_html: every output embeds the same fragment, with no markup in the data", {
  d <- story_payload(lumen_scenarios()[[1]])
  d$meta$title <- "Drug </script><b>X</b> study"
  page <- as.character(story_html(d))
  frag <- as.character(story_html(d, standalone = FALSE, mode = "quarto"))
  expect_match(page, "^<!DOCTYPE html>")
  expect_false(grepl("<html", frag, fixed = TRUE))
  for (id in c("lumen-story", "lumen-story-css", "lumen-story-data", "lumen-story-js")) {
    expect_match(frag, sprintf("id=\"%s\"", id), fixed = TRUE)
  }
  expect_match(frag, "data-mode=\"quarto\" data-theme=\"dark\"", fixed = TRUE)
  expect_match(page, "<body class=\"ls-host ls-host-dark\">", fixed = TRUE)
  d$meta$theme <- "auto"
  # no theme on the story element (the CSS itself does mention data-theme)
  expect_match(as.character(story_html(d, standalone = FALSE)), "id=\"lumen-story\" data-mode=\"html\">", fixed = TRUE)
  json <- regmatches(frag, regexpr("(?s)id=\"lumen-story-data\">.*?</script>", frag, perl = TRUE))
  json <- sub("^id=\"lumen-story-data\">", "", sub("</script>$", "", json))
  expect_false(grepl("<", json, fixed = TRUE))
  expect_identical(jsonlite::fromJSON(json)$meta$title, "Drug </script><b>X</b> study")
  expect_match(page, "<title>Drug &lt;/script&gt;&lt;b&gt;X&lt;/b&gt; study", fixed = TRUE)
})

test_that("story assets are ASCII and free of markup that hosts could re-parse", {
  for (f in c("lumen-story.js", "lumen-story.css", "lumen-story-shiny.js", "profiles.json")) {
    txt <- story_asset(f)
    expect_false(any(utf8ToInt(txt) > 127), info = f)
    expect_false(grepl("</?(script|style|body|html|head)\\b|<!DOCTYPE|<!--", txt, ignore.case = TRUE), info = f)
  }
})

test_that("export_story_html writes one self-contained file", {
  local_lumen_options()
  f <- withr::local_tempfile(fileext = ".html")
  d <- story_payload(lumen_scenarios()[[1]])
  expect_message(out <- export_story_html(f, data = d, open = FALSE), "Study story written")
  expect_identical(out, f)
  html <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(html, "id=\"lumen-story-data\"", fixed = TRUE)
  expect_false(grepl("<script[^>]+src=|<link[^>]+href=", html))
})

test_that("story_data options: reference arm, notes, parameters", {
  withr::local_options(story_options_unset)
  lumen <- story_lumen(lumen_scenarios()[[1]])
  arms <- story_levels(lumen$datasets$ADSL$ARM)
  expect_identical(story_reference_arm(c("A: Drug X", "B: Placebo")), "B: Placebo")
  expect_identical(story_reference_arm(c("Low dose", "High dose")), "High dose")
  expect_identical(story_data(lumen, reference_arm = arms[[1]])$meta$reference_arm, arms[[1]])
  expect_error(story_data(lumen, reference_arm = "nope"), "not an ARM value")
  expect_error(story_data(lumen, notes = list("no name")), "named list")
  d <- story_data(lumen, notes = list(safety = c("One.", "Two.")), params = "ALT", max_params = 1L)
  expect_identical(d$meta$notes$safety, "One.\n\nTwo.")
  expect_identical(vapply(Filter(function(p) p$domain == "Lab", d$meas), `[[`, "", "code"), "ALT")
  expect_true(all(table(vapply(d$meas, `[[`, "", "domain")) <= 1L))
})

test_that("Shiny: the app object builds, the page carries the bridge and the upload input", {
  local_lumen_options()
  app <- suppressMessages(run_story())
  expect_s3_class(app, "shiny.appobj")
  d <- story_payload(lumen_scenarios()[[1]])
  d$meta$shiny <- list(max_n = 100L, upload = TRUE, folder = FALSE)
  html <- htmltools::renderTags(story_shiny_ui(d))$html
  expect_match(html, "data-mode=\"shiny\"", fixed = TRUE)
  expect_match(html, "lumen-story-data", fixed = TRUE)
  expect_match(html, "addCustomMessageHandler", fixed = TRUE)
  expect_match(html, "id=\"lumen_story_files\"", fixed = TRUE)
})

test_that("Shiny: folders only on localhost or inside data_root; uploads keep their names", {
  expect_true(story_is_local("127.0.0.1:3838"))
  expect_true(story_is_local("localhost"))
  expect_false(story_is_local("connect.example.com"))
  expect_false(story_is_local(NULL))
  root <- withr::local_tempdir()
  inside <- file.path(root, "study1")
  dir.create(inside)
  root <- normalizePath(root, winslash = "/")
  expect_error(story_request_folder(inside, NULL, allowed = FALSE), "only possible")
  expect_identical(story_request_folder(inside, NULL, allowed = TRUE), normalizePath(inside, winslash = "/"))
  expect_identical(story_request_folder(inside, root, allowed = TRUE), normalizePath(inside, winslash = "/"))
  expect_error(story_request_folder(tempdir(), root, allowed = TRUE), "must be inside")
  expect_error(story_request_folder(file.path(root, "nope"), root, allowed = TRUE), "not found")
  up <- withr::local_tempfile(fileext = ".csv")
  writeLines("USUBJID,ARM", up)
  dir <- story_upload_dir(data.frame(name = c("adsl.csv", "notes.txt"), datapath = c(up, up), stringsAsFactors = FALSE))
  expect_identical(list.files(dir), "adsl.csv")
  expect_error(story_upload_dir(data.frame(name = "x.txt", datapath = up)), "Please upload")
})

test_that("story_quarto copies the template and refuses to overwrite", {
  dir <- withr::local_tempdir()
  qmd <- story_quarto(dir)
  expect_true(file.exists(qmd))
  txt <- readLines(qmd)
  expect_true(any(grepl("story_quarto_block(", txt, fixed = TRUE)))
  expect_true(any(grepl("embed-resources: true", txt, fixed = TRUE)))
  expect_error(story_quarto(dir), "already exists")
  expect_silent(story_quarto(dir, overwrite = TRUE))
  skip_if_not_installed("knitr")
  block <- story_quarto_block(story_payload(lumen_scenarios()[[1]]))
  expect_s3_class(block, "knit_asis")
  expect_match(block, "```{=html}", fixed = TRUE)
})

# ---- Study setup, disease areas, your own data ----------------------------------
# The study engine (simulated patients, disease-area designs, showcase effects)
# runs in the browser; it is tested in tools/story-dev/test-engine.mjs.

test_that("story_profiles lists the disease areas; profiles.json is complete", {
  p <- story_profiles()
  expect_identical(nrow(p), 6L)
  expect_identical(names(p), c("area", "label", "study", "disease", "phase", "drug", "patients", "arms", "allocation"))
  expect_true(all(p$arms %in% 2:4))
  specs <- story_profile_specs()
  expect_identical(specs$schema, 3L)
  pool <- unlist(specs$pool)
  expect_false(anyDuplicated(pool) > 0)
  expect_true(all(pool %in% names(specs$regions)))
  dict <- ae_dictionary()
  ae_names <- unname(dict[lengths(strsplit(names(dict), ".", fixed = TRUE)) == 5])
  for (k in names(specs$profiles)) {
    s <- specs$profiles[[k]]
    keys <- vapply(s$arms, `[[`, "", "key")
    expect_length(keys, 4)
    expect_setequal(vapply(s$arms, function(a) as.integer(a$rank), 1L), 1:4)
    expect_true(all(names(s$countries) %in% pool), info = k)
    expect_true(all(names(s$ae$terms) %in% ae_names), info = k)
    for (e in s$ae$effects) expect_true(e$term %in% ae_names, info = k)
  }
})

test_that("story_setup validates the options and is recorded in the payload", {
  s <- story_setup("cardiology", patients = 612, arms = 4, countries = 23, effect = "stronger", drug = "Lumenib")
  expect_s3_class(s, "lumen_story_setup")
  expect_identical(s$patients, 612L)
  expect_identical(s$countries, 23L)
  expect_null(s$source)
  expect_identical(story_setup(simulate = TRUE)$source, "simulated")
  expect_output(print(s), "cardiology")
  expect_error(story_setup("dermatology"), "Unknown disease area")
  expect_error(story_setup(patients = 5), "between 20")
  expect_error(story_setup(patients = 1501), "between 20")
  expect_equal(story_setup(patients = 1500, simulate = TRUE)$patients, 1500L)
  expect_error(story_setup(arms = 6), "between 2 and 4")
  expect_error(story_setup(effect = "huge"), "should be one of")
  d <- withr::with_options(story_options_unset, story_data(story_lumen(lumen_scenarios()[[1]]), setup = s))
  expect_identical(d$meta$setup$area, "cardiology")
  back <- jsonlite::fromJSON(as.character(story_json(d)))
  expect_identical(back$meta$setup$patients, 612L)
  expect_identical(back$meta$setup$drug, "Lumenib")
  # a plain list works too (e.g. from options or Quarto parameters)
  d2 <- withr::with_options(story_options_unset, story_data(story_lumen(lumen_scenarios()[[1]]), setup = list(area = "neurology")))
  expect_identical(d2$meta$setup$area, "neurology")
})

test_that("simulated setup: no patients in the file, the story simulates them", {
  withr::local_options(story_options_unset)
  d <- story_data(setup = story_setup("metabolic", patients = 1234, simulate = TRUE), title = "My demo")
  expect_identical(d$meta$source, "simulated")
  expect_length(d$subjects$id, 0)
  expect_identical(d$meta$setup$source, "simulated")
  expect_true(d$meta$keep_title)
  f <- withr::local_tempfile(fileext = ".html")
  suppressMessages(export_story_html(f, data = d, open = FALSE))
  expect_lt(file.size(f), 600 * 1024) # front end + profiles only
})

test_that("your own data: a folder of ADaM files (csv, parquet, xpt), only ADSL required", {
  withr::local_options(story_options_unset)
  raw <- ingest_bundled()
  dir <- withr::local_tempdir()
  adsl <- as.data.frame(raw$ADSL)
  adsl$AGEGR1 <- NULL
  utils::write.csv(adsl, file.path(dir, "adsl.csv"), row.names = FALSE)
  utils::write.csv(as.data.frame(raw$ADTTE), file.path(dir, "adtte_adam.csv"), row.names = FALSE)
  writeLines("not a dataset", file.path(dir, "readme.txt"))
  if (requireNamespace("arrow", quietly = TRUE)) arrow::write_parquet(raw$ADAE, file.path(dir, "adae.parquet"))
  if (requireNamespace("haven", quietly = TRUE)) {
    rs <- as.data.frame(raw$ADRS)
    rs[] <- lapply(rs, function(x) if (is.factor(x)) as.character(x) else x)
    haven::write_xpt(rs[c("STUDYID", "USUBJID", "PARAMCD", "PARAM", "AVISIT", "AVALC")], file.path(dir, "adrs.xpt"))
  }
  lumen <- suppressMessages(story_read_study(dir))
  expect_true(all(c("ADSL", "ADTTE") %in% names(lumen$datasets)))
  expect_identical(levels(lumen$datasets$ADSL$AGEGR1), c("<65", ">=65"))
  d <- suppressMessages(story_data(data_dir = dir))
  expect_identical(d$meta$n, nrow(adsl))
  expect_false(d$meta$is_synthetic)
  expect_identical(d$meta$source, "files")
  expect_identical(d$meta$data_dir, basename(dir))
  expect_true(length(d$tte) > 0)
  if (requireNamespace("haven", quietly = TRUE)) expect_true(length(d$rsp) > 0)
  if (requireNamespace("arrow", quietly = TRUE)) expect_identical(length(d$ae$subj), sum(raw$ADAE$USUBJID %in% adsl$USUBJID))
  # only ADSL is required
  empty <- withr::local_tempdir()
  expect_error(story_read_study(empty), "No ADaM files")
  utils::write.csv(data.frame(USUBJID = "S1"), file.path(empty, "adsl.csv"), row.names = FALSE)
  expect_error(story_read_study(empty), "USUBJID and ARM")
})

test_that("story_html embeds the disease areas for the browser", {
  d <- story_payload(lumen_scenarios()[[1]])
  frag <- as.character(story_html(d, standalone = FALSE))
  prof <- regmatches(frag, regexpr("(?s)id=\"lumen-story-profiles\">.*?</script>", frag, perl = TRUE))
  prof <- sub("^id=\"lumen-story-profiles\">", "", sub("</script>$", "", prof))
  expect_false(grepl("<", prof, fixed = TRUE))
  expect_setequal(names(jsonlite::fromJSON(prof)$profiles), story_profiles()$area)
})

# ---- Password lock ------------------------------------------------------------------

test_that("password lock: a salted hash in the page, computed like the browser does", {
  expect_null(story_lock(NULL))
  expect_null(story_lock(""))
  expect_null(story_lock(FALSE))
  expect_error(story_lock(c("a", "b")), "single string")
  expect_error(story_lock(NA_character_), "single string")
  # sha256("abc:health"); lumen-story.js computes the same (tools/story-dev)
  expect_identical(story_lock("health", salt = "abc")$hash, "1a5550bfbb85926cd1a12383b849f343ecf74e3029384e7aa1fcbfd04662e21c")
  expect_identical(story_lock(1234, salt = "s")$hash, story_lock("1234", salt = "s")$hash)
  expect_false(identical(story_lock("health")$salt, story_lock("health")$salt))
  expect_true(story_password_ok("health", "health"))
  expect_false(story_password_ok("Health", "health"))
  expect_false(story_password_ok(NULL, "health"))
  expect_false(story_password_ok(list("health"), "health"))
  expect_false(story_password_ok("", "health"))
})

test_that("password lock: on by default (\"health\"), off with NULL or \"\", never in clear text", {
  withr::local_options(story_options_unset)
  d <- story_data(setup = story_setup(simulate = TRUE))
  expect_named(d$meta$lock, c("salt", "hash"))
  expect_identical(d$meta$lock$hash, story_lock("health", salt = d$meta$lock$salt)$hash)
  expect_null(story_data(setup = story_setup(simulate = TRUE), password = NULL)$meta[["lock"]])
  off <- withr::with_options(list(lumen.story_password = ""), story_data(setup = story_setup(simulate = TRUE)))
  expect_null(off$meta[["lock"]])
  secret <- story_data(setup = story_setup(simulate = TRUE), password = "zebra-42")
  expect_false(grepl("zebra-42", as.character(story_html(secret)), fixed = TRUE))
  file_data <- story_data(story_lumen(lumen_scenarios()[[1]]), password = "zebra-42")
  expect_identical(file_data$meta$lock$hash, story_lock("zebra-42", salt = file_data$meta$lock$salt)$hash)
  # Shiny: the password is validated up front
  expect_error(suppressMessages(run_story(password = c("a", "b"))), "single string")
  expect_s3_class(suppressMessages(run_story(password = NULL)), "shiny.appobj")
})

