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
  lumen.story_profile = NULL, lumen.story_theme = NULL
)
story_lumen <- function(sc) {
  out <- scenario(sc)$processed
  list(datasets = out$datasets, meta = out$meta, source = lumen_source_config("bundled"), created = Sys.time())
}
story_payload <- local({
  cache <- new.env()
  function(sc) {
    # no profile: the payload must reproduce the ADaM data exactly
    if (is.null(cache[[sc]])) cache[[sc]] <- withr::with_options(story_options_unset, story_data(story_lumen(sc), profile = "none"))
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
  expect_true(is.null(back$meta$title))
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
  expect_false(grepl("data-theme=", as.character(story_html(d, standalone = FALSE)), fixed = TRUE))
  json <- regmatches(frag, regexpr("(?s)id=\"lumen-story-data\">.*?</script>", frag, perl = TRUE))
  json <- sub("^id=\"lumen-story-data\">", "", sub("</script>$", "", json))
  expect_false(grepl("<", json, fixed = TRUE))
  expect_identical(jsonlite::fromJSON(json)$meta$title, "Drug </script><b>X</b> study")
  expect_match(page, "<title>Drug &lt;/script&gt;&lt;b&gt;X&lt;/b&gt; study", fixed = TRUE)
})

test_that("story assets are ASCII and free of markup that hosts could re-parse", {
  for (f in c("lumen-story.js", "lumen-story.css", "lumen-story-shiny.js")) {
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
  expect_identical(story_data(lumen, reference_arm = arms[[1]], profile = "none")$meta$reference_arm, arms[[1]])
  expect_error(story_data(lumen, reference_arm = "nope", profile = "none"), "not an ARM value")
  expect_error(story_data(lumen, notes = list("no name")), "named list")
  expect_error(story_data(lumen, profile = "dermatology"), "Unknown story profile")
  d <- story_data(lumen, notes = list(safety = c("One.", "Two.")), params = "ALT", max_params = 1L, profile = "none")
  expect_identical(d$meta$notes$safety, "One.\n\nTwo.")
  expect_identical(vapply(Filter(function(p) p$domain == "Lab", d$meas), `[[`, "", "code"), "ALT")
  expect_true(all(table(vapply(d$meas, `[[`, "", "domain")) <= 1L))
})

test_that("Shiny: the app object builds, the page carries the bridge, requests are validated", {
  local_lumen_options()
  app <- suppressMessages(run_story())
  expect_s3_class(app, "shiny.appobj")
  d <- story_payload(lumen_scenarios()[[1]])
  d$meta$shiny <- list(allow = I("synthetic"), max_n = 100L)
  html <- htmltools::renderTags(story_shiny_ui(d))
  expect_match(html$html, "data-mode=\"shiny\"", fixed = TRUE)
  expect_match(html$html, "lumen-story-data", fixed = TRUE)
  expect_match(html$html, "addCustomMessageHandler", fixed = TRUE)
  launch <- lumen_source_config("bundled")
  allow <- c("bundled", "synthetic")
  expect_identical(story_request_config(list(source = "synthetic", N = 50, seed = 3), launch, allow)$synthetic$N, 50L)
  expect_identical(story_request_config(list(source = "bundled"), launch, allow)$source, "bundled")
  expect_error(story_request_config(list(source = "parquet"), launch, allow), "not available")
  expect_error(story_request_config(list(source = "synthetic", N = 5, seed = 1), launch, allow), "between 20")
  expect_error(story_request_config(list(source = "synthetic", N = 50, seed = "x"), launch, allow), "whole number")
  expect_identical(story_request_profile("metabolic"), "metabolic")
  expect_null(story_request_profile(""))
  expect_error(story_request_profile("../etc"), "Unknown study profile")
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

# ---- Fictitious study profiles ---------------------------------------------------

test_that("story_profiles: six areas with valid specifications", {
  p <- story_profiles()
  expect_identical(nrow(p), 6L)
  expect_identical(names(p), c("profile", "area", "study", "disease", "phase", "drug"))
  specs <- story_profile_specs()
  dict <- ae_dictionary()
  ae_names <- unname(dict[lengths(strsplit(names(dict), ".", fixed = TRUE)) == 5])
  for (k in names(specs$profiles)) {
    s <- specs$profiles[[k]]
    w <- story_num_map(s$countries)
    expect_equal(sum(w), 100, info = k)
    expect_true(all(w >= 8), info = k)
    expect_true(all(names(w) %in% names(specs$regions)), info = k)
    keys <- vapply(s$arms, `[[`, "", "key")
    expect_true(length(keys) >= 2 && length(keys) <= 6 && !anyDuplicated(keys), info = k)
    expect_match(s$arms[[match(s$reference, keys)]]$label, "Placebo", info = k)
    expect_true(s$focus %in% setdiff(keys, s$reference), info = k)
    arm_keys <- c(
      unlist(lapply(c(s$tte, s$rsp, s$meas, s$qs), function(x) names(x$effect))),
      unlist(lapply(s$ae$effects, function(x) names(x$drop))),
      unlist(lapply(s$disposition$arm_factor, names))
    )
    expect_true(all(arm_keys %in% keys), info = k)
    expect_equal(sum(story_num_map(s$disposition$status)), 1, info = k)
    rates <- unlist(lapply(s$tte, `[[`, "rate"))
    expect_true(all(rates > 0 & rates < 1), info = k)
    expect_true(s$population$female > 0 && s$population$female < 1, info = k)
    expect_true(all(names(s$ae$terms) %in% ae_names), info = k)
    for (e in s$ae$effects) expect_true(e$term %in% ae_names, info = k)
    relabelled <- vapply(ae_names, function(t) if (!is.null(s$ae$terms[[t]])) s$ae$terms[[t]][[1]] else t, "")
    expect_false(anyDuplicated(relabelled) > 0, info = k)
    for (code in names(s$tte)) {
      expect_true(all(c("name", "short", "event", "alive", "died") %in% names(s$tte[[code]])), info = paste(k, code))
    }
  }
  expect_null(story_resolve_profile("auto", "parquet"))
  expect_identical(story_resolve_profile("auto", "synthetic")$key, "oncology")
  expect_null(story_resolve_profile("none", "bundled"))
})

for (sc in lumen_scenarios()) {
  test_that(sprintf("[%s] story profile: relabelled study, diverse countries, stable results", sc), {
    lumen <- story_lumen(sc)
    withr::local_options(story_options_unset)
    set.seed(99)
    expected_next <- stats::runif(1)
    set.seed(99)
    d <- story_data(lumen, profile = "cardiology")
    expect_identical(stats::runif(1), expected_next) # caller's random numbers untouched
    again <- story_data(lumen, profile = "cardiology")
    d$meta$generated <- again$meta$generated <- NULL
    expect_identical(as.character(story_json(d)), as.character(story_json(again))) # deterministic

    spec <- story_resolve_profile("cardiology")
    n <- d$meta$n
    expect_identical(d$meta$profile$key, "cardiology")
    expect_identical(d$meta$study_id, "LUM-CV-302")
    expect_identical(d$meta$title, "CARDIA-HF")
    expect_identical(as.character(d$arms), vapply(spec$arms, `[[`, "", "label"))
    expect_identical(d$meta$reference_arm, "Placebo")
    expect_identical(d$meta$focus_arm, "Cardiorenix 10 mg")
    expect_identical(as.integer(d$subjects$arm), as.integer(d$subjects$actarm))
    expect_identical(d$tte[[1]]$code, "PFS")
    expect_identical(d$tte[[1]]$text$short, "CV death or HF hospitalisation")

    country <- d$subjects$vars$COUNTRY
    counts <- tabulate(as.integer(country$values) + 1L, length(country$levels))
    expect_identical(sum(counts), n)
    expect_true(all(counts >= floor(0.08 * n)))
    expect_true(all(grepl("^CV302-[A-Z]{3}-[0-9]{4}$", d$subjects$id)))
    expect_false(anyDuplicated(d$subjects$id) > 0)
    id_country <- sub("^CV302-([A-Z]{3})-.*$", "\\1", d$subjects$id)
    expect_identical(id_country, as.character(country$levels)[as.integer(country$values) + 1L])
    region <- d$subjects$vars$REGION1
    expect_identical(as.character(region$levels)[as.integer(region$values) + 1L], unname(unlist(spec$regions)[id_country]))

    expect_identical(d$subjects$vars$STRATA1$display_label, "NYHA class at baseline")
    expect_null(d$subjects$vars$DTHFL)
    ae <- d$ae
    expect_false(any(c("Hypersensitivity", "Pneumonia", "Headache") %in% ae$terms)) # relabelled for cardiology
    expect_true(any(c("Hyperkalaemia", "Acute kidney injury", "Dizziness") %in% ae$terms))
    expect_true(codes_ok(ae$term, length(ae$terms)) && codes_ok(ae$soc, length(ae$socs)))
    for (f in c("soc", "grade", "ser", "rel")) if (!is.null(ae[[f]])) expect_length(ae[[f]], length(ae$subj))
    expect_true(all(vapply(d$qs, `[[`, "", "code") %in% names(spec$qs)))
    for (p in d$tte) expect_true(all(p$event %in% c(0L, 1L, NA)), info = p$code)
  })
}

test_that("story profile: showcase effects point the intended way", {
  skip_if_not_installed("survival")
  lumen <- story_lumen(lumen_scenarios()[[1]])
  withr::local_options(story_options_unset)
  code <- function(d, label) match(label, as.character(d$arms)) - 1L
  hr <- function(d, endpoint, arm) {
    p <- Filter(function(x) x$code == endpoint, d$tte)[[1]]
    a <- as.integer(d$subjects$arm)
    keep <- a %in% c(code(d, arm), code(d, d$meta$reference_arm)) & !is.na(p$time)
    x <- as.integer(a[keep] == code(d, arm))
    exp(stats::coef(survival::coxph(survival::Surv(as.numeric(p$time[keep]), as.integer(p$event[keep])) ~ x)))
  }
  share <- function(d, term, arm) { # patients of the arm with the AE
    t <- match(term, d$ae$terms) - 1L
    with_ae <- unique(as.integer(d$ae$subj)[as.integer(d$ae$term) == t]) + 1L
    mean(seq_along(d$subjects$id)[as.integer(d$subjects$arm) == code(d, arm)] %in% with_ae)
  }
  onc <- story_data(lumen, profile = "oncology")
  neu <- story_data(lumen, profile = "neurology")
  expect_lt(hr(onc, "OS", "Zenocitinib 200 mg + chemotherapy"), 0.85) # benefit
  expect_gt(hr(neu, "PFS", "Memantrix 10 mg/kg + taurenib 50 mg"), 1.2) # harm (negative example)
  expect_gt(share(onc, "Diarrhoea", "Zenocitinib 200 mg + chemotherapy"), share(onc, "Diarrhoea", "Placebo + chemotherapy"))
})

for (sc in lumen_scenarios()) {
  test_that(sprintf("[%s] story profile: design (size, allocation, population, event rates, disposition)", sc), {
    lumen <- story_lumen(sc)
    withr::local_options(story_options_unset)
    n0 <- nrow(scenario(sc)$processed$datasets$ADSL)

    onc <- story_data(lumen, profile = "oncology") # 2 arms, 2:1
    n <- onc$meta$n
    expect_identical(n, n0)
    alloc <- tabulate(as.integer(onc$subjects$arm) + 1L, 2L)
    expect_length(onc$arms, 2L)
    expect_lte(abs(alloc[[1]] - 2 * n / 3), 4) # exact per stratum (up to rounding)
    age <- as.numeric(onc$subjects$vars$AGE$values)
    expect_true(all(age >= 30 & age <= 88, na.rm = TRUE))
    if (n >= 100) expect_lt(abs(stats::median(age, na.rm = TRUE) - 64), 4)
    agegr <- onc$subjects$vars$AGEGR1
    expect_identical(as.character(agegr$levels), c("<65", ">=65"))
    expect_identical(as.integer(agegr$values), as.integer(age >= 65))
    expect_identical(as.character(onc$subjects$vars$SEX$levels), c("F", "M"))
    expect_identical(sum(as.integer(onc$subjects$vars$SEX$values) == 0L), as.integer(round(0.36 * n)))
    race <- onc$subjects$vars$RACE
    expect_true(codes_ok(race$values, length(race$levels)))
    # deaths are the study discontinuations for death
    os <- Filter(function(x) x$code == "OS", onc$tte)[[1]]
    reason <- onc$subjects$vars$DCSREAS
    died <- as.character(reason$levels)[as.integer(reason$values) + 1L] %in% "DEATH"
    expect_identical(died, as.integer(os$event) %in% 1L)

    # placebo-level response rate calibrated (about 32% objective response on placebo + chemotherapy)
    if (n >= 100) {
      rsp <- Filter(function(x) x$code == "BESRSPI", onc$rsp)[[1]]
      pbo <- as.integer(onc$subjects$arm) == match("Placebo + chemotherapy", as.character(onc$arms)) - 1L
      responded <- as.character(rsp$cats)[as.integer(rsp$values) + 1L] %in% c("CR", "PR")
      expect_lt(abs(mean(responded[pbo & !is.na(rsp$values)]) - 0.32), 0.1)
    }

    # event rates calibrated (heart failure: CV death or HF hospitalisation about 40%, all-cause death below 30%)
    cv <- story_data(lumen, profile = "cardiology")
    rate <- function(d, endpoint) mean(as.integer(Filter(function(x) x$code == endpoint, d$tte)[[1]]$event) %in% 1L)
    expect_lt(rate(cv, "OS"), 0.3)

    # smaller phase 2b study: 240 patients, 2:2:1, subset kept consistent
    hbv <- story_data(lumen, profile = "infectious_disease")
    expect_identical(hbv$meta$n, min(240L, n0))
    m <- hbv$meta$n
    expect_length(hbv$subjects$id, m)
    for (p in hbv$tte) expect_length(p$time, m)
    for (p in hbv$rsp) expect_length(p$values, m)
    expect_true(all(as.integer(hbv$ae$subj) < m))
    for (p in c(hbv$meas, hbv$qs)) expect_true(all(as.integer(p$subj) < m))
    expect_length(hbv$arms, 3L)

    # four-arm dose-ranging study with its own colours
    ra <- story_data(lumen, profile = "immunology")
    expect_length(ra$arms, 4L)
    expect_length(ra$arm_colors, 4L)
    expect_identical(ra$meta$focus_arm, "Immunaxib 15 mg")
  })
}
