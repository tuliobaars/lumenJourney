# ADaM data generator: one catalog row -> every dataset listed in
# `datasets_used`, following the row's design, population, endpoints and data
# conventions (conv_* columns). Returns the datasets plus a "truth" object that
# records the intended meaning of the data (arm order, control arm, responder
# semantics, related/serious AEs, chronological visit order, ...) so the
# checks never need to trust the code under test.
#
# Data are generated "canonically" (character columns with NA for missing);
# writers.R applies the file-format specific habits (SAS blanks, factors in
# parquet, file naming, folder extras).

generate_study <- function(spec, max_patients = 2000L) {
  spec <- as.list(spec)
  with_seed(spec$gen_seed, gen_study_impl(spec, max_patients))
}

gen_study_impl <- function(spec, max_patients) {
  lib <- endpoint_library()
  cv <- spec[grep("^conv_", names(spec))]
  N <- as.integer(min(spec$n_patients, max_patients))
  utf8 <- identical(cv$conv_encoding, "utf8")
  ds_used <- split_list(spec$datasets_used, ";")
  fu_days <- max(7, spec$study_duration_months * 30.4375)
  tx_days <- max(1, round(spec$treatment_weeks * 7))
  early <- grepl("^1", spec$phase)
  area <- spec$therapeutic_area
  notes <- character(0)
  if (N < spec$n_patients) {
    notes <- c(notes, sprintf("Generated %s of %s planned participants (max_patients = %s).",
                              fmt_int(N), fmt_int(spec$n_patients), fmt_int(max_patients)))
  }
  start_date <- as.Date(sprintf("%d-03-01", spec$study_start_year))
  U <- function(x) if (utf8) utf8_text(x) else x

  # ---- endpoints -------------------------------------------------------------------------------
  ep_keys <- c(spec$primary_endpoint_key, split_list(spec$secondary_endpoint_keys, ";"))
  pro <- split_list(spec$pro_instruments, ";")
  eps <- lib[unique(c(ep_keys, pro)), , drop = FALSE]
  eps$role <- ifelse(eps$key == spec$primary_endpoint_key, "primary", ifelse(eps$key %in% ep_keys, "secondary", "pro"))
  # the best-overall-response PARAMCD follows the sponsor convention
  bor_cd <- switch(cv$conv_bor_paramcd, BESRSPI = "BESRSPI", BOR = "BOR", BESTRESP = "BESTRESP", by_visit_only = NA_character_)
  eps$data_paramcd <- ifelse(eps$type == "bor", bor_cd, eps$paramcd)

  # ---- arms ---------------------------------------------------------------------------------------
  design_arms <- strsplit(spec$arm_labels, "; ", fixed = TRUE)[[1]]
  K <- length(design_arms)
  ratio <- as.numeric(strsplit(spec$allocation_ratio, ":", fixed = TRUE)[[1]])
  ctrl_i <- match(spec$control_arm, design_arms)
  arm_lab <- arm_data_labels(design_arms, cv$conv_arm_label, utf8)
  arm_cd <- arm_codes(design_arms)
  counts <- allocate(ratio, N)
  arm_i <- sample(rep(seq_len(K), counts))
  comparative <- !is.na(ctrl_i) && !(spec$control_type %in% c("none")) && K > 1 &&
    !grepl("crossover|fixed-sequence", spec$design)
  strength_arm <- rep(0, K)
  if (comparative) {
    act <- setdiff(seq_len(K), ctrl_i)
    strength_arm[act] <- spec$expected_effect * c(1, stats::runif(length(act) - 1, 0.5, 1.1))[seq_along(act)]
  }
  strength <- strength_arm[arm_i]
  is_ctrl <- if (is.na(ctrl_i)) rep(FALSE, N) else arm_i == ctrl_i

  # ---- participants ------------------------------------------------------------------------------
  pop <- spec$population_type
  sex <- if (pop %in% c("women", "pregnant") || spec$pct_female >= 0.999) rep("F", N)
         else if (pop == "men" || spec$pct_female <= 0.001) rep("M", N)
         else ifelse(stats::runif(N) < spec$pct_female, "F", "M")
  if (N >= 300 && !pop %in% c("women", "men", "pregnant") && spec$pct_female > 0.001 && spec$pct_female < 0.999) {
    sex[sample(N, max(1, round(N * 0.003)))] <- "U"
  }
  age_years <- rtnorm(N, spec$age_mean, spec$age_sd, spec$age_min, spec$age_max)
  months <- identical(spec$age_unit, "MONTHS") || spec$age_max < 3
  age <- if (months) pmax(0L, as.integer(round(age_years * 12))) else pmax(as.integer(floor(spec$age_min)), as.integer(floor(age_years)))

  race_share <- c(W = spec$pct_white, B = spec$pct_black, A = spec$pct_asian, AIAN = spec$pct_aian, NHPI = spec$pct_nhpi,
                  MULT = spec$pct_multiple, OTH = spec$pct_other_race, UNK = spec$pct_race_not_reported)
  race <- unname(race_codes()[rcat(N, race_share)])
  ethnic <- ifelse(stats::runif(N) < spec$pct_hispanic, "HISPANIC OR LATINO", "NOT HISPANIC OR LATINO")
  ethnic[stats::runif(N) < 0.02] <- "NOT REPORTED"

  regions <- parse_mix(spec$regions)
  pools <- region_countries()
  study_countries <- split_list(spec$countries, ";")
  reg <- rcat(N, regions)
  country <- character(N)
  for (r in unique(reg)) {
    cand <- intersect(study_countries, pools[[r]])
    if (!length(cand)) cand <- pools[[r]][1]
    w <- 1 / seq_along(cand)^0.7
    idx <- which(reg == r)
    country[idx] <- if (length(cand) == 1) cand else sample(cand, length(idx), replace = TRUE, prob = w)
  }
  region1 <- unname(region_labels()[reg])
  country_out <- if (cv$conv_country == "name") {
    nm <- country_names()[country]
    if (!utf8) nm <- iconv(nm, "UTF-8", "ASCII//TRANSLIT")
    unname(nm)
  } else country

  # sites and subject identifiers
  n_sites <- max(1L, min(spec$n_sites, ceiling(N / 3)))
  ctab <- table(country)
  site_per_country <- allocate(as.numeric(ctab), max(n_sites, length(ctab)))
  site_per_country[] <- pmax(1L, site_per_country)
  names(site_per_country) <- names(ctab)
  site <- character(N)
  for (k in seq_along(ctab)) {
    cn <- names(ctab)[k]
    idx <- which(country == cn)
    ids <- sprintf("%d%02d", k, seq_len(site_per_country[[cn]]))
    site[idx] <- sample(ids, length(idx), replace = TRUE)
  }
  subj_no <- stats::ave(seq_len(N), site, FUN = seq_along)
  usubjid <- switch(cv$conv_id_format,
    study_site_subject = sprintf("%s-%s-%04d", spec$studyid_code, site, subj_no),
    site_subject = sprintf("%s-%04d", site, subj_no),
    numeric_like = sprintf("%s%04d", site, subj_no)
  )
  if (anyDuplicated(usubjid)) usubjid <- make.unique(usubjid, sep = "-")
  subjid <- sprintf("%04d", subj_no)

  # enrolment, treatment, disposition
  accrual <- fu_days * (if (early) 0.5 else 0.6)
  r_day <- stats::runif(N, 0, accrual)
  randdt <- start_date + floor(r_day)
  fa <- pmax(1, fu_days - r_day) # follow-up available
  treated <- if (early) rep(TRUE, N) else stats::runif(N) > 0.015
  act_i <- arm_i
  if (K > 1 && grepl("blind|mask", spec$blinding) && !grepl("crossover", spec$design)) {
    sw <- which(treated & stats::runif(N) < 0.003)
    if (length(sw)) act_i[sw] <- vapply(sw, function(s) sample(setdiff(seq_len(K), arm_i[s]), 1), 1L)
  }
  p_disc <- if (early) 0.03 else clamp(0.04 + 0.08 * fu_days / 365, 0.03, 0.40)
  disc <- treated & stats::runif(N) < p_disc
  disc_day <- ifelse(disc, pmax(1, stats::runif(N, 0.05, 1) * pmin(tx_days, fa)), NA_real_)
  last_tx_day <- ifelse(treated, pmin(tx_days, fa, ifelse(disc, disc_day, Inf)), NA_real_)
  trtsdt <- ifelse(treated, randdt + sample(0:3, N, replace = TRUE), NA)
  trtsdt <- as.Date(trtsdt, origin = "1970-01-01")
  trtedt <- trtsdt + floor(pmax(0, last_tx_day - 1))

  # ---- time to event -------------------------------------------------------------------------------
  tte_defs <- eps[eps$type == "tte", , drop = FALSE]
  tte_rows <- list()
  tte_truth <- list()
  t_os <- NULL
  resp_subject <- NULL # responders from a best-overall-response endpoint (for DOR)
  tte_unit <- cv$conv_tte_unit
  dropout <- stats::rexp(N, -log(1 - 0.05) / fu_days)
  sim_tte <- function(ctrl, hr, horizon = fa) {
    lam0 <- -log(1 - min(ctrl, 0.995)) / mean(horizon)
    lam <- lam0 * exp(log(hr) * strength)
    stats::rexp(N, lam)
  }
  # simulate OS first: deaths feed the disposition and other endpoints
  if ("OS" %in% tte_defs$key) t_os <- sim_tte(lib["OS", "ctrl"], lib["OS", "eff"])
  death_source <- NULL

  # ---- best overall response (needed by DOR) ------------------------------------------------------
  if ("ORR" %in% eps$key) {
    e <- lib["ORR", ]
    p <- clamp(e$ctrl + e$eff * strength, 0.01, 0.95)
    resp_subject <- stats::runif(N) < p
  }

  for (k in seq_len(nrow(tte_defs))) {
    e <- tte_defs[k, ]
    hours <- identical(e$unit, "HOURS")
    horizon <- if (hours) rep(21 * 24, N) else fa
    t <- if (e$key == "OS") t_os else sim_tte(e$ctrl, e$eff, horizon)
    cens <- if (hours) horizon else pmin(fa, dropout)
    keep <- treated | !early
    if (e$key %in% c("PFS", "RPFS", "DFS", "IDFS", "EFS") && !is.null(t_os)) t <- pmin(t, t_os)
    if (e$key == "DOR") {
      keep <- if (is.null(resp_subject)) stats::runif(N) < 0.35 else resp_subject
      cens <- cens * stats::runif(N, 0.5, 0.9)
    }
    aval_days <- pmax(if (hours) 0.5 else 1, pmin(t, cens))
    cnsr <- as.integer(t > cens)
    if (e$key == "OS") death_source <- list(day = ifelse(cnsr == 0, aval_days, NA_real_))
    if (is.null(death_source) && e$key %in% c("DEATH28", "CVDEATH")) death_source <- list(day = ifelse(cnsr == 0, aval_days, NA_real_))
    unit_true <- if (hours) "HOURS" else switch(tte_unit, MONTHS = "MONTHS", WEEKS = "WEEKS", "DAYS")
    aval <- if (hours) round(aval_days, 1) else switch(unit_true, MONTHS = round(aval_days / 30.4375, 2), WEEKS = round(aval_days / 7, 2), round(aval_days))
    ev_desc <- switch(e$key, OS = "DEATH", DEATH28 = "DEATH", CVDEATH = "CARDIOVASCULAR DEATH",
                      PFS = "DISEASE PROGRESSION OR DEATH", RPFS = "RADIOGRAPHIC PROGRESSION OR DEATH", RECOV = "RECOVERY",
                      INFLU = "ALLEVIATION OF SYMPTOMS", paste(toupper(e$param), "EVENT"))
    d <- data.frame(
      STUDYID = spec$studyid_code, USUBJID = usubjid, PARAMCD = e$paramcd, PARAM = e$param, AVAL = aval,
      CNSR = cnsr, EVNTDESC = ifelse(cnsr == 0, ev_desc, NA_character_),
      CNSDTDSC = ifelse(cnsr == 1, sample(c("LAST KNOWN ALIVE DATE", "LAST ASSESSMENT", "END OF STUDY"), N, TRUE), NA_character_),
      STARTDT = randdt, ADT = randdt + floor(aval_days / (if (hours) 24 else 1)), ARMCD = arm_cd[arm_i],
      stringsAsFactors = FALSE
    )
    if (!identical(tte_unit, "missing_avalu") || hours) d$AVALU <- unit_true
    if (identical(cv$conv_cnsr_type, "character")) d$CNSR <- as.character(d$CNSR)
    d <- d[keep, , drop = FALSE]
    tte_rows[[e$paramcd]] <- d
    tte_truth[[e$paramcd]] <- list(key = e$key, unit = unit_true, avalu_present = "AVALU" %in% names(d),
                                   n = nrow(d), events = sum(as.integer(d$CNSR) == 0))
  }

  # deaths and disposition
  died <- rep(FALSE, N)
  death_day <- rep(NA_real_, N)
  if (!is.null(death_source)) {
    died <- !is.na(death_source$day)
    death_day <- death_source$day
  } else {
    p_death <- switch(area, Oncology = 0.08, Cardiology = 0.03, Haematology = 0.04, 0.005) * fu_days / 365
    died <- stats::runif(N) < min(p_death, 0.3)
    death_day <- ifelse(died, stats::runif(N, 0.1, 1) * fa, NA_real_)
  }
  eosstt <- ifelse(died | disc, "DISCONTINUED", "COMPLETED")
  ongoing <- !died & !disc & spec$primary_endpoint_type == "tte" & area == "Oncology" & stats::runif(N) < 0.3
  eosstt[ongoing] <- "ONGOING"
  reasons <- c("ADVERSE EVENT" = 0.25, "WITHDRAWAL BY SUBJECT" = 0.25, "LOST TO FOLLOW-UP" = 0.12, "PHYSICIAN DECISION" = 0.10,
               "LACK OF EFFICACY" = 0.10, "PROTOCOL DEVIATION" = 0.06, "OTHER" = 0.07)
  if (area == "Oncology") reasons <- c(reasons, "PROGRESSIVE DISEASE" = 0.45)
  if (any(sex == "F") && !pop %in% c("elderly")) reasons <- c(reasons, "PREGNANCY" = 0.01)
  dcsreas <- ifelse(died, "DEATH", ifelse(disc, rcat(N, reasons), NA_character_))
  dcsreas[!treated & !died] <- "WITHDRAWAL BY SUBJECT" # randomised but never treated
  eosstt[!treated & !died] <- "DISCONTINUED"

  # ---- ADSL ------------------------------------------------------------------------------------------
  strata <- strata_defs(area)
  act_lab <- ifelse(treated, arm_lab[act_i], "Not Treated")
  act_cd <- ifelse(treated, arm_cd[act_i], "NOTTRT")
  weight <- if (months || spec$age_mean < 15) round(3.5 + age_years * 3 + stats::rnorm(N, 0, 1.5), 1) else round(stats::rnorm(N, ifelse(sex == "F", 72, 85), 14), 1)
  if ("WEIGHT" %in% eps$key) weight <- round(rtnorm(N, lib["WEIGHT", "b"], lib["WEIGHT", "bs"], 60, 220), 1)
  height <- if (months || spec$age_mean < 15) round(50 + age_years * 6 + stats::rnorm(N, 0, 4), 1) else round(stats::rnorm(N, ifelse(sex == "F", 163, 176), 7), 1)
  adsl <- data.frame(
    STUDYID = spec$studyid_code, USUBJID = usubjid, SUBJID = subjid, SITEID = site,
    AGE = age, AGEU = if (months) "MONTHS" else "YEARS", SEX = sex, RACE = race, ETHNIC = ethnic,
    COUNTRY = country_out, REGION1 = region1,
    ARM = arm_lab[arm_i], ARMCD = arm_cd[arm_i], ACTARM = act_lab, ACTARMCD = act_cd,
    TRT01P = arm_lab[arm_i], TRT01A = ifelse(treated, arm_lab[act_i], NA_character_),
    RANDFL = "Y",
    STRATA1 = U(rcat(N, strata$STRATA1)), STRATA2 = U(rcat(N, strata$STRATA2)),
    BMRKR1 = round(stats::rlnorm(N, 1.5, 0.8), 2), BMRKR2 = rcat(N, c(LOW = .35, MEDIUM = .40, HIGH = .25)),
    EOSSTT = eosstt, DCSREAS = dcsreas, DTHFL = ifelse(died, "Y", NA_character_),
    DTHDT = randdt + floor(death_day),
    RANDDT = randdt, TRTSDT = trtsdt, TRTEDT = trtedt,
    TRTDURD = ifelse(treated, as.integer(trtedt - trtsdt) + 1L, NA_integer_),
    WEIGHTBL = weight, HEIGHTBL = height, BMIBL = round(weight / (height / 100)^2, 1),
    stringsAsFactors = FALSE
  )
  saf <- ifelse(treated, "Y", "N")
  fas <- ifelse(treated & stats::runif(N) > 0.01, "Y", "N")
  if (!identical(cv$conv_saffl, "absent")) adsl$SAFFL <- saf
  itt_var <- switch(cv$conv_itt_flag, ITTFL = "ITTFL", FASFL_only = "FASFL", MITTFL_only = "MITTFL", ITTFL_and_FASFL = c("ITTFL", "FASFL"))
  if ("ITTFL" %in% itt_var) adsl$ITTFL <- "Y"
  if ("FASFL" %in% itt_var) adsl$FASFL <- fas
  if ("MITTFL" %in% itt_var) adsl$MITTFL <- fas
  adsl$PPROTFL <- ifelse(fas == "Y" & stats::runif(N) > 0.08, "Y", "N")
  if (identical(cv$conv_dates, "datetime")) {
    adsl$TRTSDTM <- as.POSIXct(adsl$TRTSDT) + stats::runif(N, 7, 17) * 3600
    adsl$TRTEDTM <- as.POSIXct(adsl$TRTEDT) + stats::runif(N, 7, 17) * 3600
    attr(adsl$TRTSDTM, "tzone") <- "UTC"
    attr(adsl$TRTEDTM, "tzone") <- "UTC"
  }
  if (cv$conv_agegr1 != "absent") adsl$AGEGR1 <- U(age_groups(age, months, cv$conv_agegr1, pop))
  if (grepl("crossover", spec$design) && K >= 2) adsl$TRT02P <- rev(arm_lab)[arm_i]

  # ---- measurement datasets -----------------------------------------------------------------------------
  visits <- as.numeric(split_list(spec$visit_weeks, ";"))
  vis <- visit_plan(visits, cv, area)
  meas_truth <- list()
  ctx <- list(N = N, usubjid = usubjid, studyid = spec$studyid_code, treated = treated, strength = strength,
              last_week = ifelse(treated, last_tx_day / 7, 0), disc = disc, vis = vis, cv = cv, utf8 = utf8,
              trtsdt = trtsdt, arm = arm_lab[act_i], sex = sex, age_years = age_years)
  out <- list(ADSL = adsl)
  add_meas <- function(name, params) {
    res <- gen_measurements(ctx, params, name)
    out[[name]] <<- res$data
    meas_truth[[name]] <<- res$truth
  }
  ep_meas <- function(ds) {
    e <- eps[eps$type == "cont" & eps$dataset == ds, , drop = FALSE]
    if (!nrow(e)) return(NULL)
    data.frame(paramcd = e$paramcd, param = e$param, unit = ifelse(is.na(e$unit), NA_character_, e$unit),
               mean = e$b, sd = e$bs, lo = NA_real_, hi = NA_real_, category = ifelse(ds == "ADQS", "QUESTIONNAIRE", "EFFICACY"),
               chg_ctrl = e$ctrl, chg_eff = e$eff, chg_sd = e$cs, endpoint = TRUE, stringsAsFactors = FALSE)
  }
  if ("ADLB" %in% ds_used) {
    pool <- lab_pool()
    lp <- split_list(spec$lab_params, ";")
    safety <- pool[pool$paramcd %in% lp, , drop = FALSE]
    safety <- data.frame(paramcd = safety$paramcd, param = safety$param, unit = safety$unit, mean = safety$mean, sd = safety$sd,
                         lo = safety$lo, hi = safety$hi, category = safety$category, chg_ctrl = 0, chg_eff = 0, chg_sd = 0,
                         endpoint = FALSE, stringsAsFactors = FALSE)
    epl <- ep_meas("ADLB")
    if (!is.null(epl)) safety <- safety[!safety$paramcd %in% epl$paramcd, , drop = FALSE]
    add_meas("ADLB", rbind(epl, safety))
  }
  if ("ADVS" %in% ds_used) {
    vs <- data.frame(
      paramcd = c("SYSBP", "DIABP", "PULSE", "RESP", "TEMP", "WEIGHT"),
      param = c("Systolic Blood Pressure (mmHg)", "Diastolic Blood Pressure (mmHg)", "Pulse Rate (beats/min)",
                "Respiratory Rate (breaths/min)", "Temperature (C)", "Weight (kg)"),
      unit = c("mmHg", "mmHg", "beats/min", "breaths/min", "C", "kg"),
      mean = c(128, 78, 72, 16, 36.7, stats::median(weight)), sd = c(14, 9, 10, 2, 0.3, stats::sd(weight)),
      lo = c(90, 60, 60, 12, 36.1, NA), hi = c(140, 90, 100, 20, 37.2, NA), category = "VITAL SIGNS",
      chg_ctrl = 0, chg_eff = 0, chg_sd = 0, endpoint = FALSE, stringsAsFactors = FALSE)
    if (months || spec$age_mean < 12) { vs$mean[1:4] <- c(100, 62, 105, 26); vs$sd[1:4] <- c(10, 8, 15, 5) }
    epv <- ep_meas("ADVS")
    if (!is.null(epv)) vs <- vs[!vs$paramcd %in% epv$paramcd, , drop = FALSE]
    add_meas("ADVS", rbind(epv, vs))
  }
  if ("ADEG" %in% ds_used) {
    eg <- data.frame(
      paramcd = c("HR", "PR", "QRS", "QT", "QTCF", "RR"),
      param = c("ECG Mean Heart Rate (beats/min)", "PR Interval, Aggregate (msec)", "QRS Duration, Aggregate (msec)",
                "QT Interval, Aggregate (msec)", "QTcF Interval, Aggregate (msec)", "RR Interval, Aggregate (msec)"),
      unit = c("beats/min", "msec", "msec", "msec", "msec", "msec"),
      mean = c(70, 160, 95, 390, 410, 860), sd = c(10, 20, 10, 25, 18, 120), lo = c(60, 120, 80, 350, 350, 600),
      hi = c(100, 200, 110, 450, 450, 1000), category = "ECG", chg_ctrl = 0, chg_eff = 0, chg_sd = 0, endpoint = FALSE,
      stringsAsFactors = FALSE)
    epe <- ep_meas("ADEG")
    if (!is.null(epe)) eg <- eg[!eg$paramcd %in% epe$paramcd, , drop = FALSE]
    add_meas("ADEG", rbind(epe, eg))
    # interpretation records: character result, no numeric value
    intp <- out$ADEG[out$ADEG$PARAMCD == out$ADEG$PARAMCD[1], , drop = FALSE]
    if (nrow(intp)) {
      intp$PARAMCD <- "EGINTP"; intp$PARAM <- "ECG Interpretation"; intp$AVAL <- NA_real_; intp$AVALU <- NA_character_
      intp$AVALC <- sample(c("NORMAL", "ABNORMAL, NOT CLINICALLY SIGNIFICANT", "ABNORMAL, CLINICALLY SIGNIFICANT"), nrow(intp), TRUE, c(.8, .17, .03))
      for (cc in intersect(c("BASE", "CHG", "PCHG", "ANRLO", "ANRHI"), names(intp))) intp[[cc]] <- NA_real_
      for (cc in intersect(c("ANRIND", "BNRIND"), names(intp))) intp[[cc]] <- NA_character_
      if (!"AVALC" %in% names(out$ADEG)) out$ADEG$AVALC <- NA_character_
      out$ADEG <- rbind(out$ADEG, intp[names(out$ADEG)])
    }
  }
  if ("ADQS" %in% ds_used) {
    qs <- ep_meas("ADQS")
    if (identical(cv$conv_qs_items, "items_and_totals") && !is.null(qs)) {
      items <- do.call(rbind, lapply(seq_len(nrow(qs)), function(k) {
        n_it <- if (qs$paramcd[k] == "QL2") 30 else sample(5:10, 1)
        cd <- if (qs$paramcd[k] == "QL2") sprintf("QLQ%02d", seq_len(n_it)) else sprintf("%s%02d", substr(qs$paramcd[k], 1, 5), seq_len(n_it))
        data.frame(paramcd = cd, param = sprintf("%s: Item %d", sub(" Total.*| Score.*", "", qs$param[k]), seq_len(n_it)),
                   unit = NA_character_, mean = 2.5, sd = 0.9, lo = NA_real_, hi = NA_real_, category = "QUESTIONNAIRE ITEM",
                   chg_ctrl = 0, chg_eff = 0, chg_sd = 0, endpoint = FALSE, stringsAsFactors = FALSE)
      }))
      qs <- rbind(qs, items)
    }
    if (!is.null(qs)) add_meas("ADQS", qs)
  }
  if ("ADEFF" %in% ds_used) {
    ef <- ep_meas("ADEFF")
    if (!is.null(ef)) add_meas("ADEFF", ef)
    cnt <- eps[eps$type == "count" & eps$dataset == "ADEFF", , drop = FALSE]
    if (nrow(cnt)) {
      yrs <- pmax(0.05, ifelse(treated, pmax(last_tx_day, 14), 14) / 365.25)
      rows <- lapply(seq_len(nrow(cnt)), function(k) {
        e <- cnt[k, ]
        rate <- e$ctrl * exp(log(e$eff) * strength)
        n_ev <- stats::rpois(N, rate * yrs * stats::rgamma(N, 2, 2))
        rbind(
          data.frame(STUDYID = spec$studyid_code, USUBJID = usubjid, PARAMCD = e$paramcd, PARAM = e$param, AVAL = round(n_ev / yrs, 3),
                     AVALU = e$unit, AVISIT = "OVERALL", stringsAsFactors = FALSE),
          data.frame(STUDYID = spec$studyid_code, USUBJID = usubjid, PARAMCD = paste0(substr(e$paramcd, 1, 6), "N"),
                     PARAM = paste("Number of events:", e$param), AVAL = n_ev, AVALU = "events", AVISIT = "OVERALL", stringsAsFactors = FALSE)
        )
      })
      cd <- do.call(rbind, rows)
      cd <- rbind(cd, data.frame(STUDYID = spec$studyid_code, USUBJID = usubjid, PARAMCD = "FUPYRS", PARAM = "Follow-up Time (years)",
                                 AVAL = round(yrs, 3), AVALU = "years", AVISIT = "OVERALL", stringsAsFactors = FALSE))
      cd <- cd[rep(treated, length.out = nrow(cd)), , drop = FALSE]
      out$ADEFF <- if (is.null(out$ADEFF)) cd else bind_fill(out$ADEFF, cd)
    }
    if (is.null(out$ADEFF)) out$ADEFF <- data.frame(STUDYID = spec$studyid_code, USUBJID = usubjid[treated], PARAMCD = "DUMMY",
                                                     PARAM = "Placeholder efficacy record", AVAL = NA_real_, stringsAsFactors = FALSE)
  }
  if ("ADOE" %in% ds_used) {
    oe <- ep_meas("ADOE")
    if (!is.null(oe)) {
      add_meas("ADOE", oe)
      out$ADOE$EYE <- "STUDY EYE"
    }
  }

  # ---- response --------------------------------------------------------------------------------------------
  rsp_truth <- list()
  if ("ADRS" %in% ds_used) {
    rs_rows <- list()
    e_bor <- eps[eps$type == "bor", , drop = FALSE]
    if (nrow(e_bor)) {
      resp <- if (is.null(resp_subject)) stats::runif(N) < clamp(lib["ORR", "ctrl"] + lib["ORR", "eff"] * strength, .01, .95) else resp_subject
      cr <- resp & stats::runif(N) < 0.25
      bor <- ifelse(cr, "CR", ifelse(resp, "PR", rcat(N, c(SD = .5, PD = .4, NE = .1))))
      code <- c(CR = 1, PR = 2, SD = 3, PD = 4, NE = 5)
      keep <- treated
      if (!is.na(bor_cd)) {
        rs_rows$bor <- data.frame(STUDYID = spec$studyid_code, USUBJID = usubjid, PARAMCD = bor_cd,
                                  PARAM = "Best Overall Response by Investigator (RECIST 1.1)", AVALC = bor, AVAL = unname(code[bor]),
                                  AVISIT = NA_character_, stringsAsFactors = FALSE)[keep, , drop = FALSE]
        rsp_truth[[bor_cd]] <- list(key = "ORR", kind = "bor", records = "single", coding = "RECIST",
                                    ids = usubjid[keep], responder = resp[keep], n = sum(keep))
      }
      # tumour assessments by visit (several records per subject)
      assess <- vis$post[vis$post$week %% 6 == 0 | vis$post$week == max(vis$post$week), , drop = FALSE]
      if (nrow(assess)) {
        grid <- expand.grid(s = which(keep), v = seq_len(nrow(assess)))
        grid <- grid[assess$week[grid$v] <= pmax(6, ctx$last_week[grid$s] + 6), , drop = FALSE]
        ov <- ifelse(bor[grid$s] %in% c("CR", "PR") & stats::runif(nrow(grid)) < 0.7, bor[grid$s], rcat(nrow(grid), c(SD = .7, PD = .2, NE = .1)))
        rs_rows$ovr <- data.frame(STUDYID = spec$studyid_code, USUBJID = usubjid[grid$s], PARAMCD = "OVRLRESP",
                                  PARAM = "Overall Response by Investigator", AVALC = ov, AVAL = unname(code[ov]),
                                  AVISIT = assess$label[grid$v], stringsAsFactors = FALSE)
        rsp_truth[["OVRLRESP"]] <- list(key = "OVRLRESP", kind = "by_visit", records = "multiple", coding = "RECIST")
      }
    }
    e_bin <- eps[eps$type == "bin", , drop = FALSE]
    for (k in seq_len(nrow(e_bin))) {
      e <- e_bin[k, ]
      p <- clamp(e$ctrl + e$eff * strength, 0.005, 0.995)
      final <- stats::runif(N) < p
      keep <- treated | !early
      prim_v <- utils::tail(vis$post, 1)
      codes <- response_coding(cv$conv_response_coding)
      mk <- function(resp, vlab, vnum) {
        d <- data.frame(STUDYID = spec$studyid_code, USUBJID = usubjid, PARAMCD = e$paramcd, PARAM = e$param,
                        AVALC = ifelse(resp, codes$yes, codes$no), AVAL = as.numeric(resp), AVISIT = vlab, stringsAsFactors = FALSE)
        d[keep, , drop = FALSE]
      }
      if (identical(cv$conv_response_records, "every_visit") && nrow(vis$post) > 1) {
        vv <- utils::tail(vis$post, min(4, nrow(vis$post)))
        parts <- lapply(seq_len(nrow(vv)), function(j) {
          f <- j / nrow(vv)
          r <- if (j == nrow(vv)) final else stats::runif(N) < p * (0.5 + 0.5 * f)
          mk(r, vv$label[j], vv$avisitn[j])
        })
        rs_rows[[e$paramcd]] <- do.call(rbind, parts)
        recs <- "multiple"
      } else {
        rs_rows[[e$paramcd]] <- mk(final, prim_v$label, prim_v$avisitn)
        recs <- "single"
      }
      rsp_truth[[e$paramcd]] <- list(key = e$key, kind = "bin", records = recs, coding = cv$conv_response_coding,
                                     ids = usubjid[keep], responder = final[keep], n = sum(keep), yes = codes$yes, no = codes$no)
    }
    if (length(rs_rows)) {
      adrs <- do.call(bind_fill, unname(rs_rows))
      adrs$AVALC[is.na(adrs$AVALC)] <- NA_character_
      if (identical(cv$conv_response_coding, "numeric_only")) adrs$AVALC[adrs$PARAMCD %in% e_bin$paramcd] <- NA_character_
      out$ADRS <- adrs
    } else {
      out$ADRS <- data.frame(STUDYID = spec$studyid_code, USUBJID = usubjid[1], PARAMCD = "NONE", PARAM = "No response data",
                             AVALC = NA_character_, AVAL = NA_real_, stringsAsFactors = FALSE)
    }
  }
  if (length(tte_rows)) out$ADTTE <- do.call(bind_fill, unname(tte_rows))

  # ---- adverse events -----------------------------------------------------------------------------------------
  ae_truth <- NULL
  if ("ADAE" %in% ds_used) {
    g <- gen_adae(ctx, spec, cv, area, tx_days, is_ctrl, act_lab, randdt)
    out$ADAE <- g$data
    ae_truth <- g$truth
  }

  # ---- other datasets ---------------------------------------------------------------------------------------------
  if ("ADCM" %in% ds_used) out$ADCM <- gen_adcm(ctx, tx_days)
  if ("ADMH" %in% ds_used) out$ADMH <- gen_admh(ctx)
  if ("ADEX" %in% ds_used) out$ADEX <- gen_adex(ctx, arm_lab, act_i, last_tx_day)
  if (any(c("ADPC", "ADPP") %in% ds_used)) {
    pk <- gen_pk(ctx, spec, act_i, arm_lab, design_arms)
    if ("ADPC" %in% ds_used) out$ADPC <- pk$adpc
    if ("ADPP" %in% ds_used) out$ADPP <- pk$adpp
  }
  if ("ADCE" %in% ds_used) out$ADCE <- gen_adce(ctx)
  if ("ADDV" %in% ds_used) out$ADDV <- gen_addv(ctx)

  # ---- labels ---------------------------------------------------------------------------------------------------
  if (identical(cv$conv_labels, "yes")) {
    labs <- adam_labels()
    out <- lapply(out, function(d) {
      for (v in intersect(names(d), names(labs))) attr(d[[v]], "label") <- labs[[v]]
      d
    })
  }
  out <- out[intersect(c("ADSL", ds_used), names(out))]

  truth <- list(
    study_id = spec$study_id, N = N, N_planned = spec$n_patients, ids = usubjid,
    arm_design_order = arm_lab, control_label = if (is.na(ctrl_i)) NA_character_ else arm_lab[ctrl_i],
    control_type = spec$control_type, comparative = comparative,
    arm_counts = stats::setNames(as.integer(table(factor(arm_i, levels = seq_len(K)))), arm_lab),
    not_treated = sum(!treated), saffl_present = "SAFFL" %in% names(adsl), itt_vars = itt_var,
    n_saf = sum(treated), n_itt_flag = if ("ITTFL" %in% itt_var) N else sum(fas == "Y"),
    age_unit = if (months) "MONTHS" else "YEARS", agegr1_present = "AGEGR1" %in% names(adsl),
    population = pop,
    endpoints = data.frame(key = eps$key, role = eps$role, type = eps$type, dataset = eps$dataset,
                           paramcd = eps$data_paramcd, param = eps$param, stringsAsFactors = FALSE),
    primary = list(key = spec$primary_endpoint_key, type = spec$primary_endpoint_type, dataset = spec$primary_dataset,
                   paramcd = eps$data_paramcd[eps$role == "primary"][1]),
    tte = tte_truth, rsp = rsp_truth, ae = ae_truth, meas = meas_truth,
    countries = sort(unique(adsl$COUNTRY)),
    notes = notes
  )
  list(datasets = out, truth = truth)
}

# ---- helpers -----------------------------------------------------------------------------------------------------

# ASCII -> typical Unicode spellings used by some sponsors
utf8_text <- function(x) {
  x <- gsub(">=", "\u2265", x, fixed = TRUE)
  x <- gsub("<=", "\u2264", x, fixed = TRUE)
  x <- gsub("\\bug\\b", "\u00b5g", x, perl = TRUE)
  x <- gsub("umol/L", "\u00b5mol/L", x, fixed = TRUE)
  x <- gsub("cells/uL", "cells/\u00b5L", x, fixed = TRUE)
  x <- gsub("1.73m2", "1.73m\u00b2", x, fixed = TRUE)
  x <- gsub("\\(um\\)", "(\u00b5m)", x, perl = TRUE)
  x
}

arm_data_labels <- function(arms, style, utf8) {
  lab <- switch(style,
    coded_prefix = paste0(LETTERS[seq_along(arms)], ": ", arms),
    upper = toupper(arms),
    arms
  )
  if (utf8) lab <- utf8_text(lab)
  lab
}

arm_codes <- function(arms) {
  words <- strsplit(gsub("[^A-Za-z0-9 ]", " ", arms), " +")
  cd <- vapply(words, function(w) {
    w <- w[nzchar(w)]
    toupper(substr(paste(substr(w, 1, ifelse(seq_along(w) == 1, 4, 1)), collapse = ""), 1, 8))
  }, "")
  cd[!nzchar(cd)] <- "ARM"
  make.unique(cd, sep = "")
}

age_groups <- function(age, months, style, pop) {
  if (months) {
    return(ifelse(age < 6, "<6 months", ifelse(age < 12, "6-11 months", ">=12 months")))
  }
  if (style == "present_65") return(ifelse(age < 65, "<65", ">=65"))
  if (pop %in% c("pediatric", "adolescent")) return(ifelse(age < 6, "<6", ifelse(age < 12, "6-11", "12-17")))
  if (pop == "elderly") return(ifelse(age < 75, "<75", ">=75"))
  ifelse(age <= 40, "18-40", ifelse(age <= 64, "41-64", ">=65"))
}

response_coding <- function(style) {
  switch(style,
    Y_N = list(yes = "Y", no = "N"),
    RESPONDER_upper = list(yes = "RESPONDER", no = "NON-RESPONDER"),
    Responder_mixed = list(yes = "Responder", no = "Non-responder"),
    YES_NO = list(yes = "YES", no = "NO"),
    numeric_only = list(yes = NA_character_, no = NA_character_),
    list(yes = "Y", no = "N")
  )
}

# Row-bind data.frames with different columns (missing columns filled with NA)
bind_fill <- function(...) {
  dfs <- Filter(function(d) !is.null(d) && nrow(d) > 0, list(...))
  if (!length(dfs)) return(NULL)
  cols <- unique(unlist(lapply(dfs, names)))
  dfs <- lapply(dfs, function(d) {
    for (cc in setdiff(cols, names(d))) {
      proto <- NULL
      for (o in dfs) if (cc %in% names(o)) { proto <- o[[cc]]; break }
      d[[cc]] <- if (inherits(proto, "Date")) as.Date(NA) else if (is.numeric(proto)) NA_real_ else NA_character_
    }
    d[cols]
  })
  do.call(rbind, dfs)
}

# Visit plan: labels, numbers and chronological order following the conventions
visit_plan <- function(weeks, cv, area) {
  style <- cv$conv_visit_names
  base_lab <- switch(cv$conv_baseline_name, BASELINE = "BASELINE", Baseline = "Baseline", DAY_1 = "DAY 1", SCREENING = "SCREENING")
  lab <- switch(style,
    week_upper = sprintf("WEEK %s", weeks),
    week_mixed = sprintf("Week %s", weeks),
    visit_number = sprintf("VISIT %d", seq_along(weeks) + 2L),
    day_number = sprintf("DAY %d", round(weeks * 7) + 1L),
    month = sprintf("MONTH %s", pmax(1, round(weeks / 4.345))),
    cycle = sprintf("CYCLE %d DAY 1", floor(weeks / 3) + 1L),
    sprintf("WEEK %s", weeks)
  )
  if (anyDuplicated(lab)) lab <- sprintf(if (style == "week_mixed") "Week %s" else "WEEK %s", weeks)
  if (base_lab %in% lab) base_lab <- "BASELINE"
  num <- switch(style, visit_number = seq_along(weeks) + 2, day_number = round(weeks * 7) + 1, weeks)
  list(
    base = data.frame(label = base_lab, avisitn = if (style == "visit_number") 2 else if (base_lab == "DAY 1") 1 else 0, week = 0,
                      stringsAsFactors = FALSE),
    screening = base_lab != "SCREENING",
    post = data.frame(label = lab, avisitn = num, week = weeks, stringsAsFactors = FALSE)
  )
}

# Longitudinal measurements for one dataset (labs, vital signs, ECG, questionnaires, efficacy)
gen_measurements <- function(ctx, params, name) {
  N <- ctx$N
  vis <- ctx$vis
  cv <- ctx$cv
  subj <- which(ctx$treated)
  if (!length(subj)) subj <- 1L
  sched <- rbind(vis$base, vis$post)
  grid <- expand.grid(k = seq_len(nrow(sched)), s = subj)
  last <- ctx$last_week[grid$s]
  w <- sched$week[grid$k]
  observed <- w == 0 | w <= last + 0.5
  locf <- !observed & identical(cv$conv_dtype, "locf_rows") & ctx$disc[grid$s]
  grid <- grid[observed | locf, , drop = FALSE]
  grid$locf <- (!observed | FALSE)[observed | locf]
  # screening records (before baseline) and follow-up / unscheduled records
  extra <- NULL
  if (name %in% c("ADLB", "ADVS") && isTRUE(vis$screening)) {
    extra <- rbind(extra, data.frame(k = NA, s = subj, locf = FALSE, label = "SCREENING", avisitn = -1, week = -2))
  }
  if (name %in% c("ADLB", "ADVS")) {
    fu_s <- subj[stats::runif(length(subj)) < 0.3]
    if (length(fu_s)) extra <- rbind(extra, data.frame(k = NA, s = fu_s, locf = FALSE, label = "FOLLOW-UP", avisitn = 999,
                                                       week = ctx$last_week[fu_s] + 4))
    un_s <- subj[stats::runif(length(subj)) < 0.05]
    if (length(un_s)) extra <- rbind(extra, data.frame(k = NA, s = un_s, locf = FALSE, label = "UNSCHEDULED 1.01", avisitn = NA,
                                                       week = pmax(1, ctx$last_week[un_s] / 2)))
  }
  grid$label <- sched$label[grid$k]
  grid$avisitn <- sched$avisitn[grid$k]
  grid$week <- sched$week[grid$k]
  if (!is.null(extra)) grid <- rbind(grid, extra)
  n <- nrow(grid)
  T_end <- max(vis$post$week, 1)
  rows <- vector("list", nrow(params))
  for (p in seq_len(nrow(params))) {
    pr <- params[p, ]
    sd <- if (is.na(pr$sd) || pr$sd <= 0) max(abs(pr$mean) * 0.1, 0.1) else pr$sd
    u <- stats::rnorm(N, 0, sd * 0.8)
    base <- pr$mean + u[grid$s] + stats::rnorm(n, 0, sd * 0.3)
    f <- pmin(1, 1 - exp(-3 * pmax(grid$week, 0) / T_end))
    chg_mean <- (pr$chg_ctrl + pr$chg_eff * ctx$strength[grid$s]) * f
    noise <- stats::rnorm(n, 0, ifelse(pr$chg_sd > 0, pr$chg_sd, sd * 0.35) * sqrt(pmax(f, 0.15)))
    val <- base + ifelse(grid$week > 0, chg_mean + noise, 0)
    if (!isTRUE(pr$endpoint) && name == "ADLB" && pr$paramcd %in% c("ALT", "AST", "CK", "LIPASE", "CRP")) {
      spike <- stats::runif(n) < 0.01
      val[spike] <- val[spike] * stats::runif(sum(spike), 3, 8)
    }
    if (pr$category == "QUESTIONNAIRE ITEM") val <- round(clamp(val, 1, 4))
    if (!(pr$paramcd %in% c("PACC", "SPID48"))) val <- pmax(val, if (pr$mean > 0) pr$mean * 0.02 else -Inf)
    digits <- if (abs(pr$mean) >= 100) 0 else if (abs(pr$mean) >= 10) 1 else 2
    val <- round(val, digits)
    # baseline per subject = value at the baseline visit
    is_base <- grid$week == 0 & !is.na(grid$k)
    base_by_s <- stats::setNames(val[is_base], grid$s[is_base])
    b <- unname(base_by_s[as.character(grid$s)])
    # LOCF rows carry the last observed value
    if (any(grid$locf)) {
      obs <- !grid$locf & !is.na(grid$k)
      last_val <- tapply(val[obs], grid$s[obs], function(x) x[length(x)])
      val[grid$locf] <- unname(last_val[as.character(grid$s[grid$locf])])
    }
    unit <- if (is.na(pr$unit)) NA_character_ else pr$unit
    paramlab <- pr$param
    if (ctx$utf8) { unit <- utf8_text(unit); paramlab <- utf8_text(paramlab) }
    if (ctx$utf8 && identical(unit, "C")) { unit <- "\u00b0C"; paramlab <- sub("(C)", "(\u00b0C)", paramlab, fixed = TRUE) }
    d <- data.frame(
      STUDYID = ctx$studyid, USUBJID = ctx$usubjid[grid$s], PARAMCD = pr$paramcd, PARAM = paramlab, PARCAT1 = pr$category,
      AVAL = val, AVALU = unit, AVISIT = grid$label, AVISITN = grid$avisitn,
      ADY = as.integer(round(grid$week * 7)) + ifelse(grid$week >= 0, 1L, 0L),
      ABLFL = ifelse(is_base, "Y", NA_character_),
      BASE = ifelse(grid$week > 0 | is_base | grid$label %in% c("FOLLOW-UP", "UNSCHEDULED 1.01"), b, NA_real_),
      DTYPE = ifelse(grid$locf, "LOCF", NA_character_),
      stringsAsFactors = FALSE
    )
    d$CHG <- ifelse(is.na(d$BASE) | is_base | grid$week < 0, NA_real_, round(d$AVAL - d$BASE, digits + 1))
    d$PCHG <- ifelse(is.na(d$CHG) | d$BASE == 0, NA_real_, round(100 * d$CHG / d$BASE, 2))
    if (!is.na(pr$lo) && !is.na(pr$hi)) {
      d$ANRLO <- pr$lo
      d$ANRHI <- pr$hi
      d$ANRIND <- ifelse(d$AVAL < pr$lo, "LOW", ifelse(d$AVAL > pr$hi, "HIGH", "NORMAL"))
      bi <- ifelse(b < pr$lo, "LOW", ifelse(b > pr$hi, "HIGH", "NORMAL"))
      d$BNRIND <- ifelse(is.na(d$BASE), NA_character_, bi)
    }
    rows[[p]] <- d
  }
  data <- do.call(bind_fill, rows)
  data$ADT <- ctx$trtsdt[match(data$USUBJID, ctx$usubjid)] + pmax(0, data$ADY - 1L)
  if (identical(cv$conv_avisitn, "absent")) data$AVISITN <- NULL
  if (!any(!is.na(data$DTYPE))) data$DTYPE <- NULL
  truth <- list(
    visit_order = c(if (name %in% c("ADLB", "ADVS") && isTRUE(vis$screening)) "SCREENING", vis$base$label, vis$post$label),
    baseline_label = vis$base$label,
    params = data.frame(paramcd = params$paramcd, endpoint = params$endpoint, stringsAsFactors = FALSE),
    n_params = nrow(params)
  )
  list(data = data, truth = truth)
}

gen_adae <- function(ctx, spec, cv, area, tx_days, is_ctrl, act_lab, randdt) {
  N <- ctx$N
  w <- ae_weights(area)
  pool <- ae_pool()
  lam <- ae_rate(area, spec$phase) * ifelse(is_ctrl, 1, 1.2) * clamp(0.4 + tx_days / 365, 0.4, 1.6)
  n_ae <- ifelse(ctx$treated, stats::rpois(N, lam), 0L)
  pre <- if (identical(cv$conv_trtemfl, "includes_pre_treatment")) as.integer(stats::runif(N) < 0.08) else rep(0L, N)
  s <- c(rep(seq_len(N), n_ae), rep(seq_len(N), pre))
  is_pre <- c(rep(FALSE, sum(n_ae)), rep(TRUE, sum(pre)))
  n <- length(s)
  if (n == 0) {
    empty <- data.frame(STUDYID = character(0), USUBJID = character(0), AETERM = character(0), AEDECOD = character(0),
                        AEBODSYS = character(0), AESEV = character(0), AESER = character(0), AEREL = character(0),
                        stringsAsFactors = FALSE)
    return(list(data = empty, truth = list(n = 0, related = logical(0), serious = logical(0), grade = integer(0),
                                           grade_var = "none", pre_treatment = 0L, uncoded = 0L)))
  }
  pt <- sample(names(w), n, replace = TRUE, prob = w)
  soc <- pool$soc[match(pt, pool$pt)]
  onc <- area %in% c("Oncology", "Haematology")
  grade <- as.integer(rcat(n, if (onc) c(`1` = .45, `2` = .33, `3` = .17, `4` = .04, `5` = .01) else c(`1` = .60, `2` = .30, `3` = .08, `4` = .015, `5` = .005)))
  serious <- stats::runif(n) < c(.01, .04, .35, .8, 1)[grade]
  related_p <- ifelse(is_ctrl[s], 0.25, 0.45)
  related <- stats::runif(n) < related_p
  day <- ifelse(is_pre, -sample(1:14, n, TRUE), pmax(1, round(stats::runif(n) * tx_days)))
  dur <- round(stats::rexp(n, 1 / 12)) + 1
  # verbatim terms
  verb <- pt
  lowr <- stats::runif(n) < 0.3
  verb[lowr] <- tolower(verb[lowr])
  qual <- stats::runif(n) < 0.1
  verb[qual] <- paste(verb[qual], sample(c("(intermittent)", "- mild", "worsening", "post-dose"), sum(qual), TRUE))
  if (identical(cv$conv_long_text, "yes")) {
    lng <- stats::runif(n) < 0.2
    verb[lng] <- substr(paste0(verb[lng], " reported by the participant at the visit; onset after dosing, ",
                               "assessed by the investigator, follow-up ongoing with repeat assessment planned at the next scheduled visit ",
                               "and concomitant medication recorded"), 1, 200)
  }
  uncoded <- stats::runif(n) < 0.005
  decod <- ifelse(uncoded, NA_character_, pt)
  sev <- c("MILD", "MODERATE", "SEVERE")[pmin(grade, 3)]
  d <- data.frame(STUDYID = ctx$studyid, USUBJID = ctx$usubjid[s], AETERM = verb, AELLT = decod, AEDECOD = decod,
                  AEBODSYS = ifelse(uncoded, NA_character_, soc), AESOC = ifelse(uncoded, NA_character_, soc), stringsAsFactors = FALSE)
  gv <- cv$conv_ae_grade
  grade_var <- "none"
  if (grepl("AETOXGR", gv)) {
    d$AETOXGR <- switch(gv, AETOXGR_numeric = grade, AETOXGR_text = paste("GRADE", grade), as.character(grade))
    grade_var <- "AETOXGR"
  }
  if (grepl("AESEV", gv)) {
    d$AESEV <- if (gv == "AESEV_mixed_case") tools::toTitleCase(tolower(sev)) else sev
    if (grade_var == "none") grade_var <- "AESEV"
  }
  yn <- if (identical(cv$conv_aeser, "Yes_No")) c("Yes", "No") else c("Y", "N")
  d$AESER <- ifelse(serious, yn[1], yn[2])
  d$AEREL <- switch(cv$conv_aerel,
    Y_N = ifelse(related, "Y", "N"),
    Yes_No = ifelse(related, "Yes", "No"),
    RELATED_NOT_RELATED = ifelse(related, "RELATED", "NOT RELATED"),
    five_point = ifelse(related, rcat(n, c("POSSIBLY RELATED" = .5, "PROBABLY RELATED" = .3, "DEFINITELY RELATED" = .2)),
                        rcat(n, c("NOT RELATED" = .7, "UNLIKELY RELATED" = .3)))
  )
  withdrawn <- stats::runif(n) < ifelse(grade >= 3, 0.12, 0.03)
  d$AEACN <- ifelse(withdrawn, "DRUG WITHDRAWN", rcat(n, c("DOSE NOT CHANGED" = .85, "DRUG INTERRUPTED" = .08, "DOSE REDUCED" = .04, "NOT APPLICABLE" = .03)))
  d$AEACN[is_pre] <- "NOT APPLICABLE"
  d$AEOUT <- ifelse(grade == 5, "FATAL", rcat(n, c("RECOVERED/RESOLVED" = .8, "RECOVERING/RESOLVING" = .1, "NOT RECOVERED/NOT RESOLVED" = .1)))
  d$ASTDY <- as.integer(day)
  d$AENDY <- as.integer(day + dur)
  ref <- ctx$trtsdt[s]
  ref[is.na(ref)] <- randdt[s][is.na(ref)]
  d$ASTDT <- ref + ifelse(day > 0, day - 1, day)
  d$AENDT <- d$ASTDT + dur
  d$TRTEMFL <- ifelse(is_pre, NA_character_, "Y")
  d$TRTA <- act_lab[s]
  if (identical(spec$primary_endpoint_key, "DLT")) d$DLTFL <- ifelse(grade >= 3 & day <= 28 & related, "Y", NA_character_)
  o <- order(s, day)
  d <- d[o, , drop = FALSE]
  d$AESEQ <- as.integer(stats::ave(seq_len(n), d$USUBJID, FUN = seq_along))
  rownames(d) <- NULL
  list(data = d, truth = list(
    n = n, related = related[o], serious = serious[o], grade = grade[o], grade_var = grade_var, grade_coding = gv,
    severity = pmin(grade, 3L)[o], pre_treatment = sum(is_pre), uncoded = sum(uncoded), withdrawn = sum(withdrawn[o] & !is_pre[o]),
    aerel_coding = cv$conv_aerel, aeser_coding = cv$conv_aeser
  ))
}

gen_adcm <- function(ctx, tx_days) {
  pool <- cm_pool()
  k <- stats::rpois(ctx$N, 3)
  s <- rep(seq_len(ctx$N), k)
  if (!length(s)) s <- 1L
  i <- sample(nrow(pool), length(s), replace = TRUE)
  start <- round(stats::runif(length(s), -365, tx_days))
  d <- data.frame(STUDYID = ctx$studyid, USUBJID = ctx$usubjid[s], CMTRT = pool$trt[i], CMDECOD = pool$decod[i],
                  CMCLAS = pool$class[i], ATC2 = pool$atc2[i], ASTDY = as.integer(start),
                  PREFL = ifelse(start < 0, "Y", NA_character_), ONTRTFL = ifelse(start >= 0, "Y", NA_character_),
                  stringsAsFactors = FALSE)
  d$CMSEQ <- as.integer(stats::ave(seq_along(s), d$USUBJID, FUN = seq_along))
  d
}

gen_admh <- function(ctx) {
  pool <- mh_pool()
  k <- stats::rpois(ctx$N, 2)
  s <- rep(seq_len(ctx$N), k)
  if (!length(s)) s <- 1L
  i <- sample(nrow(pool), length(s), replace = TRUE)
  yr <- sample(1990:2020, length(s), TRUE)
  d <- data.frame(STUDYID = ctx$studyid, USUBJID = ctx$usubjid[s], MHTERM = pool$term[i], MHDECOD = pool$term[i],
                  MHBODSYS = pool$soc[i],
                  MHSTDTC = ifelse(stats::runif(length(s)) < 0.5, sprintf("%d-%02d", yr, sample(1:12, length(s), TRUE)), as.character(yr)),
                  stringsAsFactors = FALSE)
  d$MHSEQ <- as.integer(stats::ave(seq_along(s), d$USUBJID, FUN = seq_along))
  d
}

gen_adex <- function(ctx, arm_lab, act_i, last_tx_day) {
  s <- which(ctx$treated)
  if (!length(s)) s <- 1L
  dur <- pmax(1, round(last_tx_day[s]))
  data.frame(
    STUDYID = ctx$studyid, USUBJID = rep(ctx$usubjid[s], 3),
    PARAMCD = rep(c("TDURD", "TNDOSE", "RDOSEINT"), each = length(s)),
    PARAM = rep(c("Overall Duration of Treatment (days)", "Total Number of Doses", "Relative Dose Intensity (%)"), each = length(s)),
    PARCAT1 = "OVERALL", PARCAT2 = rep(arm_lab[act_i[s]], 3),
    AVAL = c(dur, pmax(1, round(dur / stats::runif(length(s), 1, 14))), round(stats::runif(length(s), 70, 100), 1)),
    AVALU = rep(c("days", "doses", "%"), each = length(s)),
    stringsAsFactors = FALSE
  )
}

gen_pk <- function(ctx, spec, act_i, arm_lab, design_arms) {
  s <- which(ctx$treated & !grepl("placebo|sham|vehicle", arm_lab[act_i], ignore.case = TRUE))
  if (!length(s)) s <- which(ctx$treated)
  if (!length(s)) s <- 1L
  if (!grepl("^1", spec$phase) && length(s) > 200) s <- sort(sample(s, 200))
  periods <- if (grepl("crossover", spec$design)) 2L else 1L
  tpt <- c(0, 0.5, 1, 2, 4, 8, 12, 24)
  grid <- expand.grid(t = tpt, s = s, per = seq_len(periods))
  ka <- 1.2; ke <- stats::rlnorm(length(s), log(0.12), 0.25)
  dose_f <- stats::rlnorm(length(s), 0, 0.35)
  ke_g <- ke[match(grid$s, s)]
  f_g <- dose_f[match(grid$s, s)] * ifelse(grid$per == 2, 0.95, 1)
  conc <- 100 * f_g * ka / (ka - ke_g) * (exp(-ke_g * grid$t) - exp(-ka * grid$t))
  conc <- round(conc * stats::rlnorm(nrow(grid), 0, 0.12), 2)
  blq <- conc < 0.5
  adpc <- data.frame(STUDYID = ctx$studyid, USUBJID = ctx$usubjid[grid$s], PARAMCD = "DRUGCONC",
                     PARAM = "Drug Concentration in Plasma (ng/mL)", APERIOD = grid$per,
                     PCTPT = ifelse(grid$t == 0, "PREDOSE", sprintf("%gH POST-DOSE", grid$t)),
                     ARELTM = grid$t, ARELTMU = "h", AVAL = ifelse(blq, NA_real_, conc),
                     AVALC = ifelse(blq, "<LLOQ", format(conc, trim = TRUE)), AVALU = "ng/mL", stringsAsFactors = FALSE)
  key <- unique(grid[, c("s", "per")])
  auc <- round(100 * dose_f[match(key$s, s)] / ke[match(key$s, s)] * stats::rlnorm(nrow(key), 0, 0.1), 1)
  cmax <- round(60 * dose_f[match(key$s, s)] * stats::rlnorm(nrow(key), 0, 0.15), 2)
  tmax <- sample(c(1, 2, 4), nrow(key), TRUE)
  adpp <- data.frame(STUDYID = ctx$studyid, USUBJID = rep(ctx$usubjid[key$s], 3), APERIOD = rep(key$per, 3),
                     PARAMCD = rep(c("AUCIFO", "CMAX", "TMAX"), each = nrow(key)),
                     PARAM = rep(c("AUC Infinity Obs", "Max Conc", "Time of CMAX"), each = nrow(key)),
                     AVAL = c(auc, cmax, tmax), AVALU = rep(c("h*ng/mL", "ng/mL", "h"), each = nrow(key)), stringsAsFactors = FALSE)
  list(adpc = adpc, adpp = adpp)
}

gen_adce <- function(ctx) {
  terms <- c("Injection site pain" = .6, "Injection site swelling" = .15, "Injection site redness" = .12, "Fever" = .12,
             "Fatigue" = .45, "Headache" = .4, "Myalgia" = .3, "Chills" = .2)
  s <- which(ctx$treated)
  rows <- lapply(names(terms), function(tm) {
    hit <- s[stats::runif(length(s)) < terms[[tm]]]
    if (!length(hit)) return(NULL)
    data.frame(STUDYID = ctx$studyid, USUBJID = ctx$usubjid[hit], CECAT = ifelse(grepl("^Injection", tm), "LOCAL", "SYSTEMIC"),
               CETERM = tm, CESEV = rcat(length(hit), c(MILD = .6, MODERATE = .33, SEVERE = .07)),
               ADY = sample(1:7, length(hit), TRUE), stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, rows)
  if (is.null(d)) d <- data.frame(STUDYID = ctx$studyid, USUBJID = ctx$usubjid[1], CECAT = "LOCAL", CETERM = "Injection site pain",
                                  CESEV = "MILD", ADY = 1L, stringsAsFactors = FALSE)
  d
}

gen_addv <- function(ctx) {
  k <- stats::rpois(ctx$N, 0.4)
  s <- rep(seq_len(ctx$N), k)
  if (!length(s)) s <- 1L
  terms <- c("Visit out of window", "Missed assessment", "Inclusion criterion not met", "Incorrect study drug dispensed",
             "Informed consent process deviation", "Prohibited medication taken")
  data.frame(STUDYID = ctx$studyid, USUBJID = ctx$usubjid[s], DVTERM = sample(terms, length(s), TRUE),
             DVCAT = rcat(length(s), c(MINOR = .8, MAJOR = .2)), stringsAsFactors = FALSE)
}
