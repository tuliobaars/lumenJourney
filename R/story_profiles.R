# Study story: fictitious study profiles.
#
# The synthetic random.cdisc.data study has generic labels ("A: Drug X",
# strata "A"/"B"/"C", ...) and no real treatment effect. A profile turns it
# into a fictitious but realistic study of one therapeutic area, *for the
# story only* (the teal app keeps the original data):
#   * labels: study, treatments, stratification factors, biomarkers,
#     endpoints, response criteria, questionnaires, adverse event terms;
#   * countries: a diverse set, each with at least 8% of the patients;
#   * showcase effects: benefits, no differences and harms between the
#     treatments and placebo, so the story has something to show.
# Profiles are defined in inst/story/profiles.json and applied to the story
# payload (see story_data()). They are never applied to real (parquet) data by
# default, and the story says clearly that the study is fictitious.

#' Fictitious study profiles for the study story
#'
#' The synthetic data have generic labels ("A: Drug X", "B: Placebo") and no
#' real treatment effect. A profile turns them into a fictitious but
#' realistic study of one therapeutic area, for the study story only (the teal
#' app keeps the original data):
#' * **labels**: study name, treatments, stratification factors, biomarkers,
#'   endpoints, response criteria, questionnaires and adverse event terms;
#' * **design**: the patients are re-randomised into the study's own arms (two
#'   to four arms, e.g. 2:1 or a 1:1:1:1 dose-ranging design; stratified by
#'   `STRATA1`), with an optional smaller trial size (phase 2b) and a trial
#'   duration that fits the disease;
#' * **population**: age, sex, race and ethnicity that fit the disease and the
#'   countries;
#' * **countries**: 7 to 12 countries, each with at least 8% of the patients
#'   (with matching regions and patient IDs);
#' * **rates**: realistic event rates per endpoint, placebo response rates and
#'   patient disposition (reasons for leaving the study);
#' * **showcase effects**: benefits, differences that are not clear, and harms
#'   between the treatments and placebo, so the story has results to show.
#'
#' The story states that the study is fictitious and lists the effects that
#' were added. Use a profile with [story_data()] (`profile = "cardiology"`), or
#' through [export_story_html()], [run_story()] and [story_quarto()], which
#' pass it on. `profile = "auto"` (the default) uses `"oncology"` for the
#' bundled and synthetic sources and no profile for parquet (real) data.
#'
#' @return A data.frame with one row per profile: `profile` (the name to
#'   use), `area`, `study`, `disease`, `phase` and `drug`.
#' @seealso [story_data()]
#' @examples
#' story_profiles()
#' @export
story_profiles <- function() {
  p <- story_profile_specs()$profiles
  field <- function(f) vapply(p, function(x) as.character(x[[f]]), character(1), USE.NAMES = FALSE)
  data.frame(
    profile = names(p), area = field("area"), study = field("title"), disease = field("disease"),
    phase = field("phase"), drug = field("drug"), stringsAsFactors = FALSE
  )
}

#' @noRd
story_profile_specs <- function() {
  jsonlite::read_json(system.file("story", "profiles.json", package = "lumen", mustWork = TRUE), simplifyVector = FALSE)
}

#' Resolve a profile name ("auto", "none" or a profile) to its specification
#' @noRd
story_resolve_profile <- function(profile = "auto", source = "bundled") {
  if (is.null(profile) || identical(profile, "auto")) {
    profile <- if (isTRUE(source %in% c("bundled", "synthetic"))) "oncology" else "none"
  }
  if (identical(profile, "none")) return(NULL)
  specs <- story_profile_specs()
  if (length(profile) != 1 || !profile %in% names(specs$profiles)) {
    stop("[lumen] Unknown story profile '", toString(profile), "'. Use one of: ",
         toString(c("auto", "none", names(specs$profiles))), call. = FALSE)
  }
  c(list(key = profile, regions = specs$regions, race = specs$race, hispanic = specs$hispanic), specs$profiles[[profile]])
}

#' Run code with a fixed random seed, restoring the caller's random state
#' @noRd
story_with_seed <- function(seed, code) {
  env <- globalenv()
  old <- if (exists(".Random.seed", envir = env, inherits = FALSE)) get(".Random.seed", envir = env)
  on.exit(if (is.null(old)) rm(".Random.seed", envir = env) else assign(".Random.seed", old, envir = env), add = TRUE)
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion")
  code
}

#' Named numeric vector from a JSON object (list), e.g. list(A = 1.3) -> c(A = 1.3)
#' @noRd
story_num_map <- function(x) {
  if (is.null(x) || !length(x)) return(stats::setNames(numeric(0), character(0)))
  vapply(x, as.numeric, numeric(1))
}

#' Exact allocation of n subjects to weights (largest remainder)
#' @noRd
story_allocate <- function(weights, n) {
  raw <- weights / sum(weights) * n
  out <- floor(raw)
  left <- n - sum(out)
  if (left > 0) {
    add <- order(raw - out, decreasing = TRUE)[seq_len(left)]
    out[add] <- out[add] + 1
  }
  stats::setNames(as.integer(out), names(weights))
}

#' Apply a profile to a story payload
#'
#' Steps (all with a fixed seed): trial size, re-randomisation into the
#' profile's arms (the synthetic patients are exchangeable between arms, so
#' this is a new randomisation), countries / regions / race / ethnicity /
#' patient IDs, age, sex, stratification factors and biomarkers, trial
#' duration, then endpoint, response, adverse event and measurement labels
#' and showcase effects.
#'
#' @param d Payload (list) built by story_data() without profile.
#' @param prof Profile from story_resolve_profile().
#' @return The payload with the fictitious study and `meta$profile`.
#' @noRd
story_apply_profile <- function(d, prof, seed = 20250101L) {
  story_with_seed(seed, {
    # trial size (e.g. a smaller phase 2 study)
    n0 <- length(d$subjects$id)
    if (!is.null(prof$patients) && prof$patients < n0) {
      d <- story_subset_payload(d, sort(sample.int(n0, prof$patients)))
    }
    n <- length(d$subjects$id)

    # re-randomisation, stratified by STRATA1, exact allocation ratio per stratum
    keys <- vapply(prof$arms, function(a) a$key, character(1))
    ratio <- stats::setNames(vapply(prof$arms, function(a) as.numeric(story_or(a$ratio, 1)), numeric(1)), keys)
    strata <- if (!is.null(d$subjects$vars$STRATA1)) as.integer(d$subjects$vars$STRATA1$values) else rep(0L, n)
    strata[is.na(strata)] <- -1L
    arm <- integer(n)
    for (st in unique(strata)) {
      ix <- which(strata == st)
      ix <- ix[sample.int(length(ix))]
      perm <- sample.int(length(keys)) # random arm order: remainders do not favour one arm
      counts <- story_allocate(ratio[perm], length(ix))
      arm[ix] <- rep(perm - 1L, counts)
    }
    labels <- vapply(prof$arms, function(a) a$label, character(1))
    d$arms <- I(labels)
    d$arm_short <- I(vapply(prof$arms, function(a) a$short, character(1)))
    if (any(vapply(prof$arms, function(a) !is.null(a$color), logical(1)))) {
      d$arm_colors <- I(vapply(prof$arms, function(a) story_or(a$color, NA_character_), character(1)))
    }
    d$subjects$arm <- I(arm)
    d$subjects$actarm <- I(arm)
    key <- keys[arm + 1L]

    # countries (each >= 8% by construction), regions, race, ethnicity, patient IDs
    weights <- story_num_map(prof$countries)
    counts <- story_allocate(weights, n)
    country <- character(n)
    country[sample.int(n)] <- rep(names(counts), counts)
    regions <- unname(unlist(prof$regions)[country])
    region_levels <- sort(unique(regions))
    d$subjects$vars$COUNTRY <- list(label = "Country", type = "cat", levels = I(names(weights)),
                                    values = I(match(country, names(weights)) - 1L))
    d$subjects$vars$REGION1 <- list(label = "Region", type = "cat", levels = I(region_levels),
                                    values = I(match(regions, region_levels) - 1L))
    d$subjects$vars$RACE <- story_profile_race(country, regions, prof$race, story_or(d$subjects$vars$RACE$label, "Race"))
    if (!is.null(d$subjects$vars$ETHNIC)) {
      d$subjects$vars$ETHNIC <- story_profile_ethnic(regions, prof$hispanic, d$subjects$vars$ETHNIC$label)
    }
    d$subjects$id <- I(sprintf("%s-%s-%04d", prof$id_prefix, country, seq_len(n)))

    # population: age, age group, sex
    pop <- prof$population
    if (!is.null(pop$age) && !is.null(d$subjects$vars$AGE)) {
      age <- as.numeric(d$subjects$vars$AGE$values)
      z <- (age - mean(age, na.rm = TRUE)) / max(1e-9, stats::sd(age, na.rm = TRUE))
      age <- round(pmin(pop$age$max, pmax(pop$age$min, pop$age$mean + z * pop$age$sd)))
      d$subjects$vars$AGE$values <- I(age)
      if (!is.null(pop$age_cut)) {
        cut <- pop$age_cut
        d$subjects$vars$AGEGR1 <- list(label = "Age Group", type = "cat", levels = I(c(paste0("<", cut), paste0(">=", cut))),
                                       values = I(ifelse(is.na(age), NA_integer_, as.integer(age >= cut))))
      }
    }
    if (!is.null(pop$female) && !is.null(d$subjects$vars$SEX)) {
      female <- seq_len(n) %in% sample.int(n, round(pop$female * n))
      d$subjects$vars$SEX$levels <- I(c("F", "M"))
      d$subjects$vars$SEX$values <- I(ifelse(female, 0L, 1L))
    }

    # stratification factors and biomarkers
    for (v in names(prof$vars)) {
      spec <- prof$vars[[v]]
      x <- d$subjects$vars[[v]]
      if (is.null(x)) next
      x$display_label <- spec$label
      if (identical(x$type, "cat") && !is.null(spec$levels) && length(spec$levels) == length(x$levels)) {
        x$levels <- I(unlist(spec$levels))
        x$display <- x$levels
      } else if (identical(x$type, "num") && !is.null(spec$scale)) {
        x$values <- I(signif(as.numeric(x$values) * spec$scale + story_or(spec$shift, 0), 4))
      }
      d$subjects$vars[[v]] <- x
    }
    # death flags would contradict relabelled endpoints
    d$subjects$vars$DTHFL <- NULL
    d$subjects$vars$DTHCAT <- NULL

    # trial duration
    scale <- as.numeric(story_or(prof$time_scale, 1))
    if (scale != 1) {
      d$tte <- lapply(d$tte, function(p) {
        p$time <- I(round(as.numeric(p$time) * scale, 2))
        p
      })
      for (f in c("day", "end")) if (!is.null(d$ae[[f]])) d$ae[[f]] <- I(round(as.numeric(d$ae[[f]]) * scale))
    }

    d$tte <- lapply(d$tte, function(p) story_profile_tte(p, prof$tte[[p$code]], key))
    d <- story_profile_dispo(d, prof$disposition, key)
    d$rsp <- lapply(d$rsp, function(p) story_profile_rsp(p, prof$rsp[[p$code]], key))
    if (!is.null(d$ae)) d$ae <- story_profile_ae(d$ae, prof$ae, key)
    d$meas <- lapply(d$meas, function(p) story_profile_meas(p, prof$meas[[p$code]], key, "mult"))
    qs_codes <- vapply(d$qs, `[[`, "", "code")
    if (any(qs_codes %in% names(prof$qs))) {
      d$qs <- lapply(d$qs[qs_codes %in% names(prof$qs)], function(p) {
        p$label <- prof$qs[[p$code]]$label
        story_profile_meas(p, prof$qs[[p$code]], key, "add")
      })
    }
  })

  d$meta$study_id <- prof$study_id
  d$meta$profile <- list(
    key = prof$key, area = prof$area, disease = prof$disease, phase = prof$phase, design = prof$design,
    allocation = prof$allocation, title = prof$title, subtitle = prof$subtitle, drug = prof$drug,
    reference_arm = labels[match(prof$reference, keys)], focus_arm = labels[match(prof$focus, keys)],
    n_countries = length(weights), primary_endpoint = prof$primary_endpoint, primary_response = prof$primary_response,
    showcase = I(unlist(prof$showcase))
  )
  d
}

#' Keep a subset of the patients (0-based codes renumbered in every part)
#' @noRd
story_subset_payload <- function(d, keep) {
  n <- length(d$subjects$id)
  new_code <- rep(NA_integer_, n)
  new_code[keep] <- seq_along(keep) - 1L
  pick <- function(x) if (!is.null(x)) I(unclass(x)[keep])
  for (f in c("id", "arm", "actarm", "saf", "itt")) d$subjects[[f]] <- pick(d$subjects[[f]])
  for (v in names(d$subjects$vars)) d$subjects$vars[[v]]$values <- pick(d$subjects$vars[[v]]$values)
  d$tte <- lapply(d$tte, function(p) { p$time <- pick(p$time); p$event <- pick(p$event); p })
  d$rsp <- lapply(d$rsp, function(p) { p$values <- pick(p$values); p })
  records <- function(x, fields) {
    code <- new_code[as.integer(x$subj) + 1L]
    rows <- !is.na(code)
    for (f in fields) if (!is.null(x[[f]])) x[[f]] <- I(unclass(x[[f]])[rows])
    x$subj <- I(code[rows])
    x
  }
  if (!is.null(d$ae)) d$ae <- records(d$ae, c("term", "soc", "grade", "ser", "rel", "withdrawn", "day", "end"))
  d$meas <- lapply(d$meas, records, fields = c("visit", "aval", "chg", "nr"))
  d$qs <- lapply(d$qs, records, fields = c("visit", "aval", "chg", "nr"))
  d$meta$n <- length(keep)
  d
}

#' Race drawn from the patient's country (or region) distribution
#' @noRd
story_profile_race <- function(country, regions, race, label = "Race") {
  known <- c("WHITE", "BLACK OR AFRICAN AMERICAN", "ASIAN", "AMERICAN INDIAN OR ALASKA NATIVE", "MULTIPLE",
             "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER", "OTHER", "UNKNOWN")
  value <- character(length(country))
  for (cc in unique(country)) {
    ix <- which(country == cc)
    w <- story_num_map(story_or(race$countries[[cc]], race$regions[[regions[ix[[1]]]]]))
    if (!length(w)) w <- c(UNKNOWN = 1)
    value[ix] <- names(w)[sample.int(length(w), length(ix), replace = TRUE, prob = w)]
  }
  lv <- c(intersect(known, value), sort(setdiff(value, known)))
  list(label = label, type = "cat", levels = I(lv), values = I(match(value, lv) - 1L))
}

#' Ethnicity (Hispanic or Latino) drawn from the patient's region
#' @noRd
story_profile_ethnic <- function(regions, hispanic, label = "Ethnicity") {
  share <- story_num_map(hispanic)[regions]
  share[is.na(share)] <- 0.02
  u <- stats::runif(length(regions))
  lv <- c("HISPANIC OR LATINO", "NOT HISPANIC OR LATINO", "NOT REPORTED")
  value <- ifelse(u < share, 1L, ifelse(u < share + 0.02, 3L, 2L))
  list(label = story_or(label, "Ethnicity"), type = "cat", levels = I(lv), values = I(value - 1L))
}

#' Endpoint labels + showcase effects
#'
#' `rate` (target share of all patients with the event) first thins the
#' events at random in all arms: the removed events become censored at a later
#' follow-up time. The effect k of an arm then gives a hazard ratio of about
#' 1/k versus an arm without effect: for k > 1 (benefit) each event is kept
#' with probability 1/k, the others censored at a later follow-up; for k < 1
#' (harm) patients without an event get one, so that the arm has about 1/k
#' times the events.
#' @noRd
story_profile_tte <- function(p, spec, key) {
  if (is.null(spec)) return(p)
  p$label <- story_or(spec$label, p$label)
  p$text <- list(name = spec$name, short = spec$short, event = spec$event, headline = story_or(spec$headline, spec$event),
                 alive = spec$alive, died = spec$died)
  k <- story_num_map(spec$effect)[key]
  k[is.na(k)] <- 1
  time <- as.numeric(p$time)
  event <- as.integer(p$event)
  ok <- !is.na(time) & !is.na(event)
  # realistic event rate: the same share of events in every arm becomes
  # censored at a later follow-up (exact counts, so no arm is favoured)
  arms <- unique(key[!is.na(key)])
  if (!is.null(spec$rate) && any(ok)) {
    observed <- mean(event[ok] == 1L)
    if (observed > spec$rate) {
      pool0 <- sort(time[ok & event == 0L])
      for (a in arms) {
        ev <- which(ok & key %in% a & event == 1L)
        gone <- story_pick_n(ev, length(ev) * (1 - spec$rate / observed))
        time[gone] <- round(story_follow(time[gone], pool0), 2)
        event[gone] <- 0L
      }
    }
  }
  pool <- sort(time[ok & event == 0L])
  for (a in arms) {
    rows <- which(ok & key %in% a)
    ka <- k[rows[1]]
    if (!length(rows) || is.na(ka) || ka == 1) next
    ev <- rows[event[rows] == 1L]
    if (ka > 1 && length(pool)) {
      # benefit (hazard ratio about 1/k): a share 1 - 1/k of the arm's events
      # is removed, those patients stay event-free up to a later follow-up
      gone <- story_pick_n(ev, length(ev) * (1 - 1 / ka))
      time[gone] <- round(story_follow(time[gone], pool), 2)
      event[gone] <- 0L
    } else if (ka < 1) {
      # harm: patients without an event have one during their follow-up, so
      # that the arm has about 1/k times the events
      hit <- story_pick_n(rows[event[rows] == 0L], length(ev) * (1 / ka - 1))
      time[hit] <- round(time[hit] * stats::runif(length(hit), 0.1, 1), 2)
      event[hit] <- 1L
    }
  }
  p$time <- I(time)
  p$event <- I(event)
  p
}

#' Exactly round(m) randomly chosen elements of ix (all of them if fewer)
#' @noRd
story_pick_n <- function(ix, m) {
  m <- min(length(ix), round(m))
  if (m <= 0) return(ix[0])
  ix[sample.int(length(ix), m)]
}

#' Follow-up time for patients observed up to t: drawn from the observed
#' censoring times at or after t (t itself when there are none)
#' @noRd
story_follow <- function(t, pool) {
  if (!length(t)) return(numeric(0))
  below <- findInterval(t, pool, left.open = TRUE)
  n_later <- length(pool) - below
  pick <- below + pmax(1L, ceiling(stats::runif(length(t)) * n_later))
  ifelse(n_later > 0, pool[pmin(length(pool), pmax(1L, pick))], t)
}

#' Disposition: patients with an event of the endpoint (e.g. death) left the
#' study for that reason; the others get a status by share and, when
#' discontinued, a reason by weight (arm_factor: reason x arm multipliers)
#' @noRd
story_profile_dispo <- function(d, spec, key) {
  st <- d$subjects$vars$EOSSTT
  if (is.null(spec) || is.null(st)) return(d)
  n <- length(key)
  status <- rep(NA_character_, n)
  reason <- rep(NA_character_, n)
  reasons <- story_num_map(spec$reasons)
  draw_reason <- function(ix) {
    vapply(ix, function(i) {
      w <- reasons
      for (r in intersect(names(spec$arm_factor), names(w))) {
        m <- story_num_map(spec$arm_factor[[r]])[key[[i]]]
        if (!is.na(m)) w[[r]] <- w[[r]] * m
      }
      names(w)[sample.int(length(w), 1L, prob = w)]
    }, character(1))
  }
  p <- Filter(function(x) identical(x$code, spec$endpoint), d$tte)
  if (length(p)) {
    ev <- which(as.integer(p[[1]]$event) %in% 1L)
    status[ev] <- "DISCONTINUED"
    reason[ev] <- if (!is.null(spec$endpoint_reason)) spec$endpoint_reason else draw_reason(ev)
  }
  share <- story_num_map(spec$status)
  rest <- which(is.na(status))
  if (length(rest)) status[rest] <- names(share)[sample.int(length(share), length(rest), replace = TRUE, prob = share)]
  disc <- which(status %in% "DISCONTINUED" & is.na(reason))
  if (length(disc)) reason[disc] <- draw_reason(disc)
  lv_status <- intersect(c("COMPLETED", "ONGOING", "DISCONTINUED"), status)
  lv_reason <- intersect(c(spec$endpoint_reason, names(reasons)), reason)
  d$subjects$vars$EOSSTT <- list(label = st$label, type = "cat", levels = I(lv_status), values = I(match(status, lv_status) - 1L))
  d$subjects$vars$DCSREAS <- list(label = story_or(d$subjects$vars$DCSREAS$label, "Reason for Discontinuation from Study"),
                                  type = "cat", levels = I(lv_reason), values = I(match(reason, lv_reason) - 1L))
  d
}

#' Response labels + shifts (s > 0: share of patients moved to a better level)
#' @noRd
story_profile_rsp <- function(p, spec, key) {
  if (is.null(spec)) return(p)
  for (f in c("name", "kicker", "title", "sub", "responded", "journey")) if (!is.null(spec[[f]])) p[[f]] <- spec[[f]]
  cats <- as.character(p$cats)
  ladder <- c("PD", "SD", "PR", "CR")
  if (!is.null(spec$effect) && all(c("PR", "SD") %in% cats)) {
    known <- c("CR", "PR", "SD", "NON CR/PD", "NON-CR/NON-PD", "PD", "NE", "NA", "MISSING")
    cats <- union(cats, ladder)
    cats <- c(intersect(known, cats), setdiff(cats, known))
    now <- as.character(p$cats)[as.integer(p$values) + 1L]
    # placebo-level response rate: the same share of patients is moved in every arm
    if (!is.null(spec$rate)) {
      resp <- now %in% c("CR", "PR")
      observed <- mean(resp[!is.na(now)])
      for (a in unique(key[!is.na(key)])) {
        rows <- which(key %in% a & !is.na(now))
        if (observed > spec$rate) {
          down_to <- story_pick_n(rows[resp[rows]], length(rows[resp[rows]]) * (1 - spec$rate / observed))
          now[down_to] <- "SD"
        } else if (observed < spec$rate && observed < 1) {
          non <- rows[!resp[rows] & now[rows] %in% c("SD", "PD")]
          up_to <- story_pick_n(non, length(rows) * (spec$rate - observed) / (1 - observed))
          now[up_to] <- "PR"
        }
      }
    }
    eff <- story_num_map(spec$effect)
    up <- down <- promote <- rep(FALSE, length(now))
    for (a in intersect(names(eff), key)) {
      rows <- which(key %in% a & !is.na(now))
      chosen <- story_pick_n(rows, length(rows) * abs(eff[[a]]))
      if (eff[[a]] > 0) {
        up[chosen] <- TRUE
        promote[story_pick_n(chosen, length(chosen) / 3)] <- TRUE
      } else {
        down[chosen] <- TRUE
      }
    }
    new <- now
    new[up & now %in% c("PD", "SD")] <- "PR"
    new[promote & now %in% "PR"] <- "CR"
    new[down & now %in% "CR"] <- "PR"
    new[down & now %in% "PR"] <- "SD"
    new[down & now %in% "SD"] <- "PD"
    p$cats <- I(cats)
    p$values <- I(match(new, cats) - 1L)
    p$responders <- I(intersect(cats, union(as.character(p$responders), c("CR", "PR"))))
  }
  if (!is.null(spec$labels)) {
    lab <- unlist(spec$labels)
    p$labels <- I(unname(ifelse(as.character(p$cats) %in% names(lab), lab[as.character(p$cats)], as.character(p$cats))))
  }
  p
}

#' Adverse events: remove a share of patients' events of a term in some arms,
#' then relabel terms and body systems
#' @noRd
story_profile_ae <- function(ae, spec, key) {
  if (is.null(spec)) return(ae)
  terms <- as.character(ae$terms)
  subj <- as.integer(ae$subj)
  term <- as.integer(ae$term)
  keep <- rep(TRUE, length(subj))
  for (e in spec$effects) {
    code <- match(e$term, terms) - 1L
    if (is.na(code)) next
    drop <- story_num_map(e$drop)
    rows <- which(term == code)
    patients <- unique(subj[rows])
    gone <- integer(0)
    for (a in intersect(names(drop), key)) {
      mine <- patients[key[patients + 1L] %in% a]
      gone <- c(gone, story_pick_n(mine, length(mine) * drop[[a]]))
    }
    keep[rows[subj[rows] %in% gone]] <- FALSE
  }
  per_record <- c("subj", "term", "soc", "grade", "ser", "rel", "withdrawn", "day", "end")
  for (f in intersect(per_record, names(ae))) {
    if (!is.null(ae[[f]])) ae[[f]] <- I(unclass(ae[[f]])[keep])
  }
  # relabel: new term names and their body systems
  socs_old <- as.character(ae$socs)
  map <- spec$terms
  new_term <- vapply(terms, function(t) if (!is.null(map[[t]])) map[[t]][[1]] else t, character(1), USE.NAMES = FALSE)
  new_soc <- vapply(seq_along(terms), function(i) {
    t <- terms[[i]]
    if (!is.null(map[[t]])) map[[t]][[2]] else socs_old[as.integer(ae$term_soc[[i]]) + 1L]
  }, character(1))
  terms_sorted <- sort(unique(new_term))
  socs_sorted <- sort(unique(new_soc))
  rec_term <- new_term[as.integer(ae$term) + 1L]
  ae$terms <- I(terms_sorted)
  ae$socs <- I(socs_sorted)
  ae$term <- I(match(rec_term, terms_sorted) - 1L)
  ae$soc <- I(match(new_soc[match(rec_term, new_term)], socs_sorted) - 1L)
  ae$term_soc <- I(match(new_soc[match(terms_sorted, new_term)], socs_sorted) - 1L)
  ae
}

#' Measurements: a treatment effect that grows linearly to the last visit
#' (type "mult": relative change; "add": points added)
#' @noRd
story_profile_meas <- function(p, spec, key, type = c("mult", "add")) {
  type <- match.arg(type)
  eff <- story_num_map(spec$effect)
  if (!length(eff)) return(p)
  nv <- length(p$visits)
  visit <- as.integer(p$visit)
  base <- if (is.null(p$base)) -1L else as.integer(p$base)
  w <- if (nv - 1L > base) pmax(0, (visit - base) / (nv - 1L - base)) else rep(0, length(visit))
  f <- eff[key[as.integer(p$subj) + 1L]]
  f[is.na(f)] <- 0
  aval <- as.numeric(p$aval)
  new <- if (type == "mult") aval * (1 + f * w) else aval + f * w
  changed <- !is.na(aval) & f != 0 & w > 0
  chg <- as.numeric(p$chg)
  chg[changed] <- chg[changed] + (new[changed] - aval[changed])
  p$aval <- I(signif(new, 4))
  p$chg <- I(signif(chg, 4))
  if (!is.null(p$nr) && !is.null(p$lo) && !is.null(p$hi)) {
    nr <- as.integer(p$nr)
    nr[changed] <- ifelse(new[changed] < p$lo, -1L, ifelse(new[changed] > p$hi, 1L, 0L))
    p$nr <- I(nr)
  }
  p
}
