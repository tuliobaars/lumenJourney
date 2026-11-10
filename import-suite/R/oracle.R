# Checks: what the story shows (its JSON payload, extracted from each output)
# versus the source data and the study's intended meaning (the generator's
# truth object). Expectations come from the data and the study design, not from
# lumen's code, so the checks do not inherit its assumptions.
#
# Severities
#   ERROR      something failed, or the story shows numbers that differ from the data
#   WARNING    R/JS warnings; study content that is silently missing (an endpoint, a population)
#   ATTENTION  presentation or semantics worth a look (order, labels, units, comparator, limits)
#   INFO       context, not counted as a problem

severities <- function() c("ERROR", "WARNING", "ATTENTION", "INFO")

new_findings <- function() {
  data.frame(severity = character(0), code = character(0), output = character(0), message = character(0),
             detail = character(0), stringsAsFactors = FALSE)
}

collector <- function(output) {
  rows <- list()
  add <- function(severity, code, message, detail = NA_character_) {
    tmp <- function(x) gsub("lumen-upload-[0-9a-f]+", "lumen-upload-<random>", x)
    message <- tmp(message)
    detail <- tmp(detail)
    rows[[length(rows) + 1]] <<- data.frame(severity = severity, code = code, output = output, message = message,
                                            detail = if (length(detail) && !all(is.na(detail))) paste(detail[!is.na(detail)], collapse = "; ") else NA_character_,
                                            stringsAsFactors = FALSE)
    invisible(NULL)
  }
  get <- function() if (length(rows)) do.call(rbind, rows) else new_findings()
  list(add = add, get = get)
}

# ---- payload extraction ---------------------------------------------------------------------------

extract_payload_json <- function(html) {
  if (is.null(html) || !nzchar(html)) return(NULL)
  m <- regexpr("<script type=\"application/json\" id=\"lumen-story-data\">", html, fixed = TRUE)
  if (m < 0) return(NULL)
  start <- m + attr(m, "match.length")
  end <- regexpr("</script>", substr(html, start, nchar(html)), fixed = TRUE)
  if (end < 0) return(NULL)
  substr(html, start, start + end - 2)
}

parse_payload <- function(json) {
  if (is.null(json)) return(NULL)
  tryCatch(jsonlite::fromJSON(json, simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE),
           error = function(e) structure(list(error = conditionMessage(e)), class = "payload_error"))
}

read_text_file <- function(path) {
  if (!file.exists(path)) return(NULL)
  x <- readBin(path, "raw", file.size(path))
  s <- rawToChar(x)
  Encoding(s) <- "UTF-8"
  s
}

# ---- small helpers --------------------------------------------------------------------------------

norm_chr <- function(x) {
  x <- as.character(x)
  x[!is.na(x) & trimws(x) == ""] <- NA_character_
  x
}
as_int <- function(x) suppressWarnings(as.integer(unlist(x)))
as_num <- function(x) suppressWarnings(as.numeric(unlist(x)))
short_list <- function(x, n = 8) {
  x <- unique(as.character(x))
  if (length(x) > n) paste0(toString(utils::head(x, n)), ", ... (", length(x), " in total)") else toString(x)
}
quote_list <- function(x, n = 8) short_list(sprintf("'%s'", x), n)
pl <- function(n, one, many = paste0(one, "s")) paste(fmt_int(n), if (n == 1) one else many)

# how the story front end reads a time unit (inst/story/lumen-story.js, timeScale())
story_unit_reading <- function(u) {
  u <- toupper(u %||% "DAYS")
  if (grepl("YEAR", u)) "YEARS" else if (grepl("MONTH", u)) "MONTHS" else if (grepl("WEEK", u)) "WEEKS" else if (grepl("HOUR", u)) "HOURS" else "DAYS"
}

payload_list <- function(x) if (is.null(x)) list() else if (!is.null(names(x)) && "code" %in% names(x)) list(x) else x

# ---- the checks --------------------------------------------------------------------------------------

#' Check one payload against the source data and the study's truth
#' @param p parsed payload; @param gen generator output; @param cfg story configuration (story_config())
check_payload <- function(p, gen, spec, cfg, output, format) {
  C <- collector(output)
  ds <- gen$datasets
  tr <- gen$truth
  adsl <- ds$ADSL
  ids <- as.character(adsl$USUBJID)
  N <- length(ids)

  # -- participants ----------------------------------------------------------------------------------
  n_pay <- as_int(p$meta$n)
  pid <- as.character(unlist(p$subjects$id))
  if (!identical(n_pay, N) || length(pid) != N) {
    C$add("ERROR", "N-SUBJECTS", sprintf("The story has %s participants; ADSL has %s.", fmt_int(n_pay %||% length(pid)), fmt_int(N)))
  } else if (!identical(pid, ids)) {
    C$add("ERROR", "SUBJECT-IDS", sprintf("%s participant IDs differ from ADSL (order or spelling).", fmt_int(sum(pid != ids))),
          quote_list(utils::head(setdiff(pid, ids), 5)))
  }

  # -- treatment groups ------------------------------------------------------------------------------
  arms <- as.character(unlist(p$arms))
  planned <- unique(norm_chr(adsl$ARM)); planned <- planned[!is.na(planned)]
  actual <- unique(norm_chr(adsl$ACTARM)); actual <- actual[!is.na(actual)]
  expected_arms <- union(planned, actual)
  if (!setequal(arms, expected_arms)) {
    C$add("ERROR", "ARMS-SET", "Treatment groups in the story differ from ARM/ACTARM in ADSL.",
          c(if (length(setdiff(arms, expected_arms))) paste("only in the story:", quote_list(setdiff(arms, expected_arms))),
            if (length(setdiff(expected_arms, arms))) paste("only in the data:", quote_list(setdiff(expected_arms, arms)))))
  }
  arm_codes <- as_int(p$subjects$arm)
  if (length(arm_codes) == N) {
    shown <- arms[arm_codes + 1L]
    bad <- sum(shown != norm_chr(adsl$ARM), na.rm = TRUE) + sum(is.na(shown) != is.na(norm_chr(adsl$ARM)))
    if (bad) C$add("ERROR", "ARM-ASSIGNMENT", sprintf("%s participants are in a different treatment group than ARM says.", fmt_int(bad)))
  }
  design <- tr$arm_design_order[tr$arm_design_order %in% planned]
  shown_planned <- arms[arms %in% planned]
  if (length(design) > 1 && !identical(shown_planned, design)) {
    C$add("ATTENTION", "ARM-ORDER", "Treatment groups are not shown in the study's design order.",
          c(paste("story:", quote_list(shown_planned, 10)), paste("design:", quote_list(design, 10))))
  }
  ref <- p$meta$reference_arm %||% NA_character_
  if (!is.na(tr$control_label) && tr$control_label %in% planned) {
    if (!identical(ref, tr$control_label)) {
      C$add("ATTENTION", "REFERENCE-ARM", sprintf("The story compares against '%s', but the study's control arm is '%s' (%s control).",
                                                  ref, tr$control_label, tr$control_type))
    }
  } else if (length(planned) > 2 || (length(planned) == 2 && is.na(tr$control_label))) {
    C$add("ATTENTION", "REFERENCE-ARM-NOCONTROL", sprintf("The design (%s) has no control arm, but the story compares every group with '%s'.",
                                                          spec$design, ref))
  }

  # -- populations --------------------------------------------------------------------------------------
  saf <- as_int(p$subjects$saf); itt <- as_int(p$subjects$itt)
  if ("SAFFL" %in% names(adsl)) {
    exp_saf <- sum(norm_chr(adsl$SAFFL) %in% "Y")
    if (!identical(sum(saf, na.rm = TRUE), exp_saf)) {
      C$add("ERROR", "POP-SAFETY", sprintf("Safety population: story %s, SAFFL = 'Y' %s.", fmt_int(sum(saf, na.rm = TRUE)), fmt_int(exp_saf)))
    }
  } else if (tr$not_treated > 0) {
    C$add("WARNING", "POP-SAFETY-FLAG", sprintf("ADSL has no SAFFL: the story counts all %s participants as treated, including %s who never received treatment.",
                                                fmt_int(N), fmt_int(tr$not_treated)))
  }
  if ("ITTFL" %in% names(adsl)) {
    exp_itt <- sum(norm_chr(adsl$ITTFL) %in% "Y")
    if (!identical(sum(itt, na.rm = TRUE), exp_itt)) {
      C$add("ERROR", "POP-ITT", sprintf("Efficacy population: story %s, ITTFL = 'Y' %s.", fmt_int(sum(itt, na.rm = TRUE)), fmt_int(exp_itt)))
    }
  } else {
    other <- intersect(c("FASFL", "MITTFL"), names(adsl))
    if (length(other)) {
      k <- sum(norm_chr(adsl[[other[1]]]) %in% "Y")
      C$add("WARNING", "POP-ITT-FLAG", sprintf("ADSL has %s but no ITTFL: the story's efficacy population is all %s participants, while %s = 'Y' for %s.",
                                               other[1], fmt_int(N), other[1], fmt_int(k)))
    }
  }

  # -- participant characteristics ---------------------------------------------------------------------
  vars <- p$subjects$vars %||% list()
  for (v in intersect(cfg$subject_vars, names(adsl))) {
    x <- adsl[[v]]
    pv <- vars[[v]]
    num <- is.numeric(x)
    vals <- if (num) x else norm_chr(x)
    n_lv <- length(unique(vals[!is.na(vals)]))
    if (is.null(pv)) {
      if (n_lv > 0) {
        C$add("ATTENTION", "VAR-DROPPED", sprintf("%s is in ADSL (%s distinct values) but the story does not offer it (no filter, subgroup or chart).",
                                                  v, fmt_int(n_lv)), if (!num && n_lv > 60) "more than 60 distinct values")
      }
      next
    }
    if (num != identical(pv$type, "num")) {
      C$add("ATTENTION", "VAR-TYPE", sprintf("%s is %s in the data but %s in the story.", v, if (num) "numeric" else "text",
                                             if (identical(pv$type, "num")) "numeric" else "categorical"))
      next
    }
    pvals <- unlist(pv$values)
    if (length(pvals) != N) {
      C$add("ERROR", "VAR-VALUES", sprintf("%s: the story has %s values for %s participants.", v, fmt_int(length(pvals)), fmt_int(N)))
      next
    }
    if (num) {
      a <- as_num(pvals); b <- signif(as.numeric(x), 4)
      bad <- sum(xor(is.na(a), is.na(b))) + sum(abs(a - b) > 1e-6 * pmax(1, abs(b)), na.rm = TRUE)
    } else {
      decoded <- as.character(unlist(pv$levels))[as_int(pvals) + 1L]
      bad <- sum(xor(is.na(decoded), is.na(vals))) + sum(decoded != vals, na.rm = TRUE)
    }
    if (bad) C$add("ERROR", "VAR-VALUES", sprintf("%s: %s participants show a different value than in ADSL.", v, fmt_int(bad)),
                   if (!num) paste("story levels:", quote_list(unlist(pv$levels))))
    lab <- attr(x, "label", exact = TRUE)
    if (!is.null(lab) && identical(pv$label, v) && !identical(lab, v)) {
      C$add("ATTENTION", "LABELS-LOST", sprintf("%s has the label '%s' in the data, but the story shows the code '%s'.", v, lab, v))
    }
  }
  if (identical(tr$age_unit, "MONTHS") && "AGE" %in% names(vars)) {
    C$add("ATTENTION", "AGE-UNIT", "AGE is in months (AGEU = 'MONTHS'); the story shows it as 'Age' with no unit.",
          if (!tr$agegr1_present && "AGEGR1" %in% names(vars)) "the story also derives age groups <65 / >=65 from it (everyone lands in '<65')")
  } else if (!tr$agegr1_present && "AGEGR1" %in% names(vars) && tr$population %in% c("pediatric", "adolescent", "infant")) {
    C$add("ATTENTION", "AGEGR-DERIVED", "Paediatric study without AGEGR1: the story derives adult age groups (<65 / >=65), so everyone is in one group.")
  }
  if ("COUNTRY" %in% names(vars) && identical(spec$conv_country, "iso3")) {
    unknown <- setdiff(unique(norm_chr(adsl$COUNTRY)), c(cfg$js_countries, NA))
    if (length(unknown)) {
      C$add("ATTENTION", "COUNTRY-NAMES", sprintf("%s country codes have no display name or flag in the story and appear as raw codes.", fmt_int(length(unknown))),
            quote_list(sort(unknown)))
    }
  }

  # -- time to event -------------------------------------------------------------------------------------
  tte <- payload_list(p$tte)
  tte_codes <- vapply(tte, function(z) as.character(z$code), "")
  if (!is.null(ds$ADTTE)) {
    at <- as.data.frame(ds$ADTTE)
    for (cd in names(tr$tte)) {
      t <- tr$tte[[cd]]
      role <- tr$endpoints$role[match(cd, tr$endpoints$paramcd)]
      k <- match(cd, tte_codes)
      if (is.na(k)) {
        C$add("WARNING", "TTE-MISSING", sprintf("Time-to-event endpoint %s (%s) is in ADTTE but not in the story.", cd, role))
        next
      }
      pp <- tte[[k]]
      rec <- at[at$PARAMCD == cd & !is.na(at$AVAL), , drop = FALSE]
      rec <- rec[!duplicated(rec$USUBJID), , drop = FALSE]
      i <- match(ids, rec$USUBJID)
      exp_time <- round(as.numeric(rec$AVAL[i]), 2)
      exp_event <- as.integer(as.numeric(rec$CNSR[i]) == 0)
      time <- as_num(pp$time); event <- as_int(pp$event)
      if (length(time) != N || length(event) != N) {
        C$add("ERROR", "TTE-COUNTS", sprintf("%s: time/event vectors do not match the participants.", cd))
        next
      }
      if (sum(!is.na(event)) != sum(!is.na(exp_event)) || sum(event, na.rm = TRUE) != sum(exp_event, na.rm = TRUE)) {
        C$add("ERROR", "TTE-COUNTS", sprintf("%s: story %s participants / %s events; ADTTE %s / %s.", cd, fmt_int(sum(!is.na(event))),
                                             fmt_int(sum(event, na.rm = TRUE)), fmt_int(sum(!is.na(exp_event))), fmt_int(sum(exp_event, na.rm = TRUE))))
      }
      dt <- abs(time - exp_time)
      if (any(dt > 0.011, na.rm = TRUE)) {
        C$add("ERROR", "TTE-TIMES", sprintf("%s: %s times differ from AVAL.", cd, fmt_int(sum(dt > 0.011, na.rm = TRUE))))
      }
      reading <- story_unit_reading(pp$unit)
      if (!identical(reading, t$unit)) {
        C$add("ERROR", "TTE-UNIT", sprintf("%s: AVAL is in %s but the story reads it as %s (unit field '%s').", cd, t$unit, reading, pp$unit %||% "none"),
              if (!t$avalu_present) "ADTTE has no AVALU column")
      }
    }
  }
  prim <- tr$primary
  if (identical(prim$type, "tte") && length(tte_codes)) {
    if (!identical(p$meta$primary_endpoint, prim$paramcd)) {
      C$add("ATTENTION", "PRIMARY-ENDPOINT", sprintf("The story's headline time-to-event endpoint is %s; the study's primary endpoint is %s.",
                                                     p$meta$primary_endpoint %||% "none", prim$paramcd),
            if (!"OS" %in% tte_codes) "with no OS in the data, the story falls back to the first endpoint code")
    }
  } else if (!prim$type %in% c("tte", "safety") && length(tte_codes)) {
    C$add("ATTENTION", "HEADLINE-NOT-PRIMARY", sprintf("The primary endpoint is %s (%s, %s) but the story's survival headline uses %s, a %s endpoint.",
                                                       prim$paramcd, prim$type, prim$dataset, p$meta$primary_endpoint %||% tte_codes[1],
                                                       tr$endpoints$role[match(p$meta$primary_endpoint %||% tte_codes[1], tr$endpoints$paramcd)] %||% "secondary"))
  }

  # -- response ----------------------------------------------------------------------------------------
  rsp <- payload_list(p$rsp)
  rsp_codes <- vapply(rsp, function(z) as.character(z$code), "")
  for (cd in names(tr$rsp)) {
    r <- tr$rsp[[cd]]
    if (identical(r$kind, "by_visit")) next
    role <- tr$endpoints$role[match(r$key, tr$endpoints$key)]
    k <- match(cd, rsp_codes)
    if (is.na(k)) {
      why <- if (identical(r$records, "multiple")) {
        "ADRS holds one record per visit for it; the story only shows response endpoints with a single record per participant"
      } else if (identical(r$coding, "numeric_only")) {
        "AVALC is empty: the responder status is only in AVAL (1/0)"
      } else if (!is.null(r$yes) && !toupper(r$yes) %in% c("CR", "PR", "Y", "RESPONDER")) {
        sprintf("responders are coded AVALC = '%s'", r$yes)
      } else if (!is.null(r$yes) && !r$yes %in% c("CR", "PR", "Y", "RESPONDER")) {
        sprintf("responders are coded AVALC = '%s' (case differs from 'RESPONDER'/'Y')", r$yes)
      } else NA_character_
      C$add("WARNING", "RSP-MISSING", sprintf("Response endpoint %s (%s) is not in the story.", cd, role), why)
      next
    }
    pp <- rsp[[k]]
    vals <- as_int(pp$values)
    cats <- as.character(unlist(pp$cats))
    resp_set <- as.character(unlist(pp$responders))
    shown <- cats[vals + 1L] %in% resp_set
    exp <- rep(NA, N)
    exp[match(r$ids, ids)] <- r$responder
    n_s <- sum(shown & !is.na(vals)); n_e <- sum(exp, na.rm = TRUE)
    if (n_s != n_e || sum(!is.na(vals)) != sum(!is.na(exp))) {
      C$add("ERROR", "RSP-COUNTS", sprintf("%s: story %s responders of %s; data %s of %s.", cd, fmt_int(n_s), fmt_int(sum(!is.na(vals))),
                                           fmt_int(n_e), fmt_int(sum(!is.na(exp)))))
    }
  }
  if (prim$type %in% c("bin", "bor") && !is.na(prim$paramcd) && prim$paramcd %in% rsp_codes &&
      !identical(p$meta$primary_response, prim$paramcd)) {
    C$add("ATTENTION", "PRIMARY-RESPONSE", sprintf("The story's headline response endpoint is %s; the study's primary endpoint is %s.",
                                                   p$meta$primary_response %||% "none", prim$paramcd))
  }

  # -- adverse events ------------------------------------------------------------------------------------
  if (!is.null(ds$ADAE) && nrow(ds$ADAE) > 0) {
    a <- p$ae
    ae <- as.data.frame(ds$ADAE)
    keep <- ae$USUBJID %in% ids
    t <- tr$ae
    if (is.null(a) || !length(unlist(a$subj))) {
      C$add("ERROR", "AE-MISSING", sprintf("ADAE has %s records but the story shows no adverse events.", fmt_int(sum(keep))))
    } else {
      n_a <- length(unlist(a$subj))
      if (n_a != sum(keep)) C$add("ERROR", "AE-COUNT", sprintf("The story has %s adverse events; ADAE has %s.", fmt_int(n_a), fmt_int(sum(keep))))
      else {
        grade <- as_int(a$grade)
        exp_grade <- if (identical(t$grade_var, "AETOXGR")) t$grade[keep] else if (identical(t$grade_var, "AESEV")) t$severity[keep] else NULL
        exp_scale <- switch(t$grade_var, AETOXGR = "toxicity", AESEV = "severity", NA_character_)
        if (!is.na(exp_scale) && !identical(a$grade_scale, exp_scale)) {
          C$add("ERROR", "AE-SCALE", sprintf("AE intensity shown on the '%s' scale; the data has %s.", a$grade_scale %||% "none", t$grade_var))
        } else if (!is.null(exp_grade)) {
          lost <- if (length(grade) == length(exp_grade)) sum(is.na(grade) & !is.na(exp_grade)) else length(exp_grade)
          wrong <- if (length(grade) == length(exp_grade)) sum(grade != exp_grade, na.rm = TRUE) else 0
          if (lost || wrong) {
            ex <- unique(as.character(ae[[t$grade_var]]))
            C$add("ERROR", "AE-GRADE", sprintf("%s of %s AE grades are missing and %s differ from the data.", fmt_int(lost), fmt_int(length(exp_grade)), fmt_int(wrong)),
                  paste0(t$grade_var, " values: ", quote_list(utils::head(sort(ex), 6))))
          }
        }
        ser <- sum(as_int(a$ser), na.rm = TRUE)
        if (!is.null(a$ser) && ser != sum(t$serious[keep])) {
          C$add("ERROR", "AE-SERIOUS", sprintf("The story counts %s serious AEs; the data has %s.", fmt_int(ser), fmt_int(sum(t$serious[keep]))),
                paste("AESER values:", quote_list(unique(ae$AESER))))
        }
        rel <- sum(as_int(a$rel), na.rm = TRUE)
        if (!is.null(a$rel) && rel != sum(t$related[keep])) {
          C$add("ERROR", "AE-RELATED", sprintf("The story counts %s treatment-related AEs; the data has %s.", fmt_int(rel), fmt_int(sum(t$related[keep]))),
                paste("AEREL values:", quote_list(sort(unique(ae$AEREL)))))
        }
        decod <- norm_chr(ae$AEDECOD[keep])
        n_terms <- length(unique(decod[!is.na(decod)])) + any(is.na(decod))
        if (length(unlist(a$terms)) != n_terms) {
          C$add("ERROR", "AE-TERMS", sprintf("The story has %s AE terms; ADAE has %s.", fmt_int(length(unlist(a$terms))), fmt_int(n_terms)))
        }
      }
      if (t$pre_treatment > 0) {
        C$add("ATTENTION", "AE-PRETREATMENT", sprintf("%s AEs started before the first dose (TRTEMFL not 'Y'); the story counts them with the treatment-emergent AEs.",
                                                     fmt_int(t$pre_treatment)))
      }
      if (t$uncoded > 0) C$add("INFO", "AE-UNCODED", sprintf("%s AEs without AEDECOD are grouped as 'Uncoded term'.", fmt_int(t$uncoded)))
    }
  }

  # -- measurements over time -------------------------------------------------------------------------
  domains <- c(ADLB = "Lab", ADVS = "Vital sign", ADEG = "ECG", ADQS = "Questionnaire")
  all_meas <- c(payload_list(p$meas), payload_list(p$qs))
  for (dn in intersect(names(domains), names(ds))) {
    mt <- tr$meas[[dn]]
    if (is.null(mt)) next
    d <- as.data.frame(ds[[dn]])
    entries <- Filter(function(z) identical(z$domain, domains[[dn]]), all_meas)
    shown <- vapply(entries, function(z) as.character(z$code), "")
    numeric_params <- unique(d$PARAMCD[!is.na(d$AVAL)])
    endpoints <- mt$params$paramcd[mt$params$endpoint]
    for (e in setdiff(intersect(endpoints, numeric_params), shown)) {
      role <- tr$endpoints$role[match(e, tr$endpoints$paramcd)]
      C$add("WARNING", "MEAS-ENDPOINT-MISSING", sprintf("Endpoint %s (%s) is in %s but not shown in the story's over-time charts.", e, role, dn),
            sprintf("%s shows %s of %s parameters", dn, length(shown), length(numeric_params)))
    }
    hidden <- setdiff(numeric_params, shown)
    if (length(hidden) && !any(hidden %in% endpoints)) {
      C$add("ATTENTION", "MEAS-TRUNCATED", sprintf("%s: %s of %s parameters are not shown.", dn, length(hidden), length(numeric_params)),
            paste("hidden:", short_list(sort(hidden), 6)))
    }
    order_issue <- NULL; base_issue <- NULL; visit_issue <- NULL
    for (pp in entries) {
      cd <- as.character(pp$code)
      sched <- mt$visit_order
      r <- d[d$PARAMCD == cd & !is.na(d$AVAL) & d$AVISIT %in% sched & d$USUBJID %in% ids, , drop = FALSE]
      if ("DTYPE" %in% names(r)) r <- r[is.na(norm_chr(r$DTYPE)), , drop = FALSE]
      r <- r[!duplicated(paste(r$USUBJID, r$AVISIT)), , drop = FALSE]
      visits <- as.character(unlist(pp$visits))
      subj <- as_int(pp$subj); vis <- as_int(pp$visit); aval <- as_num(pp$aval)
      missing_v <- setdiff(unique(r$AVISIT), visits)
      if (length(missing_v)) visit_issue <- c(visit_issue, sprintf("%s: %s", cd, quote_list(missing_v, 4)))
      if (length(subj) != nrow(r)) {
        C$add("ERROR", "MEAS-RECORDS", sprintf("%s %s: the story has %s records; the data has %s scheduled records.", dn, cd, fmt_int(length(subj)), fmt_int(nrow(r))),
              if (length(setdiff(visits, sched))) paste("visits not in the schedule:", quote_list(setdiff(visits, sched))))
      } else if (nrow(r)) {
        key_p <- paste(ids[subj + 1L], visits[vis + 1L], sep = "\r")
        key_d <- paste(r$USUBJID, r$AVISIT, sep = "\r")
        j <- match(key_p, key_d)
        bad <- sum(is.na(j)) + sum(abs(aval - signif(as.numeric(r$AVAL[j]), 4)) > 1e-6 * pmax(1, abs(aval)), na.rm = TRUE)
        if (bad) C$add("ERROR", "MEAS-VALUES", sprintf("%s %s: %s values differ from AVAL.", dn, cd, fmt_int(bad)))
      }
      exp_order <- sched[sched %in% visits]
      if (!identical(visits[visits %in% sched], exp_order)) order_issue <- c(order_issue, cd)
      bl <- mt$baseline_label
      if (bl %in% visits) {
        b <- as_int(pp$base)
        if (!length(b) || is.na(b[1])) base_issue <- bl
        else if (visits[b[1] + 1L] != bl) C$add("ERROR", "MEAS-BASELINE", sprintf("%s %s: baseline marked at '%s' instead of '%s'.", dn, cd, visits[b[1] + 1L], bl))
      }
      unit_d <- norm_chr(r$AVALU); unit_d <- unit_d[!is.na(unit_d)][1]
      if (!is.na(unit_d %||% NA) && !identical(as.character(pp$unit %||% NA), unit_d)) {
        C$add("ERROR", "TEXT-UNIT", sprintf("%s %s: unit '%s' in the story, '%s' in the data.", dn, cd, pp$unit %||% "none", unit_d))
      }
    }
    if (length(order_issue)) {
      ex <- entries[[match(order_issue[1], shown)]]
      C$add("ATTENTION", "MEAS-VISIT-ORDER", sprintf("%s: visits are not in chronological order in %s charts.", dn, pl(length(order_issue), "parameter")),
            c(paste("story:", short_list(unlist(ex$visits), 6)), if (!"AVISITN" %in% names(d)) "the dataset has no AVISITN"))
    }
    if (!is.null(base_issue)) {
      C$add("ATTENTION", "MEAS-BASELINE", sprintf("%s: the baseline visit is named '%s', which the story does not recognise as baseline (no baseline reference in its charts).",
                                                  dn, base_issue))
    }
    if (length(visit_issue)) {
      C$add("WARNING", "MEAS-VISITS-DROPPED", sprintf("%s: scheduled visits are missing from the story.", dn), short_list(visit_issue, 4))
    }
  }

  # -- endpoints in datasets the story does not read -----------------------------------------------------
  read_by_story <- c("ADSL", "ADTTE", "ADRS", "ADAE", "ADLB", "ADVS", "ADEG", "ADQS")
  ep <- tr$endpoints[tr$endpoints$role %in% c("primary", "secondary") & !tr$endpoints$dataset %in% read_by_story, , drop = FALSE]
  for (k in seq_len(nrow(ep))) {
    C$add(if (ep$role[k] == "primary") "WARNING" else "ATTENTION", "ENDPOINT-NOT-READ",
          sprintf("%s endpoint %s (%s) is in %s, a dataset the story does not read.", tools::toTitleCase(ep$role[k]), ep$paramcd[k], ep$param[k], ep$dataset[k]))
  }
  C$get()
}

# ---- cross-output and cross-format comparisons ----------------------------------------------------------

# lock: random salt per page, compared on its own (check_lock)
volatile_meta <- function() c("generated", "mode", "shiny", "data_dir", "data_created", "build_ms", "version", "lock")

normalise_payload <- function(p) {
  if (!is.list(p)) return(NULL)
  p$meta[intersect(names(p$meta), volatile_meta())] <- NULL
  p
}

payload_parts_differ <- function(a, b) {
  a <- normalise_payload(a); b <- normalise_payload(b)
  parts <- union(names(a), names(b))
  diff <- parts[!vapply(parts, function(k) identical(a[[k]], b[[k]]), logical(1))]
  if ("meta" %in% diff) {
    m <- union(names(a$meta), names(b$meta))
    diff <- c(setdiff(diff, "meta"), paste0("meta$", m[!vapply(m, function(k) identical(a$meta[[k]], b$meta[[k]]), logical(1))]))
  }
  diff
}

check_cross_output <- function(payloads, reference) {
  C <- collector("cross-output")
  ref <- payloads[[reference]]
  for (nm in setdiff(names(payloads), reference)) {
    p <- payloads[[nm]]
    if (!is.list(p)) next
    d <- payload_parts_differ(ref, p)
    if (length(d)) C$add("ERROR", "CROSS-OUTPUT", sprintf("The %s output shows different data than the %s output.", nm, reference),
                         paste("differs in:", toString(d)))
  }
  C$get()
}

decode_var <- function(v) if (identical(v$type, "num")) as_num(v$values) else as.character(unlist(v$levels))[as_int(v$values) + 1L]

check_cross_format <- function(pa, pb, na = "sas7bdat", nb = "parquet") {
  C <- collector("cross-format")
  if (is.null(pa) || is.null(pb)) return(C$get())
  arms_a <- as.character(unlist(pa$arms)); arms_b <- as.character(unlist(pb$arms))
  if (!identical(arms_a, arms_b)) {
    C$add(if (setequal(arms_a, arms_b)) "ATTENTION" else "ERROR", "CROSS-FORMAT-ARMS",
          sprintf("Treatment groups differ between the %s and %s files.", na, nb),
          c(paste0(na, ": ", quote_list(arms_a, 10)), paste0(nb, ": ", quote_list(arms_b, 10))))
  }
  if (!identical(pa$meta$reference_arm, pb$meta$reference_arm)) {
    C$add("ATTENTION", "CROSS-FORMAT-REFERENCE", sprintf("Comparator differs: '%s' (%s) vs '%s' (%s).", pa$meta$reference_arm, na, pb$meta$reference_arm, nb))
  }
  va <- pa$subjects$vars %||% list(); vb <- pb$subjects$vars %||% list()
  if (!setequal(names(va), names(vb))) {
    C$add("ERROR", "CROSS-FORMAT-VARS", "Participant characteristics differ between formats.",
          c(paste0("only ", na, ": ", toString(setdiff(names(va), names(vb)))), paste0("only ", nb, ": ", toString(setdiff(names(vb), names(va))))))
  }
  for (v in intersect(names(va), names(vb))) {
    if (!identical(decode_var(va[[v]]), decode_var(vb[[v]]))) {
      C$add("ERROR", "CROSS-FORMAT-VALUES", sprintf("%s values differ between the %s and %s files.", v, na, nb))
    } else if (!identical(va[[v]]$levels, vb[[v]]$levels)) {
      C$add("ATTENTION", "CROSS-FORMAT-ORDER", sprintf("%s categories are ordered differently (%s vs %s).", v, na, nb),
            c(paste0(na, ": ", quote_list(unlist(va[[v]]$levels), 6)), paste0(nb, ": ", quote_list(unlist(vb[[v]]$levels), 6))))
    }
    if (!identical(va[[v]]$label, vb[[v]]$label)) {
      C$add("ATTENTION", "CROSS-FORMAT-LABEL", sprintf("%s label differs: '%s' (%s) vs '%s' (%s).", v, va[[v]]$label, na, vb[[v]]$label, nb))
    }
  }
  # the numbers the story shows, part by part: differences are format-dependent results (ERROR);
  # same numbers in a different structure (order, labels) are ATTENTION
  sa <- payload_numbers(pa); sb <- payload_numbers(pb)
  for (part in c("tte", "rsp", "ae", "meas", "qs")) {
    a <- sa[[part]]; b <- sb[[part]]
    keys <- union(names(a), names(b))
    diff <- keys[vapply(keys, function(k) !identical(a[[k]], b[[k]]), logical(1))]
    if (length(diff)) {
      C$add("ERROR", "CROSS-FORMAT-NUMBERS", sprintf("The story shows different %s results for the %s and %s files of the same study.",
                                                   c(tte = "time-to-event", rsp = "response", ae = "adverse event", meas = "lab / vital sign / ECG",
                                                     qs = "questionnaire")[[part]], na, nb),
            utils::head(sprintf("%s: %s %s vs %s %s", diff, na, vapply(diff, function(k) a[[k]] %||% "absent", ""),
                                nb, vapply(diff, function(k) b[[k]] %||% "absent", "")), 6))
    } else if (!identical(pa[[part]], pb[[part]])) {
      C$add("ATTENTION", "CROSS-FORMAT-CONTENT", sprintf("The %s part of the story is built differently from the %s and %s files (same numbers).", part, na, nb))
    }
  }
  C$get()
}

# Headline numbers of each part of a payload, as text, keyed by endpoint / parameter
payload_numbers <- function(p) {
  tte <- lapply(payload_list(p$tte), function(z) sprintf("%d participants, %d events, unit %s", sum(!is.na(as_int(z$event))),
                                                         sum(as_int(z$event), na.rm = TRUE), z$unit %||% "none"))
  names(tte) <- vapply(payload_list(p$tte), function(z) as.character(z$code), "")
  rsp <- lapply(payload_list(p$rsp), function(z) {
    v <- as_int(z$values); cats <- as.character(unlist(z$cats))
    sprintf("%d responders of %d", sum(cats[v + 1L] %in% unlist(z$responders)), sum(!is.na(v)))
  })
  names(rsp) <- vapply(payload_list(p$rsp), function(z) as.character(z$code), "")
  ae <- if (is.null(p$ae)) list() else list(
    events = as.character(length(unlist(p$ae$subj))), terms = as.character(length(unlist(p$ae$terms))),
    serious = as.character(sum(as_int(p$ae$ser), na.rm = TRUE)), related = as.character(sum(as_int(p$ae$rel), na.rm = TRUE)),
    graded = as.character(sum(!is.na(as_int(p$ae$grade)))), scale = as.character(p$ae$grade_scale %||% "none"))
  mm <- function(list) {
    out <- lapply(payload_list(list), function(z) sprintf("%d records, %d visits, mean %.4g", length(unlist(z$subj)), length(unlist(z$visits)),
                                                          mean(as_num(z$aval), na.rm = TRUE)))
    names(out) <- vapply(payload_list(list), function(z) paste(z$domain, z$code), "")
    out
  }
  list(tte = tte, rsp = rsp, ae = ae, meas = mm(p$meas), qs = mm(p$qs))
}

# Which datasets the story read from the folder (lumen's "[lumen] Story data from <dir>: ADSL, ..." message)
check_datasets_read <- function(messages, generated, extras, output = "data (html)") {
  C <- collector(output)
  line <- grep("Story data from", messages, value = TRUE)
  if (!length(line)) return(C$get())
  read <- trimws(strsplit(sub(".*: ", "", line[length(line)]), ",")[[1]])
  missed <- setdiff(generated, read)
  if (length(missed)) {
    C$add("ERROR", "DATASET-NOT-READ", sprintf("The story did not read %s although the file is in the folder.", toString(missed)))
  }
  extra <- setdiff(read, generated)
  if (length(extra)) {
    C$add("INFO", "EXTRA-DATASETS", sprintf("The story also read %s from other files in the folder (not used, but read into memory).", toString(extra)),
          if (length(extras)) paste("other files:", short_list(extras, 6)))
  }
  C$get()
}

# ---- password lock (lumen >= the version with story_data(password =)) ----------------------------------------

sha256_hex <- function(x) {
  x <- enc2utf8(x)
  if ("sha256sum" %in% getNamespaceExports("tools")) return(unname(tools::sha256sum(bytes = charToRaw(x))))   # R >= 4.5
  if (requireNamespace("digest", quietly = TRUE)) return(digest::digest(x, algo = "sha256", serialize = FALSE))
  if (requireNamespace("openssl", quietly = TRUE)) return(as.character(openssl::sha256(x)))
  NULL
}

#' The password lumen uses when none is given (its own default), or the one given to the suite.
#' feature = FALSE: this lumen has no password lock.
lock_config <- function(setting = "auto") {
  fm <- function(f) tryCatch(formals(getExportedValue("lumen", f)), error = function(e) NULL)
  has <- function(f) "password" %in% names(fm(f))
  val <- function(f) {
    if (!has(f)) return(NULL)
    v <- tryCatch(eval(fm(f)$password, envir = new.env(parent = asNamespace("lumen"))), error = function(e) NULL)
    if (is.character(v) && length(v) == 1 && !is.na(v)) v else NULL
  }
  feature <- has("story_data") || has("run_story")
  setting <- setting %||% "auto"
  if (identical(setting, "none")) return(list(feature = feature, story = NULL, app = NULL, source = "none (--password=none)"))
  if (!identical(setting, "auto")) return(list(feature = feature, story = setting, app = setting, source = "--password"))
  story <- val("story_data")
  src <- "lumen's default (story_data() / run_story() argument `password`)"
  if (feature && is.null(story)) {   # e.g. password = NULL with the default read elsewhere: the Quarto template's parameter
    qmd <- tryCatch(readLines(system.file("quarto", "lumen-story.qmd", package = "lumen"), warn = FALSE), error = function(e) character(0))
    m <- regmatches(qmd, regexec("^\\s*password:\\s*\"([^\"]*)\"", qmd))
    m <- Filter(length, m)
    if (length(m)) {
      story <- m[[1]][2]
      src <- "the default of lumen's Quarto template (params: password)"
    }
  }
  list(feature = feature, story = story, app = val("run_story") %||% story,
       source = if (feature) src else "none (this lumen has no password lock)")
}

lock_note <- function(lc) {
  if (!isTRUE(lc$feature)) return("not in this version of lumen")
  pw <- lc$story %||% lc$app
  if (is.null(pw) || !nzchar(pw)) return("in lumen, but no password is set by default: pages are not locked")
  sprintf("locked pages are opened with %s; a wrong password is tried first and must be refused", lc$source)
}

#' The lock of one output's story data. Shiny pages (lock$server) hold a stand-in: the real study must
#' not be in them (checked against the generated participant IDs).
check_lock <- function(p, output, lc, real_ids = character(0), page_text = NULL) {
  C <- collector(output)
  if (!is.list(p)) return(C$get())
  lk <- p$meta$lock
  pw <- if (startsWith(output, "shiny")) lc$app %||% lc$story else lc$story
  if (is.null(lk)) {
    if (isTRUE(lc$feature) && nzchar(pw %||% "")) {
      C$add("WARNING", "LOCK-MISSING", sprintf("The %s output is not locked although a password is set.", output))
    }
    return(C$get())
  }
  if (isTRUE(lk$server)) {
    txt <- page_text %||% as.character(jsonlite::toJSON(p, auto_unbox = TRUE))
    ids <- utils::head(unique(real_ids[nzchar(real_ids)]), 200)
    hit <- ids[vapply(ids, function(i) grepl(i, txt, fixed = TRUE), logical(1))]
    if (length(hit)) {
      C$add("ERROR", "LOCK-LEAK", sprintf("The locked page (%s) contains the study's data (%d participant IDs) before the password is entered.", output, length(hit)),
            paste("e.g.", toString(utils::head(hit, 3))))
    }
  } else if (!is.null(lk$hash)) {
    if (is.null(pw) || !nzchar(pw)) {
      C$add("HARNESS", "LOCK-NO-PASSWORD", sprintf("The %s output is locked but the suite does not know the password (--password=).", output))
    } else {
      h <- sha256_hex(paste0(lk$salt %||% "", ":", pw))
      if (is.null(h)) C$add("HARNESS", "LOCK-NO-SHA256", "No SHA-256 available (R >= 4.5, or the digest / openssl package) to check the lock.")
      else if (!identical(h, lk$hash)) C$add("ERROR", "LOCK-PASSWORD", sprintf("The %s output is locked with another password than %s.", output, lc$source))
    }
    if (output == "html") C$add("INFO", "LOCK-COURTESY", "HTML and Quarto locks are a courtesy: the study data are in the file and readable without the password (by design).")
  } else {
    C$add("WARNING", "LOCK-UNKNOWN", sprintf("The %s output has a lock the suite does not recognise.", output), substr(as.character(jsonlite::toJSON(lk, auto_unbox = TRUE)), 1, 200))
  }
  C$get()
}

#' What the browser saw of a lock (see browser/run.js)
lock_browser_findings <- function(lk, output) {
  C <- collector(output)
  if (is.null(lk) || !isTRUE(lk$locked)) return(C$get())
  if (identical(lk$wrong, "opened")) {
    C$add("ERROR", "LOCK-WRONG-ACCEPTED", sprintf("The locked page (%s) opened with a wrong password.", output))
  } else if (is.null(lk$message) || grepl("^no password given", lk$message %||% "")) {
    C$add("HARNESS", "LOCK-NO-PASSWORD", sprintf("The page (%s) is locked and the suite has no password for it: the page was not checked past the lock.", output))
  } else if (!isTRUE(lk$unlocked)) {
    C$add("ERROR", "LOCK-UNLOCK", sprintf("The locked page (%s) did not open with the password.", output), lk$message)
  } else if (!is.null(lk$wrong) && !startsWith(lk$wrong, "refused")) {
    C$add("WARNING", "LOCK-WRONG-SILENT", sprintf("A wrong password on the page (%s) got no visible answer.", output), lk$wrong)
  }
  C$get()
}

