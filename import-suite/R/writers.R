# Writers: the generated (canonical) datasets -> a delivery folder of
# .sas7bdat or .parquet files, following the study's conventions:
#   * file naming (adsl.ext, ADSL.ext / ADSL.EXT, adsl_adam.ext)
#   * SAS habits: no factors (a SAS dataset cannot hold them), character missing = blank
#   * parquet habits: blanks or NA, optional factor columns (R pipelines)
#   * other files found in real deliveries (format catalogs, define.xml, SDTM, old versions, office files)

suite_formats <- function() c("sas7bdat", "parquet")

write_study_files <- function(datasets, dir, format = c("sas7bdat", "parquet"), spec, truth) {
  format <- match.arg(format)
  cv <- as.list(spec)[grep("^conv_", names(spec))]
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  upper_ext <- (seed_from(spec$study_id, format) %% 2L) == 0L
  harness_notes <- character(0)
  manifest <- list()
  for (nm in names(datasets)) {
    d <- prepare_for_format(datasets[[nm]], format, cv, nm, truth)
    fname <- dataset_file_name(nm, format, cv$conv_file_case, upper_ext)
    path <- file.path(dir, fname)
    t0 <- Sys.time()
    res <- capture_conditions(write_one(d, path, format))
    if (!is.null(res$error)) stop(sprintf("Could not write %s: %s", fname, res$error), call. = FALSE)
    harness_notes <- c(harness_notes, res$warnings)
    manifest[[nm]] <- data.frame(dataset = nm, file = fname, rows = nrow(d), cols = ncol(d), bytes = file.size(path),
                                 seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")), stringsAsFactors = FALSE)
  }
  extras <- write_folder_extras(dir, format, cv$conv_folder_extras, datasets, upper_ext)
  list(
    manifest = do.call(rbind, manifest),
    extras = extras,
    harness_notes = unique(harness_notes),
    dir = dir
  )
}

dataset_file_name <- function(name, format, case, upper_ext = FALSE) {
  ext <- format
  switch(case,
    upper = paste0(toupper(name), ".", if (upper_ext) toupper(ext) else ext),
    adam_suffix = paste0(tolower(name), "_adam.", ext),
    paste0(tolower(name), ".", ext)
  )
}

write_one <- function(d, path, format) {
  if (format == "sas7bdat") {
    need_pkgs("haven", "writing sas7bdat files")
    haven::write_sas(d, path)
  } else {
    need_pkgs("arrow", "writing parquet files")
    arrow::write_parquet(d, path)
  }
  invisible(path)
}

# Character columns that hold identifiers or free text (never factors)
free_text_cols <- function() {
  c("STUDYID", "USUBJID", "SUBJID", "SITEID", "AETERM", "AELLT", "CMTRT", "MHTERM", "MHSTDTC", "DVTERM", "AVALC", "PCTPT",
    "EVNTDESC", "CNSDTDSC")
}

prepare_for_format <- function(d, format, cv, name, truth) {
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  keep_label <- function(x, old) {
    lab <- attr(old, "label", exact = TRUE)
    if (!is.null(lab)) attr(x, "label") <- lab
    x
  }
  for (v in names(d)) {
    x <- d[[v]]
    if (is.factor(x)) d[[v]] <- keep_label(as.character(x), x)
    if (is.logical(x)) d[[v]] <- keep_label(ifelse(is.na(x), NA_character_, ifelse(x, "Y", "N")), x)
  }
  chr <- names(d)[vapply(d, is.character, logical(1))]
  if (format == "sas7bdat") {
    # SAS has no missing value for characters: blanks
    for (v in chr) { x <- d[[v]]; x[is.na(x)] <- ""; d[[v]] <- keep_label(x, d[[v]]) }
    return(d)
  }
  if (identical(cv$conv_char_missing, "blank")) {
    for (v in chr) { x <- d[[v]]; x[is.na(x)] <- ""; d[[v]] <- keep_label(x, d[[v]]) }
  }
  if (identical(cv$conv_factor_columns, "factor")) {
    arm_levels <- unique(c(truth$arm_design_order, "Not Treated"))
    for (v in setdiff(chr, free_text_cols())) {
      x <- d[[v]]
      lv <- if (v %in% c("ARM", "ACTARM", "TRT01P", "TRT01A", "TRTA", "PARCAT2")) {
        c(intersect(arm_levels, unique(x)), sort(setdiff(unique(x[!is.na(x)]), arm_levels)))
      } else {
        u <- unique(x[!is.na(x)])
        if (length(u) > 200) next
        sort(u)
      }
      d[[v]] <- keep_label(factor(x, levels = lv), x)
    }
  }
  d
}

write_folder_extras <- function(dir, format, style, datasets, upper_ext) {
  files <- character(0)
  put_text <- function(name, text) {
    writeLines(text, file.path(dir, name))
    files <<- c(files, name)
  }
  put_bytes <- function(name, n = 2048L) {
    writeBin(as.raw(sample(0:255, n, replace = TRUE)), file.path(dir, name))
    files <<- c(files, name)
  }
  small <- function(d, n = 10) utils::head(as.data.frame(d), n)
  switch(style,
    sas_ecosystem = {
      put_text("define.xml", c('<?xml version="1.0" encoding="UTF-8"?>', '<ODM FileType="Snapshot"><Study OID="S"/></ODM>'))
      if (format == "sas7bdat") {
        put_bytes("formats.sas7bcat")
        put_text("adsl.log", c("NOTE: The data set ADAM.ADSL has 100 observations.", "NOTE: DATA statement used (Total process time):"))
        put_text("adam_programs.sas", "data adam.adsl; set sdtm.dm; run;")
      } else {
        put_text("_SUCCESS", character(0))
        put_text(".adsl.parquet.crc", "crc")
      }
    },
    sdtm_alongside = {
      dm <- small(datasets$ADSL)[, intersect(c("STUDYID", "USUBJID", "AGE", "SEX", "RACE", "COUNTRY"), names(datasets$ADSL))]
      write_one(prepare_for_format(dm, format, list(), "DM", list()), file.path(dir, paste0("dm.", format)), format)
      files <- c(files, paste0("dm.", format))
      if (!is.null(datasets$ADAE) && nrow(datasets$ADAE)) {
        ae <- small(datasets$ADAE)[, intersect(c("STUDYID", "USUBJID", "AETERM", "AEDECOD"), names(datasets$ADAE))]
        write_one(prepare_for_format(ae, format, list(), "AE", list()), file.path(dir, paste0("ae.", format)), format)
        files <- c(files, paste0("ae.", format))
      }
    },
    old_versions = {
      old <- datasets$ADSL[seq_len(max(1, floor(nrow(datasets$ADSL) * 0.9))), , drop = FALSE]
      nm <- paste0("adsl_v1.", format)
      write_one(prepare_for_format(old, format, list(), "ADSL", list()), file.path(dir, nm), format)
      files <- c(files, nm)
      if (!is.null(datasets$ADAE) && nrow(datasets$ADAE)) {
        nm <- paste0("adae_old.", format)
        write_one(prepare_for_format(small(datasets$ADAE, 50), format, list(), "ADAE", list()), file.path(dir, nm), format)
        files <- c(files, nm)
      }
    },
    office_files = {
      put_bytes("Study summary.docx")
      put_bytes("~$tracker.xlsx", 165L)
      put_bytes(".DS_Store", 6148L)
      put_text("Thumbs.db", "")
    },
    NULL
  )
  files
}
