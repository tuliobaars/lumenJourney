# Study story: disease areas and the study setup.
#
# The synthetic random.cdisc.data study has generic labels ("A: Drug X",
# strata "A"/"B"/"C", ...) and no real treatment effect. A disease-area
# profile (inst/story/profiles.json) turns it into a fictitious but realistic
# study, *for the story only* (the teal app keeps the original data).
#
# The study engine runs in the browser (inst/story/lumen-story.js: simulated
# patients + study designs), so the Shiny app, the Quarto document and the
# HTML file offer the same "Study setup" and rebuild a study in a fraction of
# a second. R records the setup (story_setup()) in the payload; the page
# builds the study from it. Real data are never relabelled.

#' Disease areas of the study story
#'
#' The synthetic data have generic labels ("A: Drug X", "B: Placebo") and no
#' real treatment effect. A disease area turns them into a fictitious but
#' realistic study, for the study story only (the teal app keeps the original
#' data):
#' * **design**: the patients are randomised into the study's own treatment
#'   groups (two to four, with the study's allocation ratio, stratified by
#'   `STRATA1`), the trial size and duration fit the disease;
#' * **population**: age, sex, race and ethnicity that fit the disease and the
#'   countries;
#' * **countries**: at least one country per 10 patients (up to the pool of
#'   countries), starting with the countries typical of the disease area;
#' * **labels**: study name, treatments, stratification factors, biomarkers,
#'   endpoints, response criteria, questionnaires and adverse event terms;
#' * **rates**: realistic event rates, placebo response rates and reasons for
#'   leaving the study;
#' * **showcase effects**: benefits, differences that are not clear, and harms
#'   between the treatments and placebo.
#'
#' The story states that the study is fictitious and lists the effects that
#' were added. Choose the area and the design with [story_setup()], or in the
#' story itself (button "Study setup", in every output).
#'
#' @return A data.frame with one row per disease area: `area` (the name to use
#'   in [story_setup()]), `label`, `study`, `disease`, `phase`, `drug`,
#'   `patients` (default number), `arms` (default number of treatment groups)
#'   and `allocation`.
#' @seealso [story_setup()], [story_data()]
#' @examples
#' story_profiles()
#' @export
story_profiles <- function() {
  p <- story_profile_specs()$profiles
  field <- function(f) vapply(p, function(x) as.character(x[[f]]), character(1), USE.NAMES = FALSE)
  data.frame(
    area = names(p), label = field("area"), study = field("title"), disease = field("disease"),
    phase = field("phase"), drug = field("drug"),
    patients = vapply(p, function(x) as.integer(x$patients), integer(1), USE.NAMES = FALSE),
    arms = vapply(p, function(x) as.integer(x$default_arms), integer(1), USE.NAMES = FALSE),
    allocation = field("allocation"), stringsAsFactors = FALSE
  )
}

#' Study setup of the study story
#'
#' The options of the story's "Study setup" panel, so that a story can be
#' created with them from R ([export_story_html()], [run_story()],
#' [story_quarto()]). Readers can change them in the story itself: the study
#' is rebuilt in their browser in a fraction of a second, the same way in the
#' Shiny app, the Quarto document and the HTML file.
#'
#' @param area Disease area (see [story_profiles()]), `"none"` for the generic
#'   synthetic labels, or `"auto"`: `"oncology"` for synthetic data, `"none"`
#'   for real data. Real study data are never relabelled.
#' @param patients Number of patients, from 20 to 1500. With `simulate = TRUE`
#'   the number of simulated patients. With synthetic data (bundled or
#'   generated), up to the number in the data is a random subset of them and
#'   more are simulated; real study data are never padded (at most all their
#'   patients).
#'   `NULL` uses the area's default (e.g. 386).
#' @param arms Number of treatment groups, placebo included: 2, 3 or 4. `NULL`
#'   uses the area's study design.
#' @param allocation `"design"` (the study's ratio, e.g. 2:1), `"equal"` or
#'   `"2:1"` (twice as many patients on each treatment as on placebo).
#' @param countries `"auto"` (at least one country per 10 patients) or a
#'   number.
#' @param effect Treatment effects: `"designed"`, `"stronger"`, `"weaker"` or
#'   `"none"` (the treatments do not differ, apart from chance).
#' @param seed Random seed: the same seed always gives the same study.
#' @param drug,study_name Optional names replacing the area's drug and study
#'   name.
#' @param simulate Use simulated patients (generated in the browser) instead of
#'   the data? Makes the HTML file small and the story independent of R data.
#' @return A list (class `lumen_story_setup`).
#' @seealso [story_profiles()], [export_story_html()]
#' @examples
#' story_setup("cardiology", patients = 612, arms = 4, simulate = TRUE)
#' @export
story_setup <- function(area = "auto", patients = NULL, arms = NULL,
                        allocation = c("design", "equal", "2:1"), countries = "auto",
                        effect = c("designed", "stronger", "weaker", "none"),
                        seed = 20250101L, drug = NULL, study_name = NULL, simulate = FALSE) {
  areas <- c("auto", "none", names(story_profile_specs()$profiles))
  if (length(area) != 1 || !area %in% areas) {
    stop("[lumen] Unknown disease area '", toString(area), "'. Use one of: ", toString(areas), call. = FALSE)
  }
  whole <- function(x, name, lo, hi) {
    if (is.null(x)) return(NULL)
    if (length(x) != 1 || is.na(suppressWarnings(as.numeric(x))) || as.numeric(x) < lo || as.numeric(x) > hi) {
      stop(sprintf("[lumen] %s must be a number between %s and %s.", name, lo, hi), call. = FALSE)
    }
    as.integer(round(as.numeric(x)))
  }
  if (!identical(countries, "auto")) countries <- whole(countries, "countries", 1, 200)
  setup <- list(
    area = area,
    source = if (isTRUE(simulate)) "simulated",
    patients = whole(patients, "patients", 20, 1500),
    arms = whole(arms, "arms", 2, 4),
    allocation = match.arg(allocation),
    countries = countries,
    effect = match.arg(effect),
    seed = whole(seed, "seed", 0, .Machine$integer.max),
    drug = story_or(drug, NULL),
    study_name = story_or(study_name, NULL)
  )
  structure(Filter(Negate(is.null), setup), class = "lumen_story_setup")
}

#' @export
print.lumen_story_setup <- function(x, ...) {
  cat("<lumen story setup>", paste0(names(x), " = ", vapply(x, format, ""), collapse = ", "), "\n")
  invisible(x)
}

#' @noRd
story_profile_specs <- function() {
  jsonlite::read_json(system.file("story", "profiles.json", package = "lumen", mustWork = TRUE), simplifyVector = FALSE)
}
