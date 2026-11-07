#' Lumen options
#'
#' All settings are regular R options. Set them before building the app (or
#' pass the equivalent arguments to [run_app()] / [load_lumen_data()]).
#'
#' @section Data source:
#' \describe{
#'   \item{`lumen.data_source`}{`"bundled"` (default), `"synthetic"` or
#'     `"parquet"`. See [ingest_adam()].}
#'   \item{`lumen.synthetic`}{Settings for the `"synthetic"` source:
#'     `list(N = 400, seed = 2025, args = list())`. `N` is the number of
#'     subjects; change `seed` for a new draw (`NA` draws a random seed once per
#'     session); `args` holds extra arguments per dataset for the
#'     `random.cdisc.data::rad*()` generators, e.g.
#'     `list(ADAE = list(max_n_aes = 5))`.}
#'   \item{`lumen.parquet_dir`}{Folder read by the `"parquet"` source
#'     (default `"cache"`).}
#' }
#'
#' @section Caching:
#' \describe{
#'   \item{`lumen.use_cache`}{Use the session memory and disk caches
#'     (default `TRUE`).}
#'   \item{`lumen.refresh_cache`}{Force re-ingestion and re-processing
#'     (default `FALSE`).}
#'   \item{`lumen.cache_global`}{Copy every dataset (`ADSL`, `ADAE`, ...) into
#'     the Global Environment for easy console access (default `FALSE`;
#'     [run_app()] turns it on).}
#'   \item{`lumen.cache_dir`}{Folder of the disk cache (default
#'     `tools::R_user_dir("lumen", "cache")`).}
#' }
#'
#' @section Study story:
#' Defaults for [story_data()] (and so for [export_story_html()],
#' [run_story()] and [story_quarto()]):
#' \describe{
#'   \item{`lumen.story_title`, `lumen.story_subtitle`}{Headline and
#'     sub-headline (default: built from the study ID).}
#'   \item{`lumen.story_notes`}{Study team commentary, a named list such as
#'     `list(efficacy = "...", safety = "...")`.}
#'   \item{`lumen.story_reference_arm`}{Comparator arm (default: the arm named
#'     like placebo/control, else the last arm).}
#'   \item{`lumen.story_primary_endpoint`, `lumen.story_primary_response`}{
#'     Headline endpoints (default `"OS"` and `"BESRSPI"`).}
#'   \item{`lumen.story_params`}{`PARAMCD` values shown in the over-time
#'     charts (default: the first 12 of each dataset).}
#'   \item{`lumen.story_setup`}{Study setup: disease area, patients, treatment
#'     groups, countries, effects, names ([story_setup()]; default
#'     `story_setup()`).}
#'   \item{`lumen.story_theme`}{`"dark"` (default), `"light"` or `"auto"`.}
#'   \item{`lumen.story_password`}{Password readers enter to open the story
#'     (default `"health"`; `""` for none). See [story_data()] and
#'     [run_story()].}
#'   \item{`lumen.teal_url`}{Link to the full teal app, shown in the story's
#'     footer.}
#' }
#'
#' @examples
#' \dontrun{
#' options(lumen.data_source = "synthetic", lumen.synthetic = list(N = 200, seed = 7))
#' run_app()
#' options(lumen.story_title = "Drug X in advanced disease")
#' export_story_html("study.html")
#' }
#' @name lumen_options
NULL

lumen_cache_dir_default <- function() {
  getOption("lumen.cache_dir", tools::R_user_dir("lumen", which = "cache"))
}
