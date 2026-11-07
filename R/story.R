# Study story: one front end (inst/story/), three outputs.
#
#   export_story_html()  a single self-contained .html file (no server, no CDN)
#   run_story()          a Shiny app (adds: generate a new synthetic study live)
#   story_quarto()       a Quarto document (.qmd) rendering to self-contained HTML
#
# All three embed the same HTML fragment from story_html(): the front end
# (CSS + JavaScript, no external dependencies) and the JSON payload from
# story_data().

#' The study story as HTML
#'
#' Assembles the story: the front end (CSS and JavaScript shipped in
#' `inst/story/`, no external dependencies) plus the data payload. Used by
#' every output: [export_story_html()], [run_story()] and [story_quarto()].
#'
#' @param data Payload from [story_data()].
#' @param standalone Return a complete HTML document (`TRUE`) or a fragment
#'   to embed in another page (`FALSE`)?
#' @param mode Where the story runs: `"html"`, `"shiny"` or `"quarto"`.
#' @return An `html` character string ([htmltools::HTML()]).
#' @examples
#' \donttest{
#' html <- story_html(story_data(source = "bundled"))
#' nchar(html)
#' }
#' @export
story_html <- function(data = story_data(), standalone = TRUE, mode = c("html", "shiny", "quarto")) {
  mode <- match.arg(mode)
  data$meta$mode <- mode
  theme <- story_or(data$meta$theme, "dark")
  # initial theme in the markup, so the page does not flash before the script runs
  theme_attr <- if (theme %in% c("dark", "light")) paste0(" data-theme=\"", theme, "\"") else ""
  # every "<" escaped, so no host (browser, pandoc, Quarto) can read markup in the data
  json <- gsub("<", "\\u003c", as.character(story_json(data)), fixed = TRUE)
  fragment <- paste0(
    "<div class=\"lumen-story\" id=\"lumen-story\" data-mode=\"", mode, "\"", theme_attr, ">",
    "<noscript><p style=\"padding:40px;font:16px system-ui\">This study story needs JavaScript.</p></noscript>",
    "</div>\n",
    "<style id=\"lumen-story-css\">\n", story_asset("lumen-story.css"), "\n</style>\n",
    "<script type=\"application/json\" id=\"lumen-story-data\">", json, "</script>\n",
    "<script id=\"lumen-story-js\">\n", story_asset("lumen-story.js"), "\n</script>\n"
  )
  if (isTRUE(standalone)) {
    fragment <- paste0(
      "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n",
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n",
      "<meta name=\"color-scheme\" content=\"light dark\">\n",
      "<title>", htmltools::htmlEscape(story_page_title(data)), "</title>\n",
      "</head>\n<body class=\"ls-host", if (identical(theme, "dark")) " ls-host-dark", "\">\n", fragment, "</body>\n</html>\n"
    )
  }
  htmltools::HTML(fragment)
}

#' Export the study story as a single HTML file
#'
#' Writes one self-contained `.html` file: data, styles and code inline, no
#' server and no internet connection needed. Share it by e-mail, on an
#' intranet or in a document system; it opens in any modern browser.
#'
#' @inheritParams load_lumen_data
#' @param file Output file.
#' @param data Payload from [story_data()]; by default built from `source`,
#'   `synthetic` and `parquet_dir`.
#' @param open Open the file in the browser afterwards?
#' @param ... Further arguments to [story_data()] (e.g. `title`, `notes`).
#' @return Invisibly, the path of the written file.
#' @seealso [run_story()], [story_quarto()]
#' @examples
#' \donttest{
#' f <- export_story_html(file.path(tempdir(), "study.html"), open = FALSE)
#' file.size(f)
#' }
#' @export
export_story_html <- function(file = "lumen-story.html",
                              source = getOption("lumen.data_source", "bundled"),
                              synthetic = getOption("lumen.synthetic", list()),
                              parquet_dir = getOption("lumen.parquet_dir", "cache"),
                              data = NULL,
                              open = interactive(),
                              ...) {
  if (is.null(data)) data <- story_data(source = source, synthetic = synthetic, parquet_dir = parquet_dir, ...)
  html <- story_html(data, standalone = TRUE, mode = "html")
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  writeBin(charToRaw(enc2utf8(as.character(html))), file)
  message(sprintf("[lumen] Study story written to %s (%.1f MB)", file, file.size(file) / 1024^2))
  if (isTRUE(open)) utils::browseURL(normalizePath(file))
  invisible(file)
}

#' Run the study story as a Shiny app
#'
#' The story as a Shiny app. Compared with the HTML file it adds a "Study
#' data" panel: pick the therapeutic area of the fictitious study
#' ([story_profiles()]), switch to the bundled data or generate a brand-new
#' synthetic study (number of patients, seed) live; the page re-animates with
#' the new data. Every view can still be saved as a standalone HTML file from
#' the page.
#'
#' For security, browsers can only request the sources listed in `allow`;
#' the parquet folder is fixed when the app is launched.
#'
#' @inheritParams load_lumen_data
#' @param allow Data sources the page may switch to: any of `"bundled"`,
#'   `"synthetic"` (and `"parquet"`, the folder given at launch). Use
#'   `character(0)` to hide the panel.
#' @param max_n Largest synthetic study the page may request.
#' @param ... Further arguments to [story_data()] (e.g. `title`, `notes`).
#' @return A `shiny.appobj`; it starts when printed (like [run_app()]).
#' @examples
#' \dontrun{
#' run_story()
#' run_story(source = "synthetic", synthetic = list(N = 600, seed = 11))
#' run_story(source = "parquet", parquet_dir = "path/to/adam", allow = "parquet")
#' }
#' @export
run_story <- function(source = getOption("lumen.data_source", "bundled"),
                      synthetic = getOption("lumen.synthetic", list()),
                      parquet_dir = getOption("lumen.parquet_dir", "cache"),
                      allow = c("bundled", "synthetic"),
                      max_n = 1500L,
                      ...) {
  allow <- intersect(allow, lumen_data_sources())
  story_args <- list(...)
  launch <- lumen_source_config(source, synthetic, parquet_dir)

  build <- function(lumen, profile = NULL) {
    args <- story_args
    if (!is.null(profile)) args$profile <- profile
    data <- do.call(story_data, c(list(lumen = lumen), args))
    data$meta$mode <- "shiny"
    data$meta$shiny <- list(allow = I(allow), max_n = max_n, profiles = story_profiles()[c("profile", "area", "study", "disease")])
    data
  }

  ui <- function(req) {
    lumen <- load_lumen_data(launch$source, launch$synthetic, launch$parquet_dir, cache_global = FALSE)
    story_shiny_ui(build(lumen))
  }

  server <- function(input, output, session) {
    shiny::observeEvent(input$lumen_story_request, {
      request <- input$lumen_story_request
      reply <- tryCatch(
        {
          config <- story_request_config(request, launch, allow, max_n)
          lumen <- load_lumen_data(
            config$source, config$synthetic, config$parquet_dir,
            cache_global = FALSE,
            cache_dir = file.path(lumen_cache_dir_default(), "story"),
            memory_env = story_memory
          )
          profile <- story_request_profile(request$profile)
          list(ok = TRUE, nonce = request$nonce, json = as.character(story_json(build(lumen, profile))))
        },
        error = function(e) list(ok = FALSE, nonce = request$nonce, message = conditionMessage(e))
      )
      session$sendCustomMessage("lumen-story-data", reply)
    })
  }

  shiny::shinyApp(ui, server)
}

#' Create (and optionally render) the study story Quarto document
#'
#' Copies the story template `lumen-story.qmd` into `dir`. Edit its YAML
#' parameters (data source, title) and add your own commentary as `notes`,
#' then render it with Quarto: the result is a self-contained HTML file.
#' Inside the document the story is inserted with [story_quarto_block()].
#'
#' @param dir Folder receiving the `.qmd` file.
#' @param file File name.
#' @param overwrite Overwrite an existing file?
#' @param render Render it right away (needs the 'quarto' R package and the
#'   Quarto command-line tool)?
#' @param params Named list of parameters passed to the render, e.g.
#'   `list(source = "synthetic", N = 300, seed = 4)`.
#' @param data Payload from [story_data()].
#' @return `story_quarto()`: invisibly, the path of the `.qmd` file (or of the
#'   rendered HTML when `render = TRUE`). `story_quarto_block()`: the story as
#'   a raw HTML block (`knit_asis`) for a Quarto or R Markdown chunk.
#' @examples
#' \donttest{
#' qmd <- story_quarto(tempdir(), overwrite = TRUE)
#' readLines(qmd, n = 5)
#' }
#' @export
story_quarto <- function(dir = ".", file = "lumen-story.qmd", overwrite = FALSE,
                         render = FALSE, params = list()) {
  template <- system.file("quarto", "lumen-story.qmd", package = "lumen", mustWork = TRUE)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  dest <- file.path(dir, file)
  if (file.exists(dest) && !isTRUE(overwrite)) {
    stop("[lumen] ", dest, " already exists (use overwrite = TRUE).", call. = FALSE)
  }
  file.copy(template, dest, overwrite = TRUE)
  if (!isTRUE(render)) return(invisible(dest))
  if (!requireNamespace("quarto", quietly = TRUE)) {
    stop("[lumen] Rendering needs the 'quarto' R package (and the Quarto CLI): install.packages(\"quarto\")",
         call. = FALSE)
  }
  quarto::quarto_render(dest, execute_params = if (length(params)) params)
  invisible(sub("\\.qmd$", ".html", dest))
}

#' @rdname story_quarto
#' @export
story_quarto_block <- function(data = story_data()) {
  html <- story_html(data, standalone = FALSE, mode = "quarto")
  knitr::asis_output(paste0("\n\n```{=html}\n", html, "\n```\n\n"))
}

# ---- Internal ----------------------------------------------------------------

# Session memory cache for data requested from the story page (kept apart from
# the teal app's cache so switching data in the story does not evict it).
story_memory <- new.env(parent = emptyenv())

#' Shiny page: the story fragment plus the Shiny bridge (no Bootstrap)
#' @noRd
story_shiny_ui <- function(data) {
  htmltools::tagList(
    htmltools::tags$head(
      htmltools::tags$title(story_page_title(data)),
      htmltools::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      htmltools::tags$meta(name = "color-scheme", content = "light dark")
    ),
    story_html(data, standalone = FALSE, mode = "shiny"),
    htmltools::tags$script(htmltools::HTML(story_asset("lumen-story-shiny.js")))
  )
}

#' @noRd
story_asset <- function(name) {
  path <- system.file("story", name, package = "lumen", mustWork = TRUE)
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

#' @noRd
story_page_title <- function(data) {
  meta <- data$meta
  paste0(story_or(meta$title, paste(story_or(meta$study_id, "Study"), "study")), " \u00b7 Lumen")
}

#' Validate the study profile requested by the story page (NULL: keep the default)
#' @noRd
story_request_profile <- function(profile) {
  if (is.null(profile) || identical(profile, "")) return(NULL)
  profile <- as.character(profile)
  if (length(profile) != 1 || !profile %in% c("auto", "none", story_profiles()$profile)) {
    stop("[lumen] Unknown study profile.", call. = FALSE)
  }
  profile
}

#' Validate a data request sent from the story page
#' @noRd
story_request_config <- function(request, launch, allow, max_n = 1500L) {
  src <- as.character(story_or(request$source, ""))
  if (length(src) != 1 || !src %in% allow) {
    stop("[lumen] This data source is not available here.", call. = FALSE)
  }
  if (src == "synthetic") {
    N <- suppressWarnings(as.integer(request$N))
    seed <- suppressWarnings(as.integer(request$seed))
    if (length(N) != 1 || is.na(N) || N < 20 || N > max_n) {
      stop(sprintf("[lumen] Number of patients must be between 20 and %d.", max_n), call. = FALSE)
    }
    if (length(seed) != 1 || is.na(seed)) stop("[lumen] The seed must be a whole number.", call. = FALSE)
    return(lumen_source_config("synthetic", list(N = N, seed = seed)))
  }
  if (src == "parquet") {
    return(lumen_source_config("parquet", parquet_dir = story_or(launch$parquet_dir, "cache")))
  }
  lumen_source_config("bundled")
}
