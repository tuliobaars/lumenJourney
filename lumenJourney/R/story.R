# Study story: one front end (inst/story/), three outputs.
#
#   export_story_html()  a single self-contained .html file (no server, no CDN)
#   run_story()          a Shiny app (adds: upload or load your own ADaM files)
#   story_quarto()       a Quarto document (.qmd) rendering to self-contained HTML
#
# All three embed the same HTML fragment from story_html(): the front end
# (CSS + JavaScript, no external dependencies), the disease-area profiles and
# the JSON payload from story_data(). The Study setup panel (disease area,
# patients, groups, countries, ...) works the same in all three: the study is
# built in the browser.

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
    "<script type=\"application/json\" id=\"lumen-story-profiles\">",
    gsub("<", "\\u003c", story_asset("profiles.json"), fixed = TRUE), "</script>\n",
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
#' intranet or in a document system; it opens in any modern browser. Readers
#' can still change the study setup in it (disease area, patients, treatment
#' groups, countries, ...).
#'
#' @inheritParams load_lumen_data
#' @inheritParams story_data
#' @param file Output file.
#' @param data Payload from [story_data()]; by default built from `setup` and
#'   the data (`data_dir`, or `source`, `synthetic` and `parquet_dir`).
#' @param open Open the file in the browser afterwards?
#' @param ... Further arguments to [story_data()] (e.g. `title`, `notes`,
#'   `password`: the file opens with a password box, `"health"` by default).
#' @return Invisibly, the path of the written file.
#' @seealso [run_story()], [story_quarto()]
#' @examples
#' \donttest{
#' f <- export_story_html(file.path(tempdir(), "study.html"), open = FALSE)
#' file.size(f)
#' # a simulated heart-failure study with 612 patients and 4 treatment groups
#' export_story_html(file.path(tempdir(), "cardia.html"), open = FALSE,
#'                   setup = story_setup("cardiology", patients = 612, arms = 4, simulate = TRUE))
#' }
#' \dontrun{
#' # your own ADaM files (parquet, sas7bdat, xpt or csv)
#' export_story_html("study.html", data_dir = "path/to/adam")
#' }
#' @export
export_story_html <- function(file = "lumen-story.html",
                              setup = getOption("lumen.story_setup", story_setup()),
                              data_dir = NULL,
                              source = getOption("lumen.data_source", "bundled"),
                              synthetic = getOption("lumen.synthetic", list()),
                              parquet_dir = getOption("lumen.parquet_dir", "cache"),
                              data = NULL,
                              open = interactive(),
                              ...) {
  if (is.null(data)) {
    data <- story_data(source = source, synthetic = synthetic, parquet_dir = parquet_dir, setup = setup, data_dir = data_dir, ...)
  }
  html <- story_html(data, standalone = TRUE, mode = "html")
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  writeBin(charToRaw(enc2utf8(as.character(html))), file)
  message(sprintf("[lumen] Study story written to %s (%.1f MB)", file, file.size(file) / 1024^2))
  #if (isTRUE(open)) utils::browseURL(normalizePath(file))
  invisible(file)
}

#' Run the study story as a Shiny app
#'
#' The story as a Shiny app. Everything the HTML file does (the "Study setup"
#' panel rebuilds fictitious studies in the browser in a moment), plus your
#' own data: readers can upload ADaM files (parquet, sas7bdat, xpt, csv) or,
#' when allowed, load a folder on the server. Every view can still be saved
#' as a standalone HTML file from the page.
#'
#' For security, reading folders on the server is only offered when the app
#' runs on the reader's own computer (localhost) or inside `data_root`.
#'
#' With a `password` (default `"health"`), the page first shows a simulated
#' stand-in study, out of focus behind a password box; the server checks the
#' password and only then sends the study (and accepts uploads or folders).
#'
#' @inheritParams load_lumen_data
#' @inheritParams story_data
#' @param data_dir Folder with your own ADaM files to open the app with (see
#'   [story_data()]); otherwise the app opens with `source`.
#' @param uploads Let readers upload ADaM files?
#' @param data_root Folder whose subfolders readers may load by path (also
#'   on a server). `NULL`: folders can only be loaded when the app runs on
#'   localhost.
#' @param max_upload_mb Largest total upload, in MB.
#' @param max_n Largest number of simulated patients readers may ask for
#'   (at most 1500).
#' @param password Password to open the app (default `"health"`, option
#'   `lumen.story_password`); `NULL` or `""` for none. Checked on the server.
#'   Saved copies of the story keep it (as a hash).
#' @param ... Further arguments to [story_data()] (e.g. `title`, `notes`).
#' @return A `shiny.appobj`; it starts when printed (like [run_app()]).
#' @examples
#' \dontrun{
#' run_story()
#' run_story(setup = story_setup("neurology", patients = 1234, simulate = TRUE))
#' run_story(data_dir = "path/to/adam")
#' run_story(data_root = "/data/studies", uploads = FALSE)
#' run_story(password = "a-better-password")
#' run_story(password = NULL) # no password
#' }
#' @export
run_story <- function(setup = getOption("lumen.story_setup", story_setup()),
                      data_dir = NULL,
                      source = getOption("lumen.data_source", "bundled"),
                      synthetic = getOption("lumen.synthetic", list()),
                      parquet_dir = getOption("lumen.parquet_dir", "cache"),
                      uploads = TRUE,
                      data_root = NULL,
                      max_upload_mb = 500,
                      max_n = 1500L,
                      password = getOption("lumen.story_password", "health"),
                      ...) {
  if (!inherits(setup, "lumen_story_setup")) setup <- do.call(story_setup, as.list(setup))
  story_args <- list(...)
  locked <- !is.null(story_lock(password)) # also validates the password
  max_n <- suppressWarnings(as.integer(max_n)[1])
  max_n <- if (is.na(max_n)) 1500L else max(20L, min(max_n, 1500L))
  launch <- lumen_source_config(source, synthetic, parquet_dir)
  if (!is.null(data_root)) data_root <- normalizePath(data_root, winslash = "/", mustWork = TRUE)

  build <- function(lumen = NULL, dir = NULL, folder_ok = FALSE, study_setup = setup) {
    data <- do.call(story_data, c(list(lumen = lumen, data_dir = dir, setup = study_setup, password = NULL), story_args))
    data$meta$mode <- "shiny"
    data$meta$shiny <- list(
      max_n = max_n, upload = isTRUE(uploads), folder = isTRUE(folder_ok),
      data_root = data_root, max_upload_mb = max_upload_mb
    )
    # files saved from the page keep the password (as a hash)
    if (locked) data$meta$lock <- story_lock(password)
    data
  }
  # your own data always opens as it is (area "auto" = none for real data)
  data_setup <- story_setup("auto", seed = story_or(setup$seed, 20250101L))
  study <- function(folder_ok) {
    if (!is.null(data_dir)) {
      build(dir = data_dir, folder_ok = folder_ok, study_setup = data_setup)
    } else if (isTRUE(setup$source == "simulated")) {
      build(folder_ok = folder_ok)
    } else {
      build(lumen = load_lumen_data(launch$source, launch$synthetic, launch$parquet_dir, cache_global = FALSE), folder_ok = folder_ok)
    }
  }
  # locked: the page opens with a simulated stand-in (no data of the study),
  # out of focus behind the password box; the server sends the study once the
  # password is right
  stand_in <- function(folder_ok) {
    simulated <- setup
    simulated$source <- "simulated"
    data <- build(folder_ok = folder_ok, study_setup = simulated)
    data$meta$lock <- list(server = TRUE, title = story_or(story_args[["title"]], NULL))
    data
  }

  ui <- function(req) {
    folder_ok <- !is.null(data_root) || story_is_local(req$HTTP_HOST)
    story_shiny_ui(if (locked) stand_in(folder_ok) else study(folder_ok))
  }

  server <- function(input, output, session) {
    folder_allowed <- function() !is.null(data_root) || story_is_local(session$clientData$url_hostname)
    unlocked <- !locked # per session
    attempts <- 0L
    shiny::observeEvent(input$lumen_story_auth, {
      if (!unlocked) {
        attempts <<- attempts + 1L
        if (attempts > 20L) {
          session$sendCustomMessage("lumen-story-auth", list(ok = FALSE, message = "Too many attempts. Reload the page to try again."))
          session$close()
          return(invisible())
        }
        if (!story_password_ok(input$lumen_story_auth[["password"]], password)) {
          session$sendCustomMessage("lumen-story-auth", list(ok = FALSE, message = "That is not the password. Try again."))
          return(invisible())
        }
        unlocked <<- TRUE
      }
      msg <- tryCatch(
        list(ok = TRUE, json = as.character(story_json(study(folder_allowed())))),
        error = function(e) list(ok = FALSE, message = conditionMessage(e))
      )
      session$sendCustomMessage("lumen-story-auth", msg)
    })
    reply <- function(nonce, make) {
      if (!unlocked) {
        session$sendCustomMessage("lumen-story-data", list(ok = FALSE, nonce = nonce, message = "Enter the password first."))
        return(invisible())
      }
      msg <- tryCatch(
        list(ok = TRUE, nonce = nonce, json = as.character(story_json(make()))),
        error = function(e) list(ok = FALSE, nonce = nonce, message = conditionMessage(e))
      )
      session$sendCustomMessage("lumen-story-data", msg)
    }
    shiny::observeEvent(input$lumen_story_request, {
      request <- input$lumen_story_request
      if (identical(request$action, "folder")) {
        reply(request$nonce, function() {
          dir <- story_request_folder(request$path, data_root, folder_allowed())
          build(dir = dir, folder_ok = TRUE, study_setup = data_setup)
        })
      }
    })
    shiny::observeEvent(input$lumen_story_files, {
      reply(NULL, function() {
        if (!isTRUE(uploads)) stop("[lumen] Uploads are switched off in this app.", call. = FALSE)
        build(dir = story_upload_dir(input$lumen_story_files), folder_ok = folder_allowed(), study_setup = data_setup)
      })
    })
  }

  shiny::shinyApp(ui, server, onStart = function() {
    old <- options(shiny.maxRequestSize = max_upload_mb * 1024^2)
    shiny::onStop(function() options(old))
  })
}

#' Create (and optionally render) the study story Quarto document
#'
#' Copies the story template `lumen-story.qmd` into `dir`. Edit its YAML
#' parameters (study setup: disease area, patients, groups, countries, ...;
#' or `data_dir` for your own ADaM files) and add your own commentary as
#' `notes`, then render it with Quarto: the result is a self-contained HTML
#' file, with the same Study setup panel as the app.
#' Inside the document the story is inserted with [story_quarto_block()].
#'
#' @param dir Folder receiving the `.qmd` file.
#' @param file File name.
#' @param overwrite Overwrite an existing file?
#' @param render Render it right away (needs the 'quarto' R package and the
#'   Quarto command-line tool)?
#' @param params Named list of parameters passed to the render, e.g.
#'   `list(area = "cardiology", patients = 612, arms = 4)`.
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
    # the page's "Choose files" button opens this (hidden) Shiny file input
    htmltools::div(
      style = "position:absolute;left:-10000px;top:0;width:1px;height:1px;overflow:hidden",
      `aria-hidden` = "true",
      shiny::fileInput("lumen_story_files", NULL, multiple = TRUE, accept = c(".parquet", ".sas7bdat", ".xpt", ".csv"))
    ),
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
  # [[ ]]: exact names (`$` matches partially, e.g. `title` -> `title_*`)
  id <- story_or(meta[["study_id"]], "Study")
  paste0(story_or(meta[["title"]], if (identical(id, "Study")) "Study story" else paste(id, "study")), " \u00b7 Lumen")
}

#' Is the app opened on the computer that runs it?
#' @noRd
story_is_local <- function(host) {
  isTRUE(grepl("^(127\\.0\\.0\\.1|localhost|::1|\\[::1\\])(:[0-9]+)?$", story_or(host, "")))
}

#' Validate a folder requested by the story page
#' @noRd
story_request_folder <- function(path, data_root = NULL, allowed = FALSE) {
  if (!isTRUE(allowed)) {
    stop("[lumen] Loading folders is only possible when the app runs on your computer (or inside its data_root).", call. = FALSE)
  }
  path <- as.character(story_or(path, ""))
  if (length(path) != 1 || !nzchar(path)) stop("[lumen] Please give a folder.", call. = FALSE)
  full <- normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
  if (!dir.exists(full)) stop("[lumen] Folder not found: ", path, call. = FALSE)
  if (!is.null(data_root) && !(full == data_root || startsWith(full, paste0(sub("/$", "", data_root), "/")))) {
    stop("[lumen] The folder must be inside ", data_root, ".", call. = FALSE)
  }
  full
}

#' Uploaded files (Shiny fileInput) into a folder, with their original names
#' @noRd
story_upload_dir <- function(files) {
  if (!is.data.frame(files) || !nrow(files)) stop("[lumen] No files received.", call. = FALSE)
  ok <- grepl("\\.(parquet|sas7bdat|xpt|csv)$", files$name, ignore.case = TRUE)
  if (!any(ok)) stop("[lumen] Please upload parquet, sas7bdat, xpt or csv files.", call. = FALSE)
  dir <- tempfile("lumen-upload-")
  dir.create(dir)
  file.copy(files$datapath[ok], file.path(dir, basename(files$name[ok])))
  dir
}
