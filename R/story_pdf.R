#' Export the study story as a journal-style PDF
#'
#' Writes the story as an article, laid out like a journal paper (Nature,
#' Science, JAMA): title and standfirst, key points, a structured abstract,
#' then participants (baseline table, patient flow), the patient journey (one
#' panel per step of the story), efficacy (Kaplan-Meier curves with numbers at
#' risk, time-to-event table, subgroups, response), safety (adverse events,
#' measurements over time), methods and article information. Every number is
#' the one the interactive story shows.
#'
#' The layout is made by the story itself and printed to PDF by headless
#' Chrome, with the \pkg{chromote} package and Google Chrome or Chromium. In a
#' browser, the story's "PDF" button opens the same layout, to save as PDF from
#' the print dialog (no R needed).
#'
#' @inheritParams export_story_html
#' @param file Output PDF file.
#' @param paper Paper size: `"a4"` or `"letter"`.
#' @param open Open the PDF afterwards?
#' @param timeout Seconds to wait for the browser.
#' @param ... Further arguments to [story_data()] (e.g. `title`, `notes`).
#' @return Invisibly, the path of the PDF.
#' @seealso [export_story_html()]
#' @examples
#' \dontrun{
#' export_story_pdf("study.pdf", data_dir = "path/to/adam")
#' export_story_pdf("cardia.pdf", paper = "letter",
#'                  setup = story_setup("cardiology", patients = 612, simulate = TRUE))
#' }
#' @export
export_story_pdf <- function(file = "lumen-story.pdf",
                             setup = getOption("lumen.story_setup", story_setup()),
                             data_dir = NULL,
                             source = getOption("lumen.data_source", "bundled"),
                             synthetic = getOption("lumen.synthetic", list()),
                             parquet_dir = getOption("lumen.parquet_dir", "cache"),
                             data = NULL,
                             paper = c("a4", "letter"),
                             open = interactive(),
                             timeout = 120,
                             ...) {
  paper <- match.arg(paper)
  if (!requireNamespace("chromote", quietly = TRUE)) {
    stop("[lumen] export_story_pdf() needs the 'chromote' package and Google Chrome or Chromium: install.packages(\"chromote\"). ",
         "Without them, open the story in a browser and use its \"PDF\" button.", call. = FALSE)
  }
  if (is.null(data)) {
    data <- story_data(source = source, synthetic = synthetic, parquet_dir = parquet_dir, setup = setup, data_dir = data_dir, ...)
  }
  data$meta$lock <- NULL # the password lock belongs to the page, not to the printed article
  html <- tempfile("lumen-story-", fileext = ".html")
  on.exit(unlink(html), add = TRUE)
  writeBin(charToRaw(enc2utf8(as.character(story_html(data, standalone = TRUE, mode = "html")))), html)

  b <- chromote::ChromoteSession$new(width = 1280, height = 900)
  on.exit(try(b$close(), silent = TRUE), add = TRUE)
  path <- normalizePath(html, winslash = "/")
  url <- paste0("file://", if (!startsWith(path, "/")) "/", utils::URLencode(path), "#lumen-print")
  b$Page$navigate(url = url, wait_ = FALSE)
  # the page builds the article as soon as the story has started (window.__lumenArticle)
  t0 <- Sys.time()
  repeat {
    state <- tryCatch(b$Runtime$evaluate("window.__lumenArticle || ''", returnByValue = TRUE)$result$value, error = function(e) "")
    if (identical(state, "ready")) break
    if (identical(state, "failed")) stop("[lumen] The story could not lay out the article.", call. = FALSE)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) {
      stop(sprintf("[lumen] The story did not start in the browser within %d s.", as.integer(timeout)), call. = FALSE)
    }
    Sys.sleep(0.2)
  }
  try(b$Runtime$evaluate("document.fonts ? document.fonts.ready.then(function () { return 1; }) : 1", awaitPromise = TRUE), silent = TRUE)
  size <- switch(paper, a4 = c(8.27, 11.69), letter = c(8.5, 11))
  # margins, running footer and page numbers come from the article's own @page rules
  res <- b$Page$printToPDF(printBackground = TRUE, paperWidth = size[1], paperHeight = size[2],
                           marginTop = 0, marginBottom = 0, marginLeft = 0, marginRight = 0, preferCSSPageSize = FALSE)
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  writeBin(jsonlite::base64_dec(res$data), file)
  message(sprintf("[lumen] Study story (article) written to %s (%.1f MB)", file, file.size(file) / 1024^2))
  if (isTRUE(open)) utils::browseURL(normalizePath(file))
  invisible(file)
}
