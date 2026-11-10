# Lumen import suite - shared helpers (logging, conditions, small utilities).
#
# Everything in this folder is a *test harness*: it never modifies the lumen
# package or the data it generates in order to make a check pass ("passive").

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x

suite_log <- function(..., .indent = 0L) {
  msg <- paste0(strrep("  ", .indent), ...)
  cat(format(Sys.time(), "%H:%M:%S"), " ", msg, "\n", sep = "")
  invisible(msg)
}

clamp <- function(x, lo, hi) pmin(pmax(x, lo), hi)

fmt_int <- function(x) formatC(x, format = "d", big.mark = ",")

fmt_bytes <- function(x) {
  if (is.na(x)) return("NA")
  u <- c("B", "KB", "MB", "GB")
  i <- max(1L, min(length(u), floor(log(max(x, 1), 1024)) + 1L))
  sprintf("%.1f %s", x / 1024^(i - 1), u[i])
}

fmt_secs <- function(x) if (is.na(x)) "NA" else if (x < 60) sprintf("%.1f s", x) else sprintf("%.1f min", x / 60)

# Split "a,b;c" style lists (';' or ',') into trimmed non-empty strings
split_list <- function(x, sep = "[;,]") {
  if (is.null(x) || !length(x) || is.na(x) || !nzchar(x)) return(character(0))
  out <- trimws(strsplit(x, sep)[[1]])
  out[nzchar(out)]
}

# Parse "k1:v1,k2:v2" into a named numeric vector
parse_mix <- function(x) {
  parts <- split_list(x, ",")
  if (!length(parts)) return(stats::setNames(numeric(0), character(0)))
  kv <- strsplit(parts, ":", fixed = TRUE)
  stats::setNames(as.numeric(vapply(kv, `[`, "", 2)), trimws(vapply(kv, `[`, "", 1)))
}

format_mix <- function(x, digits = 2) {
  x <- x[x > 0]
  paste0(names(x), ":", formatC(x, format = "f", digits = digits), collapse = ",")
}

normalise <- function(x) {
  x[is.na(x) | x < 0] <- 0
  if (sum(x) <= 0) return(x)
  x / sum(x)
}

# Largest-remainder allocation of n items to weights w (sums exactly to n)
allocate <- function(w, n) {
  w <- normalise(w)
  raw <- w * n
  cnt <- floor(raw)
  left <- n - sum(cnt)
  if (left > 0) {
    o <- order(raw - cnt, decreasing = TRUE)[seq_len(left)]
    cnt[o] <- cnt[o] + 1
  }
  stats::setNames(as.integer(cnt), names(w))
}

# Sample n values from named probabilities
rcat <- function(n, probs) {
  probs <- normalise(probs)
  if (!length(probs)) return(rep(NA_character_, n))
  sample(names(probs), n, replace = TRUE, prob = probs)
}

# Truncated normal by rejection (vectorised, falls back to clamping)
rtnorm <- function(n, mean, sd, lo = -Inf, hi = Inf) {
  if (n == 0) return(numeric(0))
  x <- stats::rnorm(n, mean, sd)
  for (k in 1:20) {
    bad <- x < lo | x > hi
    if (!any(bad)) break
    x[bad] <- stats::rnorm(sum(bad), mean, sd)
  }
  clamp(x, lo, hi)
}

# Deterministic integer seed from a string (stable across sessions/platforms)
seed_from <- function(...) {
  s <- paste(..., sep = "|")
  v <- utf8ToInt(s)
  h <- 5381
  for (k in v) h <- (h * 33 + k) %% 2147483647
  as.integer(h)
}

# Run expr with a temporary RNG seed, restoring the caller's RNG state
with_seed <- function(seed, expr) {
  old <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv()) else NULL
  on.exit({
    if (is.null(old)) {
      if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", old, envir = globalenv())
    }
  })
  set.seed(seed)
  expr
}

# Evaluate expr, collecting warnings/messages instead of letting them through.
# Returns list(value, error, warnings, messages, seconds).
capture_conditions <- function(expr) {
  warnings <- character(0)
  messages <- character(0)
  t0 <- Sys.time()
  value <- tryCatch(
    withCallingHandlers(expr,
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        messages <<- c(messages, sub("\n$", "", conditionMessage(m)))
        invokeRestart("muffleMessage")
      }
    ),
    error = function(e) structure(list(message = conditionMessage(e), call = deparse1(conditionCall(e))), class = "suite_error")
  )
  err <- if (inherits(value, "suite_error")) value else NULL
  list(
    value = if (is.null(err)) value, error = err$message, warnings = unique(warnings),
    messages = messages, seconds = as.numeric(difftime(Sys.time(), t0, units = "secs"))
  )
}

# Does a package exist (without attaching it)?
has_pkg <- function(pkg) requireNamespace(pkg, quietly = TRUE)

need_pkgs <- function(pkgs, why = "the import suite") {
  miss <- pkgs[!vapply(pkgs, has_pkg, logical(1))]
  if (length(miss)) {
    stop("The following packages are needed by ", why, ": ", toString(miss),
         "\n  install.packages(c(", paste0('"', miss, '"', collapse = ", "), "))", call. = FALSE)
  }
  invisible(TRUE)
}

# Free TCP port on localhost
free_port <- function() {
  if (has_pkg("httpuv") && "randomPort" %in% getNamespaceExports("httpuv")) {
    return(httpuv::randomPort(min = 20000L, max = 40000L, host = "127.0.0.1"))
  }
  for (k in 1:50) {
    p <- sample(20000:40000, 1)
    ok <- tryCatch({
      s <- suppressWarnings(serverSocket(p))
      close(s)
      TRUE
    }, error = function(e) FALSE)
    if (ok) return(p)
  }
  stop("No free port found")
}

# Read a URL as text (base R; no extra packages). Returns NULL on failure.
http_get <- function(url, timeout = 60) {
  old <- options(timeout = timeout)
  on.exit(options(old))
  con <- NULL
  out <- tryCatch({
    con <- url(url, open = "rb")
    raw <- list()
    repeat {
      chunk <- readBin(con, "raw", 1024 * 1024)
      if (!length(chunk)) break
      raw[[length(raw) + 1]] <- chunk
    }
    rawToChar(do.call(c, raw))
  }, error = function(e) NULL, warning = function(w) NULL)
  if (!is.null(con)) try(close(con), silent = TRUE)
  if (!is.null(out)) Encoding(out) <- "UTF-8"
  out
}

dir_size <- function(dir) {
  f <- list.files(dir, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  sum(file.size(f), na.rm = TRUE)
}

# Markdown-safe inline text (single line, no pipes breaking tables)
md_escape <- function(x, max = 400) {
  x <- gsub("[\r\n\t]+", " ", as.character(x))
  x <- gsub("|", "\\|", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  ifelse(nchar(x) > max, paste0(substr(x, 1, max - 1), "\u2026"), x)
}

md_table <- function(df) {
  if (!nrow(df)) return("_(none)_")
  head <- paste0("| ", paste(names(df), collapse = " | "), " |")
  sep <- paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|")
  rows <- apply(df, 1, function(r) paste0("| ", paste(md_escape(r), collapse = " | "), " |"))
  paste(c(head, sep, rows), collapse = "\n")
}

# ---- platform ----------------------------------------------------------------------------------------

os_name <- function() {
  s <- Sys.info()[["sysname"]]
  switch(s, Darwin = "macOS", s)
}

# macOS: R started from RStudio passes Malloc* debugging variables to every child process, which then
# print "MallocStackLogging: can't turn off malloc stack logging..." at start. The suite starts many
# children (workers, browsers, Quarto): clear them once, before any child starts.
suite_platform_setup <- function() {
  if (identical(os_name(), "macOS")) {
    mv <- grep("^Malloc", names(Sys.getenv()), value = TRUE)
    if (length(mv)) Sys.unsetenv(mv)
    # MallocNanoZone (set by some apps and IDEs) is harmless; only the stack-logging switches print the
    # "recording malloc ... stack logs" lines and slow programs down
    mv <- grep("^MallocStackLogging", mv, value = TRUE)
    if (length(mv)) {
      # said once per R session: the "recording malloc (and VM allocation) stack logs" lines come from the shell setup
      if (!isTRUE(getOption("lumen.suite.malloc_note"))) {
        options(lumen.suite.malloc_note = TRUE)
        message(sprintf(paste0("Note: your shell sets %s (macOS memory debugging: the 'recording malloc ... stack logs' lines; it slows every ",
                               "program and writes logs to /private/tmp). The suite turns it off for its own processes. To turn it off ",
                               "everywhere, remove it from ~/.zshrc or ~/.zprofile (or run: unset %s)."), toString(mv), paste(mv, collapse = " ")))
      }
    }
  }
  invisible(TRUE)
}

total_memory_gb <- function() {
  os <- os_name()
  out <- tryCatch({
    if (os == "Linux" && file.exists("/proc/meminfo")) {
      x <- grep("^MemTotal", readLines("/proc/meminfo", n = 5), value = TRUE)
      as.numeric(gsub("[^0-9]", "", x)) / 1024^2
    } else if (os == "macOS") {
      as.numeric(suppressWarnings(system2("/usr/sbin/sysctl", c("-n", "hw.memsize"), stdout = TRUE, stderr = FALSE))[1]) / 1024^3
    } else NA_real_
  }, error = function(e) NA_real_)
  if (length(out) != 1 || !is.finite(out)) NA_real_ else out
}

cpu_cores <- function() {
  n <- tryCatch(parallel::detectCores(logical = TRUE), error = function(e) NA_integer_)
  if (is.na(n) || n < 1) 2L else as.integer(n)
}

# The lumen project tested: the folder above import-suite, or another checkout given with
# --project=PATH (option lumen.suite.project), e.g. to compare two versions of lumen
suite_project <- function(sdir = suite_dir()) {
  p <- getOption("lumen.suite.project") %||% Sys.getenv("LUMEN_SUITE_PROJECT", "")
  if (!nzchar(p)) p <- file.path(sdir, "..")
  if (!file.exists(file.path(p, "DESCRIPTION"))) stop("No lumen project (DESCRIPTION) in ", normalizePath(p, mustWork = FALSE), call. = FALSE)
  normalizePath(p, winslash = "/")
}
