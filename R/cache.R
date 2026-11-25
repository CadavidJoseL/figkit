# Two-level cache of built panel gtables: an in-session memory cache, plus
# an optional disk cache (`options(figkit.cache = ".figcache")` or
# fig_use_cache()). The gtable does not depend on the panel's size (plot
# areas are `null` units), so resizing a panel does not invalidate it; this
# matters for the future canvas app.

cache_env <- new.env(parent = emptyenv())

cache_dir <- function() {
  d <- getOption("figkit.cache", FALSE)
  if (isFALSE(d) || is.null(d)) return(NULL)
  d
}

cache_file <- function(key, dir) file.path(dir, paste0(key, ".rds"))

cache_get <- function(key) {
  if (isFALSE(getOption("figkit.memory_cache", TRUE))) return(NULL)
  hit <- cache_env[[key]]
  if (!is.null(hit)) return(hit)
  dir <- cache_dir()
  if (!is.null(dir)) {
    f <- cache_file(key, dir)
    if (file.exists(f)) {
      hit <- tryCatch(readRDS(f), error = function(e) NULL)
      if (!is.null(hit)) assign(key, hit, envir = cache_env)
      return(hit)
    }
  }
  NULL
}

cache_set <- function(key, value) {
  if (isFALSE(getOption("figkit.memory_cache", TRUE))) return(invisible())
  assign(key, value, envir = cache_env)
  dir <- cache_dir()
  if (!is.null(dir)) {
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    tryCatch(saveRDS(value, cache_file(key, dir)), error = function(e) NULL)
  }
  invisible()
}

#' Manage the panel cache
#'
#' Built panels are always cached in memory for the session. A disk cache
#' (default `.figcache/`) is used only when `options(figkit.cache = dir)` is
#' set, so nothing is written to your project unless you ask.
#' `fig_use_cache()` turns on the disk cache for this session and adds the
#' directory to `.gitignore` and `.Rbuildignore` (if they exist).
#' `fig_cache_clear()` empties both caches.
#'
#' Cache keys hash the panel source (file path + mtime + size; the
#' target's metadata hash; or a hash of the in-memory ggplot), the style,
#' the colour map, the priority, and the figkit and ggplot2 versions.
#' Changes hidden inside closures in a plot's environment are not seen; use
#' `fig_cache_clear()` if you suspect a stale panel.
#'
#' @param dir Cache directory.
#' @param gitignore Add `dir` to `.gitignore` / `.Rbuildignore` if present?
#' @return `dir`, invisibly.
#' @export
fig_use_cache <- function(dir = ".figcache", gitignore = TRUE) {
  options(figkit.cache = dir)
  if (gitignore) {
    add_line <- function(file, line) {
      if (!file.exists(file)) return()
      lines <- readLines(file, warn = FALSE)
      if (!line %in% lines) writeLines(c(lines, line), file)
    }
    add_line(".gitignore", paste0(dir, "/"))
    add_line(".Rbuildignore", paste0("^", gsub(".", "\\.", dir, fixed = TRUE), "$"))
  }
  invisible(dir)
}

#' @rdname fig_use_cache
#' @export
fig_cache_clear <- function(dir = cache_dir()) {
  rm(list = ls(cache_env, all.names = TRUE), envir = cache_env)
  if (!is.null(dir) && dir.exists(dir)) {
    unlink(list.files(dir, pattern = "\\.rds$", full.names = TRUE))
  }
  invisible(dir)
}
