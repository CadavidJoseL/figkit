#' Save a ggplot panel with provenance
#'
#' Saves `p` with [saveRDS()], adding an attribute `figkit.provenance` that
#' records the script that made it, when, and with which ggplot2 version.
#' `readRDS()` still returns an ordinary ggplot. At render time figkit warns
#' if the script has changed since the panel was saved, or if the ggplot2
#' major version differs.
#'
#' The script is detected on a best-effort basis: the file being knitted,
#' then the file being `source()`d, then `Rscript`'s `--file=` argument.
#' Pass `script` to set it explicitly.
#'
#' @param p A ggplot.
#' @param path Output `.rds` path (directories are created).
#' @param script Path of the producing script, or `NULL` to detect it.
#' @return `path`, invisibly.
#' @export
#' @examples
#' library(ggplot2)
#' p <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
#' f <- tempfile(fileext = ".rds")
#' fig_save_panel(p, f, script = NA)
#' attr(readRDS(f), "figkit.provenance")$ggplot2_version
fig_save_panel <- function(p, path, script = NULL) {
  if (!is_gg(p)) cli::cli_abort("{.arg p} must be a ggplot.")
  check_string(path)
  script <- script %||% detect_script()
  if (!is.na(script)) script <- normalizePath(script, winslash = "/", mustWork = FALSE)
  attr(p, "figkit.provenance") <- list(
    script = script,
    script_mtime = if (!is.na(script) && file.exists(script)) {
      as.numeric(file.mtime(script))
    } else {
      NA_real_
    },
    created = as.numeric(Sys.time()),
    ggplot2_version = pkg_version("ggplot2"),
    figkit_version = pkg_version("figkit"),
    r_version = as.character(getRversion())
  )
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  saveRDS(p, path)
  invisible(path)
}

#' Read a panel's provenance
#'
#' @param x A ggplot, or a path to an `.rds` file saved with
#'   [fig_save_panel()].
#' @return The provenance list, or `NULL` if there is none.
#' @export
fig_provenance <- function(x) {
  if (is.character(x)) x <- readRDS(x)
  attr(x, "figkit.provenance", exact = TRUE)
}

detect_script <- function() {
  if (requireNamespace("knitr", quietly = TRUE)) {
    ci <- tryCatch(knitr::current_input(dir = TRUE), error = function(e) NULL)
    if (!is.null(ci)) return(ci)
  }
  for (i in rev(seq_len(sys.nframe()))) {
    env <- sys.frame(i)
    if (exists("ofile", envir = env, inherits = FALSE)) {
      f <- get("ofile", envir = env, inherits = FALSE)
      if (is.character(f) && length(f) == 1) return(f)
    }
  }
  fa <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(fa)) return(sub("^--file=", "", fa[1]))
  NA_character_
}

provenance_warnings <- function(p, id) {
  prov <- attr(p, "figkit.provenance", exact = TRUE)
  if (is.null(prov)) return(character())
  out <- character()
  if (!is.na(prov$script) && file.exists(prov$script) &&
      as.numeric(file.mtime(prov$script)) > prov$created) {
    out <- c(out, sprintf(
      "Panel '%s' may be stale: %s was modified after the panel was saved.",
      id, basename(prov$script)
    ))
  }
  saved_major <- strsplit(prov$ggplot2_version, ".", fixed = TRUE)[[1]][1]
  now_major <- strsplit(pkg_version("ggplot2"), ".", fixed = TRUE)[[1]][1]
  if (!identical(saved_major, now_major)) {
    out <- c(out, sprintf(
      "Panel '%s' was saved with ggplot2 %s but ggplot2 %s is loaded.",
      id, prov$ggplot2_version, pkg_version("ggplot2")
    ))
  }
  out
}
