`%||%` <- function(x, y) if (is.null(x)) y else x

is_gg <- function(x) ggplot2::is_ggplot(x)

check_number <- function(x, arg = rlang::caller_arg(x), allow_na = FALSE,
                         allow_null = FALSE,
                         call = rlang::caller_env()) {
  if (allow_null && is.null(x)) return(invisible(x))
  ok <- length(x) == 1 &&
    (is.numeric(x) || (allow_na && is.logical(x) && is.na(x))) &&
    (allow_na || !is.na(x))
  if (!ok) {
    cli::cli_abort("{.arg {arg}} must be a single number.", call = call)
  }
  invisible(x)
}

check_string <- function(x, arg = rlang::caller_arg(x), allow_null = FALSE,
                         call = rlang::caller_env()) {
  if (allow_null && is.null(x)) return(invisible(x))
  if (!(is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x))) {
    cli::cli_abort("{.arg {arg}} must be a single non-empty string.", call = call)
  }
  invisible(x)
}

file_ext <- function(path) tolower(tools::file_ext(path))

# Run `code` with an off-screen measuring device open (ragg), unless a real
# device is already active. ggplot2 measures text while building gtables, so
# a device must exist; this avoids creating Rplots.pdf in batch runs.
# `type` forces that device even when another is open (checks measure text
# as export does, not on e.g. a knitr or RStudio device).
with_measure_device <- function(code, width = 100, height = 100, type = NULL) {
  if (!is.null(type) || grDevices::dev.cur() == 1L) {
    type <- type %||% "ragg"
    prev <- grDevices::dev.cur()
    if (type == "cairo") {
      tmp <- tempfile(fileext = ".pdf")
      grDevices::cairo_pdf(tmp, width = mm_to_in(width), height = mm_to_in(height))
    } else {
      tmp <- tempfile(fileext = ".png")
      ragg::agg_png(tmp, width = width, height = height, units = "mm", res = 72)
    }
    dev <- grDevices::dev.cur()
    on.exit({
      grDevices::dev.off(dev)
      if (prev != 1L && prev %in% grDevices::dev.list()) grDevices::dev.set(prev)
      unlink(tmp)
    }, add = TRUE)
  }
  force(code)
}

pkg_version <- function(pkg) as.character(utils::packageVersion(pkg))

# TRUE while fig_app() runs a figure script (see load_script_figure()).
in_app_mode <- function() isTRUE(getOption("figkit.app_mode"))
