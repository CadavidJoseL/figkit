#' Export a figure to a file
#'
#' The output device is chosen from the file extension and opened at
#' exactly the figure's size:
#' * `.png`, `.tif`/`.tiff`, `.jpg`/`.jpeg`: \pkg{ragg} (fonts via
#'   \pkg{systemfonts});
#' * `.pdf`: [grDevices::cairo_pdf()] (fonts embedded);
#' * `.svg`: [svglite::svglite()] (text kept as text).
#'
#' @param fig A [figure()].
#' @param file Output path.
#' @param dpi Resolution for raster formats.
#' @param bg Background; defaults to the figure's background.
#' @param ... Passed to the device function.
#' @return `file`, invisibly. Inside [fig_app()] nothing is written, so
#'   re-running the script on every edit never overwrites exported files.
#' @export
#' @examples
#' library(ggplot2)
#' p <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
#' fig <- figure(89, 60) |>
#'   add_panel(p, id = "scatter", x = 2, y = 2, w = 85, h = 56)
#' out <- fig_export(fig, tempfile(fileext = ".png"))
fig_export <- function(fig, file, dpi = 300, bg = NULL, ...) {
  check_figure(fig)
  check_string(file)
  if (in_app_mode()) {
    # Inside fig_app() scripts are re-run on every edit; they must not
    # overwrite their exported files.
    return(invisible(file))
  }
  render_to_file(fig, file, dpi = dpi, bg = bg, ...)
  # the canvas app's Export button reports what the script wrote
  if (!is.null(export_log$files)) export_log$files <- c(export_log$files, file)
  invisible(file)
}

render_to_file <- function(fig, file, dpi = 300, bg = NULL, ...) {
  ext <- file_ext(file)
  bg <- bg %||% fig$background
  if (is.na(bg)) bg <- "transparent"
  W <- fig$width
  H <- fig$height
  device_type <- if (ext == "pdf") "cairo" else "systemfonts"
  open <- switch(ext,
    png = function() ragg::agg_png(file, width = W, height = H, units = "mm",
                                   res = dpi, background = bg, ...),
    tif = ,
    tiff = function() ragg::agg_tiff(file, width = W, height = H, units = "mm",
                                     res = dpi, background = bg,
                                     compression = "lzw", ...),
    jpg = ,
    jpeg = function() ragg::agg_jpeg(file, width = W, height = H, units = "mm",
                                     res = dpi, background = bg, ...),
    pdf = function() grDevices::cairo_pdf(file, width = mm_to_in(W),
                                          height = mm_to_in(H), bg = bg, ...),
    svg = function() svglite::svglite(file, width = mm_to_in(W),
                                      height = mm_to_in(H), bg = bg, ...),
    cli::cli_abort("Unsupported export format {.val {ext}}; use png, tiff, jpg, pdf or svg.")
  )
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  # Build on a scratch device of the same kind first: building ggplot
  # gtables on the output device itself can start a page, which left a blank
  # first page in PDFs.
  built <- with_measure_device(
    build_figure(fig, device_type), W, H,
    type = if (device_type == "cairo") "cairo" else "ragg"
  )
  open()
  dev <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(dev), add = TRUE)
  emit_warnings(built$warnings)
  grid::grid.newpage()
  grid::grid.draw(assemble_grob(fig, built))
  invisible(built)
}

#' Render a PNG snapshot
#'
#' @inheritParams fig_export
#' @return The path of the PNG.
#' @export
fig_snapshot <- function(fig, file = tempfile(fileext = ".png"), dpi = 150) {
  check_figure(fig)
  render_to_file(fig, file, dpi = dpi)
  file
}
