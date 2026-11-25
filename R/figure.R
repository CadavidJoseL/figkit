#' Create a figure
#'
#' A figure is a page of fixed physical size that elements are placed on.
#' Coordinates are millimetres measured from the **top-left** corner, with
#' `y` pointing down.
#'
#' @param width,height Page size in mm.
#' @param style A [fig_style()].
#' @param journal Optional journal key (see [fig_journals()]) that
#'   [fig_check()] checks against. Defaults to the style's `base` journal.
#' @param background Page background colour (`NA` for transparent).
#' @param tag_tolerance Tolerance in mm when grouping panels into rows for
#'   automatic tagging (see [add_panel()]).
#' @return An object of class `figkit_figure`.
#' @export
#' @examples
#' fig <- figure(width = 89, height = 60)
#' fig
figure <- function(width, height, style = fig_style(), journal = NULL,
                   background = "white", tag_tolerance = 5) {
  check_number(width)
  check_number(height)
  if (width <= 0 || height <= 0) {
    cli::cli_abort("{.arg width} and {.arg height} must be positive.")
  }
  if (!inherits(style, "figkit_style")) {
    cli::cli_abort("{.arg style} must be created with {.fn fig_style}.")
  }
  journal <- journal %||% style$base
  if (!is.null(journal)) journal_row(journal)
  structure(
    list(
      width = width, height = height, style = style, journal = journal,
      background = background, tag_tolerance = tag_tolerance,
      elements = list()
    ),
    class = "figkit_figure"
  )
}

is_figure <- function(x) inherits(x, "figkit_figure")

check_figure <- function(fig, call = rlang::caller_env()) {
  if (!is_figure(fig)) {
    cli::cli_abort("{.arg fig} must be a figure created with {.fn figure}.",
                   call = call)
  }
}

new_fig_element <- function(type, id, x, y, w = NA_real_, h = NA_real_, ...) {
  structure(
    list(type = type, id = id, x = x, y = y, w = w, h = h, ...),
    class = c(paste0("fig_", type), "fig_element")
  )
}

append_element <- function(fig, el, call = rlang::caller_env()) {
  ids <- vapply(fig$elements, `[[`, "", "id")
  if (el$id %in% ids) {
    cli::cli_abort("An element with id {.val {el$id}} already exists.",
                   call = call)
  }
  fig$elements[[el$id]] <- el
  fig
}

#' Add a ggplot panel
#'
#' @param fig A [figure()].
#' @param source The panel: a path to an `.rds` file containing a ggplot
#'   (read lazily at render time), an in-memory ggplot (for example from
#'   `targets::tar_read()`), or a lazy [fig_target()] reference.
#' @param id A unique, stable identifier. The future canvas app finds
#'   elements in the script by this id, so keep it literal.
#' @param x,y Top-left corner in mm from the page's top-left.
#' @param w,h Panel size in mm. The plot is redrawn at exactly this size, so
#'   fonts and line widths keep their physical size.
#' @param tag Panel tag: `NULL` for automatic lettering in reading order, a
#'   string for a literal tag, or `FALSE`/`NA` for no tag.
#' @param tag_offset Optional `c(dx, dy)` in mm overriding the style's tag
#'   offset for this element. Tags are drawn with their top-left corner at
#'   the element's top-left corner plus the offset (y down), so a negative
#'   `dx` puts the tag outside the box, to its left.
#' @param align_row,align_col Alignment group names. Panels in the same
#'   `align_row` group get their plot areas' top and bottom edges aligned on
#'   the page; `align_col` aligns the left and right edges.
#' @param align Shorthand for `align_row`.
#' @param colours `"apply"` to apply the style's named colour map, or
#'   `"keep"` to leave this panel's colours alone.
#' @param priority `"style"` (shared style wins) or `"panel"` (the panel's
#'   own theme wins and the style only fills gaps). Defaults to the style's
#'   setting.
#' @param tag_colour Colour of this element's tag (default: the tag style's
#'   colour).
#' @param theme `"style"` to give this panel the style's `theme` (if it has
#'   one, see [fig_style()]), or `"own"` to keep the panel's own look. Font
#'   sizes and line widths still come from the style.
#' @return The modified figure.
#' @export
add_panel <- function(fig, source, id, x, y, w, h, tag = NULL,
                      tag_offset = NULL,
                      align_row = NULL, align_col = NULL, align = NULL,
                      colours = c("apply", "keep"), priority = NULL,
                      theme = c("style", "own"), tag_colour = NULL) {
  check_figure(fig)
  check_string(id)
  check_number(x)
  check_number(y)
  check_number(w)
  check_number(h)
  colours <- rlang::arg_match(colours)
  theme <- rlang::arg_match(theme)
  if (!is.null(priority)) priority <- rlang::arg_match(priority, c("style", "panel"))
  align_row <- align_row %||% align
  check_string(align_row, allow_null = TRUE)
  check_string(align_col, allow_null = TRUE)
  source <- check_panel_source(source)
  el <- new_fig_element(
    "panel", id, x, y, w, h,
    source = source, tag = normalise_tag(tag), align_row = align_row,
    align_col = align_col, colours = colours, priority = priority,
    theme = theme, tag_colour = tag_colour,
    tag_offset = check_offset(tag_offset)
  )
  append_element(fig, el)
}

#' Add a raster image (or rasterised PDF)
#'
#' Images are placed at their true size and keep their aspect ratio. Give
#' only `w` or only `h` and the other follows from the image. If you give
#' both, `fit` decides what happens when the box has a different shape:
#' `"contain"` (default) fits the whole image inside the box, `"cover"` fills
#' the box and crops the overflowing edges, and `"stretch"` distorts the
#' image (and [fig_check()] reports it).
#'
#' Reading images needs the \pkg{magick} package; PDFs also need
#' \pkg{pdftools}. PNG, JPEG and TIFF (8- and 16-bit, greyscale or colour,
#' multi-page) are supported; 32-bit floating-point TIFFs are not. Pixel
#' values are never changed: adjust brightness and contrast before export,
#' where it can be documented.
#'
#' @inheritParams add_panel
#' @param path Path to a `.png`, `.jpg`, `.tif(f)` or `.pdf` file.
#' @param w,h Size in mm; give at least one.
#' @param tag Images are not tagged by default; use `TRUE` for an automatic
#'   tag or a string for a literal one.
#' @param tag_colour Colour of this element's tag (default: the tag style's
#'   colour). Use `"white"` for a tag inside a dark micrograph.
#' @param fit `"contain"`, `"cover"` or `"stretch"`; see Details.
#' @param hjust,vjust Where the image sits in its box (`"contain"`), or which
#'   part is kept (`"cover"`): `0` = left / top, `0.5` = centre, `1` = right /
#'   bottom.
#' @param crop Pixels to remove from each side before placing,
#'   `c(left, top, right, bottom)`. The aspect ratio and the effective DPI are
#'   those of the cropped image.
#' @param page Page of a multi-page TIFF or PDF.
#' @param density Rasterisation density (dpi) for PDF files.
#' @param interpolate Passed to [grid::rasterGrob()].
#' @return The modified figure.
#' @export
#' @examples
#' \dontrun{
#' figure(183, 60) |>
#'   add_image("cells.tif", id = "cells", x = 2, y = 2, w = 60, tag = TRUE,
#'             tag_colour = "white") |>
#'   add_image("stack.tif", id = "dapi", x = 64, y = 2, w = 40, h = 40,
#'             fit = "cover", page = 2, crop = c(100, 0, 100, 0))
#' }
add_image <- function(fig, path, id, x, y, w = NA, h = NA, tag = FALSE,
                      tag_offset = NULL, tag_colour = NULL,
                      fit = c("contain", "cover", "stretch"), hjust = 0.5,
                      vjust = 0.5, crop = NULL, page = 1, density = 300,
                      interpolate = FALSE) {
  check_figure(fig)
  check_string(path)
  check_string(id)
  check_number(x)
  check_number(y)
  check_number(w, allow_na = TRUE)
  check_number(h, allow_na = TRUE)
  check_number(hjust)
  check_number(vjust)
  check_number(page)
  fit <- rlang::arg_match(fit)
  if (is.na(w) && is.na(h)) {
    cli::cli_abort("Give at least one of {.arg w} or {.arg h} for image {.val {id}}.")
  }
  if (!is.null(crop) &&
      (!is.numeric(crop) || length(crop) != 4 || anyNA(crop) || any(crop < 0))) {
    cli::cli_abort(
      "{.arg crop} must be 4 non-negative pixel counts: c(left, top, right, bottom)."
    )
  }
  ext <- file_ext(path)
  if (!ext %in% c("png", "jpg", "jpeg", "tif", "tiff", "pdf")) {
    cli::cli_abort("Unsupported image type {.val {ext}} for {.file {path}}.")
  }
  tag <- if (isTRUE(tag)) NULL else normalise_tag(tag)
  el <- new_fig_element(
    "image", id, x, y, w, h,
    path = path, tag = tag, density = density, interpolate = interpolate,
    w_given = w, h_given = h, tag_offset = check_offset(tag_offset),
    tag_colour = tag_colour, fit = fit, hjust = hjust, vjust = vjust,
    crop = crop, page = page
  )
  if (file.exists(path)) el <- resolve_image_size(el)
  append_element(fig, el)
}

#' Add a text label
#'
#' @inheritParams add_panel
#' @param label The text.
#' @param x,y Anchor point in mm. `hjust`/`vjust` say where the text sits
#'   relative to it (`0.5` = centred).
#' @param id Optional id. If omitted an id like `"text_1"` is generated, but
#'   the canvas app can only patch elements with an explicit id.
#' @param size Font size in pt (default: the style's `base_size`).
#' @param face `"plain"`, `"bold"`, `"italic"` or `"bold.italic"`.
#' @param colour Text colour.
#' @param family Font family (default: the style's family).
#' @param hjust,vjust Justification.
#' @param angle Rotation in degrees.
#' @return The modified figure.
#' @export
add_text <- function(fig, label, x, y, id = NULL, size = NULL, face = "plain",
                     colour = "black", family = NULL, hjust = 0.5,
                     vjust = 0.5, angle = 0) {
  check_figure(fig)
  check_string(label)
  check_number(x)
  check_number(y)
  auto_id <- is.null(id)
  if (auto_id) {
    n <- sum(vapply(fig$elements, function(e) e$type == "text", TRUE)) + 1L
    id <- paste0("text_", n)
    while (id %in% names(fig$elements)) {
      n <- n + 1L
      id <- paste0("text_", n)
    }
  }
  check_string(id)
  face <- rlang::arg_match(face, c("plain", "bold", "italic", "bold.italic"))
  el <- new_fig_element(
    "text", id, x, y,
    label = label, size = size, face = face, colour = colour,
    family = family, hjust = hjust, vjust = vjust, angle = angle,
    auto_id = auto_id
  )
  append_element(fig, el)
}

check_offset <- function(offset, call = rlang::caller_env()) {
  if (is.null(offset)) return(NULL)
  if (!is.numeric(offset) || length(offset) != 2 || anyNA(offset)) {
    cli::cli_abort("{.arg tag_offset} must be a numeric vector of length 2.",
                   call = call)
  }
  offset
}

normalise_tag <- function(tag) {
  if (is.null(tag)) return(NULL)
  if (isFALSE(tag) || (length(tag) == 1 && is.na(tag))) return(NA_character_)
  if (is.character(tag) && length(tag) == 1) return(tag)
  cli::cli_abort("{.arg tag} must be NULL, FALSE, NA or a single string.")
}

#' @export
format.figkit_figure <- function(x, ...) {
  n <- length(x$elements)
  types <- vapply(x$elements, `[[`, "", "type")
  c(
    sprintf("<figkit figure> %g x %g mm, %d element%s", x$width, x$height,
            n, if (n == 1) "" else "s"),
    if (n) sprintf("  %-7s %-14s x=%-6g y=%-6g w=%-6s h=%-6s", types,
                   names(x$elements),
                   vapply(x$elements, `[[`, 0, "x"),
                   vapply(x$elements, `[[`, 0, "y"),
                   vapply(x$elements, function(e) format(e$w), ""),
                   vapply(x$elements, function(e) format(e$h), ""))
  )
}

#' Print a figure
#'
#' Renders a PNG snapshot at true size and shows it scaled to fit the
#' current graphics device, so the preview never clips. Use [fig_draw()] to
#' draw at true physical size, or [fig_export()] to write a file.
#'
#' @param x A figure.
#' @param preview If `TRUE` (the default in interactive sessions), draw a
#'   preview; otherwise only print a text summary.
#' @param dpi Preview resolution.
#' @param ... Unused.
#' @export
print.figkit_figure <- function(x, preview = interactive(), dpi = 150, ...) {
  cat(format(x), sep = "\n")
  if (preview && length(x$elements)) {
    rlang::check_installed("png", "to preview figures")
    path <- fig_snapshot(x, dpi = dpi)
    img <- png::readPNG(path)
    grid::grid.newpage()
    # A respected 1x1 layout keeps the page aspect ratio and fits the device.
    lay <- grid::grid.layout(1, 1, widths = grid::unit(x$width, "null"),
                             heights = grid::unit(x$height, "null"),
                             respect = TRUE)
    grid::pushViewport(grid::viewport(layout = lay))
    grid::grid.draw(grid::rasterGrob(
      img, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1),
      width = grid::unit(1, "npc"), height = grid::unit(1, "npc")
    ))
    grid::popViewport()
  }
  invisible(x)
}
