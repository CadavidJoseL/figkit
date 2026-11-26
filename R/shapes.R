#' Add a line or an arrow
#'
#' Draws a straight line from (`x`, `y`) to (`xend`, `yend`), in mm from the
#' page's top-left corner. `add_arrow()` is `add_line()` with an arrow head.
#'
#' @inheritParams add_panel
#' @param x,y Start point in mm.
#' @param xend,yend End point in mm.
#' @param colour Line colour.
#' @param linewidth Stroke width in **true** mm (default: the style's
#'   `linewidth`).
#' @param linetype Line type, for example `"solid"`, `"dashed"`, `"dotted"`.
#' @param head_length Length of the arrow head in mm.
#' @param head_angle Half-angle of the arrow head in degrees.
#' @param head_type `"closed"` (filled triangle) or `"open"`.
#' @param ends Which end gets the head: `"last"`, `"first"` or `"both"`.
#' @return The modified figure.
#' @export
#' @examples
#' figure(60, 40) |>
#'   add_line(id = "rule", x = 5, y = 35, xend = 55, yend = 35) |>
#'   add_arrow(id = "pointer", x = 10, y = 10, xend = 30, yend = 25)
add_line <- function(fig, id, x, y, xend, yend, colour = "black",
                     linewidth = NULL, linetype = "solid") {
  new_line(fig, id, x, y, xend, yend, colour, linewidth, linetype,
           arrow = NULL)
}

#' @rdname add_line
#' @export
add_arrow <- function(fig, id, x, y, xend, yend, colour = "black",
                      linewidth = NULL, linetype = "solid",
                      head_length = 1.5, head_angle = 25,
                      head_type = c("closed", "open"),
                      ends = c("last", "first", "both")) {
  check_number(head_length)
  check_number(head_angle)
  arrow <- list(length = head_length, angle = head_angle,
                type = rlang::arg_match(head_type),
                ends = rlang::arg_match(ends))
  new_line(fig, id, x, y, xend, yend, colour, linewidth, linetype,
           arrow = arrow, call = rlang::current_env())
}

new_line <- function(fig, id, x, y, xend, yend, colour, linewidth, linetype,
                     arrow, call = rlang::caller_env()) {
  check_figure(fig, call = call)
  check_string(id, call = call)
  check_number(x, call = call)
  check_number(y, call = call)
  check_number(xend, call = call)
  check_number(yend, call = call)
  check_number(linewidth, allow_null = TRUE, call = call)
  el <- new_fig_element(
    "line", id, x, y,
    w = abs(xend - x), h = abs(yend - y),
    xend = xend, yend = yend, colour = colour, linewidth = linewidth,
    linetype = linetype, arrow = arrow
  )
  append_element(fig, el, call = call)
}

#' Add a rectangle
#'
#' Draws a rectangle (for example a frame, a highlight or an inset box)
#' with its top-left corner at (`x`, `y`) mm.
#'
#' @inheritParams add_line
#' @param w,h Size in mm.
#' @param fill Fill colour (`NA` for none).
#' @param radius Corner radius in mm (`0` for square corners).
#' @return The modified figure.
#' @export
add_rect <- function(fig, id, x, y, w, h, colour = "black", fill = NA,
                     linewidth = NULL, linetype = "solid", radius = 0) {
  check_figure(fig)
  check_string(id)
  check_number(x)
  check_number(y)
  check_number(w)
  check_number(h)
  check_number(radius)
  check_number(linewidth, allow_null = TRUE)
  el <- new_fig_element(
    "rect", id, x, y, w, h,
    colour = colour, fill = fill, linewidth = linewidth,
    linetype = linetype, radius = radius
  )
  append_element(fig, el)
}

#' Add a scale bar to an image
#'
#' Places a scale bar in a corner of an image added with [add_image()]. Its
#' length on the page follows from the image's pixel size, so the bar stays
#' correct when the image is resized.
#'
#' @inheritParams add_line
#' @param on Id of the image.
#' @param length Bar length in the image's physical units (for example
#'   `50` for 50 micrometres).
#' @param pixel_size Physical size of one image pixel, in the same units
#'   (for example `0.325` for 0.325 micrometres per pixel).
#' @param unit Unit label used in the default label (default: micrometres).
#' @param label Text above the bar. `NULL` gives `"<length> <unit>"`;
#'   `FALSE` gives no label.
#' @param corner Corner of the image: `"bottomright"`, `"bottomleft"`,
#'   `"topright"` or `"topleft"`.
#' @param inset Distance from the image edges in mm, `c(dx, dy)` or one
#'   number for both.
#' @param thickness Bar thickness in mm.
#' @param colour Colour of the bar and label.
#' @param size Label size in pt (default: the style's `small_size`).
#' @param face Label font face.
#' @return The modified figure.
#' @export
add_scalebar <- function(fig, on, id, length, pixel_size,
                         unit = "\u00b5m", label = NULL,
                         corner = c("bottomright", "bottomleft", "topright",
                                    "topleft"),
                         inset = 2, thickness = 0.8, colour = "white",
                         size = NULL, face = "bold") {
  check_figure(fig)
  check_string(on)
  check_string(id)
  check_number(length)
  check_number(pixel_size)
  check_number(thickness)
  if (length <= 0 || pixel_size <= 0) {
    cli::cli_abort("{.arg length} and {.arg pixel_size} must be positive.")
  }
  if (!is.numeric(inset) || !length(inset) %in% 1:2) {
    cli::cli_abort("{.arg inset} must be one or two numbers (mm).")
  }
  if (is.null(label)) label <- paste(format(length), unit)
  if (isFALSE(label)) label <- NULL
  el <- new_fig_element(
    "scalebar", id, NA_real_, NA_real_,
    on = on, length = length, pixel_size = pixel_size, label = label,
    corner = rlang::arg_match(corner), inset = rep_len(inset, 2),
    thickness = thickness, colour = colour, size = size,
    face = rlang::arg_match(face, c("plain", "bold", "italic", "bold.italic"))
  )
  append_element(fig, el)
}

#' Add a placeholder panel
#'
#' Adds a gray rectangle with a label, as a stand-in for a panel that has not
#' been created yet. Replace it with [add_panel()] when the data is ready.
#'
#' @inheritParams add_rect
#' @param label Text to display in the centre.
#' @return The modified figure.
#' @export
#' @examples
#' figure(89, 60) |>
#'   add_placeholder(id = "ph", x = 5, y = 5, w = 79, h = 50)
add_placeholder <- function(fig, id, x, y, w, h, label = "placeholder") {
  check_figure(fig)
  check_string(id)
  check_number(x); check_number(y); check_number(w); check_number(h)
  check_string(label)
  el <- new_fig_element("placeholder", id, x, y, w, h, label = label)
  append_element(fig, el)
}

build_placeholder <- function(el, style) {
  gp_rect <- grid::gpar(fill = "#e0e0e0", col = "#aaaaaa",
                        lwd = mm_to_lwd(0.3), lty = "dashed")
  size_pt <- max(7, min(style$base_size, el$h * 2.5))
  gp_text <- grid::gpar(col = "#888888", fontsize = size_pt,
                        fontfamily = style$family)
  grob <- grid::gTree(children = grid::gList(
    grid::rectGrob(gp = gp_rect),
    grid::textGrob(el$label, gp = gp_text)
  ))
  list(type = "placeholder", id = el$id, box = el_box(el), grob = grob,
       warnings = character())
}

shape_gp <- function(el, style, fill = NA) {
  grid::gpar(
    col = el$colour, fill = fill, lty = el$linetype,
    lwd = mm_to_lwd(el$linewidth %||% style$linewidth), lineend = "butt",
    linejoin = "mitre"
  )
}

build_line <- function(el, style) {
  arrow <- if (!is.null(el$arrow)) {
    grid::arrow(angle = el$arrow$angle, length = mm(el$arrow$length),
                ends = el$arrow$ends, type = el$arrow$type)
  }
  fill <- if (!is.null(el$arrow) && el$arrow$type == "closed") el$colour else NA
  box <- c(x = min(el$x, el$xend), y = min(el$y, el$yend),
           w = abs(el$xend - el$x), h = abs(el$yend - el$y))
  list(type = "line", id = el$id, box = box, warnings = character(),
       shape = list(x = el$x, y = el$y, xend = el$xend, yend = el$yend,
                    arrow = arrow, gp = shape_gp(el, style, fill)))
}

build_rect <- function(el, style) {
  list(type = "rect", id = el$id, box = el_box(el), warnings = character(),
       shape = list(x = el$x, y = el$y, w = el$w, h = el$h,
                    radius = el$radius, gp = shape_gp(el, style, el$fill)))
}

build_scalebar <- function(el, style, items) {
  img <- items[[el$on]]
  if (is.null(img) || img$type != "image") {
    cli::cli_abort(
      "Scale bar {.val {el$id}}: {.arg on} = {.val {el$on}} is not an image id."
    )
  }
  ib <- img$box
  bar_w <- el$length / el$pixel_size * ib[["w"]] / img$px[["w"]]
  size <- el$size %||% style$small_size
  gap <- 0.5
  label_h <- if (is.null(el$label)) 0 else pt_to_mm(size) + gap
  total_h <- el$thickness + label_h
  right <- grepl("right", el$corner)
  bottom <- grepl("bottom", el$corner)
  bx <- if (right) ib[["x"]] + ib[["w"]] - el$inset[1] - bar_w else ib[["x"]] + el$inset[1]
  top <- if (bottom) ib[["y"]] + ib[["h"]] - el$inset[2] - total_h else ib[["y"]] + el$inset[2]
  bar <- c(x = bx, y = top + label_h, w = bar_w, h = el$thickness)
  warnings <- character()
  if (bar_w > ib[["w"]] - el$inset[1]) {
    warnings <- sprintf(
      "Scale bar '%s' (%.1f mm) is wider than image '%s'.", el$id, bar_w, el$on
    )
  }
  list(
    type = "scalebar", id = el$id,
    box = c(x = bx, y = top, w = bar_w, h = total_h), warnings = warnings,
    bar_mm = bar_w, on = el$on, source = el$on,
    shape = list(
      bar = bar, bar_gp = grid::gpar(col = NA, fill = el$colour),
      label = el$label, label_x = bx + bar_w / 2, label_y = top + label_h - gap,
      label_gp = grid::gpar(col = el$colour, fontsize = size,
                            fontface = el$face, fontfamily = style$family)
    )
  )
}
