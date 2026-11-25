#' Build a figure as a grid grob
#'
#' This is the core of the render pipeline. Each panel is styled,
#' recoloured and converted to a gtable (cached), alignment groups are
#' padded, and every element is put in a viewport of its exact mm size on a
#' page of the figure's size. The user's ggplot objects are never modified.
#'
#' @param fig A [figure()].
#' @param device_type `"systemfonts"` (ragg, svglite) or `"cairo"`
#'   (cairo_pdf). It only affects the cache key, because text metrics can
#'   differ slightly between font back-ends.
#' @param warn If `TRUE`, render warnings (stale panels, missing fonts) are
#'   raised.
#' @return A [grid::gTree()] whose viewport is exactly `width` x `height` mm.
#' @export
fig_grob <- function(fig, device_type = "systemfonts", warn = TRUE) {
  check_figure(fig)
  built <- with_measure_device(build_figure(fig, device_type),
                               width = fig$width, height = fig$height)
  if (warn) emit_warnings(built$warnings)
  assemble_grob(fig, built)
}

#' Draw a figure on the current device at true size
#'
#' @inheritParams fig_grob
#' @param newpage Start a new page first?
#' @return The figure, invisibly.
#' @export
fig_draw <- function(fig, newpage = TRUE) {
  g <- fig_grob(fig)
  if (newpage) grid::grid.newpage()
  grid::grid.draw(g)
  invisible(fig)
}

# Build every element. Must run with a device open (for text metrics).
# Returns list(items, tags, warnings), where items are named by id and each
# has $type, $box (x, y, w, h in mm), $grob, and type-specific extras.
build_figure <- function(fig, device_type = "systemfonts") {
  style <- fig$style
  warnings <- character()
  if (!font_resolves(style$family)) {
    warnings <- c(warnings, sprintf(
      "Font family '%s' was not found by systemfonts; a fallback font will be used.",
      style$family
    ))
  }
  items <- list()
  for (el in fig$elements) {
    item <- switch(el$type,
      panel = build_panel(el, style, device_type),
      image = build_image(el),
      text = build_text(el, style)
    )
    warnings <- c(warnings, item$warnings)
    items[[el$id]] <- item
  }
  items <- align_panels(items, fig)
  list(items = items, tags = assign_tags(fig, items),
       warnings = unique(warnings))
}

build_panel <- function(el, style, device_type) {
  src <- resolve_panel(el)
  priority <- el$priority %||% style$priority
  map <- if (identical(el$colours, "apply")) style$colours else NULL
  key <- rlang::hash(list(
    "panel", src$key, style_key(style), map, priority, device_type,
    pkg_version("figkit"), pkg_version("ggplot2")
  ))
  res <- cache_get(key)
  if (is.null(res)) {
    res <- with_global_geoms(style, {
      p <- apply_style(src$plot, style, priority)
      b <- ggplot2::ggplot_build(p)
      cm <- apply_colour_map(p, map, built = b)
      if (length(map) && any(cm$record$mapped)) {
        b <- ggplot2::ggplot_build(cm$plot)
      }
      list(gtable = ggplot2::ggplot_gtable(b), record = cm$record)
    })
    cache_set(key, res)
  }
  list(
    type = "panel", id = el$id, box = el_box(el), gtable = res$gtable,
    record = res$record, source = src$label, warnings = src$warnings,
    cache_key = key
  )
}

build_text <- function(el, style) {
  size <- el$size %||% style$base_size
  family <- el$family %||% style$family
  gp <- grid::gpar(fontsize = size, fontface = el$face, fontfamily = family,
                   col = el$colour)
  wpt <- systemfonts::string_width(
    el$label, family = family, size = size, res = pt_per_in,
    weight = if (grepl("bold", el$face)) "bold" else "normal",
    italic = grepl("italic", el$face)
  )
  w <- pt_to_mm(wpt)
  h <- pt_to_mm(size)
  if (abs(el$angle %% 180 - 90) < 1e-8) {
    tmp <- w
    w <- h
    h <- tmp
  }
  box <- c(x = el$x - el$hjust * w, y = el$y - (1 - el$vjust) * h, w = w, h = h)
  list(type = "text", id = el$id, box = box, size = size, family = family,
       label = el$label, gp = gp, el = el, warnings = character())
}

el_box <- function(el) c(x = el$x, y = el$y, w = el$w, h = el$h)

# Put built items on the page.
assemble_grob <- function(fig, built) {
  W <- fig$width
  H <- fig$height
  children <- list()
  if (!is.na(fig$background)) {
    children[["background"]] <- grid::rectGrob(
      gp = grid::gpar(fill = fig$background, col = NA)
    )
  }
  for (item in built$items) {
    b <- item$box
    if (item$type == "text") {
      el <- item$el
      children[[item$id]] <- grid::textGrob(
        item$label, x = mm(el$x), y = mm(H - el$y), hjust = el$hjust,
        vjust = el$vjust, rot = el$angle, gp = item$gp, name = item$id
      )
      next
    }
    vp <- grid::viewport(
      x = mm(b[["x"]]), y = mm(H - b[["y"]]), width = mm(b[["w"]]),
      height = mm(b[["h"]]), just = c("left", "top"), clip = "off"
    )
    inner <- if (item$type == "panel") item$gtable else item$grob
    children[[item$id]] <- grid::gTree(children = grid::gList(inner), vp = vp,
                                       name = item$id)
  }
  tag_style <- fig$style$tag
  for (id in names(built$tags)) {
    tag <- built$tags[[id]]
    if (is.na(tag)) next
    b <- built$items[[id]]$box
    off <- fig$elements[[id]]$tag_offset %||% tag_style$offset
    children[[paste0("tag_", id)]] <- grid::textGrob(
      tag,
      x = mm(b[["x"]] + off[1]),
      y = mm(H - b[["y"]] - off[2]),
      hjust = 0, vjust = 1, name = paste0("tag_", id),
      gp = grid::gpar(fontsize = tag_style$size, fontface = tag_style$face,
                      fontfamily = tag_style$family %||% fig$style$family)
    )
  }
  grid::gTree(
    children = do.call(grid::gList, unname(children)),
    vp = grid::viewport(width = mm(W), height = mm(H)),
    name = "figkit_figure"
  )
}

emit_warnings <- function(msgs) {
  for (m in unique(msgs)) cli::cli_warn(m)
}
