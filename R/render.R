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
  hidden <- hidden_legend_ids(fig)
  items <- list()
  # Scale bars are built last because they are placed on a built image.
  els <- fig$elements
  order <- c(which(vapply(els, `[[`, "", "type") != "scalebar"),
             which(vapply(els, `[[`, "", "type") == "scalebar"))
  for (el in els[order]) {
    item <- switch(el$type,
      panel = build_panel(el, style, device_type,
                          hide_legend = el$id %in% hidden),
      image = build_image(el),
      text = build_text(el, style),
      legend = build_legend(el, fig, device_type),
      line = build_line(el, style),
      rect = build_rect(el, style),
      scalebar = build_scalebar(el, style, items),
      placeholder = build_placeholder(el, style)
    )
    warnings <- c(warnings, item$warnings)
    items[[el$id]] <- item
  }
  items <- items[names(els)]
  items <- align_panels(items, fig)
  list(items = items, tags = assign_tags(fig, items),
       warnings = unique(warnings))
}

build_panel <- function(el, style, device_type, hide_legend = FALSE) {
  extra <- if (hide_legend) ggplot2::theme(legend.position = "none")
  res <- styled_gtable(el, style, device_type, extra)
  list(
    type = "panel", id = el$id, box = el_box(el), gtable = res$gtable,
    record = res$record, source = res$label, warnings = res$warnings,
    cache_key = res$key
  )
}

# Style, recolour and convert a panel's plot to a (cached) gtable. `extra`
# is a theme added last (used to hide or reposition the legend).
styled_gtable <- function(el, style, device_type, extra = NULL) {
  src <- resolve_panel(el)
  priority <- el$priority %||% style$priority
  theme <- el$theme %||% "style"
  map <- if (identical(el$colours, "apply")) style$colours else NULL
  key <- rlang::hash(list(
    "panel", src$key, style_key(style), map, priority, theme,
    hashable(extra), device_type, pkg_version("figkit"),
    pkg_version("ggplot2")
  ))
  res <- cache_get(key)
  if (is.null(res)) {
    res <- with_global_geoms(style, {
      p <- apply_style(src$plot, style, priority, theme)
      if (!is.null(extra)) p <- p + extra
      b <- ggplot2::ggplot_build(p)
      cm <- apply_colour_map(p, map, built = b)
      if (length(map) && any(cm$record$mapped)) {
        b <- ggplot2::ggplot_build(cm$plot)
      }
      list(gtable = ggplot2::ggplot_gtable(b), record = cm$record)
    })
    cache_set(key, res)
  }
  c(res, list(key = key, label = src$label, warnings = src$warnings))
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
  children <- c(children, element_grobs(fig, built), tag_grobs(fig, built))
  grid::gTree(
    children = do.call(grid::gList, unname(children)),
    vp = grid::viewport(width = mm(W), height = mm(H)),
    name = "figkit_figure"
  )
}

# One grob per built item, named by id, in page coordinates (drawn in a
# viewport the size of the page).
element_grobs <- function(fig, built) {
  H <- fig$height
  children <- list()
  for (item in built$items) {
    b <- item$box
    if (item$type %in% c("line", "rect", "scalebar")) {
      children[[item$id]] <- shape_grob(item, H)
      next
    }
    if (item$type == "placeholder") {
      b <- item$box
      vp <- grid::viewport(
        x = mm(b[["x"]]), y = mm(H - b[["y"]]), width = mm(b[["w"]]),
        height = mm(b[["h"]]), just = c("left", "top"), clip = "on"
      )
      children[[item$id]] <- grid::gTree(children = grid::gList(item$grob),
                                         vp = vp, name = item$id)
      next
    }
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
  children
}

# Tag grobs named by element id (page coordinates).
tag_grobs <- function(fig, built) {
  H <- fig$height
  children <- list()
  for (id in names(built$tags)) {
    tag <- tag_spec(fig, built, id)
    if (is.null(tag)) next
    children[[id]] <- grid::textGrob(
      tag$label, x = mm(tag$x), y = mm(H - tag$y), hjust = 0, vjust = 1,
      name = paste0("tag_", id), gp = tag$gp
    )
  }
  children
}

# Label, anchor (top-left, mm) and gpar of an element's tag, or NULL.
tag_spec <- function(fig, built, id) {
  tag <- built$tags[[id]]
  if (is.null(tag) || is.na(tag)) return(NULL)
  tag_style <- fig$style$tag
  b <- built$items[[id]]$box
  off <- fig$elements[[id]]$tag_offset %||% tag_style$offset
  list(
    label = tag, x = b[["x"]] + off[1], y = b[["y"]] + off[2],
    size = tag_style$size,
    gp = grid::gpar(fontsize = tag_style$size, fontface = tag_style$face,
                    fontfamily = tag_style$family %||% fig$style$family,
                    col = fig$elements[[id]]$tag_colour %||% tag_style$colour %||% "black")
  )
}

# Grob for a shape item (see shapes.R). Shape geometry is mm from the
# page's top-left; this is where it is flipped to grid's bottom-left origin.
shape_grob <- function(item, H) {
  s <- item$shape
  g <- switch(item$type,
    line = grid::segmentsGrob(
      x0 = mm(s$x), y0 = mm(H - s$y), x1 = mm(s$xend), y1 = mm(H - s$yend),
      arrow = s$arrow, gp = s$gp
    ),
    rect = grid::roundrectGrob(
      x = mm(s$x), y = mm(H - s$y), width = mm(s$w), height = mm(s$h),
      r = mm(s$radius), just = c("left", "top"), gp = s$gp
    ),
    scalebar = grid::gList(
      grid::rectGrob(
        x = mm(s$bar[["x"]]), y = mm(H - s$bar[["y"]]),
        width = mm(s$bar[["w"]]), height = mm(s$bar[["h"]]),
        just = c("left", "top"), gp = s$bar_gp
      ),
      if (!is.null(s$label)) {
        grid::textGrob(
          s$label, x = mm(s$label_x), y = mm(H - s$label_y),
          vjust = 0, gp = s$label_gp
        )
      }
    )
  )
  if (inherits(g, "gList")) g <- grid::gTree(children = g)
  grid::gTree(children = grid::gList(g), name = item$id)
}

emit_warnings <- function(msgs) {
  for (m in unique(msgs)) cli::cli_warn(m)
}
