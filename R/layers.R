# Per-element layers for the canvas app (fig_app()).
#
# Instead of one PNG of the whole page, every element and every tag is drawn
# into its own transparent PNG covering its box plus a small bleed. The file
# is named by a hash of everything that affects its pixels *except its
# position on the page*, so moving an element reuses the PNG the browser
# already has: only the elements whose look changed are redrawn.

# Render (if not already in `dir`) and describe the layers of a built
# figure. Must be called with a device open (the build's measuring device).
# Returns a list of layers: id, owner (element id), kind ("element" or
# "tag"), x, y, w, h (mm, top-left origin) and file (basename in `dir`).
render_layers <- function(fig, built, dir, dpi) {
  W <- fig$width
  H <- fig$height
  grobs <- element_grobs(fig, built)
  layers <- list()
  todo <- list()
  for (id in names(built$items)) {
    item <- built$items[[id]]
    bleed <- if (item$type == "line") 3 else 2
    lay <- layer_frame(item$box, dpi, bleed)
    key <- rlang::hash(list(
      "layer", element_layer_key(item, fig$elements[[id]]),
      round(item$box[c("w", "h")], 4), bleed, dpi, lay$px_w, lay$px_h,
      pkg_version("figkit")
    ))
    layers[[length(layers) + 1]] <- layer_entry(id, id, "element", lay, key)
    todo[[key]] <- list(grob = grobs[[id]], lay = lay)
  }
  for (id in names(built$tags)) {
    tag <- tag_spec(fig, built, id)
    if (is.null(tag)) next
    size_mm <- pt_to_mm(tag$size)
    box <- c(x = tag$x, y = tag$y, w = size_mm * (0.8 * nchar(tag$label) + 1),
             h = size_mm * 1.4)
    lay <- layer_frame(box, dpi, 1)
    key <- rlang::hash(list("tag", tag$label, tag$gp, dpi, lay$px_w, lay$px_h,
                            pkg_version("figkit")))
    grob <- grid::textGrob(tag$label, x = mm(tag$x), y = mm(H - tag$y),
                           hjust = 0, vjust = 1, gp = tag$gp)
    layers[[length(layers) + 1]] <- layer_entry(paste0("tag:", id), id, "tag",
                                                lay, key)
    todo[[key]] <- list(grob = grob, lay = lay)
  }
  for (key in names(todo)) {
    f <- file.path(dir, paste0(key, ".png"))
    if (!file.exists(f)) draw_layer_png(f, todo[[key]]$grob, todo[[key]]$lay, W, H, dpi)
  }
  layers
}

layer_entry <- function(id, owner, kind, lay, key) {
  list(id = id, owner = owner, kind = kind, x = lay$x, y = lay$y, w = lay$w,
       h = lay$h, file = paste0(key, ".png"))
}

# The layer's extent: the box plus `bleed` mm on each side, rounded up to
# whole pixels at `dpi` so the browser can show it without resampling.
layer_frame <- function(box, dpi, bleed) {
  px_w <- max(1, ceiling(mm_to_in(box[["w"]] + 2 * bleed) * dpi - 1e-6))
  px_h <- max(1, ceiling(mm_to_in(box[["h"]] + 2 * bleed) * dpi - 1e-6))
  list(x = box[["x"]] - bleed, y = box[["y"]] - bleed,
       w = in_to_mm(px_w / dpi), h = in_to_mm(px_h / dpi),
       px_w = px_w, px_h = px_h)
}

# What determines an element's pixels, relative to its own box.
element_layer_key <- function(item, el) {
  b <- item$box
  rel <- function(v) round(v, 4)
  switch(item$type,
    panel = list(item$cache_key, item$align_pad),
    image = {
      info <- file.info(el$path)
      list(normalizePath(el$path, winslash = "/", mustWork = FALSE),
           as.numeric(info$mtime), info$size, el$page, el$crop, el$density,
           unname(item$window), el$interpolate)
    },
    legend = list(item$grob),
    text = list(item$label, item$gp, el$hjust, el$vjust, el$angle,
                rel(el$x - b[["x"]]), rel(el$y - b[["y"]])),
    line = {
      s <- item$shape
      list(rel(s$xend - s$x), rel(s$yend - s$y), rel(s$x - b[["x"]]),
           rel(s$y - b[["y"]]), s$arrow, s$gp)
    },
    rect = {
      s <- item$shape
      list(s$radius, s$gp)
    },
    placeholder = list(el$label, el$w, el$h),
    # scale bars follow their image; key on their absolute geometry
    list(item$shape, b)
  )
}

# Draw `grob` (in page coordinates) into a transparent PNG showing only the
# layer's part of the page.
draw_layer_png <- function(file, grob, lay, W, H, dpi) {
  prev <- grDevices::dev.cur()
  ragg::agg_png(file, width = lay$px_w, height = lay$px_h, units = "px",
                res = dpi, background = "transparent")
  dev <- grDevices::dev.cur()
  on.exit({
    grDevices::dev.off(dev)
    if (prev != 1L && prev %in% grDevices::dev.list()) grDevices::dev.set(prev)
  }, add = TRUE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(
    x = mm(-lay$x), y = mm(lay$h + lay$y), width = mm(W), height = mm(H),
    just = c("left", "top"), clip = "off"
  ))
  grid::grid.draw(grob)
  invisible(file)
}

# Plot area (block of panel cells, after alignment padding) of every panel,
# in page mm. Must be called with a device open.
plot_areas <- function(built) {
  out <- list()
  for (it in built$items) {
    if (it$type != "panel") next
    m <- panel_margins(it$gtable)
    b <- it$box
    out[[it$id]] <- list(
      x = b[["x"]] + m$left, y = b[["y"]] + m$top,
      w = b[["w"]] - m$left - m$right, h = b[["h"]] - m$top - m$bottom
    )
  }
  out
}
