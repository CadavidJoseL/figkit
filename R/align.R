# Alignment groups. Panels sharing an `align_row` group get their plot
# areas' top and bottom edges aligned on the page; `align_col` aligns left
# and right edges. Padding is added as absolute rows/columns to a copy of the
# cached gtable, so a panel's cache entry is unaffected by its group.
#
# Limitations (documented in ?add_panel and DESIGN.md): it aligns the outer
# extent of all facet panels together, not each facet; a legend on an aligned
# side counts as margin, so the plot area shrinks to compensate; panels with
# a fixed aspect ratio (coord_fixed / aspect.ratio) may still not line up.

align_panels <- function(items, fig) {
  els <- fig$elements
  for (dir in c("row", "col")) {
    field <- paste0("align_", dir)
    grp <- vapply(els, function(e) {
      if (e$type == "panel" && !is.null(e[[field]])) e[[field]] else NA_character_
    }, "")
    for (g in unique(stats_na_omit(grp))) {
      ids <- names(els)[!is.na(grp) & grp == g]
      if (length(ids) < 2) next
      items[ids] <- align_group(items[ids], dir)
    }
  }
  items
}

stats_na_omit <- function(x) x[!is.na(x)]

align_group <- function(items, dir) {
  m <- lapply(items, function(it) panel_margins(it$gtable))
  if (dir == "row") {
    y <- vapply(items, function(it) it$box[["y"]], 0)
    h <- vapply(items, function(it) it$box[["h"]], 0)
    top <- y + vapply(m, `[[`, 0, "top")
    bottom <- y + h - vapply(m, `[[`, 0, "bottom")
    pad_a <- max(top) - top
    pad_b <- bottom - min(bottom)
  } else {
    x <- vapply(items, function(it) it$box[["x"]], 0)
    w <- vapply(items, function(it) it$box[["w"]], 0)
    left <- x + vapply(m, `[[`, 0, "left")
    right <- x + w - vapply(m, `[[`, 0, "right")
    pad_a <- max(left) - left
    pad_b <- right - min(right)
  }
  for (i in seq_along(items)) {
    gt <- items[[i]]$gtable
    if (dir == "row") {
      gt <- gtable::gtable_add_rows(gt, mm(pad_a[i]), pos = 0)
      gt <- gtable::gtable_add_rows(gt, mm(pad_b[i]), pos = -1)
    } else {
      gt <- gtable::gtable_add_cols(gt, mm(pad_a[i]), pos = 0)
      gt <- gtable::gtable_add_cols(gt, mm(pad_b[i]), pos = -1)
    }
    items[[i]]$gtable <- gt
    items[[i]]$align_pad <- c(items[[i]]$align_pad, stats::setNames(
      c(pad_a[i], pad_b[i]),
      if (dir == "row") c("top", "bottom") else c("left", "right")
    ))
  }
  items
}

# Absolute space (mm) around the block of panel cells of a ggplot gtable.
# Must be called with a device open.
panel_margins <- function(gt) {
  lay <- gt$layout[grepl("^panel", gt$layout$name), , drop = FALSE]
  t <- min(lay$t)
  b <- max(lay$b)
  l <- min(lay$l)
  r <- max(lay$r)
  sum_mm <- function(units, idx, conv) {
    idx <- idx[idx >= 1 & idx <= length(units)]
    if (!length(idx)) return(0)
    sum(vapply(idx, function(i) {
      u <- units[i]
      if (grid::unitType(u) == "null") 0 else conv(u, "mm", valueOnly = TRUE)
    }, 0))
  }
  nr <- length(gt$heights)
  nc <- length(gt$widths)
  list(
    top = sum_mm(gt$heights, seq_len(t - 1), grid::convertHeight),
    bottom = sum_mm(gt$heights, seq.int(b + 1, length.out = nr - b), grid::convertHeight),
    left = sum_mm(gt$widths, seq_len(l - 1), grid::convertWidth),
    right = sum_mm(gt$widths, seq.int(r + 1, length.out = nc - r), grid::convertWidth)
  )
}
