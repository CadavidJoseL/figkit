#' Check a figure for common problems
#'
#' Builds the figure (using the cache) and reports:
#' text smaller than the journal (or style) minimum; stretched images; images below the
#' required resolution; elements outside the page; overlapping panels and
#' images; a page width that matches none of the journal's column widths;
#' the same group shown in different colours in different panels; levels
#' missing from the colour map; fonts that cannot be found; stale panels;
#' and elements the future canvas app cannot patch (no explicit id, or
#' non-literal geometry in `script`).
#'
#' @param fig A [figure()].
#' @param journal Journal key; defaults to the figure's journal.
#' @param script Optional path of the figure script, used to check that
#'   every geometry argument is a literal number (see [fig_locate()]).
#' @return A data frame (class `figkit_check`) with columns `id`, `check`,
#'   `severity` (`"error"`, `"warning"`, `"note"`) and `message`.
#' @export
fig_check <- function(fig, journal = fig$journal, script = NULL) {
  check_figure(fig)
  # fig_app() runs its own checks and discards the script's output.
  if (in_app_mode()) {
    return(structure(
      data.frame(id = character(), check = character(), severity = character(),
                 message = character()),
      class = c("figkit_check", "data.frame")
    ))
  }
  built <- with_measure_device(build_figure(fig), fig$width, fig$height,
                               type = "ragg")
  check_built(fig, built, journal = journal, script = script)
}

# The checks of fig_check() on an already built figure.
check_built <- function(fig, built, journal = fig$journal, script = NULL) {
  j <- if (!is.null(journal)) journal_row(journal) else NULL
  style <- fig$style
  res <- list()
  add <- function(id, check, severity, message) {
    res[[length(res) + 1]] <<- data.frame(id = id, check = check,
                                          severity = severity,
                                          message = message)
  }
  items <- built$items
  W <- fig$width
  H <- fig$height

  # Text size
  min_pt <- (j$min_font_pt %|NA|% NULL) %||% style$small_size
  for (it in items) {
    fs <- switch(it$type,
      panel = grob_fontsizes(it$gtable),
      text = it$size,
      numeric()
    )
    fs <- fs[is.finite(fs)]
    if (length(fs) && min(fs) < min_pt - 0.05) {
      add(it$id, "font_size", "warning", sprintf(
        "Smallest text is %.2g pt; the minimum is %g pt.", min(fs), min_pt
      ))
    }
  }
  tag_size <- style$tag$size
  if (any(!is.na(built$tags)) && tag_size < min_pt - 0.05) {
    add(NA, "font_size", "warning",
        sprintf("Tag size %g pt is below the %g pt minimum.", tag_size, min_pt))
  }

  # Image resolution
  min_dpi <- (j$dpi_photo %|NA|% NULL) %||% 300
  for (it in items) {
    if (it$type == "image" && it$dpi < min_dpi - 0.5) {
      add(it$id, "image_dpi", "warning", sprintf(
        "Effective resolution is %.0f dpi; %g dpi is required.", it$dpi, min_dpi
      ))
    }
  }

  # Image aspect ratio (only fit = "stretch" can distort)
  for (it in items) {
    if (it$type == "image" && abs(it$distortion) > 0.01) {
      add(it$id, "image_aspect", "warning", sprintf(
        "Image is stretched: its aspect ratio is off by %.0f%% (fit = \"stretch\").",
        100 * abs(it$distortion)
      ))
    }
  }

  # Bounds and overlap
  eps <- 0.01
  for (it in items) {
    b <- it$box
    if (b[["x"]] < -eps || b[["y"]] < -eps || b[["x"]] + b[["w"]] > W + eps ||
        b[["y"]] + b[["h"]] > H + eps) {
      add(it$id, "bounds", "error", sprintf(
        "Element extends outside the %g x %g mm page.", W, H
      ))
    }
  }
  boxed <- Filter(function(it) it$type %in% c("panel", "image", "legend"), items)
  ids <- names(boxed)
  for (a in seq_along(ids)) for (b in seq_along(ids)) {
    if (b <= a) next
    ov <- overlap_area(boxed[[a]]$box, boxed[[b]]$box)
    if (ov > 0.5) {
      add(ids[a], "overlap", "warning", sprintf(
        "Overlaps '%s' by %.1f mm^2.", ids[b], ov
      ))
    }
  }

  # Page size vs journal
  if (!is.null(j)) {
    widths <- unlist(j[c("single_mm", "onehalf_mm", "double_mm")])
    widths <- widths[!is.na(widths)]
    if (length(widths)) {
      if (W > max(widths) + 1) {
        add(NA, "width", "error", sprintf(
          "Figure width %g mm exceeds %s's maximum of %g mm.", W, j$name, max(widths)
        ))
      } else if (!any(abs(W - widths) <= 1)) {
        add(NA, "width", "note", sprintf(
          "Figure width %g mm matches none of %s's column widths (%s mm).",
          W, j$name, paste(widths, collapse = ", ")
        ))
      }
    }
    if (!is.na(j$max_height_mm) && H > j$max_height_mm + 1) {
      add(NA, "height", "warning", sprintf(
        "Figure height %g mm exceeds %s's maximum of %g mm.", H, j$name, j$max_height_mm
      ))
    }
    if (!identical(j$status, "official")) {
      add(NA, "journal", "note", sprintf(
        "%s requirements are %s; verify against current guidelines.",
        j$name, j$status
      ))
    }
  }

  # Colours
  recs <- do.call(rbind, c(
    list(data.frame(id = character(), aesthetic = character(),
                    level = character(), colour = character(),
                    mapped = logical())),
    lapply(Filter(function(it) it$type == "panel", items), function(it) {
      if (!nrow(it$record)) return(NULL)
      cbind(id = it$id, it$record)
    })
  ))
  if (nrow(recs)) {
    for (lv in unique(recs$level)) {
      r <- recs[recs$level == lv, ]
      cols <- unique(toupper(r$colour))
      if (length(unique(r$id)) > 1 && length(cols) > 1) {
        add(NA, "colour_consistency", "warning", sprintf(
          "Level '%s' is drawn in %d different colours across panels (%s).",
          lv, length(cols), paste(unique(r$id), collapse = ", ")
        ))
      }
    }
    if (length(style$colours)) {
      keep <- vapply(fig$elements[recs$id], function(e) identical(e$colours, "apply"), TRUE)
      un <- recs[keep & !recs$mapped, ]
      for (id in unique(un$id)) {
        add(id, "colour_map", "note", sprintf(
          "Levels not in the colour map: %s.",
          paste(unique(un$level[un$id == id]), collapse = ", ")
        ))
      }
    }
  }

  # Fonts
  fams <- unique(c(style$family, style$tag$family,
                   unlist(lapply(fig$elements, `[[`, "family"))))
  for (f in fams) {
    if (!font_resolves(f)) {
      add(NA, "font", "warning", sprintf("Font family '%s' was not found.", f))
    } else if (f %in% systemfonts::registry_fonts()$family) {
      add(NA, "font", "note", sprintf(
        "Font '%s' is registered with systemfonts only; cairo_pdf may not find it (PNG/TIFF/SVG are fine).",
        f
      ))
    }
  }

  # Render warnings (provenance etc.)
  for (w in built$warnings) {
    id <- regmatches(w, regexpr("(?<=Panel ')[^']+", w, perl = TRUE))
    add(if (length(id)) id else NA, "render", "warning", w)
  }

  # Patchability
  for (el in fig$elements) {
    if (isTRUE(el$auto_id)) {
      add(el$id, "id", "note",
          "No explicit id; the canvas app cannot patch this element.")
    }
  }
  if (!is.null(script)) {
    loc <- fig_locate(script)
    bad <- loc[!loc$literal & loc$arg != "id", ]
    for (i in seq_len(nrow(bad))) {
      add(bad$id[i], "literal", "note", sprintf(
        "%s = %s on line %d is not a literal number; the app cannot patch it.",
        bad$arg[i], bad$value[i], bad$line1[i]
      ))
    }
  }

  out <- do.call(rbind, c(list(data.frame(id = character(), check = character(),
                                          severity = character(),
                                          message = character())), res))
  out <- out[order(match(out$severity, c("error", "warning", "note"))), , drop = FALSE]
  rownames(out) <- NULL
  class(out) <- c("figkit_check", "data.frame")
  out
}

#' @export
print.figkit_check <- function(x, ...) {
  if (!nrow(x)) {
    cli::cli_alert_success("No problems found.")
    return(invisible(x))
  }
  for (i in seq_len(nrow(x))) {
    lab <- if (is.na(x$id[i])) "" else paste0("[", x$id[i], "] ")
    msg <- paste0(lab, x$message[i])
    switch(x$severity[i],
      error = cli::cli_alert_danger(msg),
      warning = cli::cli_alert_warning(msg),
      cli::cli_alert_info(msg)
    )
  }
  invisible(x)
}

overlap_area <- function(a, b) {
  dx <- min(a[["x"]] + a[["w"]], b[["x"]] + b[["w"]]) - max(a[["x"]], b[["x"]])
  dy <- min(a[["y"]] + a[["h"]], b[["y"]] + b[["h"]]) - max(a[["y"]], b[["y"]])
  if (dx <= 0 || dy <= 0) 0 else dx * dy
}

# Effective font sizes (pt) of all non-empty text grobs in a grob tree,
# taking inherited gpar fontsize and cex into account.
grob_fontsizes <- function(g) {
  out <- numeric()
  walk <- function(g, fs, cex) {
    gp <- g$gp
    if (!is.null(gp$fontsize)) fs <- gp$fontsize
    if (!is.null(gp$cex)) cex <- cex * gp$cex
    if (inherits(g, "text") && length(g$label) &&
        any(nzchar(as.character(g$label)))) {
      out <<- c(out, min(fs * cex))
    }
    kids <- if (inherits(g, "gtable")) g$grobs else g$children
    for (k in kids) if (inherits(k, "grob")) walk(k, fs, cex)
  }
  walk(g, 12, 1)
  out
}
