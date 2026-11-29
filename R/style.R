#' Define a shared figure style
#'
#' A style is applied to every panel at render time without changing the
#' user's ggplot objects or any global ggplot2 settings: theme text and line
#' sizes are overridden with `+ theme(...)`, and geom defaults (text size,
#' line width, point size) are set through ggplot2 4.0's
#' [ggplot2::element_geom()].
#'
#' @param base Optional journal key (see [fig_journals()]). Its font, font
#'   sizes and tag style are used for any argument left `NULL`.
#' @param family Font family. It is resolved with \pkg{systemfonts}, and a
#'   warning is given if the family is not installed.
#' @param base_size Main text size in pt (axis titles, legend titles, plot
#'   titles).
#' @param small_size Small text size in pt (axis tick labels, legend text,
#'   strip text, captions, and default geom text).
#' @param text_sizes Optional named numeric vector of sizes in pt for
#'   individual theme elements, overriding `base_size`/`small_size`, for
#'   example `c(legend.title = 6, plot.title = 8, strip.text = 7)`. Names are
#'   ggplot2 theme element names (see [ggplot2::get_element_tree()]); a name
#'   also covers its more specific children (`axis.text` covers
#'   `axis.text.x.bottom`), and the most specific name wins. Use `geom` for
#'   the default size of `geom_text()`/`geom_label()`.
#' @param theme Optional ggplot2 theme used for the look of every panel. A
#'   **complete** theme (such as `ggplot2::theme_classic()`, or the function
#'   itself) replaces each panel's own theme, so all panels share the same
#'   axis lines, grid and background; each panel's legend position and
#'   aspect ratio are kept. A **partial** theme (such as
#'   `theme(panel.grid = element_blank())`) is added on top of each panel's
#'   own theme. `NULL` (the default) keeps each panel's own look. Font sizes
#'   and line widths always come from the style. A single panel can keep its
#'   own look with `add_panel(theme = "own")`.
#' @param linewidth Width of theme lines (axes, ticks, grid) as a **true**
#'   stroke width in mm (see `linewidth_units`).
#' @param geom_linewidth Default width of data lines in true mm (defaults to
#'   `linewidth`).
#' @param pointsize Default point size in ggplot2 units (unchanged if `NULL`).
#' @param colours Named colour map, for example
#'   `c(WT = "grey40", KO = "#D55E00")`. Discrete colour/fill levels with
#'   these names get these colours in every panel.
#' @param palettes Named list of theme-level default palettes, mapped to
#'   ggplot2 4.0's `palette.{aes}.{type}` theme settings, for example
#'   `list(colour.discrete = c("#000000", "#E69F00"), fill.continuous = "viridis")`.
#'   They only affect panels that do not set their own scale.
#' @param tag Panel tag style from [fig_tag_style()].
#' @param priority `"style"`: the shared style overrides the panel's own
#'   theme sizes. `"panel"`: the panel's own theme wins and the style only
#'   fills gaps. Each panel can override this.
#' @param linewidth_units `"true"` (default): line widths are physical mm.
#'   `"ggplot"`: they are passed to ggplot2 unchanged. ggplot2's own
#'   `linewidth` unit draws about 0.75x the stated mm.
#' @param global_geoms Optional list of extension `Geom` ggproto objects
#'   whose defaults do not follow the theme. Their `linewidth`/`size`
#'   defaults are set temporarily while each panel is built, and restored
#'   afterwards.
#' @return An object of class `figkit_style`.
#' @export
#' @examples
#' fig_style("nature", colours = c(WT = "grey40", KO = "#D55E00"))
fig_style <- function(base = NULL, family = NULL, base_size = NULL,
                      small_size = NULL, text_sizes = NULL, theme = NULL,
                      linewidth = NULL,
                      geom_linewidth = NULL, pointsize = NULL,
                      colours = NULL, palettes = list(), tag = NULL,
                      priority = c("style", "panel"),
                      linewidth_units = c("true", "ggplot"),
                      global_geoms = list()) {
  priority <- rlang::arg_match(priority)
  linewidth_units <- rlang::arg_match(linewidth_units)
  j <- if (!is.null(base)) journal_row(base) else NULL
  clamp <- function(v, lo, hi) {
    if (!is.null(lo) && !is.na(lo)) v <- max(v, lo)
    if (!is.null(hi) && !is.na(hi)) v <- min(v, hi)
    v
  }
  family <- family %||% (if (!is.null(j)) first_font(j$font)) %||% "Arial"
  base_size <- base_size %||% clamp(7, j$min_font_pt, j$max_font_pt)
  small_size <- small_size %||% clamp(6, j$min_font_pt, j$max_font_pt)
  linewidth <- linewidth %||% 0.25
  geom_linewidth <- geom_linewidth %||% linewidth
  if (is.null(tag)) {
    tag <- if (!is.null(j)) {
      fig_tag_style(type = j$tag_type %|NA|% "A",
                    size = j$tag_size_pt %|NA|% 8,
                    face = j$tag_face %|NA|% "bold")
    } else {
      fig_tag_style()
    }
  }
  if (!inherits(tag, "figkit_tag_style")) {
    cli::cli_abort("{.arg tag} must be created with {.fn fig_tag_style}.")
  }
  if (!is.null(colours)) {
    if (!is.character(colours) || is.null(names(colours)) ||
        any(!nzchar(names(colours)))) {
      cli::cli_abort("{.arg colours} must be a named character vector.")
    }
  }
  check_palettes(palettes)
  check_text_sizes(text_sizes)
  if (is.function(theme)) theme <- theme(base_size = base_size)
  if (!is.null(theme) && !inherits(theme, "theme")) {
    cli::cli_abort("{.arg theme} must be a ggplot2 theme or a theme function.")
  }
  for (v in list(base_size, small_size, linewidth, geom_linewidth)) check_number(v)
  structure(
    list(
      base = base, family = family, base_size = base_size,
      small_size = small_size, text_sizes = text_sizes, theme = theme,
      linewidth = linewidth, geom_linewidth = geom_linewidth, pointsize = pointsize,
      colours = colours, palettes = palettes, tag = tag,
      priority = priority, linewidth_units = linewidth_units,
      global_geoms = global_geoms
    ),
    class = "figkit_style"
  )
}

`%|NA|%` <- function(x, y) if (is.null(x) || length(x) == 0 || is.na(x)) y else x

first_font <- function(x) {
  if (is.null(x) || is.na(x)) return(NULL)
  trimws(strsplit(x, "[;/,]| or ")[[1]][1])
}

#' Panel tag style
#'
#' @param type `"A"` (upper-case letters), `"a"` (lower-case), `"1"`
#'   (numbers) or `"none"`.
#' @param size Font size in pt.
#' @param face Font face.
#' @param family Font family (defaults to the style's family).
#' @param offset `c(dx, dy)` in mm from the panel's top-left corner (y down).
#' @param colour Tag colour. Elements can override it with `tag_colour`.
#' @return An object of class `figkit_tag_style`.
#' @export
fig_tag_style <- function(type = c("A", "a", "1", "none"), size = 8,
                          face = "bold", family = NULL, offset = c(0, 0),
                          colour = "black") {
  type <- rlang::arg_match(type)
  check_number(size)
  if (!is.numeric(offset) || length(offset) != 2) {
    cli::cli_abort("{.arg offset} must be a numeric vector of length 2.")
  }
  structure(list(type = type, size = size, face = face, family = family,
                 offset = offset, colour = colour), class = "figkit_tag_style")
}

#' @export
print.figkit_style <- function(x, ...) {
  cat("<figkit style>",
      if (!is.null(x$base)) paste0("based on ", x$base), "\n")
  cat(sprintf("  font: %s %g/%g pt; lines: %g mm (geoms %g mm); priority: %s\n",
              x$family, x$base_size, x$small_size, x$linewidth,
              x$geom_linewidth, x$priority))
  if (length(x$text_sizes)) {
    cat("  text sizes:", paste0(names(x$text_sizes), "=", x$text_sizes,
                                 collapse = ", "), "\n")
  }
  if (!is.null(x$theme)) {
    cat("  theme:", if (theme_is_complete(x$theme)) {
      "complete (replaces panel themes)"
    } else {
      "partial (added to panel themes)"
    }, "\n")
  }
  cat(sprintf("  tags: %s, %g pt %s\n", x$tag$type, x$tag$size, x$tag$face))
  if (length(x$colours)) {
    cat("  colours:", paste0(names(x$colours), "=", x$colours, collapse = ", "),
        "\n")
  }
  invisible(x)
}

style_linewidth <- function(style, mm) {
  if (identical(style$linewidth_units, "ggplot")) mm else mm_to_gg_linewidth(mm)
}

small_text_pattern <- "^(axis\\.text|legend\\.text|strip\\.text|plot\\.caption)"

# Theme setting the inherited roots only: text family/size, line/rect widths,
# geom defaults, palettes, and switching off ggplot's own tag. Roots named in
# `blank` (blank in the panel's own theme, e.g. `line` in theme_void() as used
# by ggplotify::as.ggplot()) are left out, so they stay blank: replacing a
# blank root with a real element would revive every element inheriting from
# it (e.g. a black panel grid).
style_root_theme <- function(style, blank = character()) {
  lw <- style_linewidth(style, style$linewidth)
  glw <- style_linewidth(style, style$geom_linewidth)
  roots <- list(
    text = ggplot2::element_text(family = style$family, size = style$base_size),
    line = ggplot2::element_line(linewidth = lw),
    rect = ggplot2::element_rect(linewidth = lw)
  )
  roots <- roots[setdiff(names(roots), blank)]
  th <- do.call(ggplot2::theme, roots) + ggplot2::theme(
    geom = ggplot2::element_geom(
      family = style$family,
      fontsize = if ("geom" %in% names(style$text_sizes)) {
        style$text_sizes[["geom"]]
      } else {
        style$small_size
      },
      linewidth = glw,
      borderwidth = glw, pointsize = style$pointsize
    ),
    plot.tag = ggplot2::element_blank(),
    # ggplot2 4.0 derives margins, tick lengths and legend spacing from
    # `spacing`/`margins`, which complete themes set from *their* base size.
    # Rescale them (and the key size) to the style's base size, matching what
    # theme_grey(base_size = base_size) would give.
    spacing = grid::unit(style$base_size / 2, "pt"),
    margins = ggplot2::margin_auto(style$base_size / 2),
    legend.key.size = grid::unit(1.44 * style$base_size, "pt")
  )
  if (length(style$palettes)) {
    pal <- style$palettes
    names(pal) <- paste0("palette.", names(pal))
    th <- th + do.call(ggplot2::theme, pal)
  }
  th
}

# Theme overriding every explicitly sized element of the panel's effective
# theme, so the style wins over e.g. `axis.text = element_text(size = 11)`.
# Blank elements are never touched, so nothing hidden becomes visible.
# Relative line widths (e.g. minor grid `rel(0.5)`) are kept because they
# scale from the style's root width.
style_leaf_theme <- function(p, style) {
  th <- ggplot2::complete_theme(ggplot_prop(p, "theme"))
  lw <- style_linewidth(style, style$linewidth)
  out <- list()
  for (nm in names(th)) {
    e <- th[[nm]]
    if (nm %in% c("text", "line", "rect", "plot.tag", "geom")) next
    if (inherits(e, "element_text") && !is.null(e$size)) {
      out[[nm]] <- ggplot2::element_text(size = text_size_for(nm, style))
    } else if (inherits(e, "element_line") && is_absolute(e$linewidth)) {
      out[[nm]] <- ggplot2::element_line(linewidth = lw)
    } else if (inherits(e, "element_rect") && is_absolute(e$linewidth)) {
      out[[nm]] <- ggplot2::element_rect(linewidth = lw)
    }
  }
  # Elements named in `text_sizes` are set even when the theme leaves their
  # size inherited (e.g. `axis.title` in most complete themes).
  for (nm in names(style$text_sizes)) {
    if (nm == "geom" || !is.null(out[[nm]])) next
    if (inherits(th[[nm]], "element_blank")) next
    out[[nm]] <- ggplot2::element_text(size = text_size_for(nm, style))
  }
  if (!length(out)) return(ggplot2::theme())
  do.call(ggplot2::theme, out)
}

is_absolute <- function(x) !is.null(x) && !inherits(x, "rel") && is.numeric(x)

# Size (pt) for theme text element `nm`: the most specific matching entry of
# `style$text_sizes`, else small_size or base_size.
text_size_for <- function(nm, style) {
  ts <- style$text_sizes
  if (length(ts)) {
    keys <- names(ts)
    hit <- keys[nm == keys | startsWith(nm, paste0(keys, "."))]
    if (length(hit)) return(unname(ts[[hit[which.max(nchar(hit))]]]))
  }
  if (grepl(small_text_pattern, nm)) style$small_size else style$base_size
}

check_text_sizes <- function(x, call = rlang::caller_env()) {
  if (is.null(x)) return(invisible())
  if (!is.numeric(x) || is.null(names(x)) || anyNA(x) || any(x <= 0)) {
    cli::cli_abort(
      "{.arg text_sizes} must be a named vector of positive sizes in pt.",
      call = call
    )
  }
  known <- c(names(ggplot2::get_element_tree()), "geom")
  bad <- setdiff(names(x), known)
  if (length(bad)) {
    cli::cli_abort(
      "Unknown theme element{?s} in {.arg text_sizes}: {.val {bad}}.",
      call = call
    )
  }
  invisible()
}

theme_is_complete <- function(th) isTRUE(attr(th, "complete"))

# Panel theme settings that are layout choices rather than look. They are
# kept when a complete style theme replaces the panel's theme.
kept_theme_settings <- c(
  "legend.position", "legend.direction", "legend.justification",
  "legend.position.inside", "legend.location", "legend.box", "aspect.ratio"
)

# Give a copy of `p` the style's theme (see `fig_style(theme = )`).
apply_style_theme <- function(p, style) {
  th <- style$theme
  if (is.null(th)) return(p)
  if (!theme_is_complete(th)) return(p + th)
  own <- ggplot_prop(p, "theme")
  keep <- Filter(Negate(is.null), lapply(
    stats::setNames(nm = intersect(kept_theme_settings, names(own))),
    function(nm) own[[nm]]
  ))
  p <- p + th
  if (length(keep)) p <- p + do.call(ggplot2::theme, keep)
  p
}

# Apply a style to a copy of `p`. `theme = "own"` skips the style's theme.
apply_style <- function(p, style, priority = style$priority,
                        theme = "style") {
  if (identical(theme, "style")) p <- apply_style_theme(p, style)
  root <- style_root_theme(style, blank = blank_roots(p))
  if (identical(priority, "panel")) {
    p + root + ggplot_prop(p, "theme")
  } else {
    p + root + style_leaf_theme(p, style)
  }
}

# Root elements (`text`, `line`, `rect`) that are blank in `p`'s own theme.
blank_roots <- function(p) {
  own <- ggplot_prop(p, "theme")
  Filter(function(nm) inherits(own[[nm]], "element_blank"),
         c("text", "line", "rect"))
}

# Temporarily set defaults of extension geoms that do not follow the theme,
# then restore them exactly (the ggproto field is put back as it was).
with_global_geoms <- function(style, code) {
  geoms <- style$global_geoms
  if (!length(geoms)) return(force(code))
  glw <- style_linewidth(style, style$geom_linewidth)
  for (g in geoms) {
    old <- g$default_aes
    new <- old
    if ("linewidth" %in% names(new)) new$linewidth <- glw
    if ("size" %in% names(new) && "label" %in% g$required_aes) {
      new$size <- pt_to_gg_size(style$small_size)
    }
    if ("family" %in% names(new)) new$family <- style$family
    restore <- local({
      g <- g
      old <- old
      function() g$default_aes <- old
    })
    on.exit(restore(), add = TRUE)
    g$default_aes <- new
  }
  force(code)
}

style_key <- function(style) {
  s <- unclass(style)
  s$global_geoms <- lapply(s$global_geoms, class)
  if (!is.null(s$theme)) s$theme <- hashable(s$theme)
  rlang::hash(s)
}

# Check that a font family really resolves to itself (not a fallback).
font_resolves <- function(family) {
  if (family %in% c("sans", "serif", "mono")) return(TRUE)
  info <- tryCatch(systemfonts::font_info(family = family),
                   error = function(e) NULL)
  !is.null(info) && nrow(info) > 0 &&
    tolower(info$family[1]) == tolower(family)
}

check_palettes <- function(palettes, call = rlang::caller_env()) {
  if (!is.list(palettes) || (length(palettes) && is.null(names(palettes)))) {
    cli::cli_abort("{.arg palettes} must be a named list.", call = call)
  }
  ok <- grepl("^(colour|fill)\\.(discrete|continuous)$", names(palettes))
  if (!all(ok)) {
    cli::cli_abort(
      "Palette names must look like {.val colour.discrete} or {.val fill.continuous}; bad: {.val {names(palettes)[!ok]}}.",
      call = call
    )
  }
}
