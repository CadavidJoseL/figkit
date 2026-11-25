#' Add a shared legend
#'
#' Takes the legend of one panel and places it as its own element, so a
#' legend that several panels repeat is drawn once. The legend is built from
#' the styled and recoloured panel, so it shows the figure's fonts and the
#' colour map. By default the legend is removed from the `from` panel; use
#' `hide` to remove it from other panels too. Panels whose legend is hidden
#' get the freed space for their plot area.
#'
#' @inheritParams add_panel
#' @param from Id of the panel whose legend is shown.
#' @param id A unique, stable identifier.
#' @param x,y Top-left corner in mm.
#' @param w,h Optional box size in mm. By default the box is exactly the
#'   legend's natural size. A larger box places the legend inside it by
#'   `hjust`/`vjust`.
#' @param hide Which panels lose their own legend: `NULL` (only `from`),
#'   a character vector of panel ids, or `TRUE` for every panel.
#' @param direction `"vertical"` or `"horizontal"` layout of the legend.
#' @param hjust,vjust Position of the legend inside a larger box (`0` = left
#'   / top, `1` = right / bottom).
#' @return The modified figure.
#' @export
add_legend <- function(fig, from, id, x, y, w = NA, h = NA, hide = NULL,
                       direction = c("vertical", "horizontal"), hjust = 0,
                       vjust = 0) {
  check_figure(fig)
  check_string(from)
  check_string(id)
  check_number(x)
  check_number(y)
  check_number(w, allow_na = TRUE)
  check_number(h, allow_na = TRUE)
  direction <- rlang::arg_match(direction)
  if (!is.null(hide) && !isTRUE(hide) && !is.character(hide)) {
    cli::cli_abort("{.arg hide} must be NULL, TRUE or a character vector of panel ids.")
  }
  el <- new_fig_element(
    "legend", id, x, y, w, h,
    from = from, hide = hide, direction = direction, hjust = hjust,
    vjust = vjust, w_given = w, h_given = h
  )
  append_element(fig, el)
}

# Ids of panels whose own legend is removed because of add_legend() elements.
hidden_legend_ids <- function(fig) {
  panels <- names(Filter(function(e) e$type == "panel", fig$elements))
  out <- character()
  for (el in Filter(function(e) e$type == "legend", fig$elements)) {
    if (!el$from %in% panels) {
      cli::cli_abort(
        "Legend {.val {el$id}}: {.arg from} = {.val {el$from}} is not a panel id."
      )
    }
    hide <- if (isTRUE(el$hide)) panels else c(el$from, el$hide)
    bad <- setdiff(hide, panels)
    if (length(bad)) {
      cli::cli_abort(
        "Legend {.val {el$id}}: {.arg hide} names unknown panel{?s} {.val {bad}}."
      )
    }
    out <- c(out, hide)
  }
  unique(out)
}

build_legend <- function(el, fig, device_type) {
  pel <- fig$elements[[el$from]]
  pos <- if (el$direction == "horizontal") "bottom" else "right"
  res <- styled_gtable(pel, fig$style, device_type, extra = ggplot2::theme(
    legend.position = pos, legend.direction = el$direction,
    legend.margin = ggplot2::margin(0, 0, 0, 0),
    legend.box.spacing = grid::unit(0, "pt")
  ))
  gt <- res$gtable
  idx <- which(gt$layout$name == paste0("guide-box-", pos))
  g <- if (length(idx)) gt$grobs[[idx[1]]] else NULL
  if (is.null(g) || !inherits(g, "gtable")) {
    cli::cli_abort("Panel {.val {el$from}} has no legend for {.val {el$id}}.")
  }
  nat <- c(w = abs_size_mm(g$widths, grid::convertWidth),
           h = abs_size_mm(g$heights, grid::convertHeight))
  w <- if (is.na(el$w_given)) nat[["w"]] else el$w_given
  h <- if (is.na(el$h_given)) nat[["h"]] else el$h_given
  # Draw the legend at its natural size inside the box.
  inner <- grid::gTree(
    children = grid::gList(g),
    vp = grid::viewport(
      x = grid::unit(el$hjust, "npc"), y = grid::unit(1 - el$vjust, "npc"),
      width = mm(nat[["w"]]), height = mm(nat[["h"]]),
      just = c(el$hjust, 1 - el$vjust)
    )
  )
  list(type = "legend", id = el$id, box = c(x = el$x, y = el$y, w = w, h = h),
       grob = inner, natural = nat, source = el$from, warnings = character())
}

# Sum of the absolute parts of a unit vector, in mm (null units count 0).
# Must be called with a device open.
abs_size_mm <- function(units, conv) {
  if (!length(units)) return(0)
  sum(vapply(seq_along(units), function(i) {
    u <- units[i]
    if (grid::unitType(u) == "null") 0 else conv(u, "mm", valueOnly = TRUE)
  }, 0))
}
