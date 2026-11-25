# Named colour map applied by level name across all panels.
#
# For each discrete colour/fill scale whose levels intersect the map:
# * an existing user scale is cloned and only its palette is swapped, which
#   keeps name, breaks, labels, limits, guide, na.value, drop;
# * a default scale is replaced by a manual scale with the same values.
# Continuous and binned scales are never touched.
#
# Returns list(plot, record) where record is a data frame of
# (aesthetic, level, colour, mapped) for fig_check().
apply_colour_map <- function(p, map, built = NULL) {
  empty <- data.frame(aesthetic = character(), level = character(),
                      colour = character(), mapped = logical())
  built <- built %||% ggplot2::ggplot_build(p)
  scales <- built$plot$scales$scales
  records <- list(empty)
  for (sc in scales) {
    aes <- intersect(sc$aesthetics, c("colour", "fill"))
    if (!length(aes) || !sc$is_discrete()) next
    lv <- as.character(sc$get_limits())
    if (!length(lv)) next
    orig <- as.character(sc$map(lv))
    hit <- lv %in% names(map)
    if (!length(map) || !any(hit)) {
      records[[length(records) + 1]] <- data.frame(
        aesthetic = aes[1], level = lv, colour = orig, mapped = FALSE
      )
      next
    }
    values <- orig
    values[hit] <- map[lv[hit]]
    values[!hit] <- fallback_colours(orig[!hit], map)
    names(values) <- lv
    p <- swap_scale_palette(p, sc, values)
    records[[length(records) + 1]] <- data.frame(
      aesthetic = aes[1], level = lv, colour = unname(values), mapped = hit
    )
  }
  list(plot = p, record = do.call(rbind, records))
}

# Unmapped levels keep their original colours unless one would collide
# with a mapped colour; then a colour-blind-safe (Okabe-Ito) colour that is
# not already used is taken instead.
fallback_colours <- function(orig, map) {
  used <- toupper(map)
  spare <- setdiff(okabe_ito, used)
  out <- orig
  for (i in seq_along(out)) {
    if (toupper(out[i]) %in% used) {
      out[i] <- if (length(spare)) spare[1] else out[i]
      spare <- spare[-1]
    }
    used <- c(used, toupper(out[i]))
  }
  out
}

okabe_ito <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2",
               "#D55E00", "#CC79A7", "#000000")

swap_scale_palette <- function(p, built_scale, values) {
  aes <- built_scale$aesthetics
  user_scales <- ggplot_prop(p, "scales")
  user <- NULL
  for (a in intersect(aes, c("colour", "fill"))) {
    user <- user %||% user_scales$get_scales(a)
  }
  if (!is.null(user)) {
    new <- user$clone()
    new$palette <- function(n) values
    new$palette.cache <- NULL
  } else {
    new <- ggplot2::scale_colour_manual(values = values, aesthetics = aes)
  }
  suppressMessages(p + new)
}
