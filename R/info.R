#' Describe every element of a figure
#'
#' @param fig A [figure()].
#' @return A data frame with one row per element: `id`, `type`, box `x`,
#'   `y`, `w`, `h` (mm, top-left origin, after images are sized from their
#'   aspect ratio and text is measured), `tag`, `align_row`, `align_col`,
#'   `source`, `dpi` (images), and `warnings` (problems from [fig_check()]
#'   for that element).
#' @export
fig_info <- function(fig) {
  check_figure(fig)
  if (in_app_mode()) {
    # fig_app() discards the script's output: skip building (geometry as
    # written in the script, no checks).
    built <- list(items = lapply(fig$elements, function(el) list(box = el_box(el))),
                  tags = character())
    chk <- fig_check(fig)
  } else {
    built <- with_measure_device(build_figure(fig), fig$width, fig$height,
                                 type = "ragg")
    chk <- check_built(fig, built)
  }
  rows <- lapply(fig$elements, function(el) {
    it <- built$items[[el$id]]
    w <- chk$message[!is.na(chk$id) & chk$id == el$id]
    data.frame(
      id = el$id, type = el$type,
      x = it$box[["x"]], y = it$box[["y"]], w = it$box[["w"]], h = it$box[["h"]],
      tag = if (el$id %in% names(built$tags)) unname(built$tags[[el$id]]) else NA_character_,
      align_row = el$align_row %||% NA_character_,
      align_col = el$align_col %||% NA_character_,
      source = if (is.null(it$source)) NA_character_ else it$source,
      dpi = if (is.null(it$dpi)) NA_real_ else it$dpi,
      warnings = paste(w, collapse = "; ")
    )
  })
  out <- do.call(rbind, c(list(data.frame(
    id = character(), type = character(), x = numeric(), y = numeric(),
    w = numeric(), h = numeric(), tag = character(), align_row = character(),
    align_col = character(), source = character(), dpi = numeric(),
    warnings = character()
  )), unname(rows)))
  rownames(out) <- NULL
  out
}
