#' Journal figure presets
#'
#' A small table of figure requirements: column widths, font sizes, font,
#' panel-tag style and resolution. Each row records its source URL, the
#' date it was accessed, and a `status`:
#' * `"official"`: read from the journal's own guidelines page;
#' * `"secondary"`: the official page could not be read, so values come from
#'   secondary summaries;
#' * `"unverified"`: commonly cited values that could not be confirmed.
#'
#' **Always verify against the journal's current guidelines before
#' submission.** Requirements change, and some guideline pages could not be
#' read when this table was compiled. `NA` means the guideline does not
#' state a value (or it could not be confirmed).
#'
#' @return A data frame with one row per journal.
#' @export
#' @examples
#' fig_journals()[, c("journal", "single_mm", "double_mm", "min_font_pt")]
fig_journals <- function() {
  path <- system.file("extdata", "journals.csv", package = "figkit")
  utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "NA")
}

journal_row <- function(journal, call = rlang::caller_env()) {
  tab <- fig_journals()
  key <- tolower(journal)
  if (!key %in% tab$journal) {
    cli::cli_abort(
      "Unknown journal {.val {journal}}; choose one of {.val {tab$journal}}.",
      call = call
    )
  }
  as.list(tab[tab$journal == key, , drop = FALSE])
}
