#' Locate element geometry in a figure script
#'
#' Parses a figure script and finds, for every `add_*()` call (panels,
#' images, text, legends and shapes), the exact character range of its `id`,
#' `x`, `y`, `w`, `h`, `xend` and `yend` arguments. The Stage 2 canvas app uses
#' this to rewrite single numbers in place, leaving comments and formatting
#' untouched. Geometry should therefore be literal numbers (`x = 4`, not
#' `x = 2 + 2`).
#'
#' @param file Path to an R script.
#' @return A data frame with one row per argument found: `id` (the element
#'   id, `NA` if the call has none), `fun`, `arg`, `value` (source text),
#'   `literal` (is it a plain number or string?), and `line1`, `col1`,
#'   `line2`, `col2` (the value's position in the file).
#' @export
fig_locate <- function(file) {
  check_string(file)
  exprs <- parse(file, keep.source = TRUE)
  pd <- utils::getParseData(exprs, includeText = TRUE)
  pd <- pd[order(pd$line1, pd$col1, -pd$line2, -pd$col2), ]
  funs <- c("add_panel", "add_image", "add_text", "add_legend", "add_line",
            "add_arrow", "add_rect", "add_scalebar")
  calls <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% funs, ]
  rows <- list()
  for (i in seq_len(nrow(calls))) {
    fn_expr <- calls$parent[i]
    call_id <- pd$parent[pd$id == fn_expr]
    kids <- pd[pd$parent == call_id, ]
    args <- list()
    for (k in which(kids$token == "SYMBOL_SUB")) {
      if (k + 2 > nrow(kids) || kids$token[k + 1] != "EQ_SUB") next
      val <- kids[k + 2, ]
      args[[kids$text[k]]] <- list(
        value = val$text, literal = is_literal(val, pd),
        line1 = val$line1, col1 = val$col1, line2 = val$line2, col2 = val$col2
      )
    }
    id <- if (!is.null(args$id) && args$id$literal) {
      gsub("^[\"']|[\"']$", "", args$id$value)
    } else {
      NA_character_
    }
    for (a in intersect(geometry_args, names(args))) {
      v <- args[[a]]
      rows[[length(rows) + 1]] <- data.frame(
        id = id, fun = calls$text[i], arg = a, value = v$value,
        literal = v$literal, line1 = v$line1, col1 = v$col1,
        line2 = v$line2, col2 = v$col2
      )
    }
  }
  out <- do.call(rbind, c(list(data.frame(
    id = character(), fun = character(), arg = character(),
    value = character(), literal = logical(), line1 = integer(),
    col1 = integer(), line2 = integer(), col2 = integer()
  )), rows))
  rownames(out) <- NULL
  out
}

# A value node is literal if its terminals are a single NUM_CONST/STR_CONST,
# optionally preceded by a unary minus.
is_literal <- function(node, pd) {
  if (node$token %in% c("NUM_CONST", "STR_CONST")) return(TRUE)
  desc <- descendants(node$id, pd)
  term <- desc[desc$terminal, ]
  toks <- term$token
  (length(toks) == 1 && toks %in% c("NUM_CONST", "STR_CONST")) ||
    (length(toks) == 2 && toks[1] == "'-'" && toks[2] == "NUM_CONST")
}

descendants <- function(id, pd) {
  out <- pd[0, ]
  frontier <- id
  while (length(frontier)) {
    kids <- pd[pd$parent %in% frontier, ]
    out <- rbind(out, kids)
    frontier <- kids$id
  }
  out[order(out$line1, out$col1), ]
}

# Arguments the canvas app may rewrite.
geometry_args <- c("id", "x", "y", "w", "h", "xend", "yend")
