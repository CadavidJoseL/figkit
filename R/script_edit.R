# Structural edits of a figure script for the canvas app: set or remove any
# argument of a call, append a new add_*() call to the figure's pipe chain,
# and delete a call. Like fig_patch(), these change only the text they must
# and keep comments, formatting and line endings.

# Set (or, with NULL, remove) arguments of one call. The call is found by
# element `id`, or by `fun` (for figure()). Values are numbers, strings or
# logicals and are written as literals.
script_set_args <- function(file, values, id = NULL, fun = NULL, object = NULL,
                            digits = 2) {
  sc <- script_calls(file, object)
  call <- find_script_call(sc, id = id, fun = fun, file = file)
  a <- sc$args[sc$args$call == call$call, , drop = FALSE]
  a <- a[order(a$seg_line1, a$seg_col1), , drop = FALSE]
  text <- read_script(file)
  edits <- list()
  insert <- character()
  what <- id %||% paste0(fun, "()")
  for (nm in names(values)) {
    v <- values[[nm]]
    r <- a[a$arg == nm, , drop = FALSE]
    if (is.null(v)) {
      if (!nrow(r)) next
      edits[[length(edits) + 1]] <- remove_arg_edit(a, which(a$arg == nm))
      next
    }
    new <- format_r_literal(v, digits)
    if (!nrow(r)) {
      insert <- c(insert, paste0(nm, " = ", new))
      next
    }
    if (!r$literal) {
      cli::cli_abort(
        "{.arg {nm}} of {.val {what}} is {.code {r$value}} on line {r$line1}, not a literal; it cannot be changed from the canvas."
      )
    }
    if (identical(r$value, new)) next
    edits[[length(edits) + 1]] <- list(line1 = r$line1, col1 = r$col1,
                                       line2 = r$line2, col2 = r$col2,
                                       text = new)
  }
  if (length(insert)) {
    if (!nrow(a)) {
      cli::cli_abort("Cannot add arguments to {.val {what}}: it has none to follow.")
    }
    last <- a[order(a$line2, a$col2), , drop = FALSE]
    last <- last[nrow(last), ]
    edits[[length(edits) + 1]] <- list(
      line1 = last$line2, col1 = last$col2 + 1, line2 = last$line2,
      col2 = last$col2, text = paste0(", ", paste(insert, collapse = ", "))
    )
  }
  if (!length(edits)) return(invisible(text$lines))
  lines <- apply_edits(text$lines, edits)
  write_script(file, lines, text)
  invisible(lines)
}

find_script_call <- function(sc, id = NULL, fun = NULL, file = "") {
  calls <- sc$calls
  if (!is.null(id)) {
    hit <- calls[!is.na(calls$id) & calls$id == id & calls$fun != "figure", , drop = FALSE]
    what <- paste("id", encodeString(id, quote = '"'))
  } else {
    hit <- calls[calls$fun == fun, , drop = FALSE]
    what <- paste0(fun, "()")
  }
  if (!nrow(hit)) {
    cli::cli_abort("No call with {what} found in {.file {file}}.")
  }
  if (nrow(hit) > 1) {
    cli::cli_abort("{nrow(hit)} calls with {what} in {.file {file}}; give {.arg object}.")
  }
  hit
}

# The edit removing argument number `i` of `a` (sorted by position) together
# with its separating comma.
remove_arg_edit <- function(a, i) {
  r <- a[i, ]
  if (i > 1) {
    p <- a[i - 1, ]
    return(list(line1 = p$line2, col1 = p$col2 + 1, line2 = r$line2,
                col2 = r$col2, text = ""))
  }
  if (nrow(a) > 1) {
    n <- a[2, ]
    # from this argument up to (not including) the next one
    return(list(line1 = r$seg_line1, col1 = r$seg_col1, line2 = n$seg_line1,
                col2 = n$seg_col1 - 1, text = ""))
  }
  list(line1 = r$seg_line1, col1 = r$seg_col1, line2 = r$line2, col2 = r$col2,
       text = "")
}

format_r_literal <- function(v, digits = 2) {
  if (is.character(v)) return(encodeString(v, quote = "\""))
  if (is.logical(v)) return(if (is.na(v)) "NA" else if (v) "TRUE" else "FALSE")
  format_mm(v, digits)
}

# Append `code` (one add_*() call, as text) to the pipe chain of the last
# top-level assignment to `object`.
script_add_call <- function(file, code, object) {
  exprs <- parse(file, keep.source = TRUE, encoding = "UTF-8")
  pd <- utils::getParseData(exprs, includeText = TRUE)
  tops <- assignment_roots(pd, object)
  if (!length(tops)) {
    cli::cli_abort("No top-level assignment to {.code {object}} in {.file {file}}.")
  }
  tops <- pd[pd$id %in% tops, ]
  top <- tops$id[which.max(tops$line1 * 1e6 + tops$col1)]
  kids <- pd[pd$parent == top & pd$token != "COMMENT", ]
  kids <- kids[order(kids$line1, kids$col1), ]
  op <- which(kids$token %in% c("LEFT_ASSIGN", "EQ_ASSIGN", "RIGHT_ASSIGN"))
  value <- if (kids$token[op] == "RIGHT_ASSIGN") kids[op - 1, ] else kids[op + 1, ]
  text <- read_script(file)
  lines <- text$lines
  l <- value$line2
  line <- lines[l]
  at <- col_to_char(line, value$col2)
  before <- substr(line, 1, at)
  rest <- substr(line, at + 1, nchar(line))
  lead <- regmatches(line, regexpr("^[ \t]*", line))
  indent <- if (value$line1 < l && nzchar(lead)) lead else "  "
  if (grepl("^[ \t]*(#.*)?$", rest)) {
    lines[l] <- paste0(before, " |>", rest)
    lines <- append(lines, paste0(indent, code), after = l)
  } else {
    lines[l] <- paste0(before, " |>")
    lines <- append(lines, paste0(indent, code, rest), after = l)
  }
  write_script(file, lines, text)
  invisible(lines)
}

# Delete the add_*() call with element id `id` from its pipe chain.
script_delete_call <- function(file, id, object = NULL) {
  sc <- script_calls(file, object)
  call <- find_script_call(sc, id = id, file = file)
  if (is.na(call$pipe_lhs)) {
    cli::cli_abort(
      "{.val {id}} is not part of a pipe chain ({.code fig |> add_*()}); delete it in the script."
    )
  }
  pd <- sc$pd
  lhs <- pd[pd$id == call$pipe_lhs, ]
  parent <- pd$parent[pd$id == call$call]
  pipe <- pd[pd$parent == parent & pd$token %in% c("PIPE", "SPECIAL"), ]
  text <- read_script(file)
  lines <- text$lines
  l1 <- call$line1
  l2 <- call$line2
  before_call <- substr(lines[l1], 1, col_to_char(lines[l1], call$col1) - 1)
  after_call <- substr(lines[l2], col_to_char(lines[l2], call$col2) + 1,
                       nchar(lines[l2]))
  own_lines <- l1 > pipe$line1 && grepl("^[ \t]*$", before_call)
  if (own_lines && grepl("^[ \t]*(\\|>|%>%)[ \t]*(#.*)?$", after_call)) {
    # a middle link: drop its lines, the previous pipe now feeds the next call
    lines <- lines[-(l1:l2)]
  } else if (own_lines && grepl("^[ \t]*(#.*)?$", after_call)) {
    # the last link: drop its lines and the pipe that led to it
    pl <- lines[pipe$line1]
    a <- col_to_char(pl, pipe$col1)
    b <- col_to_char(pl, pipe$col2)
    lines[pipe$line1] <- paste0(sub("[ \t]+$", "", substr(pl, 1, a - 1)),
                                substr(pl, b + 1, nchar(pl)))
    lines <- lines[-(l1:l2)]
  } else {
    lines <- apply_edits(lines, list(list(
      line1 = lhs$line2, col1 = lhs$col2 + 1, line2 = l2, col2 = call$col2,
      text = ""
    )))
  }
  write_script(file, lines, text)
  invisible(lines)
}

# Swap the add_*() call with id `id` with its neighbour in the same pipe
# chain. `direction = "forward"` moves it one step later (higher z-order,
# rendered on top); `direction = "back"` moves it one step earlier.
# Only single-line calls are supported; multi-line calls must be reordered in
# the script directly.
script_move_call <- function(file, id, direction, object = NULL) {
  direction <- match.arg(direction, c("forward", "back"))
  sc <- script_calls(file, object)
  call <- find_script_call(sc, id = id, file = file)
  if (is.na(call$pipe_lhs)) {
    cli::cli_abort(
      "{.val {id}} is not part of a pipe chain; reorder it in the script directly."
    )
  }
  calls <- sc$calls
  add_calls <- calls[calls$fun != "figure" & !is.na(calls$id) &
                       calls$top == call$top, , drop = FALSE]
  idx <- which(add_calls$id == id)
  if (!length(idx)) return(invisible(NULL))
  other <- if (direction == "back") idx - 1L else idx + 1L
  if (other < 1L || other > nrow(add_calls)) return(invisible(NULL))
  ca <- add_calls[min(idx, other), , drop = FALSE]
  cb <- add_calls[max(idx, other), , drop = FALSE]
  if (ca$line1 != ca$line2 || cb$line1 != cb$line2) {
    cli::cli_abort(
      "Cannot reorder calls that span multiple lines from the canvas; edit the script directly."
    )
  }
  text <- read_script(file)
  lines <- text$lines
  la <- ca$line1
  lb <- cb$line1
  line_a <- lines[la]
  line_b <- lines[lb]
  a1 <- col_to_char(line_a, ca$col1)
  a2 <- col_to_char(line_a, ca$col2)
  b1 <- col_to_char(line_b, cb$col1)
  b2 <- col_to_char(line_b, cb$col2)
  indent_a <- substr(line_a, 1, a1 - 1)
  call_a   <- substr(line_a, a1, a2)
  trail_a  <- substr(line_a, a2 + 1, nchar(line_a))
  indent_b <- substr(line_b, 1, b1 - 1)
  call_b   <- substr(line_b, b1, b2)
  trail_b  <- substr(line_b, b2 + 1, nchar(line_b))
  lines[la] <- paste0(indent_a, call_b, trail_a)
  lines[lb] <- paste0(indent_b, call_a, trail_b)
  write_script(file, lines, text)
  invisible(lines)
}

# A fresh element id: `base`, else base_2, base_3, ...
next_element_id <- function(base, taken) {
  base <- gsub("[^A-Za-z0-9_]+", "_", base)
  base <- sub("^_+", "", base)
  if (!nzchar(base) || grepl("^[0-9]", base)) base <- paste0("el_", base)
  if (!base %in% taken) return(base)
  n <- 2L
  while (paste0(base, "_", n) %in% taken) n <- n + 1L
  paste0(base, "_", n)
}

# Text of a new add_*() call for the canvas "Add" menu. `spec` has `type`
# and, depending on it, `path`, `from`, `x`, `y`, `w`, `h`, `xend`, `yend`,
# `label`.
new_call_code <- function(spec, id) {
  f <- function(v) format_r_literal(v, 1)
  q <- function(v) format_r_literal(as.character(v))
  geom <- function(...) {
    a <- list(...)
    a <- a[!vapply(a, is.null, TRUE)]
    paste(sprintf("%s = %s", names(a), vapply(a, f, "")), collapse = ", ")
  }
  switch(spec$type,
    panel = sprintf("add_panel(%s, id = %s, %s)", q(spec$path), q(id),
                    geom(x = spec$x, y = spec$y, w = spec$w, h = spec$h)),
    image = sprintf("add_image(%s, id = %s, %s)", q(spec$path), q(id),
                    geom(x = spec$x, y = spec$y, w = spec$w)),
    text = sprintf("add_text(%s, id = %s, %s)", q(spec$label %||% "Text"),
                   q(id), geom(x = spec$x, y = spec$y)),
    line = sprintf("add_line(id = %s, %s)", q(id),
                   geom(x = spec$x, y = spec$y, xend = spec$xend, yend = spec$yend)),
    arrow = sprintf("add_arrow(id = %s, %s)", q(id),
                    geom(x = spec$x, y = spec$y, xend = spec$xend, yend = spec$yend)),
    rect = sprintf("add_rect(id = %s, %s)", q(id),
                   geom(x = spec$x, y = spec$y, w = spec$w, h = spec$h)),
    legend = sprintf("add_legend(from = %s, id = %s, %s)", q(spec$from), q(id),
                     geom(x = spec$x, y = spec$y)),
    scalebar = {
      extras <- character()
      if (!is.null(spec$unit) && !identical(spec$unit, "\u00b5m"))
        extras <- c(extras, paste0("unit = ", q(spec$unit)))
      if (!is.null(spec$corner) && !identical(spec$corner, "bottomright"))
        extras <- c(extras, paste0("corner = ", q(spec$corner)))
      paste0("add_scalebar(on = ", q(spec$on), ", id = ", q(id),
             ", length = ", f(spec$length), ", pixel_size = ", f(spec$pixel_size),
             if (length(extras)) paste0(", ", paste(extras, collapse = ", ")),
             ")")
    },
    placeholder = {
      lbl <- spec$label %||% "placeholder"
      paste0("add_placeholder(id = ", q(id), ", ",
             geom(x = spec$x, y = spec$y, w = spec$w, h = spec$h),
             if (!identical(lbl, "placeholder")) paste0(", label = ", q(lbl)),
             ")")
    },
    cli::cli_abort("Unknown element type {.val {spec$type}}.")
  )
}
