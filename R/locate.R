#' Locate element geometry in a figure script
#'
#' Parses a figure script and finds, for every `add_*()` call (panels,
#' images, text, legends and shapes), the exact character range of its `id`,
#' `x`, `y`, `w`, `h`, `xend` and `yend` arguments, given by name or by
#' position. The canvas app ([fig_app()]) uses this, through [fig_patch()],
#' to rewrite single numbers in place, leaving comments and formatting
#' untouched. Geometry should therefore be literal numbers (`x = 4`, not
#' `x = 2 + 2`).
#'
#' @param file Path to an R script.
#' @param object Optional name of the figure object. If given, only calls
#'   inside top-level assignments to that name (`fig <- figure(...) |> ...`)
#'   are returned, which matters when one script builds several figures with
#'   the same ids.
#' @return A data frame with one row per argument found: `id` (the element
#'   id, `NA` if the call has none), `fun`, `arg`, `value` (source text),
#'   `literal` (is it a plain number or string?), `line1`, `col1`, `line2`,
#'   `col2` (the value's position in the file; columns count tabs as up to 8
#'   columns, like [utils::getParseData()]), and `call` (an identifier of the
#'   call the argument belongs to).
#' @export
fig_locate <- function(file, object = NULL) {
  check_string(file)
  check_string(object, allow_null = TRUE)
  sc <- script_calls(file, object)
  a <- sc$args[sc$args$arg %in% geometry_args & sc$args$fun %in% add_funs, ,
               drop = FALSE]
  a <- a[order(a$line1, a$col1), , drop = FALSE]
  out <- data.frame(
    id = a$id, fun = a$fun, arg = a$arg, value = a$value, literal = a$literal,
    line1 = a$line1, col1 = a$col1, line2 = a$line2, col2 = a$col2,
    call = a$call
  )
  rownames(out) <- NULL
  out
}

add_funs <- c("add_panel", "add_image", "add_text", "add_legend", "add_line",
              "add_arrow", "add_rect", "add_scalebar", "add_placeholder")

# Every figkit call (figure() and the add_*() functions) in a script, with
# all its arguments matched to the function's formals (by exact name, unique
# prefix, then position; a piped call's first formal is the pipe's left-hand
# side). Returns list(pd, calls, args).
# * calls: call (parse-data id of the call expression), fun, id, the call's
#   position, `top` (its top-level expression) and `pipe_lhs` (parse id of
#   the left-hand side when the call is the right-hand side of a pipe).
# * args: call, fun, id, arg, value, literal, position of the value, plus
#   `seg1`/`seg2` (line, col of the whole `name = value` segment).
script_calls <- function(file, object = NULL) {
  exprs <- parse(file, keep.source = TRUE, encoding = "UTF-8")
  pd <- utils::getParseData(exprs, includeText = TRUE)
  pd <- pd[order(pd$line1, pd$col1, -pd$line2, -pd$col2), ]
  rownames(pd) <- NULL
  ix <- parse_index(pd)
  funs <- c("figure", add_funs)
  sym <- which(pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% funs)
  if (!is.null(object)) {
    tops <- assignment_roots(pd, object)
    keep <- vapply(pd$id[sym], function(i) top_ancestor(i, pd) %in% tops, TRUE)
    sym <- sym[keep]
  }
  calls <- vector("list", length(sym))
  args <- vector("list", length(sym))
  for (i in seq_along(sym)) {
    fn_expr <- pd$parent[sym[i]]
    call_id <- pd$parent[ix$row(fn_expr)]
    r <- ix$row(call_id)
    fun <- pd$text[sym[i]]
    lhs <- pipe_lhs(call_id, pd, ix)
    a <- match_call_args(call_id, fun, piped = !is.na(lhs), pd, ix)
    id <- NA_character_
    j <- match("id", a$arg)
    if (!is.na(j) && a$literal[j]) id <- unquote(a$value[j])
    calls[[i]] <- list(
      call = call_id, fun = fun, id = id, line1 = pd$line1[r],
      col1 = pd$col1[r], line2 = pd$line2[r], col2 = pd$col2[r],
      top = top_ancestor(call_id, pd), pipe_lhs = lhs
    )
    n <- length(a$arg)
    if (n) {
      args[[i]] <- c(list(call = rep(call_id, n), fun = rep(fun, n),
                          id = rep(id, n)), a)
    }
  }
  list(pd = pd, calls = bind_cols_list(calls, call_cols),
       args = bind_cols_list(args, arg_cols))
}

call_cols <- list(call = integer(), fun = character(), id = character(),
                  line1 = integer(), col1 = integer(), line2 = integer(),
                  col2 = integer(), top = integer(), pipe_lhs = integer())
arg_cols <- list(call = integer(), fun = character(), id = character(),
                 arg = character(), value = character(), literal = logical(),
                 line1 = integer(), col1 = integer(), line2 = integer(),
                 col2 = integer(), seg_line1 = integer(), seg_col1 = integer(),
                 named = logical())

# Stack lists of equal-length columns into one data frame with `cols`.
bind_cols_list <- function(x, cols) {
  x <- Filter(Negate(is.null), x)
  out <- lapply(names(cols), function(nm) {
    c(cols[[nm]], unlist(lapply(x, `[[`, nm), use.names = FALSE))
  })
  names(out) <- names(cols)
  as.data.frame(out, stringsAsFactors = FALSE)
}

# Fast lookups into parse data: row of an id, and rows of an id's children
# (in source order).
parse_index <- function(pd) {
  kids <- split(seq_len(nrow(pd)), pd$parent)
  list(
    row = function(id) match(id, pd$id),
    kids = function(id) {
      k <- kids[[as.character(id)]]
      if (is.null(k)) integer() else k
    }
  )
}

# Parse id of the left-hand side if call `id` is the right-hand side of a
# native pipe (`|>`) or magrittr pipe (`%>%`), else NA.
pipe_lhs <- function(id, pd, ix = parse_index(pd)) {
  parent <- pd$parent[ix$row(id)]
  k <- ix$kids(parent)
  k <- k[pd$token[k] != "COMMENT"]
  if (length(k) != 3) return(NA_integer_)
  tok <- pd$token[k[2]]
  is_pipe <- tok == "PIPE" || (tok == "SPECIAL" && pd$text[k[2]] %in% c("%>%", "%T>%"))
  if (is_pipe && pd$id[k[3]] == id) return(pd$id[k[1]])
  NA_integer_
}

# Arguments of a call expression, matched to the formals of figkit
# function `fun` the way R matches them (exact name, unique prefix, then
# position). Returns a list of equal-length columns.
match_call_args <- function(call_id, fun, piped, pd, ix = parse_index(pd)) {
  k <- ix$kids(call_id)
  tok <- pd$token[k]
  open <- which(tok == "'('")[1]
  close <- utils::tail(which(tok == "')'"), 1)
  inner <- k[seq.int(open + 1, length.out = max(0, close - open - 1))]
  inner <- inner[pd$token[inner] != "COMMENT"]
  is_comma <- pd$token[inner] == "','"
  segs <- split(inner[!is_comma], cumsum(is_comma)[!is_comma])
  formals_all <- names(formals(get(fun, envir = asNamespace("figkit"))))
  if (piped) formals_all <- formals_all[-1]
  dots <- match("...", formals_all)
  free <- if (is.na(dots)) formals_all else formals_all[seq_len(dots - 1)]
  nm <- character()
  val <- integer()
  first <- integer()
  for (s in segs) {
    t <- pd$token[s]
    if (length(s) >= 2 && t[1] %in% c("SYMBOL_SUB", "STR_CONST") && t[2] == "EQ_SUB") {
      if (length(s) < 3) next
      nm <- c(nm, unquote(pd$text[s[1]]))
      val <- c(val, s[3])
    } else {
      nm <- c(nm, NA_character_)
      val <- c(val, s[1])
    }
    first <- c(first, s[1])
  }
  out <- rep(NA_character_, length(nm))
  exact <- !is.na(nm) & nm %in% formals_all
  out[exact] <- nm[exact]
  for (j in which(!is.na(nm) & is.na(out))) {
    cand <- setdiff(free[startsWith(free, nm[j])], out)
    out[j] <- if (length(cand) == 1) cand else nm[j]
  }
  remaining <- setdiff(free, out)
  for (j in which(is.na(nm))) {
    if (!length(remaining)) break
    out[j] <- remaining[1]
    remaining <- remaining[-1]
  }
  keep <- !is.na(out)
  val <- val[keep]
  first <- first[keep]
  list(
    arg = out[keep], value = pd$text[val],
    literal = vapply(val, function(v) is_literal_row(v, pd, ix), TRUE),
    line1 = pd$line1[val], col1 = pd$col1[val], line2 = pd$line2[val],
    col2 = pd$col2[val], seg_line1 = pd$line1[first], seg_col1 = pd$col1[first],
    named = !is.na(nm[keep])
  )
}

# Is the node at row `r` a plain number or string (optionally negated)?
is_literal_row <- function(r, pd, ix, negated = FALSE) {
  tok <- pd$token[r]
  if (tok == "NUM_CONST") return(TRUE)
  if (tok == "STR_CONST") return(!negated)
  if (tok != "expr") return(FALSE)
  k <- ix$kids(pd$id[r])
  k <- k[pd$token[k] != "COMMENT"]
  if (length(k) == 1) return(is_literal_row(k, pd, ix, negated))
  if (length(k) == 2 && !negated && pd$token[k[1]] == "'-'") {
    return(is_literal_row(k[2], pd, ix, negated = TRUE))
  }
  FALSE
}

unquote <- function(x) gsub("^[\"'`]|[\"'`]$", "", x)

# Ids of top-level expressions that assign to `object` (`<-`, `=`, `->`).
assignment_roots <- function(pd, object) {
  tops <- pd[pd$parent == 0 & !pd$terminal, ]
  out <- integer()
  for (i in seq_len(nrow(tops))) {
    kids <- pd[pd$parent == tops$id[i], ]
    op <- which(kids$token %in% c("LEFT_ASSIGN", "EQ_ASSIGN", "RIGHT_ASSIGN"))
    if (length(op) != 1) next
    target <- if (kids$token[op] == "RIGHT_ASSIGN") kids[op + 1, ] else kids[op - 1, ]
    if (nrow(target) != 1) next
    term <- descendants(target$id, pd)
    term <- term[term$terminal, ]
    if (nrow(term) == 1 && term$token == "SYMBOL" && term$text == object) {
      out <- c(out, tops$id[i])
    }
  }
  out
}

top_ancestor <- function(id, pd) {
  repeat {
    p <- pd$parent[pd$id == id]
    if (!length(p) || p <= 0) return(id)
    id <- p
  }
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
