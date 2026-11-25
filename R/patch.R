#' Rewrite an element's geometry in a figure script
#'
#' Changes the literal numbers of one `add_*()` call in a figure script and
#' leaves everything else (comments, formatting, other calls) byte for byte
#' unchanged. This is what the canvas app ([fig_app()]) does for every edit;
#' it can also be called directly.
#'
#' Existing arguments are replaced in place. A missing argument (for
#' example `h` on an image placed by width only) is inserted after the
#' call's last geometry argument. Non-literal arguments (`x = 2 + 2`) are
#' never rewritten; patching one is an error.
#'
#' @param file Path to the figure script.
#' @param id The element id.
#' @param x,y,w,h,xend,yend New values in mm. `NULL` leaves an argument
#'   unchanged.
#' @param object Optional name of the figure object (see [fig_locate()]).
#' @param digits Values are rounded to this many decimals.
#' @return The new script text (invisibly). The file is rewritten only if
#'   something changed.
#' @export
#' @examples
#' f <- tempfile(fileext = ".R")
#' writeLines(c(
#'   "fig <- figure(width = 89, height = 60) |>",
#'   "  add_panel('a.rds', id = 'a', x = 2, y = 2, w = 40, h = 40) # panel a"
#' ), f)
#' fig_patch(f, "a", x = 5.04, w = 42)
#' readLines(f)
fig_patch <- function(file, id, x = NULL, y = NULL, w = NULL, h = NULL,
                      xend = NULL, yend = NULL, object = NULL, digits = 1) {
  check_string(file)
  check_string(id)
  values <- list(x = x, y = y, w = w, h = h, xend = xend, yend = yend)
  values <- values[!vapply(values, is.null, TRUE)]
  for (nm in names(values)) check_number(values[[nm]], arg = nm)
  text <- read_script(file)
  if (!length(values)) return(invisible(text$lines))
  loc <- fig_locate(file, object = object)
  rows <- loc[!is.na(loc$id) & loc$id == id, , drop = FALSE]
  n_calls <- length(unique(rows$call))
  if (n_calls == 0) {
    cli::cli_abort("No {.fn add_*} call with id {.val {id}} in {.file {file}}.")
  }
  if (n_calls > 1) {
    cli::cli_abort(c(
      "Id {.val {id}} is used by {n_calls} calls in {.file {file}}.",
      "i" = "Give {.arg object} to say which figure to edit."
    ))
  }
  edits <- list()
  insert <- character()
  for (nm in names(values)) {
    new <- format_mm(values[[nm]], digits)
    r <- rows[rows$arg == nm, , drop = FALSE]
    if (!nrow(r)) {
      insert <- c(insert, paste0(nm, " = ", new))
      next
    }
    if (!r$literal) {
      cli::cli_abort(
        "{.arg {nm}} of {.val {id}} is {.code {r$value}} on line {r$line1}, not a literal number; it cannot be patched."
      )
    }
    if (identical(r$value, new)) next
    edits[[length(edits) + 1]] <- list(line1 = r$line1, col1 = r$col1,
                                       line2 = r$line2, col2 = r$col2,
                                       text = new)
  }
  if (length(insert)) {
    last <- rows[order(rows$line2, rows$col2), , drop = FALSE]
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

format_mm <- function(v, digits = 1) {
  v <- round(v, digits)
  if (v == 0) v <- 0 # no "-0"
  format(v, scientific = FALSE, trim = TRUE, drop0trailing = TRUE,
         nsmall = 0, digits = 15)
}

# Read a script keeping what is needed to write it back identically.
read_script <- function(file) {
  raw <- readBin(file, "raw", file.size(file))
  txt <- rawToChar(raw)
  Encoding(txt) <- "UTF-8"
  crlf <- grepl("\r\n", txt, fixed = TRUE)
  final_newline <- grepl("\n$", txt)
  lines <- strsplit(txt, "\r?\n")[[1]]
  if (!length(lines)) lines <- ""
  list(lines = lines, crlf = crlf, final_newline = final_newline)
}

write_script <- function(file, lines, info) {
  eol <- if (info$crlf) "\r\n" else "\n"
  txt <- paste(lines, collapse = eol)
  if (info$final_newline) txt <- paste0(txt, eol)
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(txt)), con)
  invisible(file)
}

# Map a parse-data column (tabs expanded to the next multiple of 8) to a
# character index in `line`.
col_to_char <- function(line, col) {
  chars <- strsplit(line, "")[[1]]
  pos <- 0L
  for (i in seq_along(chars)) {
    pos <- if (chars[i] == "\t") (pos %/% 8L + 1L) * 8L else pos + 1L
    if (pos >= col) return(i)
  }
  length(chars) + (col - pos)
}

# Apply replacements (each from line1:col1 to line2:col2, parse-data
# columns) right to left so earlier positions stay valid. An insertion has
# col1 = col2 + 1 on the same line.
apply_edits <- function(lines, edits) {
  key <- vapply(edits, function(e) e$line1 * 1e6 + e$col1, 0)
  for (e in edits[order(key, decreasing = TRUE)]) {
    l1 <- lines[e$line1]
    l2 <- lines[e$line2]
    insertion <- e$line1 == e$line2 && e$col1 > e$col2
    if (insertion) {
      at <- col_to_char(l1, e$col2)
      lines[e$line1] <- paste0(substr(l1, 1, at), e$text,
                               substr(l1, at + 1, nchar(l1)))
      next
    }
    a <- col_to_char(l1, e$col1)
    b <- col_to_char(l2, e$col2)
    new <- paste0(substr(l1, 1, a - 1), e$text, substr(l2, b + 1, nchar(l2)))
    lines <- c(lines[seq_len(e$line1 - 1)], new,
               lines[seq.int(e$line2 + 1, length.out = length(lines) - e$line2)])
  }
  lines
}
