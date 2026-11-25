# Automatic panel tags in reading order: rows top-to-bottom (panels whose
# top edges are within `tag_tolerance` mm of the row's first panel share a
# row), then left-to-right. Literal tags are kept, and automatic tags skip
# any symbols already used by literal tags.

assign_tags <- function(fig, items = NULL) {
  type <- fig$style$tag$type
  els <- Filter(function(e) e$type %in% c("panel", "image"), fig$elements)
  if (!length(els)) return(character())
  ids <- names(els)
  tags <- vapply(els, function(e) if (is.null(e$tag)) NA_character_ else e$tag, "")
  auto <- vapply(els, function(e) is.null(e$tag), TRUE)
  names(tags) <- ids
  if (any(auto)) {
    if (type == "none") {
      tags[auto] <- NA_character_
    } else {
      box <- function(id) if (!is.null(items)) items[[id]]$box else el_box(els[[id]])
      x <- vapply(ids[auto], function(id) box(id)[["x"]], 0)
      y <- vapply(ids[auto], function(id) box(id)[["y"]], 0)
      o <- reading_order(x, y, fig$tag_tolerance)
      used <- tags[!auto & !is.na(tags)]
      seq <- setdiff(tag_sequence(type, sum(auto) + length(used)), used)
      tags[ids[auto][o]] <- seq[seq_len(sum(auto))]
    }
  }
  tags
}

reading_order <- function(x, y, tol = 5) {
  n <- length(x)
  if (!n) return(integer())
  o <- order(y, x)
  row <- integer(n)
  r <- 0L
  y0 <- -Inf
  for (i in o) {
    if (y[i] - y0 > tol) {
      r <- r + 1L
      y0 <- y[i]
    }
    row[i] <- r
  }
  order(row, x)
}

tag_sequence <- function(type, n) {
  if (type == "1") return(as.character(seq_len(n)))
  base <- if (type == "A") LETTERS else letters
  out <- base
  while (length(out) < n) out <- c(out, paste0(rep(base, each = 26), base))
  out[seq_len(n)]
}
