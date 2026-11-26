script <- function(lines, env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".R", .local_envir = env)
  writeLines(lines, f)
  f
}

chain <- c(
  "fig <- figure(183, 120) |>",
  "  add_panel('a.rds', id = 'a', x = 1, y = 2, w = 3, h = 4) |> # comment a",
  "  add_text('Lab', 5, 6, id = 't') |>",
  "  add_rect(id = 'r', x = 1, y = 1, w = 2, h = 2)  # last",
  "fig_export(fig, 'x.pdf')"
)

test_that("script_calls() matches named, partial and positional arguments", {
  f <- script(chain)
  sc <- figkit:::script_calls(f, "fig")
  a <- sc$args
  expect_equal(a$value[a$fun == "figure"], c("183", "120"))
  expect_equal(a$arg[a$fun == "figure"], c("width", "height"))
  # piped: the first formal is the pipe's left-hand side
  t <- a[a$id %in% "t", ]
  expect_equal(t$arg, c("label", "x", "y", "id"))
  expect_equal(t$value[1:3], c("'Lab'", "5", "6"))
  expect_true(all(t$literal))
  expect_equal(sc$calls$id, c(NA, "a", "t", "r"))
  expect_true(all(!is.na(sc$calls$pipe_lhs[-1])))
  # fig_locate() now also finds positional geometry
  loc <- fig_locate(f)
  expect_equal(loc$value[loc$id == "t" & loc$arg == "x"], "5")
})

test_that("script_set_args() replaces, inserts and removes arguments", {
  f <- script(chain)
  figkit:::script_set_args(f, list(width = 89, height = 50.25), fun = "figure", object = "fig")
  figkit:::script_set_args(f, list(label = "Say \"hi\"", size = 7), id = "t")
  figkit:::script_set_args(f, list(align_row = "r1"), id = "a")
  l <- readLines(f)
  expect_equal(l[1], "fig <- figure(89, 50.25) |>")
  expect_equal(l[2], "  add_panel('a.rds', id = 'a', x = 1, y = 2, w = 3, h = 4, align_row = \"r1\") |> # comment a")
  expect_equal(l[3], "  add_text(\"Say \\\"hi\\\"\", 5, 6, id = 't', size = 7) |>")
  figkit:::script_set_args(f, list(align_row = NULL), id = "a")
  expect_equal(readLines(f)[2], chain[2])
  # removing the first argument takes the following comma
  figkit:::script_set_args(f, list(id = NULL), id = "r")
  expect_equal(readLines(f)[4], "  add_rect(x = 1, y = 1, w = 2, h = 2)  # last")
  expect_error(figkit:::script_set_args(f, list(x = 1), id = "nope"), "No call")
  g <- script(c("w0 <- 3", "fig <- figure(10, 10) |> add_rect(id = 'r', x = 1, y = 1, w = w0, h = 2)"))
  expect_error(figkit:::script_set_args(g, list(w = 4), id = "r"), "not a literal")
})

test_that("script_add_call() appends to the figure's pipe chain", {
  f <- script(chain)
  figkit:::script_add_call(f, "add_text('x', id = 'x', x = 1, y = 1)", "fig")
  l <- readLines(f)
  expect_equal(l[4], "  add_rect(id = 'r', x = 1, y = 1, w = 2, h = 2) |>  # last")
  expect_equal(l[5], "  add_text('x', id = 'x', x = 1, y = 1)")
  expect_equal(l[6], "fig_export(fig, 'x.pdf')")
  g <- script(c("fig <- figure(10, 10)", "fig <- fig |> add_text('a', id = 'a', x = 1, y = 1)"))
  figkit:::script_add_call(g, "add_text('b', id = 'b', x = 1, y = 1)", "fig")
  expect_equal(readLines(g)[2:3], c(
    "fig <- fig |> add_text('a', id = 'a', x = 1, y = 1) |>",
    "  add_text('b', id = 'b', x = 1, y = 1)"
  ))
  expect_s3_class(eval(parse(g)), "figkit_figure")
  expect_error(figkit:::script_add_call(g, "add_text()", "nope"), "No top-level")
})

test_that("script_delete_call() removes a link of the chain cleanly", {
  f <- script(chain)
  figkit:::script_delete_call(f, "t")
  expect_equal(readLines(f), chain[-3])
  # the last link: its pipe goes too
  figkit:::script_delete_call(f, "r")
  expect_equal(readLines(f), c(
    "fig <- figure(183, 120) |>",
    "  add_panel('a.rds', id = 'a', x = 1, y = 2, w = 3, h = 4) # comment a",
    "fig_export(fig, 'x.pdf')"
  ))
  # several calls on one line
  g <- script("fig <- figure(10, 10) |> add_text('a', id = 'a', x = 1, y = 1) |> add_text('b', id = 'b', x = 1, y = 1)")
  figkit:::script_delete_call(g, "a")
  expect_equal(readLines(g), "fig <- figure(10, 10) |> add_text('b', id = 'b', x = 1, y = 1)")
  h <- script("fig <- add_text(figure(10, 10), 'a', id = 'a', x = 1, y = 1)")
  expect_error(figkit:::script_delete_call(h, "a"), "not part of a pipe")
})

test_that("script_move_call() swaps adjacent links in the pipe chain", {
  f <- script(chain)
  figkit:::script_move_call(f, "t", "forward")
  l <- readLines(f)
  # Trailing content (pipe, comment) stays with its original line position;
  # only the call bodies swap.
  expect_equal(l[3], "  add_rect(id = 'r', x = 1, y = 1, w = 2, h = 2) |>")
  expect_equal(l[4], "  add_text('Lab', 5, 6, id = 't')  # last")
  # Swapping back restores the original perfectly
  figkit:::script_move_call(f, "t", "back")
  expect_equal(readLines(f), chain)
  # Already at top of chain: no-op
  figkit:::script_move_call(f, "a", "back")
  expect_equal(readLines(f), chain)
  # Already at bottom: no-op
  figkit:::script_move_call(f, "r", "forward")
  expect_equal(readLines(f), chain)
  # Not in a pipe chain: error
  g <- script("fig <- add_text(figure(10, 10), 'a', id = 'a', x = 1, y = 1)")
  expect_error(figkit:::script_move_call(g, "a", "forward"), "not part of a pipe")
})

test_that("new ids and new calls", {
  expect_equal(figkit:::next_element_id("umap", character()), "umap")
  expect_equal(figkit:::next_element_id("umap", c("umap", "umap_2")), "umap_3")
  expect_equal(figkit:::next_element_id("2 cells", character()), "el_2_cells")
  expect_equal(
    figkit:::new_call_code(list(type = "panel", path = "p/a.rds", x = 1, y = 2.25, w = 3, h = 4), "a"),
    "add_panel(\"p/a.rds\", id = \"a\", x = 1, y = 2.2, w = 3, h = 4)"
  )
  expect_equal(
    figkit:::new_call_code(list(type = "legend", from = "a", x = 5, y = 6), "legend"),
    "add_legend(from = \"a\", id = \"legend\", x = 5, y = 6)"
  )
  expect_equal(
    figkit:::new_call_code(list(type = "scalebar", on = "cells", length = 50, pixel_size = 0.325), "sb"),
    "add_scalebar(on = \"cells\", id = \"sb\", length = 50, pixel_size = 0.3)"
  )
  expect_equal(
    figkit:::new_call_code(list(type = "scalebar", on = "cells", length = 10, pixel_size = 0.1,
                                unit = "nm", corner = "topleft"), "sb"),
    "add_scalebar(on = \"cells\", id = \"sb\", length = 10, pixel_size = 0.1, unit = \"nm\", corner = \"topleft\")"
  )
  expect_equal(
    figkit:::new_call_code(list(type = "placeholder", x = 5, y = 5, w = 30, h = 20), "ph"),
    "add_placeholder(id = \"ph\", x = 5, y = 5, w = 30, h = 20)"
  )
  expect_equal(
    figkit:::new_call_code(list(type = "placeholder", x = 5, y = 5, w = 30, h = 20,
                                label = "WIP"), "ph"),
    "add_placeholder(id = \"ph\", x = 5, y = 5, w = 30, h = 20, label = \"WIP\")"
  )
  expect_error(figkit:::new_call_code(list(type = "nope"), "x"), "Unknown")
})
