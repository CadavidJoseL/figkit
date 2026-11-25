legend_fig <- function(..., hide = NULL) {
  d <- toy_data()
  p1 <- ggplot(d, aes(x, y, colour = g)) + geom_point()
  p2 <- ggplot(d, aes(x, y, colour = g)) + geom_line()
  st <- fig_style(colours = c(WT = "grey40", KO = "#D55E00", Rescue = "#0072B2"))
  figure(150, 60, style = st) |>
    add_panel(p1, id = "a", x = 0, y = 0, w = 60, h = 60) |>
    add_panel(p2, id = "b", x = 62, y = 0, w = 60, h = 60) |>
    add_legend(from = "b", id = "leg", x = 125, y = 10, hide = hide, ...)
}

has_legend <- function(gt) {
  any(vapply(gt$grobs[grepl("^guide-box", gt$layout$name)],
             function(g) inherits(g, "gtable"), TRUE))
}

test_that("add_legend() hides the legend in `from` (and `hide`) panels", {
  it <- build_items(legend_fig())$items
  expect_false(has_legend(it$b$gtable))
  expect_true(has_legend(it$a$gtable))
  it <- build_items(legend_fig(hide = TRUE))$items
  expect_false(has_legend(it$a$gtable))
  expect_false(has_legend(it$b$gtable))
  it <- build_items(legend_fig(hide = "a"))$items
  expect_false(has_legend(it$a$gtable))
})

test_that("the legend box has its natural size unless w/h are given", {
  it <- build_items(legend_fig())$items$leg
  expect_gt(it$box[["w"]], 3)
  expect_gt(it$box[["h"]], 5)
  expect_equal(unname(it$box[c("w", "h")]), unname(it$natural))
  it2 <- build_items(legend_fig(w = 25, h = 40))$items$leg
  expect_equal(unname(it2$box[c("w", "h")]), c(25, 40))
  h <- build_items(legend_fig(direction = "horizontal"))$items$leg
  expect_gt(h$box[["w"]], h$box[["h"]])
})

test_that("the shared legend uses the style's fonts and colour map", {
  skip_if_not_installed("xml2")
  f <- withr::local_tempfile(fileext = ".svg")
  fig_export(legend_fig(hide = TRUE), f)
  s <- svg_sizes(f)
  expect_equal(unname(s$font[c("WT", "KO", "Rescue")]), rep(6, 3))
  expect_equal(unname(s$font["g"]), 7)
  svg <- paste(readLines(f), collapse = "")
  expect_match(svg, "#D55E00", ignore.case = TRUE)
})

test_that("add_legend() validates `from` and `hide`", {
  expect_error(
    build_items(figure(50, 50) |> add_legend(from = "nope", id = "l", x = 0, y = 0)),
    "not a panel id"
  )
  expect_error(build_items(legend_fig(hide = "zzz")), "unknown panel")
  expect_error(
    figure(50, 50) |> add_legend(from = "a", id = "l", x = 0, y = 0, hide = 3),
    "hide"
  )
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  fig <- figure(50, 50) |>
    add_panel(p, id = "a", x = 0, y = 0, w = 40, h = 40) |>
    add_legend(from = "a", id = "l", x = 0, y = 0)
  expect_error(build_items(fig), "no legend")
})

test_that("legends are not tagged and count for overlap checks", {
  fig <- legend_fig() |>
    add_panel(ggplot(toy_data(), aes(x, y)) + geom_point(),
              id = "c", x = 120, y = 0, w = 30, h = 30)
  b <- build_items(fig)
  expect_false("leg" %in% names(b$tags))
  chk <- fig_check(fig)
  expect_true(any(chk$check == "overlap" & chk$id %in% c("leg", "c")))
})
