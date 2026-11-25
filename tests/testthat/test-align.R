margins_of <- function(fig) {
  figkit:::with_measure_device({
    b <- figkit:::build_figure(fig)
    lapply(b$items, function(it) figkit:::panel_margins(it$gtable))
  })
}

test_that("row alignment lines up plot-area top and bottom edges", {
  df <- toy_data()
  p1 <- ggplot(df, aes(x, y)) + geom_point() + labs(title = "A tall\ntwo-line title")
  p2 <- ggplot(df, aes(x, y * 1e6)) + geom_point() + labs(x = NULL)
  fig <- figure(183, 80) |>
    add_panel(p1, id = "a", x = 4, y = 4, w = 85, h = 70, align = "r") |>
    add_panel(p2, id = "b", x = 94, y = 10, w = 85, h = 60, align = "r")
  m <- margins_of(fig)
  expect_equal(4 + m$a$top, 10 + m$b$top, tolerance = 1e-6)
  expect_equal(4 + 70 - m$a$bottom, 10 + 60 - m$b$bottom, tolerance = 1e-6)
})

test_that("column alignment lines up left and right edges", {
  df <- toy_data()
  p1 <- ggplot(df, aes(x, y * 1e6)) + geom_point()
  p2 <- ggplot(df, aes(x, y, colour = g)) + geom_point()
  fig <- figure(100, 130) |>
    add_panel(p1, id = "a", x = 4, y = 4, w = 90, h = 60, align_col = "c") |>
    add_panel(p2, id = "b", x = 8, y = 66, w = 85, h = 60, align_col = "c")
  m <- margins_of(fig)
  expect_equal(4 + m$a$left, 8 + m$b$left, tolerance = 1e-6)
  expect_equal(4 + 90 - m$a$right, 8 + 85 - m$b$right, tolerance = 1e-6)
})
