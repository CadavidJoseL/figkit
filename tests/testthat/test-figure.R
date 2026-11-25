test_that("figure() validates input", {
  expect_s3_class(figure(89, 60), "figkit_figure")
  expect_error(figure(-1, 60), "positive")
  expect_error(figure(89, 60, style = list()), "fig_style")
  expect_error(figure(89, 60, journal = "nope"), "Unknown journal")
})

test_that("add_* build elements and reject bad input", {
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  fig <- figure(183, 100) |>
    add_panel(p, id = "a", x = 1, y = 2, w = 80, h = 50) |>
    add_text("Hi", x = 10, y = 90)
  expect_named(fig$elements, c("a", "text_1"))
  expect_true(fig$elements$text_1$auto_id)
  expect_error(add_panel(fig, p, id = "a", x = 0, y = 0, w = 1, h = 1), "already exists")
  expect_error(add_panel(fig, "x.png", id = "b", x = 0, y = 0, w = 1, h = 1), "rds")
  expect_error(add_panel(fig, 1, id = "b", x = 0, y = 0, w = 1, h = 1), "ggplot")
  expect_error(add_panel(fig, p, id = "b", x = "1", y = 0, w = 1, h = 1), "number")
  expect_snapshot(print(fig, preview = FALSE))
})

test_that("rendering does not modify the user's plot", {
  p <- ggplot(toy_data(), aes(x, y, colour = g)) + geom_point()
  before <- figkit:::ggplot_key(p)
  fig <- figure(100, 60, style = fig_style(colours = c(WT = "red"))) |>
    add_panel(p, id = "a", x = 0, y = 0, w = 100, h = 60)
  fig_grob(fig)
  expect_equal(figkit:::ggplot_key(p), before)
  expect_null(p@scales$get_scales("colour"))
})
