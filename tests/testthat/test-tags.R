test_that("reading order groups rows with a tolerance", {
  x <- c(100, 5, 50, 5)
  y <- c(3, 0, 60, 62)
  expect_equal(figkit:::reading_order(x, y, tol = 5), c(2, 1, 4, 3))
})

test_that("tags follow reading order, skip literals and honour type", {
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  fig <- figure(183, 120, style = fig_style(tag = fig_tag_style("A"))) |>
    add_panel(p, id = "br", x = 94, y = 64, w = 85, h = 50) |>
    add_panel(p, id = "tl", x = 4, y = 4, w = 85, h = 50) |>
    add_panel(p, id = "tr", x = 94, y = 6, w = 85, h = 50, tag = "A") |>
    add_panel(p, id = "bl", x = 4, y = 64, w = 85, h = 50) |>
    add_panel(p, id = "none", x = 0, y = 0, w = 1, h = 1, tag = FALSE)
  tags <- figkit:::assign_tags(fig)
  expect_equal(tags[c("tr", "tl", "bl", "br")],
               c(tr = "A", tl = "B", bl = "C", br = "D"))
  expect_true(is.na(tags[["none"]]))
  fig$style$tag$type <- "none"
  expect_true(is.na(figkit:::assign_tags(fig)[["tl"]]))
  expect_equal(figkit:::tag_sequence("a", 28)[27:28], c("aa", "ab"))
  expect_equal(figkit:::tag_sequence("1", 3), c("1", "2", "3"))
})
