test_that("fig_check() finds layout and journal problems", {
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  fig <- figure(150, 100, journal = "nature") |>
    add_panel(p, id = "a", x = 0, y = 0, w = 80, h = 60) |>
    add_panel(p, id = "b", x = 70, y = 10, w = 85, h = 60) |>
    add_text("tiny", x = 10, y = 95, id = "t", size = 4)
  chk <- fig_check(fig)
  expect_s3_class(chk, "figkit_check")
  expect_true(all(c("overlap", "bounds", "width", "font_size") %in% chk$check))
  expect_equal(chk$id[chk$check == "bounds"], "b")
  expect_equal(chk$id[chk$check == "font_size"], "t")
  expect_snapshot(print(chk))
})

test_that("fig_check() is clean for a well-formed figure", {
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  fig <- figure(89, 60, style = fig_style("nature")) |>
    add_panel(p, id = "a", x = 2, y = 2, w = 85, h = 56)
  expect_equal(nrow(fig_check(fig)), 0)
})

test_that("fig_check() flags unmapped levels and non-literal geometry", {
  p <- ggplot(toy_data(), aes(x, y, colour = g)) + geom_point()
  fig <- figure(89, 60, style = fig_style(colours = c(WT = "black"))) |>
    add_panel(p, id = "a", x = 2, y = 2, w = 85, h = 56)
  script <- withr::local_tempfile(fileext = ".R")
  writeLines(
    "fig <- figure(89, 60) |> add_panel(p, id = 'a', x = 1 + 1, y = 2, w = 85, h = 56)",
    script
  )
  chk <- fig_check(fig, script = script)
  expect_true(all(c("colour_map", "literal") %in% chk$check))
})

test_that("fig_info() reports element boxes and tags", {
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  fig <- figure(183, 60) |>
    add_panel(p, id = "b", x = 94, y = 2, w = 85, h = 56) |>
    add_panel(p, id = "a", x = 2, y = 2, w = 85, h = 56) |>
    add_text("Label", x = 50, y = 59, id = "lab")
  info <- fig_info(fig)
  expect_equal(info$id, c("b", "a", "lab"))
  expect_equal(info$tag, c("B", "A", NA))
  expect_equal(info$w[1:2], c(85, 85))
  expect_gt(info$w[3], 0)
})
