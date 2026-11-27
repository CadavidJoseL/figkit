test_that("check_panel_source() accepts ggplots, paths, fig_target, and S3 objects", {
  p <- ggplot(toy_data(), aes(x, y)) + geom_point()
  expect_identical(figkit:::check_panel_source(p), p)
  f <- withr::local_tempfile(fileext = ".rds")
  saveRDS(p, f)
  expect_equal(figkit:::check_panel_source(f), f)
  expect_s3_class(figkit:::check_panel_source(fig_target("t")), "fig_target")
  expect_error(figkit:::check_panel_source("x.png"), "rds")
  expect_error(figkit:::check_panel_source(1L), "ggplot")
  expect_error(figkit:::check_panel_source(data.frame()), "ggplot")
})

test_that("check_panel_source() accepts S3 plot objects", {
  rp <- structure(list(), class = "recordedplot")
  expect_identical(figkit:::check_panel_source(rp), rp)
  grb <- grid::rectGrob(width = 0.5, height = 0.5)
  expect_identical(figkit:::check_panel_source(grb), grb)
})

test_that("in-memory grob panel renders via ggplotify", {
  skip_if_not_installed("ggplotify")
  grb <- grid::circleGrob(r = 0.3, gp = grid::gpar(fill = "steelblue"))
  fig <- figure(60, 40) |> add_panel(grb, id = "g", x = 0, y = 0, w = 60, h = 40)
  expect_s3_class(fig_grob(fig), "gTree")
})

test_that("non-ggplot RDS panel renders via ggplotify", {
  skip_if_not_installed("ggplotify")
  dir <- withr::local_tempdir()
  grb <- grid::circleGrob(r = 0.3, gp = grid::gpar(fill = "tomato"))
  f <- file.path(dir, "grob.rds")
  saveRDS(grb, f)
  fig <- figure(60, 40) |> add_panel(f, id = "g", x = 0, y = 0, w = 60, h = 40)
  expect_s3_class(fig_grob(fig), "gTree")
})
