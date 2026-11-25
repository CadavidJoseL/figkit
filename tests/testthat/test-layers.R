# Per-element PNG layers of the canvas app.

test_that("layers show the element at its place in the page", {
  skip_if_not_installed("png")
  fig <- figure(40, 30) |>
    add_rect(id = "r", x = 10, y = 5, w = 20, h = 10, fill = "red", colour = NA)
  built <- build_items(fig)
  dir <- withr::local_tempdir()
  lay <- figkit:::with_measure_device(
    figkit:::render_layers(fig, built, dir, dpi = 254), 40, 30
  )[[1]]
  expect_equal(c(lay$x, lay$y), c(8, 3))   # 2 mm bleed
  img <- png::readPNG(file.path(dir, lay$file))
  px_per_mm <- 254 / 25.4
  at <- function(x_mm, y_mm) {
    img[round((y_mm - lay$y) * px_per_mm), round((x_mm - lay$x) * px_per_mm), ]
  }
  expect_equal(at(20, 10)[4], 1)              # inside: opaque red
  expect_gt(at(20, 10)[1], 0.9)
  expect_equal(at(9, 4)[4], 0)                # bleed: transparent
  expect_equal(dim(img)[2], ceiling(24 * px_per_mm))
})

test_that("layer frames are whole pixels around the box plus bleed", {
  lay <- figkit:::layer_frame(c(x = 10, y = 5, w = 20, h = 10.01), dpi = 100, bleed = 2)
  expect_equal(c(lay$x, lay$y), c(8, 3))
  expect_equal(lay$px_w, ceiling(24 / 25.4 * 100))
  expect_equal(lay$px_h, ceiling(14.01 / 25.4 * 100))
  expect_equal(lay$w, lay$px_w / 100 * 25.4)
  expect_gte(lay$h, 14.01)
})
